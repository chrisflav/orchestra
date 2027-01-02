import Lean.Data.Json
import Std.Data.HashMap
import Orchestra.Queue
import Orchestra.TaskLog
import Orchestra.ApiClient
import Orchestra.Resident.Inbox
import Orchestra.Store

open Lean (Json ToJson FromJson)

/-!
# Telling whoever queued a task that it has ended

Every change of a queue entry's status is a row of `queue_entry_event` (`Queue.saveEntry`), with
an id that only grows. The ones into a final status — `done`, `failed`, `unfinished`,
`cancelled` — are the completions, and that id is the cursor both ways of being told use:

* **A resident** (the entry was queued through a client whose file names it,
  `ApiClient.resident`, or by the resident itself with `queue_task`) gets an **inbox item**,
  source `queue`, event `<entry>@<event id>`. The daemon's resident loop runs `sweep` every few
  seconds; the inbox's batch window (`residents.batch_window`) is what folds several completions
  close together into one turn, as it does for every other source, and its unique key is what
  keeps a completion from being delivered twice. Where the sweep has got to is kept in the
  database (`queue_notify_cursor`), so a restart, however long the daemon was down, neither loses
  a completion nor delivers one again (`startCursor`).
* **Any API client** reads its own completions with `GET /api/v1/queue/completions?after=<cursor>`
  (`feed`), or follows them on `/sse/v1/queue/completions`. Nothing is pushed anywhere: orchestra
  holds no URL of the client's to call, and a client that was down catches up from its cursor.

An entry queued with `notify: false` (`QueueEntry.notify`) is left out of both.

What a completion says is kept short, like `orchestra queue log --final`: the entry and its task,
the repository, the status and why, the pull requests the run mentions, and the end of its final
answer. The rest is the log's (`orchestra queue log`, or a resident's `read_task_log` tool).
-/

namespace Orchestra.QueueNotify

open Orchestra.Queue (QueueEntry)

/-- The statuses an entry ends in. -/
def finalStatuses : List String := ["done", "failed", "unfinished", "cancelled"]

/-- How much of the final answer a completion carries. -/
def answerTailChars : Nat := 600

/-- Rows read per query when scanning for completions. -/
def scanPage : Nat := 500

/-- One change of status into a final one, as the feed reads it. -/
structure Ended where
  cursor : Nat
  entryId : String
  status : String
  changedAt : String
  actor : Option String := none
  reason : Option String := none
deriving Repr, Inhabited

private def ofRow (r : Store.QueueEntryEventRow) : Ended :=
  { cursor := r.id.toNat, entryId := r.entry_id, status := r.status, changedAt := r.changed_at
    actor := r.actor, reason := r.reason }

/-- The status changes after `after`, oldest first, at most `scanPage`, final or not: the caller
    advances its cursor over all of them. -/
def changesAfter [Monad m] [MonadQueueRead m] (after : Nat) : m (Array Ended) := do
  return (← queueEventRowsAfter after scanPage).map ofRow

/-- The cursor that skips everything recorded so far: for a client that wants only what ends from
    now on (`after=latest`). -/
def latestCursor [Monad m] [MonadQueueRead m] : m Nat := do
  return ((← latestQueueEventRows 1)[0]?.map (ofRow · |>.cursor)).getD 0

/-- The name the residents' sweep keeps its cursor under (`queue_notify_cursor`). -/
def residentsCursorName : String := "residents"

open Db.Query.DSL in
/-- The cursor saved under `name`, if one ever was. -/
def loadCursor (name : String := residentsCursorName) : IO (Option Nat) := do
  let rows ← Store.run <| HasModel.fetch <| query% do
    let r ← from Store.QueueNotifyCursorRow
    guard r.name = name
    select r
  return rows[0]?.map (·.cursor.toNat)

/-- Save `cursor` under `name`. -/
def saveCursor (cursor : Nat) (name : String := residentsCursorName) : IO Unit :=
  Store.run <| HasModel.save ({ name, cursor := Int.ofNat cursor } : Store.QueueNotifyCursorRow)

/-- Where a daemon's `sweep` starts: where the last one got to, saved in the database as it went,
    so whatever ended while no daemon was sweeping — the restart's own `unfinished`, a cancel made
    just before it stopped, a week of downtime — is delivered, and nothing twice. The very first
    start has no cursor and starts at the end: what ended before notices existed is not news. -/
def startCursor (name : String := residentsCursorName) : IO Nat := do
  if let some c ← loadCursor name then return c
  let c ← latestCursor
  saveCursor c name
  return c

/-- The resident a `queue_task` stamp names: `resident-<name>@<day>`, where the day has no `@`
    and the name may. -/
def residentOfStamp (spawnedBy : String) : Option String := do
  guard (spawnedBy.startsWith "resident-")
  let rest := (spawnedBy.drop "resident-".length).toString
  let parts := rest.splitOn "@"
  guard (parts.length ≥ 2)
  let name := "@".intercalate parts.dropLast
  guard (!name.isEmpty)
  return name

/-- The resident to tell that `e` ended, if it was one's: queued through a client whose file
    names a resident, or by a resident itself with `queue_task`. `client` looks a client up by
    name. -/
def residentFor [Monad m] (client : String → m (Option ApiClient.ApiClient)) (e : QueueEntry) :
    m (Option String) := do
  if let some name := e.apiClient then
    return (← client name).bind (·.resident)
  return e.spawnedBy.bind residentOfStamp

/-- Whether resident `name` has a task queued or running whose end it will be told of. -/
def awaits [Monad m] [MonadLogger m] [MonadQueueRead m]
    (client : String → m (Option ApiClient.ApiClient)) (name : String) : m Bool := do
  for e in ← Queue.activeEntries do
    if e.notify != some false && (← residentFor client e) == some name then return true
  return false

/-- Everything a completion says. -/
structure Completion where
  ended : Ended
  entry : QueueEntry
  answer : Option TaskLog.FinalAnswer := none
  pullRequests : Array String := #[]
  costUsd : Option Float := none
  /-- The entry that carries an `unfinished` run on, when one has been queued. -/
  continuedBy : Option String := none
  /-- That entry's number, and the number of the entry's own run (`Orchestra.RecordNumber`). -/
  continuedByNumber : Option Nat := none
  taskNumber : Option Nat := none


/-- The first non-blank line of a prompt, without Markdown heading marks, at most 100 characters. -/
def promptLine (prompt : String) : String :=
  let line := ((prompt.splitOn "\n").find? (!·.trimAscii.isEmpty)).getD ""
  let line := (line.trimAscii.toString.dropWhile (· == '#')).trimAscii.toString
  if line.length ≤ 100 then line else (line.take 99).toString ++ "…"

/-! ### What a completion takes from the host

A completion is built from its run's log, which is files under the data directory (`TaskLog.load`),
and is kept once built in the process's memory (`completionCache`). Both stay `IO`, and the
generic code below is handed them as a `CompletionHost`, as the dashboard's reads are handed
`Dashboard.HostReads` (`docs/effects.md` §5.14). -/

/-- What building a completion takes from the host. -/
structure CompletionHost (m : Type → Type) where
  /-- Every item of run `id`'s log, with `secrets` scrubbed from it (`TaskLog.load`). -/
  taskLog : (repo : Option RepoPair) → (id : String) → (secrets : List String) →
    m (Array TaskLog.Item)
  /-- The completion already built for the change `ev`, if there is one. -/
  cached? : (ev : Ended) → m (Option Completion)
  /-- Keep the completion built for the change `ev`. -/
  keep : (ev : Ended) → Completion → m Unit

/-- What the run's log says, read and redacted: the final answer, the pull requests, the spend. -/
def completionOf [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m]
    (h : CompletionHost m) (ev : Ended) (e : QueueEntry) (secrets : List String := []) :
    m Completion := do
  let items ← match e.taskId with
    | some tid => h.taskLog e.repo tid secrets
    | none => pure #[]
  let summary := TaskLog.summarizeLog
    ((items.filter (·.kind == "agent")).toList.map (·.event.compress))
  let continuation ← if ev.status == "unfinished" then
      match e.taskId with
      | some tid => Queue.continuationOf tid e.apiClient
      | none => pure none
    else pure none
  let taskNumber ← match e.taskId with
    | some tid => pure ((← TaskStore.loadTask tid).bind (·.number))
    | none => pure none
  return { ended := ev, entry := e, answer := TaskLog.finalAnswer items
           pullRequests := TaskLog.pullRequestsOf items, costUsd := summary.costUsd
           continuedBy := continuation.map (·.id)
           continuedByNumber := continuation.bind (·.number), taskNumber }

private def optStr : Option String → Json
  | some s => .str s
  | none => .null

/-- A completion as the API serves it. -/
def Completion.toJson (c : Completion) : Json :=
  Json.mkObj [
    ("cursor", ToJson.toJson c.ended.cursor),
    ("entryId", .str c.entry.id),
    ("number", match c.entry.number with | some n => ToJson.toJson n | none => .null),
    ("label", .str c.entry.label),
    ("taskId", optStr c.entry.taskId),
    ("taskLabel", optStr (c.entry.taskId.map (RecordNumber.label · c.taskNumber))),
    ("upstream", optStr (c.entry.repo.map (·.upstream.toString))),
    ("fork", optStr (c.entry.repo.map (·.fork.toString))),
    ("status", .str c.ended.status),
    ("changedAt", .str c.ended.changedAt),
    ("actor", optStr c.ended.actor),
    ("reason", optStr c.ended.reason),
    ("prompt", .str (promptLine c.entry.prompt)),
    ("externalId", optStr c.entry.externalId),
    ("pullRequests", ToJson.toJson c.pullRequests),
    ("endReason", optStr (c.answer.bind (·.endReason))),
    ("costUsd", match c.costUsd with | some x => ToJson.toJson x | none => .null),
    ("answerTail", optStr (c.answer.map fun a => TaskLog.textTail a.text.trimAscii.toString answerTailChars)),
    ("continuedBy", optStr c.continuedBy),
    ("continuedByLabel", optStr (c.continuedBy.map (RecordNumber.label · c.continuedByNumber)))]

/-- A completion as the resident reads it: a few lines, like `orchestra queue log --final`.
    `byTool`: whether it reads the rest with `read_task_log` rather than with the CLI. -/
def Completion.text (c : Completion) (byTool : Bool := false) : String := Id.run do
  let e := c.entry
  let task := match e.taskId with
    | some t => s!" (task {RecordNumber.label t c.taskNumber})"
    | none => " (it never ran)"
  let repo := match e.repo with
    | some r => if r.fork == r.upstream then s!" on {r.upstream}" else s!" on {r.upstream} (fork {r.fork})"
    | none => ""
  let why := match c.ended.reason with | some r => s!" — {r}" | none => ""
  let mut lines := #[s!"Entry {e.label}{task}{repo} ended {c.ended.status}{why}."]
  let p := promptLine e.prompt
  unless p.isEmpty do lines := lines.push s!"It was: {p}"
  unless c.pullRequests.isEmpty do
    lines := lines.push s!"Pull requests: {", ".intercalate c.pullRequests.toList}"
  if let some n := c.continuedBy then
    lines := lines.push s!"It is continued as entry {RecordNumber.label n c.continuedByNumber}; you will be told when that one ends."
  match c.answer with
  | some a =>
    let how := match a.endReason with | some r => s!" (the run ended {r})" | none => ""
    lines := lines.push s!"The end of its final answer{how}:"
    lines := lines.push (TaskLog.textTail a.text.trimAscii.toString answerTailChars)
  | none => pure ()
  lines := lines.push <| if byTool then
      s!"More: your read_task_log tool, with entry {e.label} and view summary, tail or full"
    else s!"More: orchestra queue log {e.label} --summary | --tail N | --full"
  return "\n".intercalate lines.toList

/-! ### Building a completion once

A completion reads its run's whole log. It does not change once the entry has ended, so it is
built once and kept, by its cursor; a client's feed, the stream polling it every two seconds and
the residents' sweep share the one. -/

/-- How many completions are kept. -/
def maxCachedCompletions : Nat := 1000

private initialize completionCache : IO.Ref (Std.HashMap String Completion) ← IO.mkRef {}

/-- What a completion is kept under: the change and its entry, and the data root they are in — the
    same cursor names another change in another store (a test's). -/
private def cacheKey (ev : Ended) : IO String :=
  return s!"{← Dirs.dataBase}|{ev.cursor}|{ev.entryId}"

/-- The completion already built for the change `ev`, if there is one. -/
def cachedCompletion? (ev : Ended) : IO (Option Completion) := do
  return (← completionCache.get)[← cacheKey ev]?

/-- Keep `c` as the completion of the change `ev`. -/
private def keepCompletion (ev : Ended) (c : Completion) : IO Unit := do
  let key ← cacheKey ev
  completionCache.modify fun m =>
    (if m.size ≥ maxCachedCompletions then {} else m).insert key c

/-- The host: the run logs on disk, and the cache in this process. -/
def host : CompletionHost IO where
  taskLog repo id secrets := TaskLog.load repo id secrets
  cached? := cachedCompletion?
  keep := keepCompletion

/-- `completionOf`, built at most once per change of status. -/
def completionCached [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m]
    (h : CompletionHost m) (ev : Ended) (e : QueueEntry) (secrets : List String := []) :
    m Completion := do
  if let some c ← h.cached? ev then return c
  let c ← completionOf h ev e secrets
  h.keep ev c
  return c

/-- The inbox item for `c`: `(eventId, payload)`; `byTool` as for `Completion.text`. -/
def inboxItem (c : Completion) (byTool : Bool := false) : String × Json :=
  (s!"{c.entry.id}@{c.ended.cursor}",
   (c.toJson).setObjVal! "kind" (.str "queue_completion") |>.setObjVal! "text" (.str (c.text byTool)))

/-- Whether `e` asked to be told. -/
def wantsNotice (e : QueueEntry) : Bool := e.notify != some false

/-- One pass for the residents: every completion after `cursor` of an entry a resident queued, and
    that did not opt out, goes into that resident's inbox. Answers a line per delivery for the
    daemon's log, and the cursor past everything it read, which is also handed to `saveCursor` as it
    goes, so a restart takes up from there. `client` looks an API client up by name; `onCli` is
    whether a resident has one of its own, and so the CLI in place of `queue_task` and
    `read_task_log`.

    Generic: `sweep` is this in `IO`, and a test runs it against a fake queue and inbox. -/
def sweepWith [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m]
    [MonadResidentStore m] (h : CompletionHost m) (cursor : Nat) (secrets : List String)
    (client : String → m (Option ApiClient.ApiClient)) (saveCursor : Nat → m Unit)
    (onCli : String → m Bool := fun _ => pure false) :
    m (Array String × Nat) := do
  let mut log : Array String := #[]
  let mut clients : List (String × Option ApiClient.ApiClient) := []
  let mut cursor := cursor
  repeat
    let changes ← changesAfter cursor
    for ev in changes do
      if finalStatuses.contains ev.status then
        if let some e ← Queue.findEntry ev.entryId then
          if wantsNotice e then
            -- Each client file read once a pass, not once a completion.
            if let some n := e.apiClient then
              unless (clients.lookup n).isSome do clients := (n, ← client n) :: clients
            let cache := clients
            let lookup (n : String) : m (Option ApiClient.ApiClient) := do
              match cache.lookup n with
              | some c => return c
              | none => client n

            if let some resident ← residentFor lookup e then
              let c ← completionCached h ev e secrets
              -- Queued with `queue_task`, so it has `read_task_log` beside it, unless it has since
              -- been given a client.
              let byTool ← if e.apiClient.isNone then (! ·) <$> onCli resident else pure false
              let (eventId, payload) := inboxItem c byTool
              -- Not trusted: the notice is orchestra's, but it quotes the run's prompt and the
              -- end of its agent's answer, and either may carry text written to look like an
              -- instruction. Marked as any other outside text is (`Resident.renderItem`).
              match ← Resident.insert resident "queue" eventId false payload with
              | some item =>
                log := log.push s!"entry {e.id} ended {ev.status}; told resident {resident} \
(inbox item {item})"
              | none => pure ()
      cursor := ev.cursor
    -- Kept as it goes, so a restart takes up from here (`startCursor`).
    unless changes.isEmpty do saveCursor cursor
    if changes.size < scanPage then break
  return (log, cursor)

/-- `sweepWith` in `IO`, from and onto `cursor`: the run logs on disk, the client files, and the
    cursor saved in the database (`saveCursor`). -/
def sweep (cursor : IO.Ref Nat) (secrets : List String := [])
    (client : String → IO (Option ApiClient.ApiClient) := ApiClient.loadClient) :
    IO (Array String) := do
  let (log, next) ← sweepWith host (← cursor.get) secrets client (fun c => saveCursor c)
    -- A client file that cannot be read leaves the tools in place, as when its session starts.
    (fun name => try return (← ApiClient.forResident name).isSome catch _ => return false)
  cursor.set next
  return log

/-- How many completions one call of `feed` builds from their logs; the rest wait for the next. -/
def maxBuiltPerFeed : Nat := 10

/-- A page of client `c`'s completions after `after`: at most `limit` of them, and the cursor to
    ask from next — past every change read, so a client is not handed the same scan twice. Which
    ends a client is told of is decided here: only those of its own entries (`Queue.isClientEntry`),
    and the operator (`none`) is told of all. -/
def feed [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m] (h : CompletionHost m)
    (c : Option ApiClient.ApiClient) (after limit : Nat) (secrets : List String := []) :
    m (Array Completion × Nat) := do
  let mut out : Array Completion := #[]
  let mut cursor := after
  let mut scanned := 0
  let mut built := 0
  let mut full := false
  -- Bounded, so a request from a client far behind on a busy queue answers in bounded time; the
  -- cursor it gets back moves it on. Both the rows scanned and the completions built from their
  -- logs (`maxBuiltPerFeed`): one already built costs nothing (`completionCached`).
  while scanned < 10 * scanPage && !full do
    let changes ← changesAfter cursor
    for ev in changes do
      if out.size ≥ limit then
        full := true
        break
      if finalStatuses.contains ev.status then
        if let some e ← Queue.findEntry ev.entryId then
          let mine := match c with
            | some c => Queue.isClientEntry c.name c.resident e
            | none => true
          if mine && wantsNotice e then
            match ← h.cached? ev with
            | some done => out := out.push done
            | none =>
              -- Left for the next request, which starts at it.
              if built ≥ maxBuiltPerFeed then
                full := true
                break
              built := built + 1
              out := out.push (← completionCached h ev e secrets)
      cursor := ev.cursor
    scanned := scanned + changes.size
    if changes.size < scanPage then break
  return (out, cursor)

end Orchestra.QueueNotify
