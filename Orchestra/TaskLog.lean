import Lean.Data.Json
import Std.Data.HashMap
import Orchestra.Config
import Orchestra.Dirs
import Orchestra.Redact
import Orchestra.TaskStore
import Orchestra.Utils.FileRange

open Lean (Json ToJson FromJson)

/-!
# A run's log, as a client reads it

A task's trace lives in `<data>/logs/<repo>/`, one file per attempt: `<id>.log` for the first,
`<id>.retry<k>.log` for the `k`-th validation retry, each a JSON line per agent event
(`StreamFormat.Event`). Next to each attempt the run writes what its validation said,
`<id>[.retry<k>].validation.json` (`writeValidation`) — kept out of the attempt's own file, which
the agent's stream rewrites whole when a restarted daemon picks the run up again.

The log a client follows (`GET /api/v1/queue/{id}/log`) is these read in order and numbered: per
attempt a marker, the agent's events, then the validation record. Attempt `k + 1`'s file is only
created after attempt `k` and its validation are over, so the numbering only ever grows at the
end, and `seq` is a cursor a client can reconnect from (`--since`).

Everything read here goes through `Redact.redact` first: the log is the agent's whole run, and a
client is not the operator.

The views a reading agent asks for so as not to flood its context — the final answer, the last
few events, one line per attempt — are computed here, from the items, so that they are pure and
pinned by `OrchestraTest.QueueLog`.
-/

namespace Orchestra.TaskLog

/-- How many attempts a log is followed across: the first, plus this many validation retries.

    A hard ceiling, not a guess at the usual case — a repository whose `validation.max_retries`
    reaches it would have its last attempts left out. It is set well above any retry count that
    makes sense (each attempt is a full agent run) so that this is a bound on a runaway config
    rather than one anybody tunes against. -/
def maxAttempts : Nat := 100

/-- Where the logs of tasks on `repo` are. -/
def logDir (repo : Option RepoPair) : IO System.FilePath :=
  return (← Dirs.dataBase) / "logs" / repoLogDir repo

/-- What attempt `k`'s files are suffixed with: nothing for the first. -/
def attemptSuffix (attempt : Nat) : String :=
  if attempt == 0 then "" else s!".retry{attempt}"

def attemptFile (dir : System.FilePath) (id : String) (attempt : Nat) : System.FilePath :=
  dir / s!"{id}{attemptSuffix attempt}.log"

def validationFile (dir : System.FilePath) (id : String) (attempt : Nat) : System.FilePath :=
  dir / s!"{id}{attemptSuffix attempt}.validation.json"

/-- The complete lines of `raw`: a last line with no newline after it is still being written,
    and is left for the read that finds it whole — a follower that counted it now would count it
    again, or skip what comes after it, once it is. -/
def completeLines (raw : String) : Array String :=
  ((raw.splitOn "\n").dropLast.filter (!·.trimAscii.isEmpty)).toArray

/-! ## Validation records -/

/-- How much of a validation's output is kept: the end of it, which is where a build or a test
    run says what failed. -/
def maxValidationOutput : Nat := 65536

/-- The last `n` characters of `s`, marked as cut when they are not all of it. -/
def textTail (s : String) (n : Nat) : String :=
  if s.length ≤ n then s else "…" ++ (s.drop (s.length - n)).toString

/-- Record what attempt `attempt`'s validation said: whether it passed, and the end of its output,
    redacted (`Redact.redact`) with the run's own `secrets` — the credentials the run was handed,
    which nothing that reads the record later knows. -/
def writeValidation (repo : Option RepoPair) (id : String) (attempt : Nat) (passed : Bool)
    (output : String) (secrets : List String := []) : IO Unit := do
  let dir ← logDir repo
  IO.FS.createDirAll dir
  let output := Redact.redact secrets output
  let j := Json.mkObj [("type", "validation"), ("attempt", ToJson.toJson attempt),
    ("passed", Json.bool passed), ("output", Json.str (textTail output maxValidationOutput)),
    ("at", Json.str (← TaskStore.currentIso8601))]
  IO.FS.writeFile (validationFile dir id attempt) (j.compress ++ "\n")

/-! ## The items a client follows -/

/-- One numbered item of a run's log. `kind` is `attempt` (an attempt began), `agent` (one of the
    agent's events, as `StreamFormat.Event` writes it), or `validation`. -/
structure Item where
  seq : Nat
  attempt : Nat
  kind : String
  event : Json
deriving Inhabited

instance : ToJson Item where
  toJson i := Json.mkObj [("seq", ToJson.toJson i.seq), ("attempt", ToJson.toJson i.attempt),
    ("kind", Json.str i.kind), ("event", i.event)]

/-- Parse one redacted line; a line that is not JSON (a torn write) is kept as an `unknown`. -/
private def parseLine (secrets : List String) (line : String) : Json :=
  match Json.parse (Redact.redact secrets line) with
  | .ok j => j
  | .error _ => Json.mkObj [("type", "unknown"), ("event_type", "parse_error")]

/-- Number a run's attempts' events and validation records, already parsed and redacted, into
    items. -/
def collectParsed (attempts : Array (Array Json)) (validations : Array (Option Json)) :
    Array Item := Id.run do
  let mut out : Array Item := #[]
  let mut seq := 0
  for h : k in [0:attempts.size] do
    seq := seq + 1
    out := out.push { seq, attempt := k, kind := "attempt"
                      event := Json.mkObj [("type", "attempt"), ("attempt", ToJson.toJson k)] }
    for ev in attempts[k] do
      seq := seq + 1
      out := out.push { seq, attempt := k, kind := "agent", event := ev }
    if let some (some v) := validations[k]? then
      seq := seq + 1
      out := out.push { seq, attempt := k, kind := "validation", event := v }
  return out

/-- Number a run's attempts (`attemptLines`) and validation records into items, redacting every
    line. Pure, so the numbering is pinned without files.

    The numbering is stable because the files only grow: an attempt's log is appended to, a
    restarted daemon keeps the lines the one before wrote (`Sandbox.launchAgent`), a line still
    being written is not read (`completeLines`), and attempt `k + 1`'s file is only created after
    attempt `k` and its validation are over. -/
def collect (attempts : Array (Array String)) (validations : Array (Option String))
    (secrets : List String := []) : Array Item :=
  collectParsed (attempts.map (·.map (parseLine secrets))) (validations.map (·.map (parseLine secrets)))

/-! ### Reading without redoing

A follower looks at the log every second, and every follower of a run, and every completion
summary, reads the same files. What has been read, redacted and parsed is kept: a file whose size
and modification time have not changed is not read again, and one that has grown is read only from
where the last read stopped. -/

/-- How far one file has been read: enough to tell, next time, whether it has only grown since. -/
private structure Progress where
  size : UInt64
  mtime : IO.FS.SystemTime
  /-- The first bytes of the file, so a file written anew from its start is not mistaken for one
      that grew. -/
  head : ByteArray
  /-- Bytes consumed: up to and including the last newline read. -/
  consumed : Nat

/-- What has been made of one file so far: its events, parsed and redacted with the secrets
    `secretsKey` hashes. -/
private structure FileCache where
  progress : Progress
  events : Array Json
  secretsKey : UInt64

/-- One file's complete lines as they were written, unredacted (`taskLogLines`). -/
private structure LineCache where
  progress : Progress
  lines : Array String

/-- Values kept by key under a budget of bytes: each entry says how many bytes it holds, one that
    holds more than `fileMax` on its own is not kept at all, and once the entries together hold more
    than `budget`, whole entries go, the least recently used first. -/
structure ByteBoundedCache (α : Type) where
  /-- The value, the bytes it holds, and when it was last put or read (`clock`). -/
  entries : Std.HashMap String (α × Nat × Nat) := {}
  /-- The bytes all entries hold together. -/
  bytes : Nat := 0
  clock : Nat := 0
  budget : Nat
  fileMax : Nat

namespace ByteBoundedCache

variable {α : Type}

instance : Nonempty (ByteBoundedCache α) := ⟨{ budget := 0, fileMax := 0 }⟩

def find? (c : ByteBoundedCache α) (key : String) : Option α := c.entries[key]?.map (·.1)

/-- Mark `key` as just used, so that it is evicted after everything else. -/
def touch (c : ByteBoundedCache α) (key : String) : ByteBoundedCache α :=
  match c.entries[key]? with
  | none => c
  | some (v, n, _) => { c with entries := c.entries.insert key (v, n, c.clock), clock := c.clock + 1 }

def erase (c : ByteBoundedCache α) (key : String) : ByteBoundedCache α :=
  match c.entries[key]? with
  | none => c
  | some (_, n, _) => { c with entries := c.entries.erase key, bytes := c.bytes - n }

/-- The key used least recently. -/
private def oldest? (c : ByteBoundedCache α) : Option String :=
  (c.entries.fold (init := none) fun acc k (_, _, used) =>
    match acc with
    | some (_, u) => if used < u then some (k, used) else acc
    | none => some (k, used)).map (·.1)

/-- Keep `v`, holding `n` bytes, under `key` in place of what was there; then evict the least
    recently used entries until the rest fit the budget. -/
def put (c : ByteBoundedCache α) (key : String) (v : α) (n : Nat) : ByteBoundedCache α := Id.run do
  let c := c.erase key
  if n > c.fileMax then return c
  let entries := c.entries.insert key (v, n, c.clock)
  let mut c := { c with entries, bytes := c.bytes + n, clock := c.clock + 1 }
  while c.bytes > c.budget do
    let some k := c.oldest? | break
    c := c.erase k
  return c

end ByteBoundedCache

/-- A whole run as last loaded: the size and time of each of its files, and the items. -/
private structure RunCache where
  stamp : Array (Option (UInt64 × IO.FS.SystemTime))
  secretsKey : UInt64
  items : Array Item

/-- How many files and runs are kept. A follower's run stays in; a run nobody reads drops out
    when the cache is full and is cleared. -/
def maxCachedLogs : Nat := 64

/-- How many bytes of lines `taskLogLines` keeps between reads, over all files together. These
    are a log's whole text: a few long runs are tens of megabytes each. -/
def maxLineCacheBytes : Nat := 32 * 1024 * 1024

/-- A file longer than this is not kept by `taskLogLines` at all, so that one run cannot push out
    every other: it is read whole each time it has changed. -/
def maxCachedLineFileBytes : Nat := 8 * 1024 * 1024

private initialize fileCache : IO.Ref (Std.HashMap String FileCache) ← IO.mkRef {}
private initialize lineCache : IO.Ref (ByteBoundedCache LineCache) ←
  IO.mkRef { budget := maxLineCacheBytes, fileMax := maxCachedLineFileBytes }
/-- How many complete lines each file holds, as far as it has been read (`taskLogTail`). -/
private initialize countCache : IO.Ref (Std.HashMap String (Progress × Nat)) ← IO.mkRef {}
private initialize runCache : IO.Ref (Std.HashMap String RunCache) ← IO.mkRef {}

private def headBytes : Nat := 64

private def stampOf (path : System.FilePath) : IO (Option (UInt64 × IO.FS.SystemTime)) := do
  try
    let md ← path.metadata
    return some (md.byteSize, md.modified)
  catch _ => return none

private def sameBytes (a b : ByteArray) : Bool :=
  a.size == b.size && (List.range a.size).all fun i => a.get! i == b.get! i

/-- The lines of `bytes`, which end in a newline, that say anything. -/
private def linesOf (bytes : ByteArray) : Array String :=
  let chunk := String.fromUTF8? bytes |>.getD ""
  ((chunk.splitOn "\n").filter (!·.trimAscii.isEmpty)).toArray

/-- How many lines `linesOf bytes` answers, without making them. -/
private def countLinesOf (bytes : ByteArray) : Nat := Id.run do
  let mut n := 0
  let mut blank := true
  for b in bytes do
    if b == 10 then
      unless blank do n := n + 1
      blank := true
    else if !(b == 32 || b == 9 || b == 13) then
      blank := false
  return if blank then n else n + 1

/-- Read the complete lines of the file at `path` (whose size and time are `stamp`) that `prev`
    has not seen: only what was appended, when the file has merely grown since `prev`, and the whole
    file otherwise. Answers how far the file has now been read, whether the lines continue the ones
    `prev` saw (`false`: start again from these), and the lines' bytes, up to and including the
    last newline. The last line is left out while it has no newline after it: it is still being
    written. -/
private def readAppended (path : System.FilePath) (stamp : UInt64 × IO.FS.SystemTime)
    (prev : Option Progress) : IO (Progress × Bool × ByteArray) := do
  let (size, mtime) := stamp
  let fileSize := size.toNat
  let head ← Utils.FileRange.read path 0 (min headBytes fileSize)
  let (from_, continues, keptHead) := match prev with
    | some c =>
      if c.consumed ≤ fileSize &&
          sameBytes (head.extract 0 (min c.head.size head.size)) c.head &&
          c.head.size == min headBytes c.consumed then (c.consumed, true, c.head)
      else (0, false, ByteArray.empty)
    | none => (0, false, ByteArray.empty)
  -- Only what was appended since the last read: a follower of a long run looks every second.
  let bytes ← Utils.FileRange.read path from_ (fileSize - from_)
  -- Up to the last newline: what follows it is a line still being written.
  let mut lastNl := none
  let mut j := bytes.size
  while j > 0 do
    j := j - 1
    if bytes.get! j == 10 then
      lastNl := some j
      break
  let (lines, consumed) := match lastNl with
    | none => (ByteArray.empty, from_)
    | some nl => (bytes.extract 0 (nl + 1), from_ + nl + 1)
  let newHead := if keptHead.size == min headBytes consumed then keptHead
    else head.extract 0 (min headBytes consumed)
  return ({ size, mtime, head := newHead, consumed }, continues, lines)

/-- Put `v` under `key`, clearing the cache first when it is full and `key` is new. -/
private def remember {α : Type} (cache : IO.Ref (Std.HashMap String α)) (key : String) (v : α) :
    IO Unit :=
  cache.modify fun m => (if m.size ≥ maxCachedLogs && !m.contains key then {} else m).insert key v

/-- The events of the file at `path`, parsed and redacted, its last line left out while it is
    incomplete; reading only what was appended since the last call. -/
private def readEvents (path : System.FilePath) (secrets : List String) (key : UInt64)
    (stamp : UInt64 × IO.FS.SystemTime) : IO (Array Json) := do
  let cached := (← fileCache.get)[path.toString]?.filter (·.secretsKey == key)
  if let some c := cached then
    if c.progress.size == stamp.1 && c.progress.mtime == stamp.2 then return c.events
  let (progress, continues, bytes) ← readAppended path stamp (cached.map (·.progress))
  let prior := if continues then (cached.map (·.events)).getD #[] else #[]
  let events := prior ++ (linesOf bytes).map (parseLine secrets)
  remember fileCache path.toString { progress, events, secretsKey := key }
  return events

/-- The complete lines of the file at `path`, as written; reading only what was appended since
    the last call, and nothing while the file has not changed. Within the cache's bounds
    (`maxLineCacheBytes`, `maxCachedLineFileBytes`): past them, the file is read whole. -/
private def readLines (path : System.FilePath) : IO (Array String) := do
  let some stamp ← stampOf path | return #[]
  let cached := (← lineCache.get).find? path.toString
  if let some c := cached then
    if c.progress.size == stamp.1 && c.progress.mtime == stamp.2 then
      lineCache.modify (·.touch path.toString)
      return c.lines
  let (progress, continues, bytes) ← readAppended path stamp (cached.map (·.progress))
  let lines := linesOf bytes
  let lines := if continues then ((cached.map (·.lines)).getD #[]) ++ lines else lines
  lineCache.modify (·.put path.toString { progress, lines } progress.consumed)
  return lines

/-- Whether `taskLogLines` keeps the lines of the file at `path` at the moment. -/
def linesKept (path : System.FilePath) : IO Bool :=
  return ((← lineCache.get).find? path.toString).isSome

/-- How far the file at `path` has been read, and how many complete lines that holds; counting
    only what was appended since the last call. -/
private def countLines (path : System.FilePath) (stamp : UInt64 × IO.FS.SystemTime) :
    IO (Progress × Nat) := do
  let cached := (← countCache.get)[path.toString]?
  if let some (p, n) := cached then
    if p.size == stamp.1 && p.mtime == stamp.2 then return (p, n)
  let (progress, continues, bytes) ← readAppended path stamp (cached.map (·.1))
  let prior := if continues then (cached.map (·.2)).getD 0 else 0
  let n := prior + countLinesOf bytes
  remember countCache path.toString (progress, n)
  return (progress, n)

/-- The last `n` lines of the file at `path` before byte `upTo`, which ends a line: read from the
    end, in a window that grows until it holds them. -/
private def tailLines (path : System.FilePath) (upTo n : Nat) : IO (Array String) := do
  if n == 0 then return #[]
  let mut window := 65536
  repeat
    let from_ := upTo - min window upTo
    let bytes ← Utils.FileRange.read path from_ (upTo - from_)
    -- Unless the window starts the file, its first line is the end of one cut in two.
    let mut start := if from_ == 0 then some 0 else none
    let mut i := 0
    while start.isNone && i < bytes.size do
      if bytes.get! i == 10 then start := some (i + 1)
      i := i + 1
    let lines := match start with
      | some i => linesOf (bytes.extract i bytes.size)
      | none => #[]
    if lines.size ≥ n || from_ == 0 then return lines.extract (lines.size - min n lines.size) lines.size
    window := window * 4
  return #[]

/-- Each attempt's lines, in order, up to the first attempt that has no file.

    Read through the same cache as `load`'s events: the dashboard's page of a run reads this on
    every tick of its stream, and a run's log is megabytes that only ever grow at the end. -/
def attemptLines (repo : Option RepoPair) (id : String) : IO (Array (Array String)) := do
  let dir ← logDir repo
  let mut out : Array (Array String) := #[]
  for attempt in [0:maxAttempts] do
    let path := attemptFile dir id attempt
    if !(← path.pathExists) then break
    out := out.push (← readLines path)
  return out

/-- The last `atMost` lines of the run's whole agent trace (`taskLogLines`), and how many lines it
    has. Reads only that tail of the files, and of the rest only what was appended since the last
    call, to count it: a long run's log is megabytes, and the dashboard's page of a run shows the
    last few of its lines on every tick of its stream. Unredacted, like `taskLogLines`. -/
def taskLogTail (repo : Option RepoPair) (id : String) (atMost : Nat) :
    IO (Array String × Nat) := do
  let dir ← logDir repo
  let mut files : Array (System.FilePath × Nat × Nat) := #[]
  for attempt in [0:maxAttempts] do
    let path := attemptFile dir id attempt
    let some stamp ← stampOf path | break
    let (progress, count) ← countLines path stamp
    files := files.push (path, progress.consumed, count)
  let total := files.foldl (fun acc (_, _, n) => acc + n) 0
  let mut tail : Array String := #[]
  let mut want := atMost
  for (path, upTo, count) in files.reverse do
    if want == 0 then break
    let lines ← tailLines path upTo (min want count)
    tail := lines ++ tail
    want := want - lines.size
  return (tail, total)

/-- Every attempt's lines, concatenated: the run's whole agent trace. Unredacted — for the
    operator's own routes and for summaries; a client is served `load`. -/
def taskLogLines (repo : Option RepoPair) (id : String) : IO (List String) := do
  -- Joined once at the end rather than appended to per attempt: this runs on every SSE tick,
  -- and `++` would recopy the whole run's log for each retry it has been through.
  return ((← attemptLines repo id).map (·.toList)).toList.flatten

/-- The run `id` (on `repo`) as numbered, redacted items. `secrets` are scrubbed by value as well
    as by shape (`Redact.redact`). Nothing is read again while no file of the run has changed,
    and a log that grew is redacted only where it grew. -/
def load (repo : Option RepoPair) (id : String) (secrets : List String := []) :
    IO (Array Item) := do
  let dir ← logDir repo
  let key := hash secrets
  -- Each attempt's file and validation record, up to the first attempt that has no file.
  let mut stamps : Array (Option (UInt64 × IO.FS.SystemTime)) := #[]
  for attempt in [0:maxAttempts] do
    let some st ← stampOf (attemptFile dir id attempt) | break
    stamps := stamps.push (some st) |>.push (← stampOf (validationFile dir id attempt))
  let runKey := (dir / id).toString
  if let some c := (← runCache.get)[runKey]? then
    if c.secretsKey == key && c.stamp == stamps then return c.items
  let mut attempts : Array (Array Json) := #[]
  let mut validations : Array (Option Json) := #[]
  for k in [0:stamps.size / 2] do
    let some st := stamps[2 * k]! | break
    attempts := attempts.push (← readEvents (attemptFile dir id k) secrets key st)
    let v ← match stamps[2 * k + 1]! with
      | none => pure none
      | some _ =>
        let raw ← try IO.FS.readFile (validationFile dir id k) catch _ => pure ""
        -- Written whole, with its newline last; anything else is a write still in progress.
        pure (if raw.endsWith "\n" then some (parseLine secrets raw.trimAscii.toString) else none)
    validations := validations.push v
  let items := collectParsed attempts validations
  remember runCache runKey { stamp := stamps, secretsKey := key, items }
  return items

/-! ## Views -/

private def jStr? (j : Json) (key : String) : Option String := (j.getObjValAs? String key).toOption

/-- The event's own type: an agent event's `type`, otherwise the item's kind. -/
def Item.type (i : Item) : String :=
  if i.kind == "agent" then (jStr? i.event "type").getD "unknown" else i.kind

/-- Bookkeeping a reader looking at "the last few messages" does not want: the agent's session
    start, system notices, rate-limit events, and lines that did not parse. -/
def Item.isNoise (i : Item) : Bool :=
  i.kind == "agent" && ["init", "system", "rate_limit", "unknown"].contains i.type

/-- Every string in `j` longer than `n` characters cut to its first `n`, saying how much went:
    what the compact views show of a tool's output, which may be megabytes. -/
partial def shorten (n : Nat) : Json → Json
  | .str s => if s.length ≤ n then .str s
    else .str ((s.take n).toString ++ s!"… [{s.length - n} more characters; --full shows them]")
  | .arr xs => .arr (xs.map (shorten n))
  | .obj kvs => Json.mkObj (kvs.toList.map fun (k, v) => (k, shorten n v))
  | j => j

/-- How long a string the compact views show. -/
def compactChars : Nat := 2000

/-- The last `n` items that are not noise, their strings shortened (`shorten`). -/
def tail (items : Array Item) (n : Nat) : Array Item :=
  let kept := items.filter (!·.isNoise)
  (kept.extract (kept.size - n) kept.size).map fun i => { i with event := shorten compactChars i.event }

/-- How a run's agent answered at the end. -/
structure FinalAnswer where
  attempt : Nat
  /-- The last `result`'s subtype (`success`, `error_max_turns`, ...); `none` when the answer is
      the agent's last message because no `result` was written. -/
  endReason : Option String
  text : String
deriving Repr, BEq, Inhabited

/-- The run's final response: the last `result` event's text, or — for a run that wrote none, or
    an empty one — the last thing the agent said. -/
def finalAnswer (items : Array Item) : Option FinalAnswer := Id.run do
  let mut lastResult : Option FinalAnswer := none
  let mut lastText : Option FinalAnswer := none
  for i in items do
    unless i.kind == "agent" do continue
    match i.type with
    | "result" =>
      lastResult := some { attempt := i.attempt, endReason := jStr? i.event "subtype"
                           text := (jStr? i.event "result").getD "" }
    | "assistant" =>
      let item := (i.event.getObjVal? "item").toOption.getD .null
      if jStr? item "type" == some "text" then
        lastText := some { attempt := i.attempt, endReason := none, text := (jStr? item "text").getD "" }
    | _ => pure ()
  match lastResult, lastText with
  | some r, some t => if r.text.trimAscii.isEmpty then some { t with endReason := r.endReason } else some r
  | some r, none => some r
  | none, t => t

/-- The GitHub pull request URLs in `text` (`https://github.com/<owner>/<name>/pull/<n>`), in
    order, each once. -/
def pullRequestUrls (text : String) : Array String := Id.run do
  let pre := "https://github.com/"
  let mut out : Array String := #[]
  for piece in (text.splitOn pre).drop 1 do
    let segs := (piece.splitOn "/").take 4
    match segs with
    | [owner, name, "pull", num] =>
      let digits := (num.takeWhile Char.isDigit).toString
      let ok (seg : String) := !seg.isEmpty &&
        seg.all fun c => c.isAlphanum || c == '-' || c == '_' || c == '.'
      if ok owner && ok name && !digits.isEmpty then
        let url := s!"{pre}{owner}/{name}/pull/{digits}"
        unless out.contains url do out := out.push url
    | _ => pure ()
  return out

/-- What one agent process of a run reported spending. -/
structure CostReport where
  /-- The conversation it was in, when the log names one: a resumed process is in the same one. -/
  session : Option String := none
  /-- Its `total_cost_usd`, as reported; `none` when it has not said, or ended without saying. -/
  total : Option Float := none
deriving Repr, BEq, Inhabited

/-- What a run's log says about how it went, for an entry's `task`. -/
structure LogSummary where
  /-- What the agent reported spending, summed over every attempt's `result`. -/
  costUsd     : Option Float := none
  /-- The reports behind `costUsd`, one per process that started or reported, in order. They are
      running totals that a resumed process may carry on (`Resident.TaskSpend.spentOf`). -/
  costs       : Array CostReport := #[]
  /-- The last `result`'s subtype: `success`, `error_max_budget_usd`, `error_max_turns`, ... -/
  endReason   : Option String := none
  numTurns    : Option Nat := none
  /-- Pull request URLs the log mentions, in the order they first appear. -/
  pullRequests : Array String := #[]
deriving Repr, Inhabited

/-- Summarise a run's log lines (`taskLogLines`). Pure, so `OrchestraTest.QueueInspect` can pin
    it on recorded lines. -/
def summarizeLog (lines : List String) : LogSummary := Id.run do
  let mut sum : LogSummary := {}
  let mut session : Option String := none
  -- Whether the last of `sum.costs` is a process that has started and not reported.
  let mut awaited := false
  for line in lines do
    -- Pull requests from any line: a `create_pr` answer is a tool result, a mention is text.
    -- Looked for only where there can be one: a summary reads every line of a run, and on every
    -- tick of a page that shows it.
    if line.contains "github.com/" then
      for url in pullRequestUrls line do
        unless sum.pullRequests.contains url do
          sum := { sum with pullRequests := sum.pullRequests.push url }
    -- A process opens with an `init` event that names its conversation.
    if line.contains "\"init\"" && line.contains "\"session_id\"" then
      if let .ok j := Json.parse line then
        let field (k : String) := (j.getObjValAs? String k).toOption
        if field "type" == some "init" ||
            (field "type" == some "system" && field "subtype" == some "init") then
          session := field "session_id"
          sum := { sum with costs := sum.costs.push { session } }
          awaited := true
          continue
    -- Only a `result` event says how the run ended, and its `type` is the JSON string `"result"`
    -- however the line is spaced. Parsing every line to find the few that are was most of the
    -- cost of a summary.
    unless line.contains "\"result\"" do continue
    let some j := (Json.parse line).toOption | continue
    unless (j.getObjValAs? String "type").toOption == some "result" do continue
    let cost := match j.getObjVal? "total_cost_usd" with
      | .ok (.num n) => some n.toFloat
      | _ => none
    let costs := if awaited then sum.costs.pop else sum.costs
    awaited := false
    sum := { sum with
      costs := costs.push { session, total := cost }
      costUsd := match sum.costUsd, cost with
        | some a, some b => some (a + b)
        | none, some b   => some b
        | a, none        => a
      endReason := (j.getObjValAs? String "subtype").toOption.orElse fun _ => sum.endReason
      numTurns := (j.getObjValAs? Nat "num_turns").toOption.orElse fun _ => sum.numTurns }
  return sum

private initialize summaryCache :
    IO.Ref (Std.HashMap String (Array (UInt64 × IO.FS.SystemTime) × LogSummary)) ← IO.mkRef {}

/-- `summarizeLog` of run `id`'s lines (`taskLogLines`), worked out again only when one of its
    files has changed. A finished run's never do, and the dashboard asks for the summary of the run
    an entry became on every tick of that entry's page. -/
def logSummary (repo : Option RepoPair) (id : String) : IO LogSummary := do
  let dir ← logDir repo
  let mut stamps : Array (UInt64 × IO.FS.SystemTime) := #[]
  for attempt in [0:maxAttempts] do
    let some st ← stampOf (attemptFile dir id attempt) | break
    stamps := stamps.push st
  let key := (dir / id).toString
  if let some (seen, sum) := (← summaryCache.get)[key]? then
    if seen == stamps then return sum
  let sum := summarizeLog (← taskLogLines repo id)
  remember summaryCache key (stamps, sum)
  return sum

/-- One attempt, in a line: how the agent's run ended, what validation said, its pull requests. -/
structure AttemptSummary where
  attempt : Nat
  events : Nat
  summary : LogSummary
  /-- `some passed` once the attempt's validation has run; `none` while it has not, or when the
      repository has no validation. -/
  validation : Option Bool
deriving Inhabited

/-- One `AttemptSummary` per attempt in `items`. -/
def attemptSummaries (items : Array Item) : Array AttemptSummary := Id.run do
  let attempts := items.foldl (fun n i => max n (i.attempt + 1)) 0
  let mut out : Array AttemptSummary := #[]
  for k in [0:attempts] do
    let mine := items.filter (·.attempt == k)
    let agentLines := (mine.filter (·.kind == "agent")).toList.map (·.event.compress)
    let validation := (mine.find? (·.kind == "validation")).bind fun v =>
      (v.event.getObjValAs? Bool "passed").toOption
    out := out.push { attempt := k, events := agentLines.length, summary := summarizeLog agentLines
                      validation }
  return out

instance : ToJson AttemptSummary where
  toJson a := Json.mkObj [
    ("attempt", ToJson.toJson a.attempt),
    ("events", ToJson.toJson a.events),
    ("endReason", match a.summary.endReason with | some s => .str s | none => .null),
    ("numTurns", match a.summary.numTurns with | some n => ToJson.toJson n | none => .null),
    ("costUsd", match a.summary.costUsd with | some c => ToJson.toJson c | none => .null),
    ("validation", match a.validation with
      | some true => "passed" | some false => "failed" | none => .null),
    ("pullRequests", ToJson.toJson a.summary.pullRequests)]

/-- The pull requests the whole run mentions, each once, in order. -/
def pullRequestsOf (items : Array Item) : Array String :=
  items.foldl (init := #[]) fun acc i =>
    (pullRequestUrls i.event.compress).foldl (init := acc) fun acc u =>
      if acc.contains u then acc else acc.push u

/-- A page of the full log: the items after `since`, at most `limit` of them and at most about
    `maxBytes` of JSON — the first always, however large — and whether there are more. -/
def page (items : Array Item) (since limit maxBytes : Nat) : Array Item × Bool := Id.run do
  let after := items.filter (·.seq > since)
  let mut out : Array Item := #[]
  let mut bytes := 0
  for i in after do
    if out.size ≥ limit then break
    let size := i.event.compress.utf8ByteSize
    if !out.isEmpty && bytes + size > maxBytes then break
    out := out.push i
    bytes := bytes + size
  return (out, out.size < after.size)

end Orchestra.TaskLog
