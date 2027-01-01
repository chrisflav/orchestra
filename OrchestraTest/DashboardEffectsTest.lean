import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Lean (Json)
open Orchestra
open Orchestra.Dashboard

/-!
# The dashboard's reads, in a fake world

`Dashboard.renderStoreApi` answers every read of the stores — the queue, tasks, concerts,
sessions, residents, the overview and the authentication sources — and `Dashboard.clientOwns`
decides which entries an API client may reach. Both run here in `Fake.M`, against the fake stores,
clock and configuration file, with the host's few `IO` reads (`HostReads`) answered by the test.
Before phase 6c the handlers could only be reached through a running server, so who sees what had
no test below the route matchers (`OrchestraTest.ApiClient`).
-/

namespace OrchestraTest.DashboardEffects

/-- 2026-07-24T00:00:00Z. -/
private def t0 : Int := 1784851200

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def runFake (x : Fake.M α) (w : Fake.World) : TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

/-- A run's log as a test sees it: one final answer, which says the secrets it was read with, and
    no cache, so every completion is built. -/
private def completionHost : QueueNotify.CompletionHost Fake.M where
  taskLog _ id secrets :=
    let event := Json.mkObj [("type", "result"), ("subtype", "success"),
      ("result", Json.str s!"{id} done, redacting {secrets}")]
    return #[{ seq := 1, attempt := 0, kind := "agent", event }]
  cached? _ := return none
  keep _ _ := return ()

/-- The host as a test sees it: one log line per run, three listener files, a fixed budget day,
    and feed `feed-a` connected. -/
private def host (feeds : List (String × Resident.ZulipFeed) := []) : HostReads Fake.M where
  taskLogTail _ id _ := return (#[s!"\{\"type\":\"system\",\"run\":\"{id}\"}"], 1)
  taskLogSummary _ id := return TaskLog.summarizeLog [s!"\{\"type\":\"system\",\"run\":\"{id}\"}"]
  listenerCount := return 3
  residentDay _ := return "2026-07-24"
  residentHasClient _ := return false
  residentFeeds _ := return feeds
  feedStatus l := return if l == "feed-a" then some "connected" else none
  secrets := return ["s3cret"]
  completions := completionHost


private def query (ps : List (String × String)) : Std.Http.URI.Query :=
  ps.foldl (fun q (k, v) => q.insert k v) .empty

/-- Read `kind` as `client` (the operator when `none`) with the query `ps`. -/
private def read (kind : String) (client : Option ApiClient.ApiClient := none)
    (ps : List (String × String) := []) (feeds : List (String × Resident.ZulipFeed) := []) :
    Fake.M (Option ApiResult) :=
  renderStoreApi (host feeds) none kind (query ps) client

/-- The payload of an `ok`, or what else it was. -/
private def payload : Option ApiResult → Except String Json
  | some (.ok j) => .ok j
  | some .notFound => .error "notFound"
  | some (.badRequest e) => .error s!"badRequest: {e}"
  | none => .error "not a store read"

/-- The field at `path` of an `ok`'s payload, compressed, or what the answer was instead. -/
private def at? (r : Option ApiResult) (path : List String) : String :=
  match payload r with
  | .error e => e
  | .ok j => match path.foldlM (fun j k => j.getObjVal? k) j with
    | .ok v => v.compress
    | .error _ => "absent"

private def ids (r : Option ApiResult) : List String :=
  match payload r with
  | .ok j => match j.getObjValAs? (Array Json) "items" with
    | .ok items => items.toList.filterMap fun i => (i.getObjValAs? String "id").toOption
    | .error _ => []
  | .error _ => []

private def entry (id : String) (createdAt : String) (apiClient spawnedBy : Option String := none)
    (continuesFrom taskId : Option String := none) (status : Queue.QueueStatus := .pending) :
    Queue.QueueEntry :=
  { id, createdAt, repo := none, prompt := s!"work {id}", status, apiClient, spawnedBy
    continuesFrom, taskId }

private def pm : ApiClient.ApiClient := { name := "pm", token := "", defaults := {}, policy := {} }

/-- `pm`, as the API credential of resident `secretary`. -/
private def secretaryClient : ApiClient.ApiClient :=
  { pm with name := "sec", resident := "secretary" }

/-- A world at `t0` holding `entries`, written as the queue writes them. -/
private def worldWith (entries : List Queue.QueueEntry) (w : Fake.World := { epoch := t0 }) :
    Fake.World :=
  (Fake.run (entries.forM (Queue.saveEntry ·)) w).2

/-! ## The queue: a client sees its own entries -/

/-- An operator's entry, `pm`'s, another client's (running), and one resident `secretary` queued
    itself. -/
private def queueWorld : Fake.World := worldWith [
  entry "q-op" "2026-07-23T10:00:00Z",
  entry "q-pm" "2026-07-23T11:00:00Z" (apiClient := "pm"),
  entry "q-ci" "2026-07-23T12:00:00Z" (apiClient := "ci") (status := .running),
  entry "q-sec" "2026-07-23T13:00:00Z" (spawnedBy := "resident-secretary@2026-07-23")]

@[test]
def queue_aClientSeesItsOwnEntriesAndTheOperatorAll : Test := do
  let (r, _) ← runFake (do
    return (← read "queue", ← read "queue" pm, ← read "queue" secretaryClient,
      ← read "queue" pm [("status", "running")], ← read "queue" pm [("status", "pending")],
      ← read "queue" none [("status", "running")])) queueWorld
  let some (op, mine, sec, running, pending, opRunning) := r | return
  TestM.assertEqual (ids op) ["q-sec", "q-ci", "q-pm", "q-op"]
    (msg := "the operator reads them all")
  TestM.assertEqual (ids mine) ["q-pm"] (msg := "pm reads its own and nobody else's")
  TestM.assertEqual (at? mine ["total"]) "1" (msg := "and the total counts only its own")
  TestM.assertEqual (ids sec) ["q-sec"]
    (msg := "a resident's client reads what its resident queued, though it names no client")
  TestM.assert (mentions (at? mine ["items"]) "\"history\"")
    (msg := "a client's entries carry their history")
  TestM.assertEqual (ids opRunning) ["q-ci"] (msg := "the status filter keeps to the status")
  TestM.assertEqual (ids running) []
    (msg := "the status filter keeps to its own entries too: ci's running entry is not pm's")
  TestM.assertEqual (ids pending) ["q-pm"] (msg := "and pm's pending entry is")

@[test]
def queue_aClientMayNotAskSinceAndABadStatusIsRefused : Test := do
  let (r, _) ← runFake (do
    return (← read "queue" pm [("since", "2026-07-23T00:00:00Z")],
      ← read "queue" none [("since", "2026-07-23T10:30:00Z")],
      ← read "queue" none [("status", "sleeping")], ← read "queue" none [("limit", "abc")]))
    queueWorld
  let some (since, opSince, badStatus, badLimit) := r | return
  TestM.assertEqual (at? since [])
    "badRequest: 'since' is not supported for an API client's own queue"
  TestM.assertEqual (ids opSince) ["q-sec", "q-ci", "q-pm"] (msg := "the operator may")
  TestM.assert (mentions (at? badStatus []) "'status' must be one of pending, running")
    (msg := at? badStatus [])
  TestM.assertEqual (at? badLimit [])
    "badRequest: 'limit' must be a non-negative integer, got 'abc'"

@[test]
def clientOwns_onlyTheEntriesAClientQueuedByEitherId : Test := do
  let w := worldWith [entry "q-pm" "2026-07-23T11:00:00Z" (apiClient := "pm") (taskId := "t-pm"),
    entry "q-op" "2026-07-23T10:00:00Z" (taskId := "t-op"),
    entry "q-sec" "2026-07-23T13:00:00Z" (spawnedBy := "resident-secretary@2026-07-23")]
  let (r, _) ← runFake (do
    return [← clientOwns pm "q-pm", ← clientOwns pm "t-pm", ← clientOwns pm "q-op",
      ← clientOwns pm "t-op", ← clientOwns pm "q-none", ← clientOwns pm "q-sec",
      ← clientOwns secretaryClient "q-sec", ← clientOwns secretaryClient "q-pm"]) w
  TestM.assertEqual r (some [true, true, false, false, false, false, true, false])

@[test]
def queueEntry_aClientIsPointedOnlyAtAContinuationItMayRead : Test := do
  -- The resident's entry was interrupted and an operator's entry continues its run.
  let w := worldWith [
    entry "q-sec" "2026-07-23T13:00:00Z" (spawnedBy := "resident-secretary@2026-07-23")
      (taskId := "t-sec") (status := .unfinished),
    entry "q-next" "2026-07-23T14:00:00Z" (continuesFrom := "t-sec")]
  let (r, _) ← runFake (do
    return (← read "queue/q-sec", ← read "queue/q-sec" secretaryClient, ← read "queue/t-sec"))
    w
  let some (op, client, byTask) := r | return
  TestM.assertEqual (at? op ["continuedBy"]) "\"q-next\"" (msg := "the operator follows it")
  TestM.assertEqual (at? client ["continuedBy"]) "null"
    (msg := "the client is not pointed at an operator's entry")
  TestM.assertEqual (at? byTask ["id"]) "\"q-sec\"" (msg := "an entry is found by its run's id too")
  TestM.assertEqual (at? op ["task", "id"]) "\"t-sec\"" (msg := "with its run")

/-! ## Tasks, concerts, sessions -/

@[test]
def taskDetail_anEntryIsFollowedToItsRunAndItsLogFromTheHost : Test := do
  let w := worldWith [entry "q-1" "2026-07-23T13:00:00Z" (taskId := "t-1") (status := .running),
    entry "q-2" "2026-07-23T14:00:00Z"]
  let w := (Fake.run (TaskStore.saveTask
    { id := "t-1", createdAt := "2026-07-23T13:01:00Z", repo := none, prompt := "work q-1" }) w).2
  let (r, _) ← runFake (do
    return (← read "tasks/q-1", ← read "tasks/q-2", ← read "tasks/nope", ← read "tasks/..",
      ← read "tasks")) w
  let some (viaEntry, noRun, none_, dots, list) := r | return
  TestM.assertEqual (at? viaEntry ["id"]) "\"t-1\"" (msg := "the page is the run's")
  TestM.assertEqual (at? viaEntry ["entryId"]) "\"q-1\""
  TestM.assertEqual (at? viaEntry ["log"]) "[{\"run\":\"t-1\",\"type\":\"system\"}]"
  TestM.assertEqual (at? noRun ["taskId"]) "null"
  TestM.assertEqual (at? noRun ["log"]) "[]" (msg := "no run, no log")
  TestM.assertEqual (at? none_ []) "notFound"
  TestM.assertEqual (at? dots []) "notFound" (msg := "an id that is not a name names nothing")
  TestM.assertEqual (ids list) ["t-1"]

@[test]
def concerts_aRunAndItsSteps : Test := do
  let run : Queue.ConcertRun :=
    { id := "c-1", status := .running, startedAt := "2026-07-23T10:00:00Z" }
  let w := worldWith [{ entry "q-1" "2026-07-23T10:00:00Z" with concertId := "c-1" },
    entry "q-2" "2026-07-23T11:00:00Z"]
  let w := (Fake.run (Queue.saveConcertRun run) w).2
  let (r, _) ← runFake (do
    return (← read "concerts", ← read "concerts/c-1", ← read "concerts/c-2")) w
  let some (list, detail, missing) := r | return
  TestM.assertEqual (ids list) ["c-1"]
  TestM.assert (mentions (at? detail ["steps"]) "q-1" && !mentions (at? detail ["steps"]) "q-2")
    (msg := at? detail ["steps"])
  TestM.assertEqual (at? missing []) "notFound"

@[test]
def interactive_aSessionItsTranscriptAndOneThatDoesNotExist : Test := do
  let x : Fake.M _ := do
    Interactive.saveSession { id := "i-1", createdAt := "2026-07-23T10:00:00Z"
                              lastActivityAt := "2026-07-23T10:05:00Z", status := .idle }
    Interactive.appendEvent "i-1" 1 "2026-07-23T10:01:00Z" (.user "hello")
    Interactive.appendEvent "i-1" 2 "2026-07-23T10:02:00Z" (.user "again")
    return (← read "interactive", ← read "interactive/i-1",
      ← read "interactive/i-1/events" none [("after", "1")], ← read "interactive/i-2/events",
      ← read "interactive" none [("since", "x")])
  let (r, _) ← runFake x { epoch := t0 }
  let some (list, detail, events, missing, badSince) := r | return
  TestM.assertEqual (ids list) ["i-1"]
  TestM.assertEqual (at? detail ["status"]) "\"idle\""
  TestM.assert (mentions (at? events ["items"]) "again" && !mentions (at? events ["items"]) "hello")
    (msg := at? events ["items"])
  TestM.assertEqual (at? events ["total"]) "1"
  TestM.assertEqual (at? missing []) "notFound"
    (msg := "a 404 rather than an empty page, which would say a mistyped id is up to date")
  TestM.assertEqual (at? badSince []) "badRequest: 'since' must be an RFC 3339 timestamp, got 'x'"

/-! ## Residents -/

private def residentWorld : Fake.World :=
  let w : Fake.World :=
    { epoch := t0
      identities := [("secretary",
        "{\"name\": \"secretary\", \"resident\": {\"budget_per_day\": 5}}", none)]
      configFiles := [("config.json", { appId := 1, privateKeyPath := "" })] }
  let x : Fake.M Unit := do
    Interactive.saveSession
      { id := "resident-secretary", createdAt := "2026-07-23T10:00:00Z"
        lastActivityAt := "2026-07-23T10:05:00Z", status := .dormant, resident := "secretary" }
    let _ ← Resident.insert "secretary" "zulip" "ev-1" true (Json.mkObj [("text", "hello there")])
    Resident.addSpend "secretary" "2026-07-24" 1.5
  (Fake.run x w).2

private def feeds : List (String × Resident.ZulipFeed) :=
  [("feed-a", { name := "zulip", site := "zulip.example" })]

@[test]
def residents_theOperatorReadsTheInboxAndFeedsAndItsClientDoesNot : Test := do
  let (r, _) ← runFake (do
    return (← read "residents/secretary" (feeds := feeds),
      ← read "residents/secretary" secretaryClient (feeds := feeds),
      ← read "residents/secretary/inbox", ← read "residents/nobody", ← read "residents"))
    residentWorld
  let some (op, client, inbox, nobody, list) := r | return
  TestM.assertEqual (at? op ["state"], at? op ["configured"], at? op ["budgetPerDay"],
      at? op ["spentToday"], at? op ["budgetDay"], at? op ["inboxReady"])
    ("\"cold\"", "true", "5", "1.5", "\"2026-07-24\"", "1")
  TestM.assertEqual (at? op ["feeds"])
    "[{\"checkpoint\":null,\"connection\":\"connected\",\"enabled\":true,\"error\":null,\
\"lastEventAt\":null,\"listener\":\"feed-a\",\"name\":\"zulip\",\"site\":\"zulip.example\"}]"
    (msg := "the feed's connection is the host's")
  TestM.assert (mentions (at? op ["inbox"]) "hello there") (msg := "the operator reads the inbox")
  TestM.assert (mentions (at? op ["lastEvent"]) "hello there")
  for f in ["inbox", "feeds", "lastEvent"] do
    TestM.assertEqual (at? client [f]) "absent" (msg := s!"its client does not read '{f}'")
  TestM.assertEqual (at? client ["spentToday"]) "1.5" (msg := "but reads the rest")
  TestM.assertEqual (at? inbox ["total"]) "1"
  TestM.assertEqual (at? nobody []) "notFound"
  TestM.assertEqual (at? list ["total"]) "1"

@[test]
def residents_theDetailSaysWhatTodaysTasksSpentAndTheListDoesNot : Test := do
  let queue (id day : String) (taskId : Option String) : Fake.M Unit :=
    Queue.saveEntry { entry id "2026-07-24T01:00:00Z"
      (spawnedBy := s!"resident-secretary@{day}") with taskId, budget := some 2.0 }
  let (r, _) ← runFake (do
    queue "q-1" "2026-07-24" none
    queue "q-2" "2026-07-24" "t-2"
    queue "q-old" "2026-07-23" "t-old"
    return (← read "residents/secretary", ← read "residents")) residentWorld
  let some (one, list) := r | return
  TestM.assertEqual (at? one ["tasksToday", "count"], at? one ["tasksToday", "unknownCost"],
      at? one ["tasksToday", "budget"], at? one ["tasksToday", "ceiling"],
      at? one ["totalSpentToday"], at? one ["spentToday"]) ("2", "1", "4", "null", "1.5", "1.5")
    (msg := "the run whose log reports no cost is of unknown cost")
  TestM.assert (!mentions (at? list ["items"]) "tasksToday") (msg := "the list reads no logs")

@[test]
def residents_anUnreadableConfigurationOrIdentityLeavesItUnconfigured : Test := do
  let w := { residentWorld with configFiles := [], identities := [] }
  let (r, _) ← runFake (read "residents/secretary") w
  let some r := r | return
  TestM.assertEqual (at? r ["configured"], at? r ["budgetPerDay"]) ("false", "null")

/-! ## The overview and the authentication sources -/

private def authConfig : AppConfig :=
  { appId := 1, privateKeyPath := ""
    agentAuthConfigs := #[{
      name := "claude"
      defaultAuthSources := ["a"]
      authSources := #[{ label := "a", kind := .oauthToken "tok-a" },
                       { label := "b", kind := .apiKey "key-b" none }] }] }

@[test]
def auth_theSourcesOfTheConfigurationAndWhyItCouldNotBeRead : Test := do
  let w : Fake.World := { epoch := t0, configFiles := [("config.json", authConfig)] }
  let (r, _) ← runFake (do
    Usage.markLimited "claude" "b" none "spent"
    return (← read "auth", ← read "overview", ← read "auth" none [("limit", "5")])) w
  let some (auth, overview, limited) := r | return
  TestM.assertEqual (at? auth ["configError"]) "null"
  TestM.assert (mentions (at? auth ["backends"]) "\"defaultSource\":\"a\"") (msg := at? auth [])
  TestM.assertEqual (at? overview ["counts", "authFree"], at? overview ["counts", "authTotal"],
      at? overview ["counts", "listeners"]) ("1", "2", "3")
  TestM.assertEqual (at? limited [])
    "badRequest: 'limit' is not supported by this endpoint, which is not a collection"
  let (r, _) ← runFake (do return (← read "auth", ← read "overview")) { epoch := t0 }
  let some (auth, overview) := r | return
  TestM.assertEqual (at? auth ["configError"]) "\"no such file: config.json\""
  TestM.assertEqual (at? overview ["counts", "authTotal"]) "0"
    (msg := "the overview still renders without a configuration")

@[test]
def renderStoreApi_leavesTheConfigurationToTheHost : Test := do
  let (r, _) ← runFake (do
    return [← read "listeners", ← read "skills/x", ← read "nonsense"]) queueWorld
  TestM.assertEqual ((r.getD []).map (at? · [])) (List.replicate 3 "not a store read")

/-! ## An entry's log and the completions -/

/-- `pm`'s entry and `ci`'s, both run and ended, and the operator's, still pending; then one of
    `pm`'s that asked not to be told. -/
private def endedWorld : Fake.World :=
  let w := worldWith [
    entry "q-pm" "2026-07-23T11:00:00Z" (apiClient := "pm") (taskId := "t-pm"),
    entry "q-ci" "2026-07-23T12:00:00Z" (apiClient := "ci") (taskId := "t-ci"),
    entry "q-op" "2026-07-23T13:00:00Z",
    { entry "q-quiet" "2026-07-23T14:00:00Z" (apiClient := "pm") with notify := some false }]
  worldWith [
    entry "q-pm" "2026-07-23T11:00:00Z" (apiClient := "pm") (taskId := "t-pm") (status := .done),
    entry "q-ci" "2026-07-23T12:00:00Z" (apiClient := "ci") (taskId := "t-ci") (status := .failed),
    { entry "q-quiet" "2026-07-23T14:00:00Z" (apiClient := "pm") (status := .cancelled) with
      notify := some false }] w

private def completionIds (r : Option ApiResult) : List String :=
  match payload r with
  | .ok j => match j.getObjValAs? (Array Json) "items" with
    | .ok items => items.toList.filterMap fun i => (i.getObjValAs? String "entryId").toOption
    | .error _ => []
  | .error _ => []

@[test]
def completions_aClientIsToldOfItsOwnEndsOnly : Test := do
  let (r, _) ← runFake (do
    return (← read "queue/completions" pm, ← read "queue/completions",
      ← read "queue/completions" pm [("after", "latest")],
      ← read "queue/completions" none [("after", "x")])) endedWorld
  let some (mine, all, latest, bad) := r | return
  TestM.assertEqual (completionIds mine) ["q-pm"]
    (msg := "pm hears of its own end, not ci's, and not of the one that asked for silence")
  TestM.assertEqual (completionIds all) ["q-pm", "q-ci"] (msg := "the operator hears of every end")
  TestM.assertEqual (at? all ["cursor"]) "7" (msg := "past every change read")
  TestM.assert (mentions (at? mine ["items"]) "t-pm done, redacting [s3cret]")
    (msg := "the answer is read from the host's log, with the configuration's secrets")
  TestM.assertEqual (completionIds latest) [] (msg := "`latest` skips what has ended so far")
  TestM.assertEqual (at? latest ["cursor"]) "7"
  TestM.assertEqual (at? bad [])
    "badRequest: 'after' must be a cursor (a number) or 'latest', got 'x'"

@[test]
def queueEntryLog_isReadFromTheHostWithTheSecrets : Test := do
  let (r, _) ← runFake (do
    return (← read "queue/q-pm/log", ← read "queue/q-pm/log" none [("view", "nope")],
      ← read "queue/nothing/log", ← read "queue/q-op/log")) endedWorld
  let some (log, badView, nothing, unrun) := r | return
  TestM.assertEqual (at? log ["view"]) "\"final\"" (msg := "an ended entry's default view")
  TestM.assertEqual (at? log ["final", "text"]) "\"t-pm done, redacting [s3cret]\""
  TestM.assert (mentions (at? log ["history"]) "\"done\"") (msg := "with the entry's history")
  TestM.assert (mentions (at? badView []) "badRequest: 'view' must be one of") (msg := at? badView [])
  TestM.assertEqual (at? nothing []) "notFound"
  TestM.assertEqual (at? unrun ["total"]) "0" (msg := "an entry that never ran has no log")

/-! ## Lists as a page shows them -/

private def longPrompt (id : String) : String :=
  s!"# {id}\n\n" ++ String.join (List.replicate 40 "a long paragraph of the issue text. ")

/-- `brief=true` cuts every listed item's prompt, on the queue, the tasks and the overview, and
    leaves the item's own read and a read without it alone. A list row shows one line of a prompt,
    and whole prompts were most of what these lists weighed. -/
@[test]
def lists_briefCutsThePromptsAndNothingElse : Test := do
  let entries := (List.range 3).map fun i =>
    { entry s!"q{i}" s!"2026-07-23T1{i}:00:00Z" (status := if i == 0 then .running else .pending)
      with prompt := longPrompt s!"q{i}" }
  let (r, _) ← runFake (do
    TaskStore.saveTask { id := "t0", createdAt := "2026-07-23T09:00:00Z", repo := none,
                         prompt := longPrompt "t0" }
    return (← read "queue" none [("brief", "true")], ← read "queue",
      ← read "tasks" none [("brief", "true")], ← read "overview" none [("brief", "true")],
      ← read "queue/q1", ← read "queue" none [("brief", "yes")])) (worldWith entries)
  let some (brief, full, tasks, overview, detail, bad) := r | return
  let prompts (r : Option ApiResult) (key : String) : List String :=
    match payload r with
    | .ok j => match j.getObjValAs? (Array Json) key with
      | .ok xs => xs.toList.filterMap fun i => (i.getObjValAs? String "prompt").toOption
      | .error _ => []
    | .error _ => []
  let cut := (longPrompt "q2").take briefPromptChars |>.toString |>.append "…"
  TestM.assertEqual (prompts brief "items").head? (some cut)
    (msg := "a brief list carries the head of each prompt, marked as cut")
  TestM.assertEqual (ids brief) (ids full) (msg := "and the same items as a read without it")
  TestM.assertEqual (prompts full "items").head? (some (longPrompt "q2"))
    (msg := "a read without `brief` carries the whole prompt, as API clients expect")
  TestM.assert ((prompts tasks "items").all (·.length == briefPromptChars + 1))
    s!"the task list is cut too: {prompts tasks "items"}"
  TestM.assert (((prompts overview "activeQueue") ++ prompts overview "recentTasks").all
      (·.length == briefPromptChars + 1))
    "and so are the overview's two lists"
  TestM.assertEqual (at? detail ["prompt"]) (Json.str (longPrompt "q1")).compress
    (msg := "an entry's own read keeps all of it")
  TestM.assert (mentions (at? bad []) "badRequest: 'brief'") (msg := at? bad [])

/-- An offset past the most a page may carry is honoured rather than clamped to it: a history
    longer than that has to be reachable to its end. -/
@[test]
def lists_anOffsetPastTheLargestPageIsHonoured : Test := do
  let entries := (List.range 600).map fun i =>
    entry s!"q{i}" (Usage.secsToIso8601 (t0 - 86400 + Int.ofNat i))
  let (r, _) ← runFake (do
    return (← read "queue" none [("limit", "2"), ("offset", "598")])) (worldWith entries)
  let some page := r | return
  TestM.assertEqual (ids page) ["q1", "q0"] (msg := "the oldest two, at the end of the history")
  TestM.assertEqual (at? page ["offset"]) "598"

end OrchestraTest.DashboardEffects
