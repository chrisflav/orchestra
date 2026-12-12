import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra

/-!
# Following a queued task, and being told when it ends

`orchestra queue log` / `GET /api/v1/queue/{id}/log` (`TaskLog`, `Dashboard.queueLogView`,
`Dashboard.queueLogStep`): the numbered items, the compact views, following and reconnecting,
redaction, and who may read it. `Orchestra.QueueNotify`: a completion for each final status, in a
resident's inbox and in a client's feed, never another client's, batched into one turn.
-/

namespace OrchestraTest.QueueLog

private def withTempData (act : IO α) : IO α := Orchestra.withTempData "queue-log" act

private def has (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def entry (id : String) (status : Queue.QueueStatus := .pending)
    (apiClient : Option String := none) (spawnedBy : Option String := none)
    (taskId : Option String := none) : Queue.QueueEntry :=
  { id, createdAt := "2026-12-12T10:00:00Z", status, repo := none, prompt := s!"# Fix {id}\n\nmore"
  , apiClient, spawnedBy, taskId }

private def client (name : String) (resident : Option String := none) : ApiClient.ApiClient :=
  { name, token := "", defaults := {}, policy := {}, resident }

private def agentLine (j : String) : String := j

private def run1 : Array String := #[
  "{\"type\":\"init\",\"session_id\":\"s\",\"model\":\"opus\"}",
  "{\"type\":\"assistant\",\"item\":{\"type\":\"text\",\"text\":\"Looking.\"}}",
  "{\"type\":\"tool_result\",\"stdout\":\"GH_TOKEN=ghs_abcdefghijklmnopqrstuvwxyz0123\\nHTTPS_PROXY=http://orchestra:s3cr3t-kleis-token@proxy:3128\",\"stderr\":\"\"}",
  "{\"type\":\"result\",\"subtype\":\"error_max_turns\",\"result\":\"\",\"num_turns\":3}"]

private def run2 : Array String := #[
  "{\"type\":\"assistant\",\"item\":{\"type\":\"text\",\"text\":\"Opened https://github.com/acme/w/pull/7\"}}",
  "{\"type\":\"result\",\"subtype\":\"success\",\"result\":\"All done: https://github.com/acme/w/pull/7\",\"num_turns\":5,\"total_cost_usd\":0.5}"]

private def validation (passed : Bool) : String :=
  (Json.mkObj [("type", "validation"), ("passed", Json.bool passed),
    ("output", "lake build\nerror: token sk-ant-api03-abcdefghijklmnopqrstuvwx leaked")]).compress

/-! ## Redaction -/

@[test]
def credentialsAreScrubbedAndTheLineStillParses : Test := do
  let line := run1[2]!
  let out := Redact.redact [] line
  TestM.assert (!has out "ghs_abcdefghijklmnopqrstuvwxyz0123") "a GitHub token by its prefix"
  TestM.assert (!has out "s3cr3t-kleis-token") "the kleis token in the proxy URL"
  TestM.assert (has out "GH_TOKEN=[REDACTED]") "an assignment keeps its name"
  TestM.assert (Json.parse out).toOption.isSome "the line is still JSON"
  TestM.assert (!has (Redact.redact ["my-configured-secret"] "x my-configured-secret y")
    "my-configured-secret") "a configured value, wherever it appears"
  TestM.assert (!has (Redact.scrubPatterns "Authorization: Bearer abcdefgh12345678") "abcdefgh12345678")
    "a bearer token"
  let jwt := "eyJhbGciOiJIUzI1NiJ9.eyJzdWIiOiIxMjM0In0.c2lnbmF0dXJlLXNpZ25hdHVyZQ"
  TestM.assertEqual (Redact.scrubPatterns s!"t={jwt}") "t=[REDACTED]"
  TestM.assertEqual (Redact.scrubPatterns "see https://github.com/a/b/pull/3 and highs_score")
    "see https://github.com/a/b/pull/3 and highs_score" (msg := "ordinary text is left alone")
  TestM.assertEqual (Redact.secretsOfEnv #[("ANTHROPIC_API_KEY", "sk-1234567890"), ("HOME", "/home/someone")])
    ["sk-1234567890"]
  TestM.assert ((Redact.secretsOfEnv #[("HTTPS_PROXY", "http://orchestra:tok-tok-tok-tok@p:1")]).contains
    "tok-tok-tok-tok") "a proxy URL's password on its own"

@[test]
def theItemsAreNumberedRedactedAndInOrder : Test := do
  let items := TaskLog.collect #[run1, run2] #[some (validation false), some (validation true)]
  TestM.assertEqual (items.map (·.kind)).toList
    ["attempt", "agent", "agent", "agent", "agent", "validation",
     "attempt", "agent", "agent", "validation"]
  TestM.assertEqual (items.map (·.seq)).toList (List.range' 1 10)
  TestM.assert (items.all fun i => !has i.event.compress "s3cr3t-kleis-token" &&
    !has i.event.compress "sk-ant-api03-abcdefghijklmnopqrstuvwx") "nothing secret in any item"
  -- Growing at the end only: the first attempt's items keep their seqs when the second arrives.
  let before := TaskLog.collect #[run1] #[none]
  TestM.assertEqual (before.map (·.seq)).toList ((items.extract 0 5).map (·.seq)).toList

/-! ## The views -/

private def items : Array TaskLog.Item :=
  TaskLog.collect #[run1, run2] #[some (validation false), some (validation true)]

private def str (j : Json) (k : String) : String := (j.getObjValAs? String k).toOption.getD ""

@[test]
def theDefaultIsTheFinalAnswerOnceEndedAndTheTailBefore : Test := do
  let ended := Dashboard.queueLogView (entry "q" .done (taskId := some "t")) #[] items .auto
  TestM.assertEqual (str ended "view") "final"
  TestM.assertEqual ((ended.getObjVal? "final").toOption.map (str · "text"))
    (some "All done: https://github.com/acme/w/pull/7")
  TestM.assert (ended.getObjVal? "events").toOption.isNone "no events in the final view"
  let running := Dashboard.queueLogView (entry "q" .running (taskId := some "t")) #[] items .auto
  TestM.assertEqual (str running "view") "tail"
  let evs := (running.getObjVal? "events").toOption.bind (·.getArr?.toOption) |>.getD #[]
  TestM.assertEqual evs.size Dashboard.defaultTailItems (msg := "the last few, by default")
  TestM.assert (!evs.any fun e => has e.compress "\"init\"") "bookkeeping is left out"

@[test]
def summaryIsOneLinePerAttempt : Test := do
  let j := Dashboard.queueLogView (entry "q" .done) #[] items .summary
  let atts := (j.getObjVal? "attempts").toOption.bind (·.getArr?.toOption) |>.getD #[]
  TestM.assertEqual atts.size 2
  TestM.assertEqual (atts.map (str · "validation")).toList ["failed", "passed"]
  TestM.assertEqual (atts.map (str · "endReason")).toList ["error_max_turns", "success"]
  let lines := Client.logViewLines j
  TestM.assert (lines.any (has · "validation failed")) "printed per attempt"

@[test]
def theFullLogPagesFromACursor : Test := do
  let p1 := Dashboard.queueLogView (entry "q" .done) #[] items .full (since := 0) (limit := 4)
  TestM.assertEqual ((p1.getObjValAs? Nat "nextSince").toOption) (some 4)
  TestM.assertEqual ((p1.getObjValAs? Bool "more").toOption) (some true)
  let p2 := Dashboard.queueLogView (entry "q" .done) #[] items .full (since := 4) (limit := 100)
  let evs := (p2.getObjVal? "events").toOption.bind (·.getArr?.toOption) |>.getD #[]
  TestM.assertEqual (evs.map fun e => (e.getObjValAs? Nat "seq").toOption.getD 0).toList [5, 6, 7, 8, 9, 10]
  TestM.assertEqual ((p2.getObjValAs? Bool "more").toOption) (some false)

/-! ## Following, and reconnecting -/

@[test]
def aFollowerGetsEachItemOnceAndAnEnd : Test := do
  let hist : Array Queue.QueueEvent := #[{ changedAt := "a", status := "pending" }]
  let e := entry "q" .running (taskId := some "t")
  let early := TaskLog.collect #[run1] #[none]
  -- First tick: everything after cursor 0.
  let (f1, c1, over1) := Dashboard.queueLogStep e hist early .tail 0 0 200
  TestM.assert (!over1 && f1.isSome) "an update while it runs"
  TestM.assertEqual c1 early.size
  -- Nothing new: no frame, same cursor.
  let (f2, c2, _) := Dashboard.queueLogStep e hist early .tail c1 1 200
  TestM.assert f2.isNone "a quiet tick sends nothing"
  TestM.assertEqual c2 c1
  -- The second attempt arrives, and a status change: only those are sent.
  let hist2 := hist.push { changedAt := "b", status := "running" }
  let (f3, c3, _) := Dashboard.queueLogStep e hist2 items .tail c2 1 200
  let some f3 := f3 | TestM.fail "an update for the new items"
  let seqs := ((f3.getObjVal? "events").toOption.bind (·.getArr?.toOption) |>.getD #[]).map
    fun j => (j.getObjValAs? Nat "seq").toOption.getD 0
  TestM.assert (seqs.all (· > c2)) "nothing sent twice"
  TestM.assertEqual ((f3.getObjVal? "history").toOption.bind (·.getArr?.toOption) |>.map (·.size)) (some 1)
    (msg := "only the new status change")
  TestM.assertEqual c3 items.size
  -- A reconnect from the cursor it had (Last-Event-ID) gets exactly the same.
  let (f3', c3', _) := Dashboard.queueLogStep e hist2 items .tail c2 0 200
  TestM.assertEqual (f3'.map fun f => (f.getObjVal? "events").toOption.map (·.compress))
    (some ((f3.getObjVal? "events").toOption.map (·.compress)))
  TestM.assertEqual c3' c3
  -- It ends: the last frame carries the final answer, and the stream is over.
  let (f4, _, over4) := Dashboard.queueLogStep { e with status := .done } hist2 items .tail c3 2 200
  TestM.assert over4 "the stream ends"
  TestM.assertEqual (f4.map (str · "type")) (some "end")
  TestM.assert ((f4.map Client.endLines).getD [] |>.any (has · "All done")) "with the answer"

/-! ## Who may read it -/

@[test]
def onlyTheQueuingClientReadsTheLogAndTheCompletions : Test := do
  let c := client "pm"
  TestM.assertEqual (Dashboard.clientGate c .get "/api/v1/queue/q-1/log") (.ownEntry "q-1")
  TestM.assertEqual (Dashboard.clientGate c .get "/sse/v1/queue/q-1/log") (.ownEntry "q-1")
  TestM.assertEqual (Dashboard.clientGate c .get "/api/v1/queue/completions") .allow
  TestM.assertEqual (Dashboard.clientGate c .get "/sse/v1/queue/completions") .allow
  let theirs ← withTempData do
    Queue.saveEntry (entry "theirs" (apiClient := some "reviews"))
    Queue.saveEntry { entry "theirs" (apiClient := some "reviews") with status := .done }
    Queue.saveEntry (entry "mine" (apiClient := some "pm"))
    Queue.saveEntry { entry "mine" (apiClient := some "pm") with status := .failed }
    let (cs, _) ← QueueNotify.feed (some c) 0 50
    return cs.map (·.entry.id)
  TestM.assertEqual theirs.toList ["mine"] (msg := "another client's completion is never in the feed")

/-! ## Being told -/

/-- Each final status, for an entry a resident's client queued and one the resident queued with
    `queue_task`; one that opted out; one of a client with no resident; one still running. -/
@[test]
def aResidentIsToldOfEveryFinalStatusOnce : Test := do
  let lookup (n : String) : IO (Option ApiClient.ApiClient) :=
    pure (if n == "pm-client" then some (client "pm-client" (some "pm")) else some (client n))
  let (log, items, again, feedIds) ← withTempData do
    let mut i := 0
    for st in [Queue.QueueStatus.done, .failed, .unfinished, .cancelled] do
      i := i + 1
      let e := entry s!"r{i}" (apiClient := some "pm-client") (taskId := some s!"t{i}")
      Queue.saveEntry e
      Queue.saveEntry { e with status := st } { actor := "daemon", reason := some s!"why {i}" }
    let s := entry "s1" (spawnedBy := some "resident-pm@2026-12-12")
    Queue.saveEntry s
    Queue.saveEntry { s with status := .done }
    let quiet := { entry "quiet" (apiClient := some "pm-client") with notify := some false }
    Queue.saveEntry quiet
    Queue.saveEntry { quiet with status := .done }
    Queue.saveEntry { entry "plain" (apiClient := some "other") with status := .done }
    Queue.saveEntry { entry "busy" (apiClient := some "pm-client") with status := .running }
    -- The run of r1 left a log with an answer and a pull request.
    let dir ← TaskLog.logDir none
    IO.FS.createDirAll dir
    IO.FS.writeFile (TaskLog.attemptFile dir "t1" 0) ("\n".intercalate run2.toList)
    let cursor ← IO.mkRef 0
    let log ← QueueNotify.sweep cursor [] lookup
    let items ← Resident.ready "pm"
    let again ← QueueNotify.sweep (← IO.mkRef 0) [] lookup
    let (cs, _) ← QueueNotify.feed (some (client "pm-client" (some "pm"))) 0 50
    return (log, items, again, cs.map (·.entry.id))
  TestM.assertEqual log.size 5 (msg := s!"four statuses and the queue_task entry: {log}")
  TestM.assertEqual (items.map (·.source)).toList (List.replicate 5 "queue")
  let statuses := items.map fun i => (i.payload.getObjValAs? String "status").toOption.getD ""
  TestM.assertEqual statuses.toList ["done", "failed", "unfinished", "cancelled", "done"]
  let first := items[0]!.text
  TestM.assert (has first "Entry r1 (task t1)") "the entry and its task"
  TestM.assert (has first "ended done — why 1") "the status and why"
  TestM.assert (has first "https://github.com/acme/w/pull/7") "its pull request"
  TestM.assert (has first "All done") "the end of its answer"
  TestM.assert (!items.any fun i => has i.text "quiet") "notify: false is left out"
  TestM.assert (!items.any fun i => has i.text "plain") "a client with no resident has no inbox"
  TestM.assertEqual again.size 0 (msg := "a second sweep from the start delivers nothing twice")
  TestM.assert (!feedIds.contains "quiet" && feedIds.contains "s1" && feedIds.contains "r4")
    "the feed says the same to the client"

@[test]
def severalCompletionsBecomeOneTurn : Test := do
  let mk (id : Nat) (eventId : String) : Resident.InboxItem :=
    { id, resident := "pm", source := "queue", eventId, trusted := true
      receivedAt := "2026-12-12T10:00:0" ++ toString id ++ "Z"
      payload := Json.mkObj [("text", .str s!"Entry e{id} ended done.")] }
  let batch := #[mk 1 "e1@1", mk 2 "e2@2", mk 3 "e3@3"]
  -- Due a window after the oldest, not at each arrival: the three wait for one another.
  TestM.assertEqual (Resident.batchDueAt batch 30)
    ((Usage.parseIso8601 "2026-12-12T10:00:01Z").map (· + 30))
  let turn := Resident.renderTurn batch
  for k in [1, 2, 3] do
    TestM.assert (has turn s!"Entry e{k} ended done.") s!"completion {k} is in the one turn"
  TestM.assert (has turn "A task you queued has ended") "each says what it is"

@[test]
def aRequestMayOptOut : Test := do
  match ApiClient.parseRequest (Json.mkObj [("prompt", "p"), ("notify", Json.bool false)]) with
  | .ok r => TestM.assertEqual r.notify (some false)
  | .error e => TestM.fail e
  TestM.assert (ApiClient.parseRequest (Json.mkObj [("prompt", "p"), ("notify", "no")]) matches .error _)
    "not a boolean"
  let e := { entry "q" with notify := some false }
  TestM.assertEqual ((FromJson.fromJson? (ToJson.toJson e) : Except String Queue.QueueEntry).toOption.bind (·.notify))
    (some false) (msg := "through the daemon's socket")
  TestM.assertEqual (Queue.QueueEntry.ofRow? e.toRow |>.toOption |>.bind (·.notify)) (some false)
  TestM.assertEqual (QueueNotify.residentOfStamp "resident-pm@ops@2026-12-12") (some "pm@ops")
  TestM.assertEqual (QueueNotify.residentOfStamp "t-42") none

end OrchestraTest.QueueLog
