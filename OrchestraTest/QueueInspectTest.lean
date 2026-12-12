import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra

/-!
# Inspecting queue entries

What `GET /api/v1/queue/{id}`, `GET /api/v1/queue` and `orchestra queue entry|mine|task` show of
an entry: who queued it, every status it went through with who changed it and why, what it is
granted, and the run it became — and that a client sees only its own entries (and its resident's)
while doing so.
-/

namespace OrchestraTest.QueueInspect

private def withTempData (act : IO α) : IO α := Orchestra.withTempData "queue-inspect" act

private def parseJson (s : String) : Json :=
  match Json.parse s with
  | .ok j => j
  | .error e => panic! s!"bad test JSON: {e}"

private def entry (id : String) (apiClient : Option String := none)
    (spawnedBy : Option String := none) : Queue.QueueEntry :=
  { id, createdAt := "2026-12-09T10:00:00Z", repo := none
  , prompt := s!"# Review {id}\n\nThe whole prompt of {id}, with more lines.", apiClient, spawnedBy }

private def str (j : Json) (path : List String) : Option String :=
  match path with
  | [] => (j.getStr?).toOption
  | k :: rest => (j.getObjVal? k).toOption.bind (str · rest)

/-! ## Who queued it -/

@[test]
def theSubmitterIsReadOffTheEntry : Test := do
  TestM.assertEqual (entry "a" (apiClient := some "pm")).submitter "client:pm"
  TestM.assertEqual (entry "a" (spawnedBy := some "resident-pm@2026-12-09")).submitter "resident:pm"
  TestM.assertEqual (entry "a" (spawnedBy := some "resident-pm@ops@2026-12-09")).submitter
    "resident:pm@ops" (msg := "a resident name may hold an @; the day never does")
  TestM.assertEqual (entry "a" (spawnedBy := some "t-42")).submitter "task:t-42"
  TestM.assertEqual { entry "a" with listenerName := some "labels" }.submitter "listener:labels"
  TestM.assertEqual (entry "a").submitter "operator"
  TestM.assertEqual (Queue.actorParts "client:pm") ("client", some "pm")
  TestM.assertEqual (Queue.actorParts "operator") ("operator", none)

@[test]
def aListShowsThePromptsFirstLine : Test := do
  TestM.assertEqual (Dashboard.promptPreview "\n\n# Fix the parser\n\nDetails…") "Fix the parser"
  TestM.assertEqual (Dashboard.promptPreview "one line") "one line"
  let long := String.ofList (List.replicate 300 'x')
  TestM.assertEqual (Dashboard.promptPreview long).length 100 (msg := "cut, with an ellipsis")
  let shown := Dashboard.queueEntryJson (entry "q" (apiClient := some "pm"))
  TestM.assertEqual (str shown ["promptPreview"]) (some "Review q")
  TestM.assertEqual (str shown ["submittedBy", "actor"]) (some "client:pm")
  TestM.assertEqual (str shown ["submittedBy", "kind"]) (some "client")
  TestM.assert ((shown.getObjVal? "prompt").toOption == some (Json.str (entry "q").prompt))
    "the whole prompt is there too"
  for k in ["tools", "budget", "readOnly", "spawnPolicy", "goal"] do
    TestM.assert (shown.getObjVal? k).toOption.isSome s!"the entry shows '{k}'"

/-! ## The history -/

@[test]
def theHistoryMigrationIsTheSeventeenth : Test := do
  TestM.assertEqual (((Store.migrations.map (·.name)).drop 16).take 1) ["0017_queue_entry_events"]

@[test]
def everyStatusChangeIsRecordedWithItsActorAndReason : Test := do
  let (history, unchanged) ← withTempData do
    let e := entry "q-1" (apiClient := some "pm")
    Queue.saveEntry e
    -- Saved again unchanged (a claim writing its slot, say): nothing to record.
    Queue.saveEntry { e with slot := some 2 }
    Queue.saveEntry { e with status := .running, slot := some 2 }
      { actor := "daemon", reason := some "claimed into slot 2" }
    Queue.saveEntry { e with status := .running, taskId := some "t-1" }
    let unchanged := (← Queue.entryHistory "q-1").size
    Queue.saveEntry { e with status := .done, taskId := some "t-1" }
      { actor := "daemon", reason := some "the task completed" }
    return (← Queue.entryHistory "q-1", unchanged)
  TestM.assertEqual unchanged 2 (msg := "a save that does not change the status records nothing")
  TestM.assertEqual (history.map (·.status)).toList ["pending", "running", "done"]
  TestM.assertEqual (history.map (·.actor)).toList [some "client:pm", some "daemon", some "daemon"]
    (msg := "the first write is the submitter's")
  TestM.assertEqual (history.map (·.reason)).toList
    [some "queued", some "claimed into slot 2", some "the task completed"]

@[test]
def aCancellationRecordsItsActorAndReason : Test := do
  let (withdrawn, history) ← withTempData do
    Queue.saveEntry (entry "q-1" (apiClient := some "pm"))
    let ok ← Queue.cancelIfStillPending "q-1"
      { actor := "client:pm", reason := some "withdrawn by client pm: superseded" }
    return (ok, ← Queue.entryHistory "q-1")
  TestM.assert withdrawn "the pending entry is withdrawn"
  let some last := history.back? | TestM.fail "no history recorded"
  TestM.assertEqual last.status "cancelled"
  TestM.assertEqual last.actor (some "client:pm")
  TestM.assertEqual last.reason (some "withdrawn by client pm: superseded")
  -- And the API says so, under `cancelled`.
  let shown := Dashboard.entryWithHistoryJson
    { entry "q-1" (apiClient := some "pm") with status := .cancelled } history
  TestM.assertEqual (str shown ["cancelled", "actor", "actor"]) (some "client:pm")
  TestM.assertEqual (str shown ["cancelled", "reason"]) (some "withdrawn by client pm: superseded")
  TestM.assertEqual (str shown ["lastChange", "status"]) (some "cancelled")

@[test]
def aCascadeAndARestartSayWhyTheyCancelled : Test := do
  let history ← withTempData do
    Queue.saveEntry { entry "q-2" with continuesFrom := some "t-dead" }
    Queue.cancelDependents "t-dead"
    Queue.entryHistory "q-2"
  let some last := history.back? | TestM.fail "no history recorded"
  TestM.assertEqual last.status "cancelled"
  TestM.assertEqual last.actor (some "daemon")
  TestM.assert ((last.reason.getD "").startsWith "the task it continues (t-dead)")
    "the reason names the task it continued"

@[test]
def aRunningEntrysCancellerIsHandedToItsWorker : Test := do
  -- A running task is stopped through its token, which says only that it was cancelled; the
  -- daemon notes who asked before pulling it, and the worker's terminal write takes the note.
  Queue.noteCancel "q-9" { actor := "operator", reason := some "orchestra queue cancel" }
  let note ← Queue.takeCancelNote "q-9"
  TestM.assert (note == some { actor := "operator", reason := some "orchestra queue cancel" })
    "the note is there for the worker"
  TestM.assert (← Queue.takeCancelNote "q-9").isNone "and taken only once"

@[test]
def theSocketCarriesWhoIsActing : Test := do
  let j := parseJson "{\"type\": \"withdraw\", \"id\": \"e1\", \"actor\": \"client:pm\", \"reason\": \"why\"}"
  match (FromJson.fromJson? j : Except String DaemonRequest.DaemonRequest) with
  | .ok (.withdraw id who?) =>
    TestM.assertEqual id "e1"
    TestM.assert (who? == some { actor := "client:pm", reason := some "why" }) "actor and reason read"
  | _ => TestM.fail "a withdraw with an actor should parse as one"
  match (FromJson.fromJson? (parseJson "{\"type\": \"cancel\", \"id\": \"e1\"}")
      : Except String DaemonRequest.DaemonRequest) with
  | .ok (.cancel (some "e1") none) => pure ()
  | _ => TestM.fail "a cancel without an actor still parses, with none"

@[test]
def submittedByComesFromTheRecordOfTheQueueing : Test := do
  let e := entry "q-3" (apiClient := some "pm")
  let resumed : Array Queue.QueueEvent :=
    #[{ changedAt := "2026-12-09T10:00:00Z", status := "pending", actor := some "daemon"
        reason := some "resumes entry q-1 (task t-1), which a daemon restart interrupted" }]
  let shown := Dashboard.entryWithHistoryJson e resumed
  TestM.assertEqual (str shown ["submittedBy", "actor"]) (some "daemon")
    (msg := "an entry the daemon queued under a client says so")
  TestM.assert ((str shown ["submittedBy", "reason"]).getD "" |>.startsWith "resumes entry q-1")
    "with why"
  let bare := Dashboard.entryWithHistoryJson e #[]
  TestM.assertEqual (str bare ["submittedBy", "actor"]) (some "client:pm")
    (msg := "an entry from before the history falls back to what the entry says")
  TestM.assert ((bare.getObjVal? "cancelled").toOption == some .null) "not cancelled"

/-! ## The cancel body -/

@[test]
def aCancelMayCarryAReason : Test := do
  TestM.assert (Dashboard.cancelReason "" == .ok none) "an empty body"
  TestM.assert (Dashboard.cancelReason "{}" == .ok none) "an empty object"
  TestM.assert (Dashboard.cancelReason "{\"reason\": \" superseded \"}" == .ok (some "superseded"))
    "a reason, trimmed"
  TestM.assert (Dashboard.cancelReason "{\"reason\": 3}" matches .error _) "not a string"
  TestM.assert (Dashboard.cancelReason "[1]" matches .error _) "not an object"
  let long := "{\"reason\": \"" ++ String.ofList (List.replicate 600 'x') ++ "\"}"
  TestM.assert (Dashboard.cancelReason long matches .error _) "too long"

/-! ## The run it became -/

@[test]
def theLogSaysWhatTheRunSpentAndHowItEnded : Test := do
  let lines := [
    "{\"type\":\"init\",\"session_id\":\"s\",\"model\":\"opus\"}",
    "{\"type\":\"tool_result\",\"stdout\":\"Opened https://github.com/acme/widgets/pull/12 for review\",\"stderr\":\"\"}",
    "{\"type\":\"result\",\"subtype\":\"error_max_turns\",\"result\":\"\",\"num_turns\":3,\"total_cost_usd\":0.5}",
    "{\"type\":\"assistant\",\"item\":{\"text\":\"Updated https://github.com/acme/widgets/pull/12.\"}}",
    "{\"type\":\"result\",\"subtype\":\"success\",\"result\":\"done\",\"num_turns\":7,\"total_cost_usd\":1.25}"]
  let sum := TaskLog.summarizeLog lines
  TestM.assert (sum.costUsd == some 1.75) s!"the attempts' costs add up, got {repr sum.costUsd}"
  TestM.assertEqual sum.endReason (some "success") (msg := "the last result is how it ended")
  TestM.assertEqual sum.numTurns (some 7)
  TestM.assertEqual sum.pullRequests.toList ["https://github.com/acme/widgets/pull/12"]
    (msg := "each pull request once")
  TestM.assertEqual (TaskLog.pullRequestUrls
    "see https://github.com/a/b/pull/3, https://github.com/a/b/issues/4 and https://github.com/x/y/pull/").toList
    ["https://github.com/a/b/pull/3"]

/-! ## Who may see what -/

@[test]
def aClientSeesOnlyItsOwnEntriesAndItsResidents : Test := do
  let (mine, pending, residentsView) ← withTempData do
    Queue.saveEntry (entry "own" (apiClient := some "pm"))
    Queue.saveEntry { entry "own-done" (apiClient := some "pm") with status := .done }
    Queue.saveEntry (entry "other" (apiClient := some "reviews"))
    Queue.saveEntry (entry "resident" (spawnedBy := some "resident-pm@2026-12-09"))
    Queue.saveEntry (entry "operator")
    let (mine, _) ← Queue.clientEntriesPage "pm" none 0 50
    let (pending, _) ← Queue.clientEntriesPage "pm" none 0 50 (some .pending)
    let (residentsView, _) ← Queue.clientEntriesPage "pm-client" (some "pm") 0 50
    return (mine.map (·.id), pending.map (·.id), residentsView.map (·.id))
  TestM.assert (mine.contains "own" && mine.contains "own-done") "its own entries"
  TestM.assert (!mine.contains "other") "never another client's"
  TestM.assert (!mine.contains "operator") "nor the operator's"
  TestM.assertEqual pending.toList ["own"] (msg := "the status filter")
  TestM.assertEqual residentsView.toList ["resident"]
    (msg := "a resident's client sees what the resident queued")

@[test]
def aClientReachesTheLogOfItsOwnEntryOnly : Test := do
  let c : ApiClient.ApiClient := { name := "pm", token := "", defaults := {}, policy := {} }
  TestM.assertEqual (Dashboard.clientGate c .get "/api/v1/queue/q-1/log") (.ownEntry "q-1")
    (msg := "the log is checked against the entry's owner, like the entry")
  TestM.assertEqual (Dashboard.clientGate c .get "/sse/v1/queue/q-1/log") (.ownEntry "q-1")
    (msg := "and so is following it")

  TestM.assertEqual (Dashboard.clientGate c .get "/api/v1/queue/q-1") (.ownEntry "q-1")
  TestM.assertEqual (Dashboard.clientGate c .get "/api/v1/tasks/t-1") .forbidden
    (msg := "the task routes stay the operator's")
  TestM.assert (!Queue.isClientEntry "pm" none (entry "x" (apiClient := some "reviews")))
    "another client's entry is not the client's"

/-! ## What the CLI prints -/

@[test]
def queueEntryPrintsTheHistoryAndTheCanceller : Test := do
  let e := { entry "q-1" (apiClient := some "pm") with status := .cancelled }
  let history : Array Queue.QueueEvent :=
    #[{ changedAt := "2026-12-09T10:00:00Z", status := "pending", actor := some "client:pm"
        reason := some "queued" },
      { changedAt := "2026-12-09T10:05:00Z", status := "cancelled", actor := some "operator"
        reason := some "cancelled by the operator: wrong repository" }]
  let lines := Client.entryDetailLines (Dashboard.entryWithHistoryJson e history)
  let has (needle : String) := lines.any fun l => (l.splitOn needle).length > 1
  TestM.assert (has "by client:pm") "who queued it"
  TestM.assert (has "Cancelled  by operator") "who cancelled it"
  TestM.assert (has "wrong repository") "and why"
  TestM.assert (has "Review q-1") "the prompt's first line"
  let listed := Client.entryListLine (Dashboard.entryWithHistoryJson e history)
  TestM.assert ((listed.splitOn "by client:pm").length > 1) "the list shows the submitter"

end OrchestraTest.QueueInspect
