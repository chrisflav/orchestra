import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra
open Orchestra.DaemonRequest (DaemonRequest)

/-!
# Removed backends

`opencode` was dropped (#63). Everything that names a backend — a task file, a client file, a queue request, a
project role or reviewer, a workflow step, a listener action, a spawn policy, an MCP `queue_task`
call — is refused where it is read, with a message that says so, rather than run on claude (where
an unknown backend name otherwise falls) or failing on something unrelated. A queue entry
persisted before the removal is failed when the daemon starts.
-/

namespace OrchestraTest.RemovedBackend

private def removedMessage := "the opencode backend was removed; use claude, vibe, pi or agy"

private def parseJson (s : String) : Json :=
  (Json.parse s).toOption.getD Json.null

/-- Assert that `r` was refused, and with the removal message somewhere in its error. -/
private def assertRefused {α} (what : String) (r : Except String α) : Test :=
  match r with
  | .ok _    => TestM.fail s!"{what} naming the opencode backend was accepted"
  | .error e => TestM.assert ((e.splitOn removedMessage).length > 1)
      s!"{what}: the error names the removal, got: {e}"

@[test]
def aTaskNamingOpencodeIsRefusedAtLoad : Test := do
  let j := Json.mkObj [("prompt", "x"), ("backend", "opencode")]
  match (FromJson.fromJson? j : Except String Task) with
  | .ok _    => TestM.fail "a task naming the opencode backend was accepted"
  | .error e => TestM.assertEqual e removedMessage (msg := "the error names the removal")

@[test]
def theRemainingBackendsStillLoad : Test := do
  for b in ["claude", "vibe", "pi", "agy", "merger", "triage"] do
    let j := Json.mkObj [("prompt", "x"), ("backend", Json.str b)]
    match (FromJson.fromJson? j : Except String Task) with
    | .error e => TestM.fail s!"{b}: {e}"
    | .ok t    => TestM.assertEqual t.ioTask.backend (some b) (msg := s!"{b} is read")

@[test]
def anInteractiveSessionOnOpencodeIsRefused : Test := do
  let j := Json.mkObj [("type", "interactive_start"),
    ("spec", Json.mkObj [("backend", "opencode")])]
  match (FromJson.fromJson? j : Except String DaemonRequest) with
  | .ok _    => TestM.fail "an interactive session on opencode was accepted"
  | .error e => TestM.assertEqual e removedMessage (msg := "the error names the removal")

@[test]
def aQueueRequestOnOpencodeIsRefused : Test := do
  assertRefused "a queue request" <| ApiClient.parseRequest
    (Json.mkObj [("prompt", "x"), ("backend", "opencode")])
  match ApiClient.parseRequest (Json.mkObj [("prompt", "x"), ("backend", "vibe")]) with
  | .error e => TestM.fail s!"a request on vibe: {e}"
  | .ok r    => TestM.assertEqual r.spawn.backend (some "vibe")

@[test]
def aClientFileOnOpencodeIsRefused : Test := do
  let secrets := [("t", "0123456789abcdef0123456789abcdef")]
  let file (b : String) := parseJson s!"\{\"token\": \"\{\{t}}\", \"backend\": \"{b}\"}"
  assertRefused "a client file" <| ApiClient.parse "c" (file "opencode") secrets
  match ApiClient.parse "c" (file "claude") secrets with
  | .error e => TestM.fail s!"a client on claude: {e}"
  | .ok c    => TestM.assertEqual c.defaults.backend (some "claude")

@[test]
def aProjectRoleOnOpencodeIsRefused : Test := do
  let role (b : String) := Json.mkObj [("name", "dev"), ("permissions", Json.arr #[]),
    ("prompt_template", "x"), ("backend", Json.str b)]
  assertRefused "a role" (FromJson.fromJson? (role "opencode") : Except String Project.Role)
  match (FromJson.fromJson? (role "pi") : Except String Project.Role) with
  | .error e => TestM.fail s!"a role on pi: {e}"
  | .ok r    => TestM.assertEqual r.backend (some "pi")

@[test]
def aReviewerOnOpencodeIsRefused : Test := do
  let reviewer (b : String) := Json.mkObj [("prompt_template", "x"), ("backend", Json.str b)]
  assertRefused "a reviewer"
    (FromJson.fromJson? (reviewer "opencode") : Except String Project.ReviewerTemplate)
  match (FromJson.fromJson? (reviewer "claude") : Except String Project.ReviewerTemplate) with
  | .error e => TestM.fail s!"a reviewer on claude: {e}"
  | .ok r    => TestM.assertEqual r.backend (some "claude")

@[test]
def aWorkflowStepOnOpencodeIsRefused : Test := do
  let yaml (b : String) := s!"name: n
upstream: acme/widgets
fork: acme/widgets

steps:
  one:
    task:
      prompt: \"a\"
      backend: {b}
"
  assertRefused "a workflow step" (Workflow.WorkflowProgram.parseYaml (yaml "opencode"))
  match Workflow.WorkflowProgram.parseYaml (yaml "claude") with
  | .error e => TestM.fail s!"a step on claude: {e}"
  | .ok _    => pure ()

@[test]
def aSpawnPolicyListingOpencodeIsRefused : Test := do
  assertRefused "a spawn policy" (FromJson.fromJson?
    (Json.mkObj [("backends", Json.arr #["claude", "opencode"])]) : Except String SpawnPolicy)

@[test]
def anMcpQueueTaskOnOpencodeIsRefused : Test := do
  let args (b : String) := Json.mkObj [("prompt", "x"), ("backend", Json.str b)]
  match Project.Tools.tryParseToolCall "queue_task" (args "opencode") with
  | some r => assertRefused "a queue_task call" r
  | none   => TestM.fail "queue_task was not recognised"
  match Project.Tools.tryParseToolCall "queue_task" (args "claude") with
  | some (.ok (.queueTask r)) => TestM.assertEqual r.backend (some "claude")
  | other => TestM.fail s!"unexpected parse: {repr other}"

@[test]
def aPersistedEntryOnOpencodeIsFailedAtStartup : Test := do
  let entry (id : String) (b : String) (status := Queue.QueueStatus.pending) : Queue.QueueEntry :=
    { id, createdAt := "2026-12-11T10:00:00Z", repo := none, prompt := "x", backend := some b,
      status }
  let (failed, statuses, history) ← Orchestra.withTempData "removed-backend" do
    Queue.saveEntry (entry "old" "opencode")
    Queue.saveEntry (entry "old-unfinished" "opencode" (status := .unfinished))
    Queue.saveEntry (entry "old-done" "opencode" (status := .done))
    Queue.saveEntry (entry "new" "claude")
    let failed ← Queue.failRemovedBackendEntries
    let statuses ← ["old", "old-unfinished", "old-done", "new"].mapM fun id => do
      return (← Queue.loadEntry id).map fun (e : Queue.QueueEntry) => (ToJson.toJson e.status).compress
    return (failed, statuses, ← Queue.entryHistory "old")
  TestM.assertEqual ((failed.map (·.1)).qsort (· < ·)) #["old", "old-unfinished"]
    (msg := "only the entries still waiting to run are failed")
  TestM.assert (failed.all (·.2 == removedMessage)) "each is failed with the removal message"
  TestM.assertEqual statuses
    [some "\"failed\"", some "\"failed\"", some "\"done\"", some "\"pending\""]
  TestM.assertEqual (history.back?.map (·.reason)) (some (some removedMessage))
    (msg := "the entry's history says why")

@[test]
def aListenerActionOnOpencodeIsRefused : Test := do
  let action (b : String) := Json.mkObj [("prompt_template", "x"), ("backend", Json.str b)]
  assertRefused "a listener action"
    (FromJson.fromJson? (action "opencode") : Except String Listener.ActionConfig)
  match (FromJson.fromJson? (action "vibe") : Except String Listener.ActionConfig) with
  | .error e => TestM.fail s!"an action on vibe: {e}"
  | .ok a    => TestM.assertEqual a.backend (some "vibe")

@[test]
def aConcertStepTaskOnOpencodeIsRefused : Test := do
  let step (b : String) := Json.mkObj [("prompt", "x"), ("backend", Json.str b)]
  assertRefused "a concert step's task"
    (FromJson.fromJson? (step "opencode") : Except String (IOTask .unit .unit))
  match (FromJson.fromJson? (step "agy") : Except String (IOTask .unit .unit)) with
  | .error e => TestM.fail s!"a step on agy: {e}"
  | .ok t    => TestM.assertEqual t.backend (some "agy")

@[test]
def aDaemonAddTaskOnOpencodeIsRefused : Test := do
  let entry (b : String) : Queue.QueueEntry :=
    { id := "q", createdAt := "2026-12-11T10:00:00Z", repo := none, prompt := "x", backend := some b }
  let request (b : String) := Json.mkObj [("type", "add_task"), ("entry", ToJson.toJson (entry b))]
  assertRefused "an add_task request"
    (FromJson.fromJson? (request "opencode") : Except String DaemonRequest)
  match (FromJson.fromJson? (request "pi") : Except String DaemonRequest) with
  | .ok (.addTask e _) => TestM.assertEqual e.backend (some "pi")
  | .ok _              => TestM.fail "an add_task request read as something else"
  | .error e           => TestM.fail s!"an add_task on pi: {e}"

@[test]
def aCancelledEntryOnOpencodeIsNotRetried : Test := do
  let entry (b : String) : Queue.QueueEntry :=
    { id := "c", createdAt := "2026-12-11T10:00:00Z", repo := none, prompt := "x", backend := some b,
      status := .cancelled }
  -- The startup sweep leaves a cancelled entry alone, so it is still a retry candidate.
  TestM.assertEqual ((Queue.retryCandidates #[entry "opencode"]).map (·.id)) #["c"]
  match Queue.retryRefusal? (entry "opencode") with
  | none   => TestM.fail "a cancelled opencode entry was let through to a retry"
  | some e => TestM.assert ((e.splitOn removedMessage).length > 1) s!"the refusal names the removal: {e}"
  TestM.assert (Queue.retryRefusal? (entry "claude")).isNone "a cancelled claude entry is retried"

@[test]
def aContinuationOfAnOpencodeTaskIsRefused : Test := do
  let record (b : Option String) : TaskStore.TaskRecord :=
    { id := "t-1", createdAt := "2026-12-11T10:00:00Z", repo := none, prompt := "x", backend := b }
  assertRefused "a continuation" (Queue.continuationBackend (record (some "opencode")))
  match Queue.continuationBackend (record (some "vibe")) with
  | .error e => TestM.fail s!"a continuation on vibe: {e}"
  | .ok b    => TestM.assertEqual b (some "vibe")
  match Queue.continuationBackend (record none) with
  | .error e => TestM.fail s!"a continuation on the default backend: {e}"
  | .ok b    => TestM.assertEqual b none

/-- The last line of defence: whatever path carries a removed backend name to a run, the run is
    refused before anything is recorded, rather than going ahead on claude. -/
@[test]
def aRunOnOpencodeIsRefused : Test := do
  let cfg : AppConfig := { appId := 0, privateKeyPath := "" }
  let task : Task := { i := .unit, o := .unit, ioTask := { repo := none, prompt := "x", backend := some "opencode" } }
  let (outcome, tasks) ← Orchestra.withTempData "removed-backend-run" do
    let r ← try
        let _ ← TaskRunner.runTask cfg task 0 false (interactive := false)
        pure (Except.ok ())
      catch e => pure (Except.error (toString e))
    return (r, ← TaskStore.loadAllTasks)
  assertRefused "a run" outcome
  TestM.assertEqual tasks.size 0 (msg := "a refused run records no task")

end OrchestraTest.RemovedBackend
