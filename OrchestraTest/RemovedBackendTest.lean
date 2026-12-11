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

end OrchestraTest.RemovedBackend
