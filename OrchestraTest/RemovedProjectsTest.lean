import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra

/-!
# The projects subsystem, removed

Configuration still written against the projects subsystem — its listeners, its `taxis` section,
its task fields, its tools, its role templates — is refused where it is read, with the one message
`projectsRemoved` builds, rather than silently ignored. Records stored before the removal are
history and still load, their project fields ignored.
-/

namespace OrchestraTest.RemovedProjects

private def parseJson (s : String) : Json := (Json.parse s).toOption.getD .null

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

/-- `r` is refused with the removal message, naming `needle` as what to remove. -/
private def assertRemoved {α} (what needle : String) (r : Except String α) : Test :=
  match r with
  | .ok _    => TestM.fail s!"{what} should be refused"
  | .error e =>
    TestM.assert (mentions e "projects subsystem was removed" && mentions e needle)
      (msg := s!"{what}: expected the removal message naming {needle}, got: {e}")

@[test]
def theDispatcherListenersAreRefused : Test := do
  assertRemoved "a project-dispatcher" "project-dispatcher"
    (FromJson.fromJson? (parseJson r#"{"type":"project-dispatcher","project_id":7,
      "caps":{"implementor":1}}"#) : Except String Listener.SourceConfig)
  assertRemoved "a label-dispatcher" "label-dispatcher"
    (FromJson.fromJson? (parseJson r#"{"type":"label-dispatcher","label":"auto",
      "caps":{"maintainer":1}}"#) : Except String Listener.SourceConfig)
  -- And through the validator the API and the CLI store listeners with.
  match ← Listener.validateListenerConfig "dispatch" r#"{"source":{"type":"project-dispatcher",
      "project_id":7},"action":{"prompt_template":"x"},"interval_seconds":60}"# with
  | .ok _    => TestM.fail "validateListenerConfig accepted a project-dispatcher"
  | .error e => TestM.assert (mentions e "projects subsystem was removed") e

@[test]
def aTaxisSectionInConfigJsonIsRefused : Test := do
  assertRemoved "config.json with taxis" "'taxis'"
    (FromJson.fromJson? (parseJson r#"{"taxis":{"url":"http://taxis.example"}}"#)
      : Except String AppConfig)

@[test]
def aTaxisTokenOnAnIdentityIsRefused : Test := do
  let root : System.FilePath :=
    System.FilePath.mk "/tmp" / s!"orchestra-removed-projects-{← IO.monoNanosNow}"
  IO.FS.createDirAll (root / "maintainer")
  IO.FS.writeFile (root / "maintainer" / "identity.json")
    r#"{"name":"maintainer","taxis_token":"t-123"}"#
  let previous ← Identity.identitiesDirOverride.get
  Identity.setIdentitiesDirOverride (some root)
  let outcome ← try
      let _ ← Identity.loadIdentity "maintainer"
      pure "loaded"
    catch e => pure (toString e)
  finally
    Identity.setIdentitiesDirOverride previous
    try IO.FS.removeDirAll root catch _ => pure ()
  TestM.assert (mentions outcome "projects subsystem was removed" && mentions outcome "taxis_token")
    (msg := s!"expected the removal message, got: {outcome}")

@[test]
def projectFieldsInATaskFileAreRefused : Test := do
  for field in ["project_id", "issue_id", "role", "scope_root"] do
    let value := if field == "role" then Json.str "implementor" else Json.num 7
    let j := Json.mkObj [("prompt", "x"), (field, value)]
    assertRemoved s!"a task file with {field}" field (FromJson.fromJson? j : Except String Task)
  match (FromJson.fromJson? (Json.mkObj [("prompt", "x")]) : Except String Task) with
  | .error e => TestM.fail s!"a plain task file should load: {e}"
  | .ok _    => pure ()

@[test]
def removedToolsAreRefusedWhereverATaskIsDescribed : Test := do
  assertRemoved "a task file" "work_issues"
    (FromJson.fromJson? (parseJson r#"{"prompt":"x","tools":["create_pr","work_issues"]}"#)
      : Except String Task)
  assertRemoved "a listener action" "claim_issue"
    (FromJson.fromJson? (parseJson r#"{"prompt_template":"x","tools":["claim_issue"]}"#)
      : Except String Listener.ActionConfig)
  assertRemoved "a spawn policy" "manage_issues"
    (FromJson.fromJson? (parseJson r#"{"tools":["manage_issues"]}"#) : Except String SpawnPolicy)
  let yaml := "name: w
upstream: acme/widgets
fork: acme/widgets

steps:
  one:
    task:
      prompt: \"a\"
      tools:
        - work_issues
"
  assertRemoved "a workflow step" "work_issues" (Workflow.WorkflowProgram.parseYaml yaml)
  assertRemoved "a queue_task call" "review_issues"
    (QueueTaskTool.parseArgs (Json.mkObj [("prompt", "x"),
      ("tools", Json.arr #["review_issues"])]))

@[test]
def theIssueBindingOfQueueTaskIsRefused : Test := do
  assertRemoved "queue_task with issue_id" "issue_id"
    (QueueTaskTool.parseArgs (Json.mkObj [("prompt", "x"), ("issue_id", Json.num 42)]))
  assertRemoved "queue_task with pre_claim" "pre_claim"
    (QueueTaskTool.parseArgs (Json.mkObj [("prompt", "x"), ("pre_claim", Json.bool true)]))
  assertRemoved "a spawn policy allowing a pre-claim" "allow_pre_claim"
    (FromJson.fromJson? (parseJson r#"{"allow_pre_claim":true}"#) : Except String SpawnPolicy)

@[test]
def theMergerBackendIsRefused : Test :=
  assertRemoved "the merger backend" "merger" (checkBackend "merger")

@[test]
def roleTemplatesAreRefusedAtStartup : Test := do
  let root : System.FilePath :=
    System.FilePath.mk "/tmp" / s!"orchestra-removed-roles-{← IO.monoNanosNow}"
  let absent ← checkNoRoleTemplates (root / "roles")
  IO.FS.createDirAll (root / "roles")
  let empty ← checkNoRoleTemplates (root / "roles")
  IO.FS.writeFile (root / "roles" / "planner.json") r#"{"name":"planner"}"#
  let present ← checkNoRoleTemplates (root / "roles")
  try IO.FS.removeDirAll root catch _ => pure ()
  TestM.assert absent.toOption.isSome "no roles directory is fine"
  TestM.assert empty.toOption.isSome "an empty roles directory is fine"
  assertRemoved "a roles directory with templates" "role templates" present

/-! ## Stored records still load -/

private def repo : Repository := { owner := "acme", name := "widgets" }

/-- `j` with the fields the projects subsystem used to write added to it. -/
private def withLegacyFields (j : Json) : Json :=
  j.setObjVal! "project_id" (Json.num 12) |>.setObjVal! "issue_id" (Json.num 34)
    |>.setObjVal! "role" (Json.str "implementor") |>.setObjVal! "scope_root" (Json.num 56)

@[test]
def aStoredQueueEntryWithProjectFieldsStillLoads : Test := do
  let entry : Queue.QueueEntry :=
    { id := "e1", createdAt := "2026-01-01T00:00:00Z"
    , repo := some { upstream := repo, fork := repo }, mode := .pr, prompt := "do the thing" }
  match (FromJson.fromJson? (withLegacyFields (ToJson.toJson entry))
      : Except String Queue.QueueEntry) with
  | .error e => TestM.fail s!"a stored entry with project fields should load: {e}"
  | .ok e    =>
    TestM.assertEqual e.id "e1"
    TestM.assertEqual e.prompt "do the thing"

@[test]
def aStoredTaskRecordWithProjectFieldsStillLoads : Test := do
  let record : TaskStore.TaskRecord :=
    { id := "t1", createdAt := "2026-01-01T00:00:00Z"
    , repo := some { upstream := repo, fork := repo }, mode := .pr, prompt := "do the thing" }
  match (FromJson.fromJson? (withLegacyFields (ToJson.toJson record))
      : Except String TaskStore.TaskRecord) with
  | .error e => TestM.fail s!"a stored record with project fields should load: {e}"
  | .ok r    =>
    TestM.assertEqual r.id "t1"
    TestM.assertEqual r.prompt "do the thing"

end OrchestraTest.RemovedProjects
