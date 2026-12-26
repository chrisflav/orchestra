import OrchestraTest.TestM
import Orchestra

open Orchestra

/-!
# A run that fails before its agent gets going

A run records itself as `running` the moment it starts, and only the end of the attempt loop
writes its verdict. Everything between — the identity, the GitHub token, the clone, the execution
backend, the agent CLI and the directory it starts in — fails by throwing out of
`TaskRunner.runIOTask`. The queue entry was marked failed from that throw, but the task's own
record stayed `running` until the next daemon start swept it to `unfinished`, so the dashboard's
overview showed a task that had already ended as still going.

On the `local` backend a missing agent CLI or a deleted working directory is such a throw: since
Lean v4.37 `IO.Process.spawn` throws a bare `no such file or directory` rather than handing back a
child that exits 255.
-/

namespace OrchestraTest.StartupFailure

private def statusOf (id : String) : IO (Option TaskStore.TaskStatus) :=
  return (← TaskStore.loadTask id).map (·.status)

/-- Run `task` under `cfg` as the queue daemon would, against an empty store: the error it threw,
    if it threw, and the status of every record it left. -/
private def runAndLook (label : String) (cfg : AppConfig) (task : Task) :
    IO (Option String × Array (Option TaskStore.TaskStatus)) :=
  Orchestra.withTempData label do
    let r ← try
        let _ ← TaskRunner.runTask cfg task 0 false (interactive := false)
        pure none
      catch e => pure (some (toString e))
    let records ← TaskStore.loadAllTasks
    return (r, records.map (some ·.status))

/-- What `Exec.Local.start` threw for `spec`; `none` when it started, after waiting for it. -/
private def startError (spec : Exec.RunSpec) : IO (Option String) := do
  try
    let h ← Exec.Local.start spec
    let _ ← h.wait
    return none
  catch e => return some (toString e)

private def contains (s sub : String) : Bool := (s.splitOn sub).length > 1

/-- A task naming an identity that is not configured fails after its record is made, as a token
    that cannot be minted or a clone that cannot be made does. The record ends `failed`. -/
@[test]
def aRunThatFailsAtStartUpEndsFailed : Test := do
  let cfg : AppConfig := { appId := 0, privateKeyPath := "", execution := { backend := "local" } }
  let task : Task := { i := .unit, o := .unit
                       ioTask := { repo := none, prompt := "x"
                                   identity := some "no-such-identity-for-this-test" } }
  let (err, statuses) ← runAndLook "startup-identity" cfg task
  match err with
  | none   => TestM.fail "a run with an identity that is not configured went ahead"
  | some e =>
    TestM.assert (contains e "no-such-identity-for-this-test")
      s!"the error names the identity, got: {e}"
  TestM.assertEqual statuses.size 1 (msg := "the run made one record")
  TestM.assert (statuses.all (· == some .failed))
    s!"the record ends failed, not running: {repr statuses}"

/-- The whole way on the `local` backend: a repository-less task whose agent CLI is not installed.
    Skipped where `pi` is installed, since then the run would actually start it. -/
@[test]
def aMissingAgentCliOnTheLocalBackendEndsFailed : Test := do
  if (← Exec.resolveOnPath "pi") != "pi" then
    TestM.skip "pi is installed here, so the run would start it"
    return
  let cfg : AppConfig := { appId := 0, privateKeyPath := "", execution := { backend := "local" } }
  let task : Task := { i := .unit, o := .unit
                       ioTask := { repo := none, prompt := "x", backend := some "pi" } }
  let (err, statuses) ← runAndLook "startup-missing-cli" cfg task
  match err with
  | none   => TestM.fail "a run whose agent CLI is missing reported no error"
  | some e =>
    TestM.assert (contains e "cannot start") s!"the error says what failed, got: {e}"
  TestM.assertEqual statuses.size 1 (msg := "the run made one record")
  TestM.assert (statuses.all (· == some .failed))
    s!"the record ends failed, not running: {repr statuses}"

/-- What the local backend throws for a command that is not there and for a working directory
    that is gone: each names what is missing, where the spawn's own error names neither. -/
@[test]
def theLocalBackendSaysWhatIsMissing : Test := do
  let dir ← IO.FS.createTempDir
  try
    let missingCmd : Exec.RunSpec :=
      { command := "orchestra-test-no-such-command", workdir := dir }
    match ← startError missingCmd with
    | none => TestM.fail "a missing command started"
    | some e =>
      TestM.assert (contains e "'orchestra-test-no-such-command'") s!"names the command: {e}"
      TestM.assert (contains e "not installed or not on PATH") s!"says it is missing: {e}"
    let gone := dir / "deleted"
    let missingDir : Exec.RunSpec := { command := "true", workdir := gone }
    match ← startError missingDir with
    | none => TestM.fail "a run in a missing directory started"
    | some e =>
      TestM.assert (contains e gone.toString) s!"names the directory: {e}"
      TestM.assert (contains e "does not exist") s!"says it is gone: {e}"
  finally
    try IO.FS.removeDirAll dir catch _ => pure ()

/-- Which status a thrown run is closed with. -/
@[test]
def aThrownRunIsClosedByWhatStoppedIt : Test := do
  let err := IO.userError "boom"
  TestM.assert (TaskRunner.statusOnThrow false err == .failed) "a plain error fails the run"
  TestM.assert (TaskRunner.statusOnThrow true err == .cancelled) "a cancelled run is cancelled"
  TestM.assert (TaskRunner.statusOnThrow false (Exec.noRoom "full") == .unfinished)
    "a run with no room yet is unfinished, to be run again"

/-- A record that already says how the run ended is left as it is. -/
@[test]
def aClosedRecordIsLeftAlone : Test := do
  let (done, running) ← Orchestra.withTempData "startup-close" do
    let base : TaskStore.TaskRecord :=
      { id := "t-done", createdAt := "2026-12-26T10:00:00Z", repo := none, prompt := "x" }
    TaskStore.saveTask { base with status := .completed }
    TaskStore.saveTask { base with id := "t-running" }
    TaskRunner.closeStrandedRecord "t-done" .failed (IO.userError "late")
    TaskRunner.closeStrandedRecord "t-running" .failed (IO.userError "early")
    TaskRunner.closeStrandedRecord "t-unknown" .failed (IO.userError "never recorded")
    return (← statusOf "t-done", ← statusOf "t-running")
  TestM.assert (done == some .completed) "a completed record keeps its verdict"
  TestM.assert (running == some .failed) "a running record is closed"

end OrchestraTest.StartupFailure
