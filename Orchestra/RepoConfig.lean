import Lean.Data.Json
import Orchestra.Exec.Backend
import Orchestra.Repo
import Orchestra.Effects.Workspace
import Orchestra.Effects.Sandbox

open Lean (Json FromJson)

namespace Orchestra.RepoConfig

structure ValidationConfig where
  retryPrompt : String := "Validation failed. Please review the issues and fix them."
  maxRetries  : Nat    := 3
deriving Repr

structure RepoConfig where
  validation : ValidationConfig := {}
  /-- The image this repository's tasks should run in, when the execution backend runs them in one.

      ```json
      { "execution": { "image": "ghcr.io/acme/widgets-ci:latest" } }
      ```

      The repository is what knows which build and dev dependencies its tasks need — a toolchain, a
      JDK, a browser, a database client — and it already says so somewhere for its own CI. Ignored
      by the backends that run tasks on the daemon's own machine, where there is nothing to choose:
      what is installed there is what is installed there. -/
  image : Option String := none
deriving Repr

instance : FromJson ValidationConfig where
  fromJson? j := do
    let retryPrompt :=
      j.getObjValAs? String "retry_prompt" |>.toOption
      |>.getD "Validation failed. Please review the issues and fix them."
    let maxRetries := j.getObjValAs? Nat "max_retries" |>.toOption |>.getD 3
    return { retryPrompt, maxRetries }

instance : FromJson RepoConfig where
  fromJson? j := do
    let validation :=
      j.getObjValAs? ValidationConfig "validation" |>.toOption |>.getD {}
    let image := (j.getObjVal? "execution" |>.toOption).bind fun e =>
      e.getObjValAs? String "image" |>.toOption
    return { validation, image }

/-- The script directory of a copy made by `Repo.prepareScripts` (or `Repo.prepareCheckout`):
    `.orchestra/`, falling back to the legacy `.agent/`; `none` without a copy.

    There is no way to read it from the checkout, on purpose. The checkout is the agent's to write,
    `.orchestra/` included, and a task checked out at some commit carries whatever `.orchestra/`
    that commit's author wrote; `init.sh`, `before.sh`, `validation.sh` and `after.sh` decide what
    runs and whether the agent's work passes, and `execution.image` decides where. So every task's
    configuration and hooks come from the upstream's default branch, copied by the daemon into a
    directory of its own before any agent runs, and a task with no copy — one with no repository —
    has none. -/
private def orchestraDir [Monad m] [MonadWorkspace m] (configRoot : Option System.FilePath) :
    m (Option System.FilePath) := do
  let some root := configRoot | return none
  let newDir := root / ".orchestra"
  if ← workspacePathExists newDir then return some newDir
  let oldDir := root / ".agent"
  if ← workspacePathExists oldDir then return some oldDir
  return none

/-- Load `config.json` from the copy at `configRoot` (see `orchestraDir`). Returns defaults if there
    is no copy, or the file is absent or unparseable. -/
def loadRepoConfig [Monad m] [MonadWorkspace m] (configRoot : Option System.FilePath) :
    m RepoConfig := do
  let some dir ← orchestraDir configRoot | return {}
  let some contents ← readWorkspaceFile (dir / "config.json") | return {}
  match Json.parse contents with
  | .error _ => return {}
  | .ok j =>
    match FromJson.fromJson? j with
    | .error _ => return {}
    | .ok cfg => return cfg

/-- `config.json` as the default branch of `upstream` has it, for a caller that needs only the
    configuration and runs no script — an interactive session: a copy is made from the clone at
    `repoPath` under `label`, read, and removed. Defaults when there is none, or when it cannot be
    had. -/
def loadDefaultBranchConfig (fork upstream : Repository) (label : String)
    (repoPath : System.FilePath) (token : Option String := none) : IO RepoConfig := do
  try
    let root ← Repo.prepareScripts fork upstream label repoPath token
    try loadRepoConfig (some root) finally Repo.removeTaskDir root
  catch e =>
    IO.eprintln s!"  Warning: reading the repository's configuration from its default branch: {e}"
    return {}

/-!
## Running the repository's scripts

The scripts belong to the repository and run where the agent works — which is the daemon's own
machine for the landrun and local backends, and inside the task's pod for a backend that runs the
agent elsewhere. They go through `Exec.Session.runScript` for that reason: `bash`, the checkout as
the working directory, hooks inheriting the daemon's streams and `validation.sh` having its output
captured.

What runs is the daemon's copy of the default branch's script (`orchestraDir`), never the checkout's.
A backend that runs it elsewhere is granted the copy read-only and carries it there
(`TaskRunner`); one that runs it here runs it in place.
-/

/--
Run `<name>` from the copy at `configRoot` as a bash script with the repository as the working
directory, in `session`. Does nothing if there is no copy or the script does not exist. Throws if
the script exits non-zero.
-/
def runHook [Monad m] [MonadExceptOf IO.Error m] [MonadWorkspace m] [MonadSandbox m]
    (session : MonadSandbox.Sandbox m) (repoPath : System.FilePath)
    (configRoot : Option System.FilePath) (name : String) (runId : Option String := none) :
    m Unit := do
  let some dir ← orchestraDir configRoot | return
  let hookPath := dir / name
  if !(← workspacePathExists hookPath) then return
  let result ← runScript session {
    path := hookPath.toString, workdir := repoPath, stdio := .inherit, runId }
  if result.exitCode != 0 then
    throwThe IO.Error (.userError s!"hook {name} failed with exit code {result.exitCode}")

/--
Run `init.sh` once after the repository is first cloned. Completion is recorded beside the tree
(`Repo.initMarkerPath`), where the agent cannot reach it; subsequent calls are no-ops. Does nothing
if there is no copy of the repository's scripts.

"Once" means once per *environment*, which is why the marker is not the whole answer. The checkout
is exactly the thing an execution backend carries into a container that has nothing installed — so
a session that starts fresh every task (`freshEnvironment`) runs the hook every task, marker or no
marker. A repository's `init.sh` should be idempotent, and the ones that install a toolchain or
warm a cache already are: they check before they fetch.
-/
def runInitIfNeeded [Monad m] [MonadExceptOf IO.Error m] [MonadWorkspace m] [MonadSandbox m]
    (session : MonadSandbox.Sandbox m) (repoPath : System.FilePath)
    (configRoot : Option System.FilePath) (runId : Option String := none) : m Unit := do
  let some _ ← orchestraDir configRoot | return
  let markerPath := Repo.initMarkerPath repoPath
  if (← workspacePathExists markerPath) && !(sandboxInfo session).freshEnvironment then return
  runHook session repoPath configRoot "init.sh" runId
  writeWorkspaceFile markerPath ""

/-- Returns `true` if the copy at `configRoot` has a `validation.sh`. -/
def hasValidationScript [Monad m] [MonadWorkspace m] (configRoot : Option System.FilePath) :
    m Bool := do
  let some dir ← orchestraDir configRoot | return false
  workspacePathExists (dir / "validation.sh")

/--
Run `validation.sh` from the copy at `configRoot`, in `session`.
Returns `(true, "")` if the script passes (exit 0) or does not exist.
Returns `(false, output)` if the script exits non-zero, where `output` is the
combined stdout and stderr of the script. Does not throw.
-/
def runValidation [Monad m] [MonadWorkspace m] [MonadSandbox m]
    (session : MonadSandbox.Sandbox m) (repoPath : System.FilePath)
    (configRoot : Option System.FilePath) (runId : Option String := none)
    (cancel : Option Std.CancellationToken := none) :
    m (Bool × String) := do
  let some dir ← orchestraDir configRoot | return (true, "")
  let hookPath := dir / "validation.sh"
  if !(← workspacePathExists hookPath) then return (true, "")
  let result ← runScript session {
    path := hookPath.toString, workdir := repoPath, stdio := .piped, runId, cancel }
  return (result.exitCode == 0, result.output)

end Orchestra.RepoConfig
