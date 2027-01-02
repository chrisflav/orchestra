import Orchestra.Exec.Backend

/-!
# The local backend: no confinement at all

Runs the agent as an ordinary child process of the daemon, with the daemon's own filesystem access
and network. The `RunSpec`'s grants and ports are *ignored* — not approximated — because there is
nothing here to enforce them with.

It exists for two reasons. It is the escape hatch for a machine where Landlock is unavailable (a
non-Linux kernel, a container without the syscalls) and the alternative is not running at all. And
it is the second implementation of `Backend`, which is what keeps the interface honest: anything
`landrun` needs that is not in `RunSpec` shows up here as a field nobody can supply.

It is never the default, and it says what it is on every launch. An agent under it can read and
write anything the daemon can — including orchestra's own configuration, which holds the GitHub
App key and every API token the sandbox exists to keep away from it.
-/

namespace Orchestra.Exec.Local

open Orchestra.Exec

/-- The command `--debug` prints. Grants and ports are left out because they do not apply; what
    runs is exactly this. -/
def describe (spec : RunSpec) : IO String := do
  let env := String.intercalate " " (spec.env.toList.map fun (k, v) => shellEscape s!"{k}={v}")
  let cmd := String.intercalate " "
    ((#[spec.command] ++ spec.args).toList.map shellEscape)
  return s!"[debug] cd {shellEscape spec.workdir.toString} && {env} {cmd}"

/-- Say once per launch what this backend does not do.

    In `preflight` rather than at startup so that it is repeated for every task: this is the
    warning that should be hard to stop noticing. -/
def preflight : IO (Except String Unit) := do
  IO.eprintln "  [sandbox] warning: the 'local' execution backend runs the agent unconfined — it \
can read and write everything this daemon can, orchestra's own configuration and credentials \
included. Use it only where Landlock is unavailable."
  return .ok ()

/-- What to throw when `spec` could not be started, in place of `e`.

    A missing command and a missing working directory both throw a bare `no such file or
    directory` (`IO.Process.spawn`, since Lean v4.37), which names neither the command nor the
    directory: on a task it is all the queue entry would say. Which of the two it was is told apart
    by looking. -/
def launchError (spec : RunSpec) (e : IO.Error) : IO IO.Error := do
  if !(← spec.workdir.isDir) then
    return .userError s!"cannot start '{spec.command}': its working directory {spec.workdir} \
does not exist ({e})"
  match e with
  | .noFileOrDirectory .. =>
    return .userError s!"cannot start '{spec.command}': it is not installed or not on PATH ({e})"
  | _ => return .userError s!"cannot start '{spec.command}': {e}"

/-- `IO.Process.spawn` for `spec`, with a failure said in terms of it (`launchError`). -/
private def spawnFor (spec : RunSpec) (args : IO.Process.SpawnArgs) :
    IO (IO.Process.Child args.toStdioConfig) := do
  try IO.Process.spawn args
  catch e => throw (← launchError spec e)

/-- Start `spec` as a plain child process.

    Passthrough variables need no work: a child inherits the environment, and `env` here only adds
    to it.

    A run orchestra reads (`.piped`, `.stream`) starts in a session and process group of its own,
    which `onGroup` is told of (`ProcessGroups`). One given orchestra's terminal does not: a new
    session has no controlling terminal, and a person at that terminal is there to stop it. -/
def start (spec : RunSpec) (onGroup : UInt32 → IO Unit := fun _ => pure ()) : IO Handle := do
  let env := spec.env.map (fun (k, v) => (k, some v)) ++ (← agentPathEnv spec)
  match spec.stdio with
  | .inherit =>
    let child ← spawnFor spec {
      cmd := spec.command, args := spec.args, cwd := spec.workdir, env
      stdin := .inherit, stdout := .inherit, stderr := .inherit
    }
    return Handle.ofInheritChild child
  | .piped =>
    let child ← spawnFor spec {
      cmd := spec.command, args := spec.args, cwd := spec.workdir, env
      stdin := .null, stdout := .piped, stderr := .piped
      setsid := true
    }
    onGroup child.pid
    return Handle.ofPipedChild child (group := true)
  | .stream =>
    let child ← spawnFor spec {
      cmd := spec.command, args := spec.args, cwd := spec.workdir, env
      stdin := .piped, stdout := .piped, stderr := .piped
      setsid := true
    }
    onGroup child.pid
    Handle.ofStreamChild child (group := true)

/-- The environment a task gets here: this machine, with nothing between the agent and it. -/
def session : Session where
  id := "this machine (unconfined)"
  mcpEndpoint := pure
  describe := describe
  start := fun spec => start spec
  runScript := fun spec => hostRunScript spec
  close := pure ()

/-- `session`, for one task: closing it kills every process group its runs were started in, so
    nothing an agent left running outlives the task (`ProcessGroups`). -/
def newSession : IO Session := do
  let groups ← ProcessGroups.new
  return { session with
    start := fun spec => start (groups.tag spec) groups.add
    runScript := fun spec => hostRunScript spec #[(ProcessGroups.markerVar, groups.marker)]
    close := groups.killAll }

/-- Unconfined local execution as an execution backend.

    Reads nothing from `execution.options`: there is nothing to configure about doing nothing. -/
def backend : Backend where
  name := "local"
  preflight := preflight
  openSession spec := do
    spec.noteImageIgnored "local"
    spec.noteResourcesIgnored "local"
    spec.noteNodeSelectorIgnored "local"
    spec.noteFoldersUnkept "local" "confines nothing: every other agent can open them too"
    newSession

def factory : BackendFactory where
  name := "local"
  summary := "an ordinary child process, with no confinement at all"
  make _ := .ok backend

end Orchestra.Exec.Local
