import Orchestra.Effects.Process

/-!
# The execution backend, as a capability

`MonadSandbox m` is the right to run things where a task's agent runs: open the environment a task
is held in (a session), run the agent and the repository's scripts there, read and write the
agent's streams, carry files into it and bring its memories back, and close it. It is what
`Exec.Session` and `Exec.Handle` give the task runner today, as class operations, so that the code
that drives a run becomes generic and a fake can stand in for the whole sandbox.

As with the credentials (`docs/effects.md`, §7.1), *which* backend is in the instance. In
production it is `SandboxT`, a `ReaderT` over the `Exec.Backend` `Exec.resolve` chose, entered
with `withSandbox`; there is no `MonadSandbox IO` instance. The three backends (`Exec.Local`,
`Exec.Landrun`, `Exec.Kubernetes`) are the implementations: each operation is the field of the
`Exec.Backend`, `Exec.Session` or `Exec.Handle` it names, called unchanged.

A session and a run are the class's own types (`MonadSandbox.Sandbox`, `MonadSandbox.Run`): the
backend's `Exec.Session`, and a run's handle with its two streams drained as `MonadProcess` drains
a process's (`Process.ProcessIO`), in `IO`; records in the fake world's tables in `Fake.M`. What
a session says about itself, and a run, is a value (`SandboxInfo`, `runLabel`, `runReplayBytes`).
-/

namespace Orchestra

/-- What an opened session says about itself (the fields of `Exec.Session` that are values). -/
structure SandboxInfo where
  /-- What to call it in a log line: a host, a pod name. -/
  id : String
  /-- Every task starts from a new environment (`Exec.Session.freshEnvironment`). -/
  freshEnvironment : Bool := false
  /-- A conversation from an earlier task can be resumed here (`Exec.Session.carriesAgentState`). -/
  carriesAgentState : Bool := true
  /-- It opened on a workspace a predecessor left (`Exec.Session.workspaceReused`). -/
  workspaceReused : Bool := true
  /-- The run's own home, for a backend that gives it one (`Exec.Session.agentHome`). -/
  agentHome : Option String := none
  /-- What another daemon needs to open it again (`Exec.Session.snapshot`). -/
  snapshot : Option Lean.Json := none
deriving Inhabited

/-- Running things where a task's agent runs. -/
class MonadSandbox (m : Type → Type) where
  /-- An opened session. -/
  Sandbox : Type
  /-- A run started in one. -/
  Run : Type
  /-- The backend's name (`execution.backend`). -/
  sandboxBackend : m String
  /-- Open an environment for one task (`Exec.Backend.openSession`). Throws `Exec.noRoom` when there
      is no room for it yet. -/
  openSandbox : Exec.SessionSpec → m Sandbox
  /-- Open again the environment a previous daemon left, from its snapshot
      (`Exec.Backend.reattach`). Throws when the backend cannot reopen anything, or it is gone. -/
  reopenSandbox : Lean.Json → Exec.SessionSpec → m Sandbox
  /-- What the session says about itself. -/
  sandboxInfo : Sandbox → SandboxInfo
  /-- The MCP endpoint the agent can reach, given the one orchestra would hand it
      (`Exec.Session.mcpEndpoint`). -/
  sandboxEndpoint : Sandbox → Exec.McpEndpoint → m Exec.McpEndpoint
  /-- A run as a command a person could paste (`Exec.Session.describe`). -/
  describeRun : Sandbox → Exec.RunSpec → m String
  /-- Start a run: the agent (`Exec.Session.start`). With `spec.cancel`, the run is killed when the
      task is cancelled, until it is waited for or released (`Exec.killOnCancel`). -/
  startRun : Sandbox → Exec.RunSpec → m Run
  /-- Run one of the repository's scripts to its end (`Exec.Session.runScript`). -/
  runScript : Sandbox → Exec.ScriptSpec → m Exec.ScriptResult
  /-- Carry orchestra-supplied paths into the environment (`Exec.Session.provide`). -/
  provideFiles : Sandbox → Array Exec.PathGrant → m Unit
  /-- Write a file under the run's home: path, mode, content (`Exec.Session.putHomeFile`). -/
  putHomeFile : Sandbox → (rel mode content : String) → m Unit
  /-- Bring back what the agent wrote to a memory directory (`Exec.Session.syncBack`). -/
  syncBack : Sandbox → m Unit
  /-- Bring back what has to come back and let the environment go (`Exec.Session.close`). Once. -/
  closeSandbox : Sandbox → m Unit
  /-- What the run is called where it runs (`Exec.Handle.id`). -/
  runLabel : Run → String
  /-- How much of stdout an earlier daemon already read (`Exec.Handle.replayBytes`). -/
  runReplayBytes : Run → Nat
  /-- The next line the run wrote, on either stream, without its line break; `none` once both are
      closed. Blocks until there is one. A run started with `.inherit` has no streams: `none`. -/
  runOutput : Run → m (Option (ProcessStream × String))
  /-- Write to the run's standard input (`.stream` runs only). -/
  writeRunStdin : Run → String → m Unit
  /-- Close the run's standard input: the end of the turns. -/
  closeRunStdin : Run → m Unit
  /-- Wait for the run to end, and its exit code. Once. -/
  waitRun : Run → m UInt32
  /-- The exit code if the run has ended, without waiting. -/
  tryWaitRun : Run → m (Option UInt32)
  /-- Ask the run to stop (`SIGTERM` or its equivalent). -/
  terminateRun : Run → m Unit
  /-- Stop the run now; safe on one that has ended. -/
  killRun : Run → m Unit
  /-- Orchestra is done with the run, however it ended: nothing watches it for a cancel any more.
      `waitRun` does this too; safe to call more than once. -/
  releaseRun : Run → m Unit

export MonadSandbox (sandboxBackend openSandbox reopenSandbox sandboxInfo sandboxEndpoint
  describeRun startRun runScript provideFiles putHomeFile syncBack closeSandbox runLabel
  runReplayBytes runOutput writeRunStdin closeRunStdin waitRun tryWaitRun terminateRun killRun
  releaseRun)

/-- Code that runs things in a backend's environments: a reader over the backend. -/
abbrev SandboxT := ReaderT Exec.Backend

/-- Run `x` with `backend` as where tasks run. -/
def withSandbox (backend : Exec.Backend) (x : SandboxT m α) : m α :=
  x.run backend

/-- Run `x` on a session that is already open, `s`, for code that holds a session without the
    backend that opened it: what `x` opens is `s` again. -/
def withSession (s : Exec.Session) (x : SandboxT m α) : m α :=
  x.run { name := s.id, openSession := fun _ => pure s }

namespace Sandbox

/-- `sandboxInfo` in `IO`. -/
def infoOf (s : Exec.Session) : SandboxInfo :=
  { id := s.id, freshEnvironment := s.freshEnvironment, carriesAgentState := s.carriesAgentState
    workspaceReused := s.workspaceReused, agentHome := s.agentHome, snapshot := s.snapshot }

/-- `reopenSandbox` in `IO`. -/
def reopenIO (backend : Exec.Backend) (snapshot : Lean.Json) (spec : Exec.SessionSpec) :
    IO Exec.Session := do
  let some reattach := backend.reattach
    | throw (IO.userError s!"the '{backend.name}' backend cannot reopen an environment")
  reattach snapshot spec

/-- `startRun` in `IO`: the backend's run, its streams drained, killed on the task's cancel until
    it is waited for or released. -/
def startIO (s : Exec.Session) (spec : Exec.RunSpec) : IO Process.ProcessIO := do
  let h ← s.start spec
  let retire ← Exec.killOnCancel spec.cancel h.kill
  let p ← Process.ofHandle h (release := retire)
  return { p with wait := do let c ← p.wait; retire; return c }

end Sandbox

instance [Monad m] [MonadLiftT IO m] : MonadSandbox (SandboxT m) where
  Sandbox := Exec.Session
  Run := Process.ProcessIO
  sandboxBackend := return (← read).name
  openSandbox spec := do let b ← read; liftM (b.openSession spec : IO _)
  reopenSandbox snapshot spec := do
    let b ← read; liftM (Sandbox.reopenIO b snapshot spec : IO _)
  sandboxInfo := Sandbox.infoOf
  sandboxEndpoint s e := liftM (s.mcpEndpoint e : IO _)
  describeRun s spec := liftM (s.describe spec : IO _)
  startRun s spec := liftM (Sandbox.startIO s spec : IO _)
  runScript s spec := liftM (s.runScript spec : IO _)
  provideFiles s grants := liftM (s.provide grants : IO _)
  putHomeFile s rel mode content := liftM (s.putHomeFile rel mode content : IO _)
  syncBack s := liftM (discard (s.syncBack none) : IO Unit)
  closeSandbox s := liftM (s.close : IO _)
  runLabel r := r.label
  runReplayBytes r := r.replayBytes
  runOutput r := liftM (nextOutput r : IO _)
  writeRunStdin r text := liftM (writeStdin r text : IO _)
  closeRunStdin r := liftM (closeStdin r : IO _)
  waitRun r := liftM (waitProcess r : IO _)
  tryWaitRun r := liftM (tryWaitProcess r : IO _)
  terminateRun r := liftM (terminateProcess r : IO _)
  killRun r := liftM (killProcess r : IO _)
  releaseRun r := liftM (r.release : IO _)

instance (priority := low) (m n) [MonadLift m n] [MonadSandbox m] : MonadSandbox n where
  Sandbox := MonadSandbox.Sandbox m
  Run := MonadSandbox.Run m
  sandboxBackend := liftM (sandboxBackend : m String)
  openSandbox spec := liftM (openSandbox spec : m _)
  reopenSandbox snapshot spec := liftM (reopenSandbox snapshot spec : m _)
  sandboxInfo := sandboxInfo (m := m)
  sandboxEndpoint s e := liftM (sandboxEndpoint (m := m) s e)
  describeRun s spec := liftM (describeRun (m := m) s spec)
  startRun s spec := liftM (startRun (m := m) s spec)
  runScript s spec := liftM (runScript (m := m) s spec)
  provideFiles s grants := liftM (provideFiles (m := m) s grants)
  putHomeFile s rel mode content := liftM (putHomeFile (m := m) s rel mode content)
  syncBack s := liftM (syncBack (m := m) s)
  closeSandbox s := liftM (closeSandbox (m := m) s)
  runLabel := runLabel (m := m)
  runReplayBytes := runReplayBytes (m := m)
  runOutput r := liftM (runOutput (m := m) r)
  writeRunStdin r text := liftM (writeRunStdin (m := m) r text)
  closeRunStdin r := liftM (closeRunStdin (m := m) r)
  waitRun r := liftM (waitRun (m := m) r)
  tryWaitRun r := liftM (tryWaitRun (m := m) r)
  terminateRun r := liftM (terminateRun (m := m) r)
  killRun r := liftM (killRun (m := m) r)
  releaseRun r := liftM (releaseRun (m := m) r)

end Orchestra
