import Orchestra.Exec.Backend

/-!
# Processes, as a capability

`MonadProcess m` is the right to start a program on this machine and talk to it: write its
standard input, read what it writes, wait for it and kill it. It is the layer under orchestra's
`git` and `gh` calls (`Repo.runGit`, `Repo.runGh`), and the pattern every other spawn in the code
follows: a program with an argument vector, an environment and a directory, and an exit code to
decide on.

Operations come in two sizes:

- `runProcess`, one program from start to end: its input written, both streams read to the end,
  its exit code, and a timeout after which it is killed. What `runGit` did inline, moved here as
  the `IO` implementation (`runProcessIO`).
- `spawnProcess` and the operations on what it hands back, for a program that is talked to while
  it runs. Its two output streams are read as one sequence of lines (`nextOutput`), in the order
  they arrive. Generic code is single-threaded (`docs/effects.md`, §4.3), so it cannot read two
  streams at once; the `IO` instance drains both on threads of its own as they are written, which
  also means a stream nobody reads can never fill its pipe and stall the program.

The handle a process is known by is the class's own type (`MonadProcess.Proc`): a child process
in `IO`, an index into the fake world's table in `Fake.M`. Generic code only passes it on.

A timeout belongs to `runProcess` alone. A spawned process is waited for by its caller, which
polls `tryWaitProcess` against the clock (`MonadClock.sleepMs`) and kills it when it has had
enough: that is a decision, and generic code is where a fake can watch it being made.
-/

namespace Orchestra

/-- Where a process's standard input comes from. -/
inductive ProcessStdin where
  /-- Orchestra's own, as `IO.Process.spawn` gives by default. -/
  | inherit
  /-- Nothing: the program reads end-of-file at once. -/
  | null
  /-- A pipe the caller writes (`writeStdin`, or `runProcess`'s input) and closes. -/
  | piped
deriving BEq, Repr, Inhabited

/-- One of a process's two output streams. -/
inductive ProcessStream where
  | stdout
  | stderr
deriving BEq, Repr, Inhabited, DecidableEq

/-- A program to start. Both output streams are always read by orchestra. -/
structure ProcessSpec where
  /-- The program, resolved on orchestra's `PATH`. -/
  cmd : String
  args : Array String := #[]
  /-- Changes to orchestra's own environment, applied left to right: `none` removes a variable. -/
  env : Array (String × Option String) := #[]
  /-- Where it starts; orchestra's own working directory when `none`. -/
  cwd : Option System.FilePath := none
  stdin : ProcessStdin := .inherit
  /-- Start it in a session and process group of its own, so that `killProcess` takes whatever it
      started in the background with it (`Exec.Handle.killGroup`). -/
  setsid : Bool := false
deriving BEq, Repr, Inhabited

/-- What a program did, run from start to end (`runProcess`). -/
structure ProcessOutput where
  exitCode : UInt32
  stdout : String
  stderr : String
  /-- It was still running when the timeout came, and was killed. `exitCode` is then whatever the
      kill left, and the caller should not read anything into it. -/
  timedOut : Bool := false
deriving BEq, Repr, Inhabited

/-- Starting programs and talking to them. -/
class MonadProcess (m : Type → Type) where
  /-- What a started process is known by. -/
  Proc : Type
  /-- Start `spec`. Throws when the program cannot be started at all (not found, not executable),
      as `IO.Process.spawn` does; a program that starts and fails says so by its exit code. -/
  spawnProcess : ProcessSpec → m Proc
  /-- The next line the process wrote, on either stream, without its line break; `none` once both
      streams are closed, which is when the process (and whatever inherited them) has exited.
      Blocks until there is one. -/
  nextOutput : Proc → m (Option (ProcessStream × String))
  /-- Write `text` to the process's standard input, as it is (add the line break yourself). Throws
      when it was not started with `.piped` or the input is closed. -/
  writeStdin : Proc → String → m Unit
  /-- Close the process's standard input: the end of input a program reading it waits for. -/
  closeStdin : Proc → m Unit
  /-- Wait for the process to exit, and its exit code. -/
  waitProcess : Proc → m UInt32
  /-- The exit code if the process has exited, without waiting; `none` while it runs. -/
  tryWaitProcess : Proc → m (Option UInt32)
  /-- Ask the process to stop: `SIGTERM`, to the process only. -/
  terminateProcess : Proc → m Unit
  /-- Stop the process now: `SIGKILL`, and to its whole process group when it was started with
      `setsid`. Safe on one that has already exited: no signal reaches its id once it has been
      waited for, since the id may belong to another process by then (only its group is still
      killed, for what it left running). -/
  killProcess : Proc → m Unit
  /-- Run `spec` to the end: `input` written to its standard input when that is `.piped` (and then
      closed), both streams read whole, and its exit code. With `timeoutMs`, a program still
      running that long after its start is asked to stop (`SIGTERM`) and the answer says
      `timedOut`. Throws only when the program cannot be started. -/
  runProcess : ProcessSpec → (input : String) → (timeoutMs : Option Nat) → m ProcessOutput

export MonadProcess (spawnProcess nextOutput writeStdin closeStdin waitProcess tryWaitProcess
  terminateProcess killProcess runProcess)

/-! ## The `IO` instance -/

namespace Process

/-- A process the `IO` instance started: its child's operations, and the lines of its two streams
    as they come. -/
structure ProcessIO where
  /-- `pid <n>`, or what the backend calls a run (`Exec.Handle.id`). -/
  label : String
  /-- The standard input, until it is closed. -/
  stdin : IO.Ref (Option IO.FS.Handle)
  /-- The lines of both streams, closed when both have ended. -/
  lines : Std.CloseableChannel.Sync (ProcessStream × String)
  /-- A read of either stream that failed rather than reaching its end. `nextOutput` throws it once
      the lines read before it are taken, rather than answering a cut-off stream as a finished one. -/
  readFailure : IO.Ref (Option IO.Error)
  wait : IO UInt32
  tryWait : IO (Option UInt32)
  terminate : IO Unit
  kill : IO Unit
  /-- How many bytes at the start of stdout an earlier daemon already read (`Exec.Handle`). -/
  replayBytes : Nat := 0
  /-- Whether the process has the stream at all: a run given orchestra's terminal has none. -/
  hasStdout : Bool := true
  hasStderr : Bool := true
  /-- Called once orchestra is done with the run: retires what watches it (`Exec.killOnCancel`).
      Safe to call more than once. -/
  release : IO Unit := pure ()

/-- `line` without one trailing line break. -/
def chompLine (line : String) : String :=
  if line.endsWith "\n" then String.ofList line.toList.dropLast else line

/-- Read `h` line by line into `out`, on a thread of its own, and close `out` when the last of the
    `open_` readers is done. A read that fails is kept in `failure` (the first one only), for
    `nextOutput` to throw. -/
private def pump (out : Std.CloseableChannel.Sync (ProcessStream × String)) (open_ : IO.Ref Nat)
    (failure : IO.Ref (Option IO.Error)) (stream : ProcessStream) (h : IO.FS.Handle) : IO Unit := do
  discard <| IO.asTask (prio := .dedicated) do
    try
      repeat do
        let line ← h.getLine
        if line.isEmpty then break
        discard <| (out.send (stream, chompLine line)).toBaseIO
    catch e =>
      failure.modify (·.orElse fun _ => some e)
    finally
      if (← open_.modifyGet fun n => (n - 1, n - 1)) == 0 then
        discard <| out.close.toBaseIO

/-- Start draining `stdout` and `stderr`, whichever are there, into a new channel, and the cell a
    failed read is kept in. -/
def pumpStreams (stdout stderr : Option IO.FS.Handle) :
    IO (Std.CloseableChannel.Sync (ProcessStream × String) × IO.Ref (Option IO.Error)) := do
  let out ← Std.CloseableChannel.Sync.new
  let failure ← IO.mkRef none
  let streams := stdout.toArray.map (ProcessStream.stdout, ·) ++
    stderr.toArray.map (ProcessStream.stderr, ·)
  let open_ ← IO.mkRef streams.size
  if streams.isEmpty then discard <| out.close.toBaseIO
  for (s, h) in streams do pump out open_ failure s h
  return (out, failure)

/-- `nextOutput` in `IO`: the next line, and once there are none, the read that failed if one
    did. -/
def nextOutputIO (p : ProcessIO) : IO (Option (ProcessStream × String)) := do
  match ← p.lines.recv with
  | some l => return some l
  | none =>
    if let some e ← p.readFailure.get then throw e
    return none

/-- A `ProcessIO` over a run an execution backend started (`Exec.Session.start`). -/
def ofHandle (h : Exec.Handle) (release : IO Unit := pure ()) : IO ProcessIO := do
  let (lines, readFailure) ← pumpStreams h.stdout h.stderr
  return {
    label := h.id, stdin := ← IO.mkRef h.stdin, lines, readFailure
    wait := h.wait, tryWait := h.tryWait, terminate := h.terminate, kill := h.kill
    replayBytes := h.replayBytes, release
    hasStdout := h.stdout.isSome, hasStderr := h.stderr.isSome }

/-- Wait for `step` to answer, asking again at growing intervals (10 ms, doubling up to 100 ms). -/
private partial def pollUntil (step : IO (Option UInt32)) (delayMs : UInt32 := 10) : IO UInt32 := do
  if let some c ← step then return c
  IO.sleep delayMs
  pollUntil step (min (delayMs * 2) 100)

/-- The wait, the try-wait, the terminate and the kill of child `pid`, such that no signal is sent
    to `pid` once the child has been reaped. A reaped pid is free, and the kernel may give it to an
    unrelated process: a `kill` sent then would hit that one. So the child is only ever reaped under
    a lock (`tryWait`, polled by `wait`), which a signal is sent under while the child is not
    reaped yet. A child started with `setsid` (`group`) has its process group killed after it was
    reaped too: what it left running keeps the group's id in use, so the id still names them. Only
    a group that has emptied and whose id an unrelated process has taken for a group of its own
    could be hit; a pidfd would be needed to rule that out. -/
private def guardedChild (pid : UInt32) (group : Bool) (tryWait : IO (Option UInt32))
    (terminate : IO Unit) : IO (IO UInt32 × IO (Option UInt32) × IO Unit × IO Unit) := do
  let reaped ← Std.Mutex.new (none : Option UInt32)
  let step : IO (Option UInt32) := reaped.atomically do
    if let some c ← get then return some c
    let r ← tryWait
    if r.isSome then set r
    return r
  let signal (act : IO Unit) (afterReap : IO Unit) : IO Unit := do
    let wasReaped ← reaped.atomically do
      if (← get).isSome then return true
      act
      return false
    if wasReaped then afterReap
  return (pollUntil step, step, signal terminate (pure ()),
    signal (Exec.Handle.killChild pid group) (if group then Exec.Handle.killGroup pid else pure ()))

/-- `spec` as `IO.Process.spawn` takes it, both output streams piped. -/
abbrev spawnArgs (spec : ProcessSpec) (stdin : IO.Process.Stdio) : IO.Process.SpawnArgs :=
  { cmd := spec.cmd, args := spec.args, env := spec.env, cwd := spec.cwd, setsid := spec.setsid
    stdin, stdout := .piped, stderr := .piped }

/-- `spawnProcess` in `IO`. -/
def spawnIO (spec : ProcessSpec) : IO ProcessIO := do
  let make {cfg : IO.Process.StdioConfig} (child : IO.Process.Child cfg)
      (stdout stderr : IO.FS.Handle) (stdin : Option IO.FS.Handle) : IO ProcessIO := do
    let (wait, tryWait, terminate, kill) ← guardedChild child.pid spec.setsid child.tryWait
      (try child.kill catch _ => pure ())
    let (lines, readFailure) ← pumpStreams (some stdout) (some stderr)
    return {
      label := s!"pid {child.pid}", stdin := ← IO.mkRef stdin, lines, readFailure
      wait, tryWait, terminate, kill }
  match spec.stdin with
  | .piped =>
    let child ← IO.Process.spawn (spawnArgs spec .piped)
    let (stdin, child) ← child.takeStdin
    make child child.stdout child.stderr (some stdin)
  | .null =>
    let child ← IO.Process.spawn (spawnArgs spec .null)
    make child child.stdout child.stderr none
  | .inherit =>
    let child ← IO.Process.spawn (spawnArgs spec .inherit)
    make child child.stdout child.stderr none

/-- `writeStdin` in `IO`. -/
def writeStdinIO (p : ProcessIO) (text : String) : IO Unit := do
  let some h ← p.stdin.get
    | throw (IO.userError s!"{p.label}: its standard input is not open")
  h.putStr text
  h.flush

/-- `runProcess` in `IO`, once the process is started: `feed` writing its input, its two streams
    read to the end, with a timeout that asks it to stop. What `Repo.runGit` did inline. -/
private def collect (stdout stderr : IO.FS.Handle) (kill : IO Unit)
    (wait : IO UInt32) (timeoutMs : Option Nat) (feed : IO Unit := pure ()) : IO ProcessOutput := do
  -- `exited` is set, under its lock, before the child is reaped, and the kill happens under the
  -- same lock only while it is unset: so the pid killed is still this process's, never a recycled
  -- one.
  let exited ← Std.Mutex.new false
  let timedOut ← IO.mkRef false
  if let some ms := timeoutMs then
    discard <| IO.asTask (prio := .dedicated) do
      let mut waited := 0
      while waited < ms do
        if ← exited.atomically get then return
        IO.sleep 50
        waited := waited + 50
      exited.atomically do
        unless ← get do
          timedOut.set true
          kill
  -- The input is written on a thread of its own, once the timeout runs: a program that never reads
  -- it would otherwise block the write, and with it everything after, past any timeout; and one
  -- that writes a pipe's worth before it reads needs its output drained meanwhile.
  let feedTask ← IO.asTask (prio := .dedicated) feed
  -- stderr is drained on its own task while stdout is read here. Reading one to the end before
  -- the other deadlocks as soon as the program writes more than a pipe buffer to the second: a
  -- fetch that reports every branch of a busy repository blocks on stderr while this waits on
  -- stdout.
  let stderrTask ← IO.asTask (prio := .dedicated) stderr.readToEnd
  let out ← stdout.readToEnd
  let err ← match ← IO.wait stderrTask with
    | .ok s => pure s
    | .error e => throw e
  exited.atomically (set true)
  let exitCode ← wait
  -- A write that failed is the caller's to hear, as it was when the input was written first;
  -- unless the program was killed for its time, which is what broke the pipe.
  if let .error e ← IO.wait feedTask then
    unless ← timedOut.get do throw e
  return { exitCode, stdout := out, stderr := err, timedOut := ← timedOut.get }

/-- `runProcess` in `IO`. A program started with `setsid` is killed with its process group when
    its time is up, so that a pipeline run through `sh -c` goes whole: killing the shell alone
    leaves the commands in it running and holding the pipes `collect` reads to their end. -/
def runProcessIO (spec : ProcessSpec) (input : String) (timeoutMs : Option Nat) :
    IO ProcessOutput := do
  let kill {cfg : IO.Process.StdioConfig} (child : IO.Process.Child cfg) : IO Unit :=
    if spec.setsid then Exec.Handle.killChild child.pid true else try child.kill catch _ => pure ()
  match spec.stdin with
  | .piped =>
    let child ← IO.Process.spawn (spawnArgs spec .piped)
    let (stdin, child) ← child.takeStdin
    -- `stdin` is dropped when the write is done, which is the end of input the program waits for.
    collect child.stdout child.stderr (kill child)
      child.wait timeoutMs (feed := do stdin.putStr input; stdin.flush)
  | .null =>
    let child ← IO.Process.spawn (spawnArgs spec .null)
    collect child.stdout child.stderr (kill child) child.wait timeoutMs
  | .inherit =>
    let child ← IO.Process.spawn (spawnArgs spec .inherit)
    collect child.stdout child.stderr (kill child) child.wait timeoutMs

end Process

instance : MonadProcess IO where
  Proc := Process.ProcessIO
  spawnProcess := Process.spawnIO
  nextOutput := Process.nextOutputIO
  writeStdin := Process.writeStdinIO
  closeStdin p := p.stdin.set none
  waitProcess p := p.wait
  tryWaitProcess p := p.tryWait
  terminateProcess p := p.terminate
  killProcess p := p.kill
  runProcess := Process.runProcessIO

instance (priority := low) (m n) [MonadLift m n] [MonadProcess m] : MonadProcess n where
  Proc := MonadProcess.Proc m
  spawnProcess spec := liftM (spawnProcess spec : m _)
  nextOutput p := liftM (nextOutput (m := m) p)
  writeStdin p text := liftM (writeStdin (m := m) p text)
  closeStdin p := liftM (closeStdin (m := m) p)
  waitProcess p := liftM (waitProcess (m := m) p)
  tryWaitProcess p := liftM (tryWaitProcess (m := m) p)
  terminateProcess p := liftM (terminateProcess (m := m) p)
  killProcess p := liftM (killProcess (m := m) p)
  runProcess spec input timeoutMs := liftM (runProcess spec input timeoutMs : m _)

end Orchestra
