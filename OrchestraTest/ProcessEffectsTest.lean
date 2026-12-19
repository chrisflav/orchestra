import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra

/-!
# Processes, against scripts and for real

`MonadProcess`'s contract in the fake world: what was started, with which arguments and
environment, the two streams read as one sequence of lines, standard input and its replies, a
process that never exits, and `runProcess`'s timeout. Then the same operations in `IO`, on `sh`,
`cat` and `sleep`, which every machine the tests run on has: the class's `IO` instance is what
`Repo.runGit` runs through.
-/

namespace OrchestraTest.ProcessEffects

private def runFake (x : Fake.M α) (w : Fake.World := {}) : TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

private def errorOf (x : Fake.M α) (w : Fake.World := {}) : String × Fake.World :=
  match Fake.run x w with
  | (.ok _, w') => ("no error", w')
  | (.error e, w') => (toString e, w')

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

/-- Every line `p` writes, until both its streams close. -/
def drain [Monad m] [MonadProcess m] (p : MonadProcess.Proc m) :
    m (Array (ProcessStream × String)) := do
  let mut out := #[]
  for _ in [0:10000] do
    match ← nextOutput p with
    | some l => out := out.push l
    | none => break
  return out

/-- Wait for `p` for up to `limitMs`, looking every `stepMs`; past that, kill it. Its exit code,
    and whether it had to be killed. The pattern a caller with a deadline follows: the deadline is
    a decision, so it is made here, where a fake clock can watch it. -/
def waitOrKill [Monad m] [MonadProcess m] [MonadClock m] (p : MonadProcess.Proc m)
    (limitMs stepMs : Nat) : m (UInt32 × Bool) := do
  let mut waited := 0
  while waited < limitMs do
    if let some code ← tryWaitProcess p then return (code, false)
    sleepMs stepMs
    waited := waited + stepMs
  killProcess p
  return (← waitProcess p, true)

private def chatty : Fake.ScriptedProcess :=
  { output := #[(.stdout, "one"), (.stderr, "warning: two"), (.stdout, "three")], exitCode := 3 }

/-! ## In the fake world -/

@[test]
def spawn_recordsWhatWasStartedAndReadsBothStreamsInOrder : Test := do
  let (r, w) ← runFake (do
      let p ← spawnProcess { cmd := "git", args := #["fetch", "origin"], env := #[("GH_TOKEN", some "t")],
                             cwd := some "repos/x" }
      let lines ← drain p
      return (lines, ← waitProcess p))
    { processRules := [.command "git" chatty (args := #["fetch"])] }
  TestM.assertEqual r (some (#[(.stdout, "one"), (.stderr, "warning: two"), (.stdout, "three")], 3))
  TestM.assertEqual (w.processes.map (·.spec.args)) #[#["fetch", "origin"]]
  TestM.assertEqual (w.processes.map (·.spec.env)) #[#[("GH_TOKEN", some "t")]]
  TestM.assertEqual (w.processes.map (·.spec.cwd.map toString)) #[some "repos/x"]

@[test]
def spawn_ofAProgramNobodyScriptedThrowsAndAOnceRuleIsUsedUp : Test := do
  let (e, w) := errorOf (spawnProcess (m := Fake.M) { cmd := "kubectl" })
  TestM.assert (mentions e "no process scripted for kubectl") e
  TestM.assertEqual w.processes.size 0 (msg := "nothing started")
  let rules := [.command "gh" { exitCode := 1 } (once := true), .command "gh" { exitCode := 0 }]
  let (codes, _) ← runFake (do
      let a ← runProcess { cmd := "gh" } "" none
      let b ← runProcess { cmd := "gh" } "" none
      return (a.exitCode, b.exitCode))
    { processRules := rules }
  TestM.assertEqual codes (some (1, 0))

@[test]
def writeStdin_getsTheScriptedRepliesAndAClosedInputRefusesMore : Test := do
  let echo : Fake.ScriptedProcess := { hangs := true, replies := fun t => #[(.stdout, s!"got {t.trimAscii}")] }
  let (r, w) ← runFake (do
      let p ← spawnProcess { cmd := "claude", stdin := .piped }
      writeStdin p "hello\n"
      let first ← nextOutput p
      closeStdin p
      let refused ← try writeStdin p "more\n"; pure false catch _ : IO.Error => pure true
      terminateProcess p
      return (first, refused, ← waitProcess p))
    { processRules := [.command "claude" echo] }
  TestM.assertEqual r (some (some (.stdout, "got hello"), true, 143))
  TestM.assertEqual (w.processes.map (·.stdinWritten)) #[#["hello\n"]]
  let (e, _) := errorOf (do
      let p ← spawnProcess (m := Fake.M) { cmd := "claude", stdin := .null }
      writeStdin p "x")
    { processRules := [.command "claude" echo] }
  TestM.assert (mentions e "standard input is not open") e

@[test]
def aProcessThatHangsIsKilledByTheCallersDeadlineOnTheFakeClock : Test := do
  let (r, w) ← runFake (do
      let p ← spawnProcess { cmd := "sleep", setsid := true }
      let said ← nextOutput p
      let blocked ← try discard <| nextOutput p; pure false catch _ : IO.Error => pure true
      return (said, blocked, ← waitOrKill p 3000 1000))
    { processRules := [.command "sleep" { output := #[(.stdout, "started")], hangs := true }] }
  TestM.assertEqual r (some (some (.stdout, "started"), true, 137, true))
  TestM.assertEqual w.slept #[1000, 1000, 1000]
  TestM.assertEqual w.epoch 3
  TestM.assertEqual (w.processes.map (·.signal)) #[some 9]
  -- One that ends in time is not killed.
  let (r, w) ← runFake (do waitOrKill (← spawnProcess { cmd := "true" }) 3000 1000)
    { processRules := [.command "true" {}] }
  TestM.assertEqual r (some (0, false))
  TestM.assertEqual w.slept #[]

@[test]
def runProcess_collectsBothStreamsAndTimesOutAHangingOne : Test := do
  let (r, _) ← runFake (runProcess { cmd := "git" } "" none)
    { processRules := [.command "git" chatty] }
  TestM.assertEqual (r.map fun o => (o.exitCode, o.stdout, o.stderr, o.timedOut))
    (some (3, "one\nthree\n", "warning: two\n", false))
  let (r, w) ← runFake (runProcess { cmd := "git" } "" (some 30000))
    { processRules := [.command "git" { hangs := true }] }
  TestM.assertEqual (r.map (·.timedOut)) (some true)
  TestM.assertEqual w.epoch 30 (msg := "the timeout passed on the clock")
  TestM.assertEqual (w.processes.map (·.signal)) #[some 15]
  let (e, _) := errorOf (runProcess (m := Fake.M) { cmd := "git" } "" none)
    { processRules := [.command "git" { hangs := true }] }
  TestM.assert (mentions e "hangs and has no timeout") e

/-! ## In `IO` -/

@[test]
def io_runProcess_readsBothStreamsAndTheExitCode : Test := do
  let out ← runProcess (m := IO)
    { cmd := "sh", args := #["-c", "echo out; echo err >&2; exit 3"] } "" none
  TestM.assertEqual (out.exitCode, out.stdout, out.stderr, out.timedOut) (3, "out\n", "err\n", false)
  let out ← runProcess (m := IO) { cmd := "cat", stdin := .piped } "piped in" none
  TestM.assertEqual out.stdout "piped in"
  let out ← runProcess (m := IO) { cmd := "true", stdin := .null } "" none
  TestM.assertEqual out.exitCode 0

@[test]
def io_runProcess_killsWhatOutlivesItsTimeout : Test := do
  let start ← IO.monoMsNow
  let out ← runProcess (m := IO) { cmd := "sleep", args := #["30"], stdin := .null } "" (some 200)
  TestM.assert out.timedOut "timed out"
  TestM.assert ((← IO.monoMsNow) - start < 20000) "and did not wait for the 30 s"

@[test]
def io_spawn_readsBothStreamsAndWritesStdin : Test := do
  let p ← spawnProcess (m := IO)
    { cmd := "sh", args := #["-c", "echo a; echo b >&2; echo c"], stdin := .null }
  let lines ← drain (m := IO) p
  TestM.assertEqual (← waitProcess (m := IO) p) 0
  TestM.assertEqual (lines.filter (·.1 == .stdout)) #[(.stdout, "a"), (.stdout, "c")]
  TestM.assertEqual (lines.filter (·.1 == .stderr)) #[(.stderr, "b")]
  let p ← spawnProcess (m := IO) { cmd := "cat", stdin := .piped }
  writeStdin (m := IO) p "turn one\n"
  TestM.assertEqual (← nextOutput (m := IO) p) (some (.stdout, "turn one"))
  closeStdin (m := IO) p
  TestM.assertEqual (← nextOutput (m := IO) p) none (msg := "closing the input ends cat")
  TestM.assertEqual (← waitProcess (m := IO) p) 0

@[test]
def io_waitOrKill_killsAProcessGroupPastTheDeadline : Test := do
  let p ← spawnProcess (m := IO)
    { cmd := "sh", args := #["-c", "sleep 30 & sleep 30"], stdin := .null, setsid := true }
  let start ← IO.monoMsNow
  let (code, killed) ← waitOrKill (m := IO) p 300 100
  TestM.assert killed "killed"
  TestM.assert (code != 0) s!"a killed process does not exit 0 ({code})"
  -- The background `sleep` went with its group, so nothing holds the pipes open.
  TestM.assertEqual (← drain (m := IO) p) #[]
  TestM.assert ((← IO.monoMsNow) - start < 20000) "and nobody waited for the 30 s"

end OrchestraTest.ProcessEffects
