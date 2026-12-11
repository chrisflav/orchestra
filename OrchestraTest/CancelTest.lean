import OrchestraTest.TestM
import Orchestra

open Orchestra

/-!
# Cancelling a task, in every phase (#68)

A task's cancel token is shared by everything the task runs: each agent attempt, each
`validation.sh`, and the checks the task runner makes between them. It used to be signalled with a
custom "done" reason when the first agent attempt ended, and a `CancellationToken` is signalled
only once — so every cancel after that, during validation or a retry, was dropped.

Pinned here with real processes on this machine and no network or database: the agent is a shell
script started through `Sandbox.launchAgent` (the session swaps the agent's command for it), and
validation is a `validation.sh` run by `RepoConfig.runValidation` on the local backend.
-/

namespace OrchestraTest.Cancel

/-- A fresh directory under `/tmp`, removed afterwards. -/
private def withScratch (label : String) (act : System.FilePath → IO α) : IO α := do
  let root := System.FilePath.mk "/tmp" / s!"orchestra-{label}-{← IO.monoNanosNow}"
  IO.FS.createDirAll root
  try act root
  finally try Utils.removeTree root catch _ => pure ()

/-- A local session whose agent is `script`, whatever the agent definition asked to run. -/
private def sessionRunning (script : String) : Exec.Session :=
  { Exec.Local.session with
    start := fun spec => Exec.Local.start
      { spec with command := "/bin/sh", args := #["-c", script], env := #[] } }

/-- One agent attempt, as the task runner launches it, with `token` as the task's. -/
private def attempt (dir : System.FilePath) (token : Std.CancellationToken) (script : String) :
    IO Sandbox.LaunchResult :=
  Sandbox.launchAgent AgentDef.claude dir "do it" 0 "" (cancelToken := some token)
    (session := sessionRunning script)

/-- `act`, and the milliseconds it took. -/
private def timed (act : IO α) : IO (α × Nat) := do
  let t0 ← IO.monoMsNow
  let a ← act
  return (a, (← IO.monoMsNow) - t0)

/-- Cancel `token` after `ms` milliseconds, in the background, as the daemon's socket does. -/
private def cancelAfter (token : Std.CancellationToken) (ms : UInt32) : IO Unit := do
  discard <| IO.asTask (prio := .dedicated) do
    IO.sleep ms
    token.cancel .cancel

/-- A checkout with a `validation.sh` that runs `body`. -/
private def withValidation (body : String) (act : System.FilePath → IO α) : IO α :=
  withScratch "cancel-validate" fun dir => do
    IO.FS.createDirAll (dir / ".orchestra")
    IO.FS.writeFile (dir / ".orchestra" / "validation.sh") body
    act dir

/-- The first attempt ending normally does not use up the token: a cancel during the second
    attempt still kills it, and the attempt reports that it was cancelled. -/
@[test]
def cancelDuringALaterAgentAttemptKillsIt : Test := do
  let (first, second, ms, reason) ← withScratch "cancel-agent" fun dir => do
    let token ← Std.CancellationToken.new
    let first ← attempt dir token "exit 0"
    cancelAfter token 300
    let (second, ms) ← timed (attempt dir token "sleep 30")
    return (first, second, ms, ← token.getCancellationReason)
  TestM.assert (!first.wasCancelled) "an attempt that ended by itself was not cancelled"
  TestM.assert second.wasCancelled "the attempt running when the cancel came reports it"
  TestM.assert (ms < 10000) s!"and was killed rather than run to the end ({ms} ms)"
  TestM.assert (reason == some .cancel) "the token holds the cancel, not a \"done\" from attempt one"

/-- A cancel during the first attempt kills it, as it always did. -/
@[test]
def cancelDuringTheFirstAgentAttemptKillsIt : Test := do
  let (result, ms) ← withScratch "cancel-agent-first" fun dir => do
    let token ← Std.CancellationToken.new
    cancelAfter token 300
    timed (attempt dir token "sleep 30")
  TestM.assert result.wasCancelled "the attempt reports that it was cancelled"
  TestM.assert (ms < 10000) s!"and was killed rather than run to the end ({ms} ms)"

/-- After an agent attempt, a cancel while `validation.sh` runs kills the script — and what it
    started in the background, which would otherwise keep its output pipes open. -/
@[test]
def cancelDuringValidationKillsTheScript : Test := do
  let ((valid, _), ms, attemptCancelled) ←
    withValidation "sleep 30 &\nsleep 30\necho passed\n" fun dir => do
      let token ← Std.CancellationToken.new
      let first ← attempt dir token "exit 0"
      cancelAfter token 300
      let r ← timed (RepoConfig.runValidation Exec.Local.session dir (some dir)
        (cancel := some token))
      return (r.1, r.2, first.wasCancelled)
  TestM.assert (!attemptCancelled) "the agent attempt before it ended by itself"
  TestM.assert (!valid) "a killed validation does not pass"
  TestM.assert (ms < 10000) s!"the script was killed rather than run to the end ({ms} ms)"

/-- Validation that is not cancelled runs to the end and says what it says. -/
@[test]
def validationWithAnUncancelledTokenRunsToTheEnd : Test := do
  let (valid, out) ← withValidation "echo checked\nexit 0\n" fun dir => do
    let token ← Std.CancellationToken.new
    RepoConfig.runValidation Exec.Local.session dir (some dir) (cancel := some token)
  TestM.assert valid "the script passed"
  TestM.assertEqual out "checked" (msg := "and its output was captured")

/-- Between attempts nothing is running, so there is nothing to kill: the cancel must still be
    there to read when the next step asks, and an attempt started after it is ended at once. -/
@[test]
def cancelBetweenRetriesIsSeenByTheNextAttempt : Test := do
  let (reasonBefore, reasonAfter, next, ms) ←
    withValidation "echo failing\nexit 1\n" fun dir => do
      let token ← Std.CancellationToken.new
      discard <| attempt dir token "exit 0"
      discard <| RepoConfig.runValidation Exec.Local.session dir (some dir) (cancel := some token)
      let reasonBefore ← token.getCancellationReason
      -- The cancel lands after validation failed and before the retry starts.
      token.cancel .cancel
      let (next, ms) ← timed (attempt dir token "sleep 30")
      return (reasonBefore, ← token.getCancellationReason, next, ms)
  TestM.assert reasonBefore.isNone "an attempt and a validation that ended leave the token alone"
  TestM.assert (reasonAfter == some .cancel) "the cancel between them is recorded as one"
  TestM.assert next.wasCancelled "a retry started after the cancel reports it"
  TestM.assert (ms < 10000) s!"and is killed at once ({ms} ms)"

/-- A run that ended retires its watcher without signalling the shared token. -/
@[test]
def retiringAWatcherLeavesTheTokenUnsignalled : Test := do
  let token ← Std.CancellationToken.new
  let killed ← IO.mkRef false
  let retire ← Exec.killOnCancel (some token) (killed.set true)
  retire
  token.cancel .cancel
  IO.sleep 200
  TestM.assert (!(← killed.get)) "a retired watcher does not kill"
  TestM.assert ((← token.getCancellationReason) == some .cancel) "the token was still free to cancel"

end OrchestraTest.Cancel
