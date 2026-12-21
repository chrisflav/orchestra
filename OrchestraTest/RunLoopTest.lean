import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra

/-!
# The run loops, in a fake world

The code that drives a run, against the fake sandbox, workspace and stores: an agent's launch and
supervision (`Sandbox.runAgent`) that succeeds, hits its usage limit, or is cancelled; a hung
streaming run asked to stop and then killed (`Sandbox.shutdownRun`); a task's attempt loop with a
usage limit; a task end to end from its workspace to its verdict (`TaskRunner.runPrepared`); and
the daemon's per-slot step (`Daemon.runSlot`).
-/

namespace OrchestraTest.RunLoop

private def runFake (x : Fake.M α) (w : Fake.World := {}) : TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def upstream : Repository := { owner := "chrisflav", name := "orchestra" }
private def fork : Repository := { owner := "chrisflav-agents", name := "orchestra" }

private def world (files : List (String × String) := [("README.md", "orchestra\n")]) : Fake.World :=
  let w := Fake.withRemote (Fake.urlOf upstream) files {}
  let first := w.gitCommits[0]!.id
  { w with gitRemotes := w.gitRemotes ++ [{ url := Fake.urlOf fork, branches := [("main", first)] }] }

/-- What a launch writes on the daemon's side, as lines in the log. -/
private def host : Sandbox.AgentHost Fake.M where
  setupMcp _ _ _ _ := pure ("mcp-ctx", #[], #[])
  cleanup ctx := logLine s!"cleanup {ctx}"
  extractSessionId _ := pure none
  say line := logLine s!"say:{line}"
  openLogs _ := pure { raw := fun _ => pure (), event := fun l => logLine s!"event:{l}" }

private def initLine (sid : String) : String :=
  s!"\{\"type\":\"system\",\"subtype\":\"init\",\"session_id\":\"{sid}\",\"model\":\"m\"}"

private def resultLine (text : String) (isError : Bool := false) : String :=
  s!"\{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":{isError},\"result\":\"{text}\"}"

private def launch (tree : System.FilePath) (cancel : Option Std.CancellationToken := none) :
    Sandbox.AgentLaunch :=
  { agentDef := AgentDef.claude, repoPath := tree, prompt := "fix it", serverPort := 4000
    ghToken := "ghs_secret", cancelToken := cancel }

/-- Task `t1`'s checkout, a session on it, and the agent run there. -/
private def runOnce (cancel : Option Std.CancellationToken := none) : Fake.M Sandbox.LaunchResult := do
  let tree ← ensureTaskCheckout fork upstream "t1" none none
  let s ← openSandbox { workdir := tree, label := "t1", taskId := some "t1" }
  Sandbox.runAgent host s (launch tree cancel) (cancelRequested := Fake.cancelRequested)
    (onSessionId := fun sid => logLine s!"session {sid}")

/-! ## An agent's launch -/

@[test]
def runAgent_anAgentThatWorksNamesItsSessionLogsItsEventsAndIsReleased : Test := do
  let agent : Array Fake.AgentStep :=
    #[.say (initLine "s1"), .branch "fix", .write "README.md" "fixed\n", .commit "fix",
      .push "fix", .sayErr "a warning", .say (resultLine "done")]
  let (r, w) ← runFake (runOnce) { world with agentScripts := [agent] }
  let some r := r | return
  TestM.assertEqual r.exitCode 0
  TestM.assertEqual r.sessionId (some "s1")
  TestM.assert (r.resultSubtype == some .success) "the run's result is read"
  TestM.assert (!r.usageLimitHit && !r.wasCancelled) "neither a limit nor a cancel"
  TestM.assert (w.log.contains "session s1") "the session id is announced as it is read"
  TestM.assert (w.log.contains "a warning") "stderr is passed on"
  TestM.assert (w.log.any (·.startsWith "event:")) "events go to the structured log"
  TestM.assert (!w.log.any (mentions · "ghs_secret")) "and the token given to the run is in no line"
  TestM.assert (r.secrets.contains "ghs_secret") "it is among the run's secrets, for validation's output"
  TestM.assertEqual w.runsReleased.size 1 (msg := "the run is released")
  TestM.assert (w.log.back? == some "cleanup mcp-ctx") "and the MCP configuration put back last"
  TestM.assertEqual (w.gitPushes.map (·.branch)) #["fix"]

@[test]
def runAgent_aUsageLimitOnStderrOrInTheResultIsOne : Test := do
  let (r, _) ← runFake runOnce { world with agentScripts := [Fake.AgentStep.usageLimit] }
  TestM.assert ((r.map (·.usageLimitHit)) == some true) "Claude Code at its limit, on stderr"
  -- A subscription run says it in an error result and may exit 0.
  let agent := #[Fake.AgentStep.say (resultLine "You've reached your Opus limit" (isError := true))]
  let (r, _) ← runFake runOnce { world with agentScripts := [agent] }
  TestM.assert ((r.map (·.usageLimitHit)) == some true) "an error result reporting it, exit 0"
  let (r, _) ← runFake runOnce { world with agentScripts := [#[.say (resultLine "done")]] }
  TestM.assert ((r.map (·.usageLimitHit)) == some false) "and a run that finished is not one"

@[test]
def runAgent_aCancelKillsTheRunItWatches : Test := do
  let token ← Std.CancellationToken.new
  let agent : Array Fake.AgentStep := #[.say (initLine "s2"), .cancel, .say "never said"]
  let (r, w) ← runFake (runOnce (some token)) { world with agentScripts := [agent] }
  let some r := r | return
  TestM.assert r.wasCancelled "the run ended cancelled"
  TestM.assertEqual r.exitCode 137 (msg := "killed")
  TestM.assertEqual r.sessionId (some "s2")
  TestM.assert (!w.log.any (mentions · "never said")) "nothing after the cancel happened"
  TestM.assertEqual w.runsReleased.size 1

/-! ## A streaming run asked to stop -/

private def streamRun : Fake.M (MonadSandbox.Run Fake.M) := do
  let tree ← ensureTaskCheckout fork upstream "t1" none none
  let s ← openSandbox { workdir := tree, label := "t1" }
  let some (r, _) ← Sandbox.startStreaming host s AgentDef.claude tree 4000 "" { mcpContext := "" }
    | throwThe IO.Error (IO.userError "no streaming mode")
  return r

@[test]
def shutdownRun_aHungAgentIsKilledAfterItsGraceAndOneThatStopsIsNot : Test := do
  let (r, w) ← runFake (do
      let r ← streamRun
      writeRunStdin r "turn 1"
      let first ← runOutput r
      Sandbox.shutdownRun r
      return first)
    { world with agentScripts := [#[.turn ["working"], .ignoreTerm, .hang]] }
  TestM.assertEqual r (some (some (.stdout, "working"))) (msg := "the turn is answered")
  TestM.assertEqual (w.processes.map (·.signal)) #[some 9] (msg := "SIGTERM ignored, then killed")
  TestM.assertEqual w.slept.size Sandbox.shutdownGracePolls (msg := "after the whole grace")
  let (_, w) ← runFake (do Sandbox.shutdownRun (← streamRun))
    { world with agentScripts := [#[.hang]] }
  TestM.assertEqual (w.processes.map (·.signal)) #[some 15] (msg := "one that stops is not killed")
  TestM.assertEqual w.slept.size 0

/-! ## A task's attempt loop -/

@[test]
def attemptLoop_aUsageLimitEndsTheLoopUnfinishedAndIsRecorded : Test := do
  let loop : Fake.M TaskRunner.LoopOutcome := do
    let tree ← ensureTaskCheckout fork upstream "t1" none none
    let s ← openSandbox { workdir := tree, label := "t1" }
    TaskRunner.attemptLoop 3 0 none "" Fake.cancelRequested
      (fun _ _ _ => Sandbox.runAgent host s (launch tree) (cancelRequested := Fake.cancelRequested))
      (fun _ _ => pure (some (false, "still broken")))
      (fun l => logLine s!"say:{l}")
      (onUsageLimit := fun r => logLine s!"limited {r.exitCode}")
  let (out, w) ← runFake loop
    { world with agentScripts := [#[.say (resultLine "tried")], Fake.AgentStep.usageLimit] }
  let some out := out | return
  TestM.assertEqual out.lastAttempt 1
  TestM.assert (out.status == .unfinished) "unfinished, to be retried after the reset"
  TestM.assert (w.log.contains "limited 1") "the limit is recorded against the source"
  TestM.assert (w.log.contains "say:  Validation failed, retrying (1/2)...") "after one failed validation"

/-! ## A task, from its workspace to its verdict -/

private def appConfig : AppConfig := { appId := 1, privateKeyPath := "" }

/-- The daemon's side of a task, as lines in the log. -/
private def hooks : TaskRunner.TaskHooks Fake.M where
  say line := logLine s!"say:{line}"
  pluginDirs := pure #[]
  mcpBinding := pure ("127.0.0.1", none, none)
  serveMcp _ _ _ _ := do
    logLine "mcp started"
    return (4000, logLine "mcp stopped", pure (some (Lean.Json.str "out")))
  enterReattachable _ := pure ()
  leaveReattachable _ := pure ()
  markStarted := pure ()
  selectAuthSource := pure none
  resolveAuthEnv _ _ _ := pure #[]
  loadSystemPrompt _ := pure none
  loadPrependPrompt _ := pure none
  logFiles _ _ := pure (none, none)
  agentHost _ _ _ := host
  writeValidation attempt passed _ _ := logLine s!"validation {attempt} {passed}"
  cancelRequested := Fake.cancelRequested

private def prepared : TaskRunner.Prepared .unit .string :=
  { appConfig, ioTask := { repo := some { upstream, fork }, prompt := "fix it" }, input := ()
    idx := 0, debug := false, taskId := "t1"
    initialRecord := { id := "t1", createdAt := "2026-07-23T10:00:00Z", repo := some { upstream, fork }
                       prompt := "fix it" }
    auth := { appToken := "ghs_app", fetchToken := "ghs_app" }
    backendName := "fake", persistent := true }

private def runTask : Fake.M ((String × TaskStore.TaskStatus) × Option String × Option Lean.Json) :=
  TaskRunner.runPrepared (n := Fake.M) (fun _ x => x) hooks prepared

@[test]
def runPrepared_aTaskRunsInItsOwnCheckoutAndLeavesNothingBehind : Test := do
  let files := [("README.md", "orchestra\n"), (".orchestra/validation.sh", "check\n")]
  let agent : Array Fake.AgentStep :=
    #[.say (initLine "s1"), .branch "fix", .write "README.md" "fixed\n", .commit "fix",
      .push "fix", .say (resultLine "done")]
  let (r, w) ← runFake runTask { world files with agentScripts := [agent] }
  let some ((id, status), output, _) := r | return
  TestM.assertEqual id "t1"
  TestM.assert (status == .completed) "completed"
  TestM.assertEqual output (some "out") (msg := "with the output the agent submitted")
  -- The workspace, then the session, the server, the agent and validation, then the clean-up.
  TestM.assertEqual (w.workspaceCalls.toList.take 2).length 2
  TestM.assertEqual (w.sandboxes.map (·.closed)) #[true] (msg := "the environment was closed once")
  TestM.assertEqual (w.scriptsRun.map (·.2.1)) #["repos/chrisflav-agents/orchestra-tasks/t1.config/.orchestra/validation.sh"]
  TestM.assert (w.log.contains "validation 0 true") "validation's result is recorded"
  let stops := w.log.filter (· == "mcp stopped")
  TestM.assert (stops.size ≥ 1) "the MCP server was stopped"
  TestM.assert (w.removedDirs.any (mentions · "t1")) "the task's checkout is removed"
  TestM.assertEqual (w.gitPushes.map (·.branch)) #["fix"]
  let saved := w.tasks.filter (·.id == "t1")
  TestM.assert (saved.any (·.status == "completed")) "the record says completed"

@[test]
def runPrepared_aSessionThatCannotOpenTakesTheCheckoutWithIt : Test := do
  let (e, w) := match Fake.run runTask { world with sandboxFailure := some "no room" } with
    | (.ok _, w) => ("no error", w)
    | (.error e, w) => (toString e, w)
  TestM.assert (mentions e "no room") s!"the failure is thrown: {e}"
  TestM.assertEqual w.sandboxes.size 0
  TestM.assert (w.removedDirs.any (mentions · "t1")) "and the checkout made for it is gone"
  TestM.assert (!w.log.contains "mcp started") "no server was started"

/-- What each workspace operation of a `runPrepared` with `auth` was given, for each way the
    workspace is prepared: a per-task checkout, a pooled slot and the cache clone. -/
private def tokensGiven (auth : TaskRunner.TaskGitHubAuth) :
    TestM (List (Array (String × Option String × Option String))) := do
  let modes : List (TaskRunner.Prepared .unit .string) :=
    [{ prepared with auth },
     { prepared with auth, persistent := false, slotOverride := some { slot := 0 } },
     { prepared with auth, persistent := false }]
  return modes.map fun p =>
    (Fake.run (TaskRunner.runPrepared (n := Fake.M) (fun _ x => x) hooks p) world).2.workspaceTokens

@[test]
def runPrepared_theUpstreamGetsThePatOnlyWhenVouchedForAndTheForkNever : Test := do
  let pat := "ghp_thepat"
  let app := "ghs_app"
  let installed (vouched : Bool) (upstreamInstalled : Bool := false) :=
    TaskRunner.TaskGitHubAuth.decide (some fork.owner) true pat (some (7, app))
      (patVouched := vouched) (upstreamOwner := some upstream.owner)
      (upstreamInstalled := upstreamInstalled)
  let cases :=
    [(installed true, true, "a vouched-for upstream the installation cannot see"),
     (installed false, false, "an upstream nobody vouched for"),
     (installed true (upstreamInstalled := true), false, "an upstream whose owner is installed too")]
  for (r, usesPat, what) in cases do
    let .ok auth := r | TestM.fail s!"{what}: refused"
    for calls in ← tokensGiven auth do
      TestM.assert (!calls.isEmpty) s!"{what}: the workspace was prepared"
      for (op, token, forkToken) in calls do
        TestM.assertEqual token (some (if usesPat then pat else app))
          (msg := s!"{what}: {op} fetches the upstream with the {if usesPat then "PAT" else "App"}")
        if op != "prepareCheckout" && op != "prepareScripts" then
          TestM.assertEqual forkToken (some app)
            (msg := s!"{what}: {op} clones the fork with the installation token, never the PAT")
  -- Without an installation there is no other token: a vouched-for read-only task is fetched and
  -- cloned with the PAT, as before, and runs with none.
  let .ok auth := TaskRunner.TaskGitHubAuth.decide (some fork.owner) false pat none
    | TestM.fail "a read-only task was refused"
  for calls in ← tokensGiven auth do
    for (op, token, forkToken) in calls do
      TestM.assertEqual token (some pat) (msg := s!"fallback: {op}")
      if op != "prepareCheckout" && op != "prepareScripts" then
        TestM.assertEqual forkToken (some pat) (msg := s!"fallback: {op}")

/-! ## The daemon's per-slot step -/

private def entry : Queue.QueueEntry :=
  { id := "e1", createdAt := "2026-07-23T10:00:00Z", repo := none, prompt := "work", status := .running }

private def slotHooks (run : Fake.M (String × TaskStore.TaskStatus × Option Lean.Json)) :
    Daemon.SlotHooks Fake.M where
  runTask _ _ := run
  signalConcert key _ := logLine s!"concert {key}"
  takeCancelNote := pure none
  cancelRequested := Fake.cancelRequested
  stopping := pure false
  reattachStarted := pure none
  abandonAdoption := pure true
  withResumeLock act := act
  say line := logLine s!"say:{line}"

private def statusAfter (run : Fake.M (String × TaskStore.TaskStatus × Option Lean.Json))
    (w : Fake.World := {}) : TestM (Option Queue.QueueStatus × Fake.World) := do
  let (r, w) ← runFake (do
    Queue.saveEntry entry
    Daemon.runSlot appConfig true (slotHooks run) entry
    return (← Queue.loadEntry "e1").map (·.status)) w
  return (r.join, w)

@[test]
def runSlot_anEntryEndsAsItsTaskDidOrGoesBackWhenThereIsNoRoom : Test := do
  let (s, _) ← statusAfter (pure ("t1", .completed, none))
  TestM.assert (s == some .done) "a completed task's entry is done"
  let (s, _) ← statusAfter (throwThe IO.Error (Exec.noRoom "the cluster is full"))
  TestM.assert (s == some .pending) "no room puts it back"
  let (s, w) ← statusAfter (throwThe IO.Error (IO.userError "clone failed"))
  TestM.assert (s == some .failed) "anything else fails it"
  TestM.assert (w.log.any (mentions · "clone failed")) "saying why"
  let (s, _) ← statusAfter (throwThe IO.Error (IO.userError "killed")) { cancelled := true }
  TestM.assert (s == some .cancelled) "and after a cancel it is cancelled"

end OrchestraTest.RunLoop
