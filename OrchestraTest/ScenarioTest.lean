import OrchestraTest.TestM
import OrchestraTest.Scenario
import Orchestra

open Lean (Json)
open Orchestra
open OrchestraTest.Scenario

/-!
# The daemon end to end, in the fake world

Scenarios written in `OrchestraTest.Scenario`'s language: work submitted, claimed, prepared and run
by a scripted agent that edits, commits, pushes and opens a pull request through the task's MCP
server; CI holding the merge back and then letting it through; the resident that queued it told;
the dashboard's view of it. And what goes wrong: a usage limit on one source with the retry on the
next, a cancel mid-run, the daemon dying mid-run and resuming after its restart, a pull request the
task may not open, a repository the App cannot push to, untrusted senders in a resident's inbox, a
hung agent, a validation that fails once.
-/

namespace OrchestraTest.ScenarioTest

private def has (hay needle : String) : Bool := mentions hay needle

/-- A task that fixes the README on branch `fix` and opens a pull request for it. -/
private def fixer (sid : String := "s1") : Array Fake.AgentStep :=
  #[.say (initLine sid), .branch "fix", .write "README.md" "fixed\n", .commit "fix the readme",
    .push "fix",
    .tool "create_pr" (Json.mkObj [("title", "Fix the README"), ("body", "It was wrong."),
      ("head", "fix"), ("base", "main")]),
    .say (resultLine "Opened https://github.com/chrisflav/orchestra/pull/1")]

/-- A task that merges pull request 1. -/
private def merger : Array Fake.AgentStep :=
  #[.tool "merge_pr" (Json.mkObj [("pr_number", (1 : Nat))]), .say (resultLine "asked to merge")]

private def view (status : String) : String :=
  s!"\{\"state\":\"OPEN\",\"mergeable\":\"MERGEABLE\",\"mergeStateStatus\":\"{status}\"}"

private def ada : ApiClient.ApiClient :=
  { name := "ada-client", token := "", defaults := {}, policy := {}, resident := some "ada" }

/-- The answer the agent's `n`-th tool call got, as text. -/
private def answer (w : Fake.World) (n : Nat) : String :=
  (w.mcpCalls[n]?.map (·.2.2.compress)).getD "no such call"

@[test]
def aTaskFromItsSubmissionToItsMergeAndTheResidentThatQueuedIt : Test := do
  let w := { gitHub [("README.md", "orchestra\n"), (".orchestra/validation.sh", "check\n")] with
    agentScripts := [fixer, merger, merger] }
  let (r, w) ← runOk (do
      submit { entry "q-1" "Fix the README" ["create_pr"] with apiClient := some "ada-client" }
      let first ← runUntilIdle
      -- CI is still running: the merge is refused, with why.
      world fun w => { w with prViews := [(1, view "BLOCKED")] }
      submit (entry "q-2" "Merge it" ["merge_pr"])
      discard runUntilIdle
      -- CI passed.
      world fun w => { w with prViews := [(1, view "CLEAN")] }
      submit (entry "q-3" "Merge it" ["merge_pr"])
      discard runUntilIdle
      let told ← notifyResidents [ada]
      let detail ← dashboard "queue/q-1"
      let log ← dashboard "queue/q-1/log"
      let inbox ← fake (Resident.ready "ada")
      return (first, told, detail, log, inbox)) w
  let some (first, told, detail, log, inbox) := r | return
  TestM.assertEqual first 1 (msg := "one entry, one step")
  TestM.assertEqual (statuses w) [("q-1", "done"), ("q-2", "done"), ("q-3", "done")]
  -- The agent's branch is on the fork, and the pull request on the upstream from it.
  TestM.assertEqual (w.gitPushes.map (·.branch)) #["fix"]
  TestM.assert (w.gitPushes.all (·.url == Fake.urlOf fork)) "pushed to the fork"
  TestM.assertEqual (w.prsOpened.map fun pr => (toString pr.repo, pr.head, pr.base, pr.title))
    #[(toString upstream, "chrisflav-agents:fix", "main", "Fix the README")]
  -- The merge: refused while CI ran, made once it passed.
  TestM.assert (has (answer w 1) "required check") s!"refused while CI runs: {answer w 1}"
  TestM.assertEqual (w.merges.map (·.number)) #[1]
  -- The task record of q-1, its session and the PR the entry's log shows.
  let some e := entryIn w "q-1" | TestM.fail "q-1 is gone"
  let some tid := e.taskId | TestM.fail "q-1 never became a task"
  let some t := taskIn w tid | TestM.fail "no record for q-1's task"
  TestM.assertEqual (Store.enumColumn t.status) "completed"
  TestM.assertEqual t.sessionId (some "s1")
  -- Validation ran on the default branch's copy of the script, and passed.
  TestM.assert (w.log.any (has · s!"validation {tid} 0 true"))
    s!"validation ran and passed: {w.log.filter (has · "validation ")}"
  -- The resident that queued it through its client is told, untrusted; the others asked nobody.
  TestM.assertEqual told.size 1
  TestM.assert (told.all (has · "q-1")) s!"about q-1: {told}"
  TestM.assertEqual (inbox.map (·.trusted)) #[false]
  TestM.assert (inbox.all fun i => has (Resident.renderItem i) "[not from a trusted source]")
    "and its turn says so"
  -- The dashboard's view of it.
  let some detail := detail | TestM.fail "the dashboard has no q-1"
  TestM.assert (has detail.compress "\"done\"") s!"the entry is done: {detail.compress.take 300}"
  TestM.assert (has detail.compress tid) "and names its task"
  let some log := log | TestM.fail "no log for q-1"
  TestM.assert (has log.compress "pull/1") s!"the log shows the PR: {log.compress.take 300}"

@[test]
def aUsageLimitOnOneSourceSendsTheRetryToTheNext : Test := do
  let cfg : AppConfig := {
    appId := 1, privateKeyPath := "",
    agentAuthConfigs := #[{
      name := "claude", defaultAuthSources := ["a", "b"],
      authSources := #[{ label := "a", kind := .oauthToken "tok-a" },
                       { label := "b", kind := .oauthToken "tok-b" }] }] }
  let w := { gitHub with
    agentScripts := [#[.say (initLine "s1")] ++ Fake.AgentStep.usageLimit (toString (t0 + 3600)),
                     #[.say (initLine "s2"), .say (resultLine "done")]] }
  let (r, w) ← runOk (do
      submit (entry "q-1")
      discard runUntilIdle
      let blocks label := return (← Usage.loadState "claude" label).blocks.map (·.untilEpoch)
      let blocked ← fake (return (← blocks "a", ← blocks "b"))
      retry "q-1" "q-2"
      discard runUntilIdle
      return blocked) w { config := cfg }
  let some (blockedA, blockedB) := r | return
  TestM.assertEqual (statuses w) [("q-1", "unfinished"), ("q-2", "done")]
  TestM.assertEqual ((entryIn w "q-1").bind (·.resolvedAuthSource)) (some "a")
  TestM.assertEqual ((entryIn w "q-2").bind (·.resolvedAuthSource)) (some "b")
    (msg := "a is at its limit, so the retry runs on b")
  TestM.assert (said w |>.any (has · "Task unfinished")) "the daemon says why q-1 stopped"
  TestM.assertEqual blockedA #[some (t0 + 3600)] (msg := "the limit is recorded against a")
  TestM.assertEqual blockedB #[] (msg := "and not against b")
  -- The retry continues q-1's conversation.
  TestM.assert (w.runsStarted.size == 2 && (w.runsStarted[1]!.2.2.contains "s1"))
    s!"resumed: {w.runsStarted.map (·.2.2)}"

@[test]
def aCancelMidRunEndsTheEntryCancelledAndKillsTheAgent : Test := do
  let w := { gitHub with
    agentScripts := [#[.say (initLine "s1"), .branch "fix", .cancel, .push "fix", .say "never"]] }
  let (_, w) ← runOk (do submit (entry "q-1"); discard runUntilIdle) w
  TestM.assertEqual (statuses w) [("q-1", "cancelled")]
  TestM.assertEqual (w.processes.map (·.signal)) #[some 9] (msg := "the agent was killed")
  TestM.assertEqual w.gitPushes.size 0 (msg := "nothing after the cancel happened")
  TestM.assert (w.sandboxes.all (·.closed)) "its environment is closed"
  TestM.assert (!w.log.any (has · "never")) "and it said nothing more"

@[test]
def aDaemonThatDiesMidRunResumesTheTaskAfterItsRestart : Test := do
  let w := { gitHub with
    agentScripts := [#[.say (initLine "s1"), .branch "fix", .write "README.md" "half\n",
                       .daemonDies],
                     #[.say (initLine "s1"), .say (resultLine "picked up and done")]] }
  let (r, w) ← runOk (do
      submit (entry "q-1")
      let ran ← runUntilIdle
      let dead := (← get).dead
      let afterDeath := statusOf (← fake get) "q-1"
      restart
      let resumed ← runUntilIdle
      return (ran, dead, afterDeath, resumed)) w { slotsHoldTrees := false }
  let some (ran, dead, afterDeath, resumed) := r | return
  TestM.assertEqual ran 1
  TestM.assert dead "the daemon died"
  TestM.assertEqual afterDeath "running" (msg := "its entry was left running")
  TestM.assertEqual resumed 1 (msg := "the continuation ran")
  let st := statuses w
  TestM.assertEqual (st.lookup "q-1") (some "unfinished") (msg := "interrupted by the restart")
  TestM.assert (st.any fun (id, s) => id != "q-1" && s == "done") s!"and resumed: {st}"
  TestM.assert (said w |>.any (has · "continuation")) "the start says it queued it"
  TestM.assert (w.runsStarted.size == 2 && w.runsStarted[1]!.2.2.contains "s1")
    s!"in the conversation the agent had started: {w.runsStarted.map (·.2.2)}"

@[test]
def aPullRequestTheTaskMayNotOpenIsRefused : Test := do
  -- Not among its tools.
  let w := { gitHub with agentScripts := [fixer] }
  let (_, w) ← runOk (do submit (entry "q-1" "fix" []); discard runUntilIdle) w
  TestM.assert (has (answer w 0) "not enabled") s!"refused: {answer w 0}"
  TestM.assertEqual w.prsOpened.size 0
  TestM.assertEqual (statuses w) [("q-1", "done")] (msg := "the task itself is not failed for it")
  -- Behind kleis: GitHub is the proxy's, and the task's server serves none of it, whatever its
  -- tools say.
  let ok (body : String) : Fake.ProbeAnswer := .respond 200 #[] body
  let kleis : KleisConfig :=
    { url := "https://kleis.test", issuerToken := "issuer", ttl := "2h", grants := ["orchestra-github"] }
  let w := { gitHub with
    agentScripts := [fixer]
    kleisAnswers := [ok "{\"token\": \"tk\", \"revocation_id\": \"r1\", \"expires\": 99}",
                     ok "{\"proxy\": {\"ca_pem\": \"CA\"}}", ok "{}"] }
  let (_, w) ← runOk (do
      submit { entry "q-1" "fix" ["create_pr"] with kleisSpec := some "worker" }
      discard runUntilIdle) w { config := { appId := 1, privateKeyPath := "", kleis := some kleis } }
  TestM.assert (has (answer w 0) "through a proxy") s!"refused behind kleis: {answer w 0}"
  TestM.assertEqual w.prsOpened.size 0
  TestM.assert (w.kleisCalls.size ≥ 2) "the task's token came from kleis"
  TestM.assert (w.kleisCalls.any fun
      | .post "/.kleis/v1/revoke" _ => true
      | _ => false) "and is revoked when the task ends"

@[test]
def aRepositoryTheAppCannotPushToIsForkedAndTheTaskPushesThere : Test := do
  let widget : Repository := { owner := "acme", name := "widget" }
  let widgetFork : Repository := { owner := "chrisflav-agents", name := "widget" }
  let w0 := Fake.withRemote (Fake.urlOf widget) [("README.md", "widget\n")] { epoch := t0 }
  let first := w0.gitCommits[0]!.id
  let w := { w0 with
    pushAccess := [(widget, some false)]
    installations := [(widgetFork.owner, 7)]
    agentScripts := [#[.branch "fix", .write "README.md" "fixed\n", .commit "fix", .push "fix",
                       .say (resultLine "done")]] }
  let cfg : AppConfig := { appId := 1, privateKeyPath := "", defaultOrganization := some "chrisflav-agents" }
  let spawn : ResolvedSpawn :=
    { prompt := "fix the widget", backend := none, model := none, tools := [], repo := some widget
      budget := none, priority := 0, readOnly := false, maxTasks := 3 }
  let (r, w) ← runOk (do
      let queued ← fake (TaskRunner.enqueueTaskWith cfg spawn "t-parent")
      -- GitHub makes the fork.
      world fun w => { w with
        gitRemotes := w.gitRemotes ++ [{ url := Fake.urlOf widgetFork, branches := [("main", first)] }] }
      discard runUntilIdle
      return queued) w { config := cfg }
  let some (.ok (id, _)) := r | TestM.fail s!"nothing was queued"
  TestM.assertEqual (w.forksMade.map fun (r, o) => (toString r, o)) #[("acme/widget", "chrisflav-agents")]
  TestM.assertEqual ((entryIn w id).bind (·.repo) |>.map (toString ·.fork)) (some "chrisflav-agents/widget")
  TestM.assertEqual (statusOf w id) "done"
  TestM.assertEqual (w.gitPushes.map (·.url)) #[Fake.urlOf widgetFork] (msg := "pushed to the fork")
  TestM.assertEqual (w.knownForks.map fun (a, b) => (toString a, toString b))
    #[("acme/widget", "chrisflav-agents/widget")] (msg := "and the fork is remembered")

@[test]
def aResidentsInboxTrustsOnlyItsAllowedSenders : Test := do
  let feed : Resident.ZulipFeed := { site := "zulip.example.org", allowSenders := ["id:8"]
                                     notifySenders := ["id:24"] }
  let bot : Resident.Bot := { id := 21, fullName := "Castor" }
  let dm (id : Nat) (sender : Nat) : Resident.ZulipMessage :=
    { id, type := "private", sender := { id := sender, email := s!"u{sender}@z", name := "x" }
      content := "please deploy", timestamp := 1791672496
      recipients := [(sender, s!"u{sender}@z", "x"), (21, "castor@z", "Castor")] }
  let deliver (m : Resident.ZulipMessage) : M Bool :=
    fake <| Resident.Zulip.deliverWith say "zulip-ada" "ada" feed bot [] {} m
  let (r, w) ← runOk (do
      let a ← deliver (dm 1 8)
      let b ← deliver (dm 2 24)
      let c ← deliver (dm 3 4)
      -- A task ada queued ends, and she is told of it as well.
      world fun w => { w with agentScripts := [#[.say (resultLine "done")]] }
      submit { entry "q-1" with apiClient := some "ada-client" }
      discard runUntilIdle
      discard (notifyResidents [ada])
      return ((a, b, c), ← fake (Resident.ready "ada"))) gitHub
  let some (delivered, items) := r | return
  TestM.assertEqual delivered (true, true, false) (msg := "a stranger does not wake her")
  TestM.assertEqual (items.map fun i => (i.source.startsWith "zulip:", i.trusted)).toList
    [(true, true), (true, false), (false, false)]
    (msg := "the notify sender's message and orchestra's notice are not trusted")
  TestM.assert (said w |>.any (has · "zulip-ada")) "each delivery is said"

@[test]
def aHungAgentIsKilledAfterItsGrace : Test := do
  -- A resident's streaming session whose agent ignores SIGTERM, stopped.
  let (r, w) ← runOk (fake do
      let tree ← ensureAdhocWorkspace none none
      let s ← openSandbox { workdir := tree, label := "resident-ada" }
      let some (run, _) ← Sandbox.startStreaming (agentHost "resident-ada") s AgentDef.claude tree
          4000 "" { mcpContext := "" }
        | throwThe IO.Error (IO.userError "no streaming mode")
      writeRunStdin run "hello"
      let first ← runOutput run
      Sandbox.shutdownRun run
      closeSandbox s
      return first)
    { gitHub with agentScripts := [#[.turn ["hi"], .ignoreTerm, .hang]] }
  let some first := r | return
  TestM.assertEqual first (some (.stdout, "hi"))
  TestM.assertEqual (w.processes.map (·.signal)) #[some 9] (msg := "SIGTERM ignored, so killed")
  TestM.assertEqual w.slept (Array.replicate Sandbox.shutdownGracePolls 100)
    (msg := "after the whole grace, polled every 100 ms")
  TestM.assert (w.sandboxes.all (·.closed)) "and its environment closed"

@[test]
def aValidationThatFailsOnceIsRetried : Test := do
  let w := { gitHub [("README.md", "orchestra\n"), (".orchestra/validation.sh", "check\n")] with
    agentScripts := [#[.say (initLine "s1"), .write "README.md" "half\n", .say (resultLine "tried")],
                     #[.say (initLine "s1"), .write "README.md" "fixed\n", .say (resultLine "done")]]
    scriptQueue := [("validation.sh", { exitCode := 1, output := "README is half done" })] }
  let (_, w) ← runOk (do submit (entry "q-1"); discard runUntilIdle) w
  TestM.assertEqual (statuses w) [("q-1", "done")]
  TestM.assertEqual w.runsStarted.size 2 (msg := "a second attempt")
  TestM.assert (w.log.any (has · "validation")) "validation was recorded"
  TestM.assert (w.log.any (has · " 0 false") && w.log.any (has · " 1 true"))
    s!"failed, then passed: {w.log.filter (has · "validation ")}"
  TestM.assert (said w |>.any (has · "README is half done")) "what validation said is shown"
  TestM.assertEqual (w.runsStarted[1]!.2.2.back?)
    (some "Validation failed. Please review the issues and fix them.")
    (msg := "and the second attempt is asked to fix it")

@[test]
def aScratchDirectoryThatCannotBeMadeTakesTheTasksCheckoutWithIt : Test := do
  -- A backend that keeps workspaces gets a checkout per task, and the configuration copy beside it.
  let w := { gitHub with
    agentScripts := [#[.say (initLine "s1"), .say (resultLine "never")]]
    checkoutTmpFailure := some "disk full" }
  let (_, w) ← runOk (do submit (entry "q-1"); discard runUntilIdle) w { slotsHoldTrees := false }
  TestM.assertEqual (statuses w) [("q-1", "failed")]
  TestM.assertEqual w.runsStarted.size 0 (msg := "no agent ran")
  TestM.assert (w.workspaceCalls.any (has · "ensureTaskCheckout")) "the checkout was made"
  let left := w.dirs.map (·.1) |>.filter (has · "-tasks/")
  TestM.assertEqual left [] (msg := "and it went with the task, the configuration copy too")
  TestM.assert (w.removedDirs.any (has · ".config")) s!"removed: {w.removedDirs}"

end OrchestraTest.ScenarioTest
