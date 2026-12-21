import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra

/-!
# The sandbox, with a scripted agent and for real

`MonadSandbox`'s contract in the fake world: a session opened for a task's tree, an agent that
edits, commits and pushes there and says so, one that hits its usage limit, one that hangs until
it is killed, a cluster with no room, the repository's scripts, and what is carried into a
session. Then the `IO` instance over the `local` backend, which runs everything as a child process
of the test.
-/

namespace OrchestraTest.SandboxEffects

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

private def upstream : Repository := { owner := "chrisflav", name := "orchestra" }
private def fork : Repository := { owner := "chrisflav-agents", name := "orchestra" }

private def world : Fake.World :=
  let w := Fake.withRemote (Fake.urlOf upstream) [("README.md", "orchestra\n")] {}
  let first := w.gitCommits[0]!.id
  { w with gitRemotes := w.gitRemotes ++ [{ url := Fake.urlOf fork, branches := [("main", first)] }] }

/-- Every line `r` writes, until both its streams close. -/
def drainRun [Monad m] [MonadSandbox m] (r : MonadSandbox.Run m) :
    m (Array (ProcessStream × String)) := do
  let mut out := #[]
  for _ in [0:10000] do
    match ← runOutput r with
    | some l => out := out.push l
    | none => break
  return out

/-- Open a session on task `t1`'s checkout and run the agent in it to its end: what it said, its
    exit code, and the session. -/
def runAgent [Monad m] [MonadWorkspace m] [MonadSandbox m] :
    m (Array (ProcessStream × String) × UInt32 × MonadSandbox.Sandbox m) := do
  let tree ← ensureTaskCheckout fork upstream "t1" none none
  let s ← openSandbox { workdir := tree, label := "t1", taskId := some "t1" }
  let r ← startRun s { command := "claude", args := #["-p", "fix it"], workdir := tree }
  let out ← drainRun r
  let code ← waitRun r
  closeSandbox s
  return (out, code, s)

/-! ## In the fake world -/

@[test]
def anAgentEditsCommitsAndPushesItsBranch : Test := do
  let agent : Array Fake.AgentStep :=
    #[.branch "fix-readme", .write "README.md" "orchestra, fixed\n", .commit "fix the readme",
      .push "fix-readme", .say "{\"type\":\"result\"}"]
  let (r, w) ← runFake runAgent { world with agentScripts := [agent] }
  let some (out, code, _) := r | return
  TestM.assertEqual out #[(.stdout, "{\"type\":\"result\"}")]
  TestM.assertEqual code 0
  TestM.assertEqual (w.gitPushes.map fun p => (p.url, p.branch, p.token))
    #[(Fake.urlOf fork, "fix-readme", none)]
  let pushed := (Fake.remoteBranch w (Fake.urlOf fork) "fix-readme").bind (Fake.commitOf w ·)
  TestM.assertEqual (pushed.map (·.files.lookup "README.md")) (some (some "orchestra, fixed\n"))
  TestM.assertEqual w.runsStarted #[(0, "claude", #["-p", "fix it"])]
  TestM.assertEqual (w.sandboxes.map (·.closed)) #[true]
  TestM.assertEqual (w.processes.map (·.spec.cwd.map toString)) #[some "repos/chrisflav-agents/orchestra-tasks/t1"]

@[test]
def anAgentAtItsUsageLimitSaysSoOnStderrAndExitsOne : Test := do
  let (r, _) ← runFake runAgent { world with agentScripts := [Fake.AgentStep.usageLimit] }
  let some (out, code, _) := r | return
  TestM.assertEqual code 1
  let stderr := String.intercalate "\n" (out.filterMap fun (s, l) => if s == .stderr then some l else none).toList
  TestM.assert (AgentDef.stdUsageLimitError code stderr) s!"read as a usage limit: {stderr}"

@[test]
def anAgentThatHangsRunsUntilItIsKilled : Test := do
  let (r, w) ← runFake (do
      let tree ← ensureTaskCheckout fork upstream "t1" none none
      let s ← openSandbox { workdir := tree, label := "t1" }
      let r ← startRun s { command := "claude", workdir := tree, stdio := .stream }
      let said ← runOutput r
      let running ← tryWaitRun r
      let blocked ← try discard <| waitRun r; pure false catch _ : IO.Error => pure true
      killRun r
      return (said, running, blocked, ← waitRun r))
    { world with agentScripts := [#[.say "working", .hang, .say "never"]] }
  TestM.assertEqual r (some (some (.stdout, "working"), none, true, 137))
  TestM.assertEqual (w.processes.map (·.pending.length)) #[0] (msg := "nothing after the hang")

@[test]
def noRoomOpensNothingAndAClosedSessionRunsNothing : Test := do
  let (e, w) := errorOf runAgent
    { world with sandboxFailure := some (toString (Exec.noRoom "the cluster is full")) }
  TestM.assert (mentions e Exec.noRoomPrefix) e
  TestM.assertEqual w.sandboxes.size 0
  TestM.assertEqual w.runsStarted.size 0
  let (e, _) := errorOf (do
      let (_, _, s) ← runAgent
      discard <| startRun s { command := "claude", workdir := "." })
    { world with agentScripts := [#[]] }
  TestM.assert (mentions e "already closed") e
  let (e, _) := errorOf runAgent world
  TestM.assert (mentions e "no agent scripted") e

@[test]
def scriptsHomeFilesAndProvidedPathsAreRecordedPerSession : Test := do
  let (r, w) ← runFake (do
      let s ← openSandbox { workdir := "tree", label := "t1" }
      let ok ← runScript s { path := "cfg/.orchestra/before.sh", workdir := "tree" }
      let v ← runScript s { path := "cfg/.orchestra/validation.sh", workdir := "tree", stdio := .piped }
      provideFiles s #[{ path := "/data/mcp.json", access := .ro, from_ := .orchestra }]
      putHomeFile s ".zuliprc" "0600" "[api]"
      syncBack s
      let again ← reopenSandbox (Lean.Json.str "pod-1") { workdir := "tree", label := "t1" }
      return (ok.exitCode, v.exitCode, v.output, (sandboxInfo s).id, (sandboxInfo again).snapshot,
        (sandboxInfo s).freshEnvironment))
    { scriptResults := [("validation.sh", { exitCode := 1, output := "lake build failed" })]
      sandboxTraits := { id := "", freshEnvironment := true } }
  let some (ok, v, out, id, snapshot, fresh) := r | return
  TestM.assertEqual (ok, v, out, id, fresh) (0, 1, "lake build failed", "fake-t1", true)
  TestM.assertEqual (snapshot.map (·.compress)) (some "\"pod-1\"")
  TestM.assertEqual (w.scriptsRun.map (·.2.1)) #["cfg/.orchestra/before.sh", "cfg/.orchestra/validation.sh"]
  TestM.assertEqual (w.sandboxes.map (·.provided)) #[#["/data/mcp.json"], #[]]
  TestM.assertEqual (w.sandboxes.map (·.homeFiles)) #[#[(".zuliprc", "0600", "[api]")], #[]]
  TestM.assertEqual (w.sandboxes.map (·.syncs)) #[1, 0]
  TestM.assertEqual (w.sandboxes.map (·.reopened)) #[false, true]

/-! ## In `IO`, on the `local` backend -/

@[test]
def io_theLocalBackendRunsAgentAndScriptsAsChildProcesses : Test := do
  let root ← IO.FS.createTempDir
  try
    IO.FS.writeFile (root / "validation.sh") "echo checking; exit 4\n"
    let (name, out, code, script, info) ← withSandbox (m := IO) Exec.Local.backend do
      let s ← openSandbox { workdir := root, label := "t1" }
      let r ← startRun s
        { command := "sh", args := #["-c", "pwd; echo there >&2; exit 2"], workdir := root }
      let out ← drainRun r
      let code ← waitRun r
      let script ← runScript s { path := (root / "validation.sh").toString, workdir := root
                                 stdio := .piped }
      closeSandbox s
      return (← sandboxBackend, out, code, script, sandboxInfo s)
    TestM.assertEqual name "local"
    TestM.assertEqual code 2
    let real ← IO.FS.realPath root
    TestM.assertEqual (out.filter (·.1 == .stdout)) #[(.stdout, real.toString)]
    TestM.assertEqual (out.filter (·.1 == .stderr)) #[(.stderr, "there")]
    TestM.assertEqual (script.exitCode, script.output) (4, "checking")
    TestM.assertEqual info.snapshot.isNone true (msg := "nothing to reopen on this machine")
    let refused ← try
        withSandbox (m := IO) Exec.Local.backend do
          discard <| reopenSandbox Lean.Json.null { workdir := root }
        pure false
      catch _ => pure true
    TestM.assert refused "the local backend cannot reopen a session"
  finally
    IO.FS.removeDirAll root

end OrchestraTest.SandboxEffects
