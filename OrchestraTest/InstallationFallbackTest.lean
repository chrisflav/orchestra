import OrchestraTest.TestM
import Orchestra

open Lean (Json)
open Orchestra
open Orchestra.Exec

/-!
# A read-only task on a repository the App is not installed on

A task with a repository mints its GitHub token from the App's installation on the repository's
owner. When there is none, a task that only reads — a review queued by an API client on the
reviewed repository itself — is checked out with the PAT, or anonymously without one, and runs
with no GitHub token at all; a task that writes is refused as it always was
(`TaskRunner.TaskGitHubAuth`).

What has to hold is where the PAT goes: to the daemon's own `git` while the workspace is prepared,
through that process's environment, and nowhere the agent can read — not its environment, not the
pod, not the tree's `.git`. The decision is pure and checked directly; the fetch runs against a
bare repository on this disk standing in for the upstream, and the credential each `git` would
present is asked of `git credential fill` itself, so none of it needs the network.
-/

namespace OrchestraTest.InstallationFallback

open Orchestra.TaskRunner

private def mentions (msg needle : String) : Bool := (msg.splitOn needle).length > 1

private def pat : String := "ghp_thepatnobodyelsemayread"
private def appToken : String := "ghs_theinstallationtoken"

/-- `TaskGitHubAuth.decide` for a task on `chrisflav/…`. -/
private def decide (readOnly : Bool) (backend : Option String) (pat : String)
    (installation : Option (Nat × String)) : Except String TaskGitHubAuth :=
  TaskGitHubAuth.decide (some "chrisflav") (TaskGitHubAuth.writes readOnly backend) pat installation

/-! ## The decision -/

@[test]
def anInstallationIsUsedAsBefore : Test := do
  -- Read-only or not, with a PAT configured or not: an installation is what the task runs on.
  for readOnly in [true, false] do
    for p in [pat, ""] do
      match decide readOnly none p (some (42, appToken)) with
      | .error e => TestM.fail s!"an installed owner was refused: {e}"
      | .ok a =>
        TestM.assertEqual a.installationId (some 42)
        TestM.assertEqual a.appToken appToken (msg := "the agent gets the installation token")
        TestM.assertEqual a.fetchToken appToken (msg := "and so does the checkout")
        TestM.assert a.fallback.isNone "no fallback is logged"

@[test]
def withoutAnInstallationAReadOnlyTaskIsFetchedWithThePat : Test := do
  match decide true none pat none with
  | .error e => TestM.fail s!"a read-only task was refused: {e}"
  | .ok a =>
    TestM.assertEqual a.installationId none
    TestM.assertEqual a.appToken "" (msg := "the run gets no token at all")
    TestM.assertEqual a.fetchToken pat (msg := "the daemon's fetch uses the PAT")
    match a.fallback with
    | none => TestM.fail "the fallback is not logged"
    | some note =>
      TestM.assert (mentions note "not installed on chrisflav") s!"the log names the owner: {note}"
      TestM.assert (mentions note "with the PAT") s!"and how it is checked out: {note}"
      TestM.assert (!mentions note pat) "and never the token"

@[test]
def withoutAnInstallationOrAPatAReadOnlyTaskIsFetchedAnonymously : Test := do
  match decide true none "" none with
  | .error e => TestM.fail s!"a read-only task was refused: {e}"
  | .ok a =>
    TestM.assertEqual a.appToken ""
    TestM.assertEqual a.fetchToken "" (msg := "an empty fetch token is an anonymous fetch")
    TestM.assert ((a.fallback.map (mentions · "anonymously")).getD false)
      s!"the log says so: {a.fallback}"

@[test]
def withoutAnInstallationAWritingTaskFailsAsBefore : Test := do
  -- Not read-only; and read-only on a backend that is nothing but a write.
  for (readOnly, backend) in [(false, none), (false, some "claude"), (true, some "merger"),
                              (true, some "triage")] do
    match decide readOnly backend pat none with
    | .ok _ => TestM.fail s!"a writing task ({readOnly}, {backend}) ran on the PAT"
    | .error e =>
      TestM.assertEqual e "no installation found for owner 'chrisflav'"
        (msg := "the error is the one it always got")

@[test]
def aRepositoryIndependentTaskStillRunsWithoutAToken : Test := do
  match TaskGitHubAuth.decide none true pat none with
  | .error e => TestM.fail s!"refused: {e}"
  | .ok a =>
    TestM.assertEqual a.appToken ""
    TestM.assertEqual a.fetchToken "" (msg := "and the PAT is not picked up for it")
    TestM.assert a.fallback.isNone "it is not the fallback"

/-! ## Where the token goes -/

/-- `git` in `cwd` for building the fixture, with a commit identity pinned. -/
private def git (cwd : System.FilePath) (args : Array String) : IO String := do
  let out ← IO.Process.output
    { cmd := "git"
      args := #["-c", "user.name=t", "-c", "user.email=t@example.org", "-c", "commit.gpgsign=false"]
        ++ args
      cwd }
  if out.exitCode != 0 then
    throw (.userError s!"git {args} failed: {out.stderr}")
  return out.stdout.trimAscii.toString

private def commitFile (repo : System.FilePath) (name content : String) : IO String := do
  if let some parent := (repo / name).parent then IO.FS.createDirAll parent
  IO.FS.writeFile (repo / name) content
  let _ ← git repo #["add", name]
  let _ ← git repo #["commit", "--quiet", "-m", name]
  git repo #["rev-parse", "HEAD"]

private def repo : Repository := { owner := "chrisflav", name := "diff-reviewer-post-test" }

/-- An upstream with `main` and a pull request under `refs/pull/7/head`, and the checkout a review
    of that pull request's head gets, prepared with `fetchToken`. Returns the tree. -/
private def checkoutWith (fetchToken : String) : IO System.FilePath := do
  let dir ← Dirs.dataBase
  let bare := dir / "upstream.git"
  let work := dir / "work"
  IO.FS.createDirAll work
  let _ ← git dir #["init", "--quiet", "--bare", "-b", "main", bare.toString]
  let _ ← git dir #["init", "--quiet", "-b", "main", work.toString]
  let _ ← commitFile work ".orchestra/config.json" "{}"
  let _ ← git work #["push", "--quiet", bare.toString, "main:refs/heads/main"]
  let _ ← git work #["checkout", "--quiet", "-b", "pr"]
  let head ← commitFile work "change.txt" "under review"
  let _ ← git work #["push", "--quiet", bare.toString, "pr:refs/pull/7/head"]
  let (tree, _) ← Repo.prepareCheckout repo repo "t-1"
    { commit := head, fetchRef := some "refs/pull/7/head" }
    (token := some fetchToken) (url := some bare.toString)
  return tree

/-- Every file under `dir`, `.git` included. -/
private partial def filesUnder (dir : System.FilePath) : IO (Array System.FilePath) := do
  let mut out := #[]
  for e in ← dir.readDir do
    if ← e.path.isDir then out := out ++ (← filesUnder e.path)
    else out := out.push e.path
  return out

/-- Whether any file under `dir` holds `needle`. -/
private def anyFileHolds (dir : System.FilePath) (needle : String) : IO Bool := do
  for f in ← filesUnder dir do
    let bytes ← IO.FS.readBinFile f
    if mentions (String.fromUTF8? bytes |>.getD "") needle then return true
  return false

/-- What the daemon's `git` would present to `host` for token `token`, run in `cwd` exactly as
    `Repo.runGit` runs it: `git credential fill`'s output, or `none` when it has nothing. -/
private def credentialFor (cwd : System.FilePath) (token : Option String)
    (host := "github.com") : IO (Option String) := do
  let child ← IO.Process.spawn {
    cmd := "git"
    args := Repo.hardeningArgs ++ Repo.credentialArgs token ++ #["credential", "fill"]
    cwd
    env := (← Repo.hardeningEnv cwd) ++ Repo.tokenEnv token
    stdin := .piped, stdout := .piped, stderr := .piped }
  let (stdin, child) ← child.takeStdin
  stdin.putStr s!"protocol=https\nhost={host}\n\n"
  stdin.flush
  let stdout ← child.stdout.readToEnd
  let _ ← child.stderr.readToEnd
  let code ← child.wait
  return if code == 0 then some stdout else none

/-- The task's environment and pod for a tree, as `TaskRunner` builds them from `auth`. -/
private def agentEnv (auth : TaskGitHubAuth) (tree : System.FilePath) : Array (String × String) :=
  let mcp : McpEndpoint := { host := "orchestra.svc", port := 4000, token := some "mcp" }
  (Sandbox.specFor AgentDef.claude tree mcp auth.appToken #[] #[] #[] #[] true #[] {}).env

private def podOf (tree : System.FilePath) : Json :=
  let cfg : Kubernetes.Config := { image := "ghcr.io/example/agent:1", mcpHost := "orchestra.svc" }
  let spec : SessionSpec := {
    workdir := tree, label := "t-1"
    grants := #[{ path := tree.toString, access := .rox, required := true, from_ := .orchestra }] }
  Kubernetes.podManifest cfg spec "orchestra-t-1" cfg.image
    (Kubernetes.stagedPaths cfg "/home/daemon" spec)

@[test]
def thePatIsPresentedToGitHubAndKeptOutOfEverythingTheAgentSees : Test := do
  let some auth := (decide true none pat none).toOption
    | TestM.fail "a read-only task was refused"
  let r ← Orchestra.withTempData "installation-fallback-pat" do
    let tree ← checkoutWith auth.fetchToken
    return (← credentialFor tree (some auth.fetchToken),
            ← credentialFor tree (some auth.fetchToken) (host := "elsewhere.example"),
            ← anyFileHolds tree pat, ← IO.FS.readFile (tree / ".git" / "config"),
            agentEnv auth tree, podOf tree)
  let (toGitHub, elsewhere, inTree, gitConfig, env, pod) := r
  TestM.assert ((toGitHub.map (mentions · s!"password={pat}")).getD false)
    s!"the daemon's git presents the PAT to github.com: {toGitHub}"
  TestM.assert (!(elsewhere.map (mentions · pat)).getD false) "and to no other host"
  TestM.assert (!inTree) "the PAT is in no file of the tree, `.git` included"
  TestM.assert (!mentions gitConfig pat) "not in its remotes or credential configuration"
  TestM.assert (!env.any fun (k, v) => k == "GH_TOKEN" || k == "GITHUB_TOKEN" || mentions v pat)
    s!"the agent's environment holds no GitHub token: {env.map (·.1)}"
  TestM.assert (!mentions (Kubernetes.envFileContents env) pat)
    "nor does the environment file the kubernetes backend writes into the pod"
  TestM.assert (!mentions pod.compress pat) "nor the pod spec"

@[test]
def anAnonymousFetchPresentsNoCredential : Test := do
  let some auth := (decide true none "" none).toOption
    | TestM.fail "a read-only task was refused"
  let r ← Orchestra.withTempData "installation-fallback-anon" do
    let tree ← checkoutWith auth.fetchToken
    let head ← git tree #["rev-parse", "HEAD"]
    return (head != "",
            -- The tree's own configuration carries orchestra's credential helper (for an agent
            -- that has a token), whose fallback is the daemon user's `gh` login: anonymous has to
            -- mean no helper at all, not that one.
            ← git tree #["config", "--get", "credential.https://github.com.helper"],
            ← credentialFor tree (some auth.fetchToken), agentEnv auth tree)
  let (checkedOut, helper, presented, env) := r
  TestM.assert checkedOut "the checkout is made without a credential"
  TestM.assert (mentions helper "gh auth git-credential") "the tree carries orchestra's helper"
  TestM.assertEqual presented none (msg := "and an anonymous git presents nothing through it")
  TestM.assert (!env.any fun (k, _) => k == "GH_TOKEN" || k == "GITHUB_TOKEN")
    "the agent gets no GitHub token"

@[test]
def anInstallationTokenIsHandledAsBefore : Test := do
  let some auth := (decide false none pat (some (42, appToken))).toOption
    | TestM.fail "an installed owner was refused"
  let r ← Orchestra.withTempData "installation-fallback-app" do
    let tree ← checkoutWith auth.fetchToken
    return (← credentialFor tree (some auth.fetchToken), agentEnv auth tree)
  let (toGitHub, env) := r
  TestM.assert ((toGitHub.map (mentions · s!"password={appToken}")).getD false)
    "the checkout is fetched with the installation token"
  TestM.assert (env.any fun (k, v) => k == "GH_TOKEN" && v == appToken)
    "and the agent gets it as GH_TOKEN, as before (without kleis)"
  TestM.assert (!env.any fun (_, v) => mentions v pat) "the PAT is in neither"

end OrchestraTest.InstallationFallback