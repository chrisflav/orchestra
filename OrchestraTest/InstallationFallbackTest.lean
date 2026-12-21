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
  -- Read-only or not, with a PAT configured or not, vouched for or not: an installation is what
  -- the task runs on, and what its fork is cloned with.
  for readOnly in [true, false] do
    for p in [pat, ""] do
      for vouched in [true, false] do
        match TaskGitHubAuth.decide (some "chrisflav-agents")
            (TaskGitHubAuth.writes readOnly none) p (some (42, appToken)) (patVouched := vouched) with
        | .error e => TestM.fail s!"an installed owner was refused: {e}"
        | .ok a =>
          TestM.assertEqual a.installationId (some 42)
          TestM.assertEqual a.appToken appToken (msg := "the agent gets the installation token")
          TestM.assertEqual a.forkToken appToken (msg := "and so does the fork's clone")
          TestM.assert a.fallback.isNone "no fallback is logged"

@[test]
def anInstalledTaskFetchesAVouchedForUpstreamWithThePatOnlyWhereItsInstallationCannot : Test := do
  -- The installation is the fork owner's. Only an upstream of another owner the App is not
  -- installed on may be out of its reach, and only that one is fetched with the PAT.
  for readOnly in [true, false] do
    let decideFor (p : String) (vouched : Bool) (upstreamOwner : String)
        (upstreamInstalled : Bool := false) :=
      TaskGitHubAuth.decide (some "chrisflav-agents") (TaskGitHubAuth.writes readOnly none) p
        (some (42, appToken)) (patVouched := vouched) (upstreamOwner := some upstreamOwner)
        (upstreamInstalled := upstreamInstalled)
    let cases :=
      [(decideFor pat true "chrisflav", true, "a vouched-for upstream of an uninstalled owner"),
       (decideFor pat false "chrisflav", false, "an upstream nobody vouched for"),
       (decideFor "" true "chrisflav", false, "one with no PAT configured"),
       (decideFor pat true "chrisflav-agents", false, "the fork's own owner (or fork == upstream)"),
       (decideFor pat true "chrisflav" (upstreamInstalled := true), false,
         "an owner the App is installed on too")]
    for (r, usesPat, what) in cases do
      match r with
      | .error e => TestM.fail s!"an installed owner was refused ({what}): {e}"
      | .ok a =>
        TestM.assertEqual a.fetchToken (if usesPat then pat else appToken)
          (msg := s!"{what}: fetched with the {if usesPat then "PAT" else "installation token"}")
        TestM.assertEqual a.fetchesWithPat usesPat (msg := s!"{what}: and says so")
        TestM.assertEqual a.appToken appToken (msg := s!"{what}: the run keeps the installation token")
        TestM.assertEqual a.forkToken appToken (msg := s!"{what}: and the fork is cloned with it")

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
  for (readOnly, backend) in [(false, none), (false, some "claude"), (true, some "triage")] do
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

@[test]
def aFailedFetchWithThePatSaysThePatWasUsed : Test := do
  let upstream : Repository := { owner := "chrisflav", name := "orchestra" }
  let fail : Except IO.Error Unit := throw (IO.userError "could not determine the default branch")
  let withPat : TaskGitHubAuth := { appToken, fetchToken := pat, forkToken := appToken, fetchesWithPat := true }
  match TaskGitHubAuth.notingPat withPat upstream fail with
  | .ok _ => TestM.fail "the failure was swallowed"
  | .error e =>
    let msg := toString e
    TestM.assert (mentions msg "could not determine the default branch") s!"the cause is kept: {msg}"
    TestM.assert (mentions msg "with the PAT") s!"the PAT is named: {msg}"
    TestM.assert (!mentions msg pat) "but never printed"
  match TaskGitHubAuth.notingPat { withPat with fetchToken := appToken, fetchesWithPat := false }
      upstream fail with
  | .ok _ => TestM.fail "the failure was swallowed"
  | .error e =>
    TestM.assertEqual (toString e) "could not determine the default branch"
      (msg := "a fetch with the installation token is left as it was")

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
  let some auth := (TaskGitHubAuth.decide (some "chrisflav-agents") true pat (some (42, appToken))
      (patVouched := false)).toOption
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

@[test]
def anInteractiveSessionsUpstreamTokenFollowsTheSameRule : Test := do
  let tokenFor (p : String) (vouched : Bool) (upstreamOwner : String := "chrisflav")
      (installed : Bool := false) :=
    TaskGitHubAuth.upstreamToken (some "chrisflav-agents") (some upstreamOwner) p appToken vouched
      installed
  TestM.assertEqual (tokenFor pat true) pat
  TestM.assertEqual (tokenFor pat false) appToken
  TestM.assertEqual (tokenFor "" true) appToken
  TestM.assertEqual (tokenFor pat true (upstreamOwner := "chrisflav-agents")) appToken
  TestM.assertEqual (tokenFor pat true (installed := true)) appToken

@[test]
def anInstalledTasksPatFetchStaysOutOfEverythingTheAgentSees : Test := do
  let some auth := (TaskGitHubAuth.decide (some "chrisflav-agents") true pat (some (42, appToken))
      (patVouched := true) (upstreamOwner := some "chrisflav")).toOption
    | TestM.fail "an installed owner was refused"
  let r ← Orchestra.withTempData "installation-upstream-pat" do
    let tree ← checkoutWith auth.fetchToken
    return (← credentialFor tree (some auth.fetchToken), ← anyFileHolds tree pat,
            agentEnv auth tree, podOf tree)
  let (toGitHub, inTree, env, pod) := r
  TestM.assert ((toGitHub.map (mentions · s!"password={pat}")).getD false)
    s!"the daemon's git presents the PAT to github.com for the upstream: {toGitHub}"
  TestM.assert (!inTree) "the PAT is in no file of the tree, `.git` included"
  TestM.assert (env.any fun (k, v) => k == "GH_TOKEN" && v == appToken)
    "the agent gets the installation token (without kleis)"
  TestM.assert (!env.any fun (_, v) => mentions v pat) "and never the PAT"
  TestM.assert (!mentions (Kubernetes.envFileContents env) pat)
    "nor does the environment file the kubernetes backend writes into the pod"
  TestM.assert (!mentions pod.compress pat) "nor the pod spec"

/-! ## Which repositories the PAT may read -/

private def mathlib : Repository := { owner := "leanprover-community", name := "mathlib4" }

/-- A config with only the catch-all `github.pat`, and `entries` beside it. -/
private def cfgWith (entries : Array GitHubAuth := #[]) : AppConfig :=
  { appId := 0, privateKeyPath := "", pat, patEntries := entries }

/-- An API client whose file names `repos` in its policy and `default` as its default repository. -/
private def client (repos : List Repository) (default : Option Repository := none) :
    ApiClient.ApiClient :=
  { name := "diff-reviewer", token := "t", defaults := { repo := default, readOnly := true }
    policy := { repos := repos.map fun r => { repo := r } } }

@[test]
def thePatIsSpentOnlyOnARepositoryTheOperatorNamed : Test := do
  -- The catch-all `github.pat` names no repository: it is configured for everything.
  TestM.assert (!TaskGitHubAuth.patVouchedFor (cfgWith) repo none)
    "github.pat alone vouches for nothing"
  TestM.assert (TaskGitHubAuth.patVouchedFor
      (cfgWith #[{ label := "mine", token := pat, repos := ["chrisflav/*"] }]) repo none)
    "a github.pats entry covering the repository does"
  TestM.assert (TaskGitHubAuth.patVouchedFor (cfgWith) repo (some (client [repo])))
    "so does the queuing client's queue_policy.repos"
  TestM.assert (TaskGitHubAuth.patVouchedFor (cfgWith) repo
      (some (client [{ owner := "chrisflav", name := "*" }])))
    "an owner wildcard in it included"
  TestM.assert (TaskGitHubAuth.patVouchedFor (cfgWith) repo (some (client [] (some repo))))
    "and the client's default repository"
  TestM.assert (!TaskGitHubAuth.patVouchedFor (cfgWith) repo (some (client [mathlib])))
    "a client that names other repositories does not"

@[test]
def anExcludedRepositoryIsNotVouchedForByTheWildcardAroundIt : Test := do
  -- A task queued before the operator carved `acme/secrets` out is checked when it runs, against
  -- the client file as it is then: the exclusion must hold there too.
  let acme : List RepoPattern :=
    [{ repo := { owner := "acme", name := "*" } },
     { repo := { owner := "acme", name := "secrets" }, exclude := true }]
  let c : ApiClient.ApiClient :=
    { name := "diff-reviewer", token := "t", defaults := { readOnly := true }
      policy := { repos := acme } }
  TestM.assert (TaskGitHubAuth.patVouchedFor (cfgWith) { owner := "acme", name := "widgets" } (some c))
    "the wildcard vouches for acme/widgets"
  TestM.assert (!TaskGitHubAuth.patVouchedFor (cfgWith) { owner := "acme", name := "secrets" } (some c))
    "but not for the excluded acme/secrets"
  TestM.assert
    (!TaskGitHubAuth.patVouchedFor (cfgWith) { owner := "ACME", name := "Secrets.git" } (some c))
    "nor for it spelt in another case or with .git"

@[test]
def anUnvouchedRepositoryIsFetchedAnonymously : Test := do
  for vouched in [true, false] do
    match TaskGitHubAuth.decide (some "chrisflav") false pat none (patVouched := vouched) with
    | .error e => TestM.fail s!"a read-only task was refused: {e}"
    | .ok a =>
      TestM.assertEqual a.fetchToken (if vouched then pat else "")
        (msg := s!"vouched={vouched}: the PAT only for a named repository")
      TestM.assertEqual a.appToken ""
      let note := a.fallback.getD ""
      TestM.assert (mentions note (if vouched then "with the PAT" else "anonymously"))
        s!"the log says which: {note}"
      TestM.assert (!mentions note pat) "and never the token"

/-! ## The MCP server of a fallback task -/

private def serverState (auth : TaskGitHubAuth) : Server.State :=
  { repo := some { upstream := repo, fork := repo }, issueNumber := some 7
    allowedTools := ["create_pr", "comment", "merge_pr", "label_issue", "get_pr_comments"]
    appId := 0, privateKeyPath := "", installationId := auth.installationId
    pat := auth.serverPat pat, kleis := none }

private def refusal (result : Json) : Option String :=
  if result.getObjValAs? Bool "isError" |>.toOption |>.getD false then
    (result.getObjVal? "content" |>.toOption |>.bind (·.getArr? |>.toOption)
      |>.bind (·[0]?) |>.bind (·.getObjValAs? String "text" |>.toOption))
  else none

@[test]
def aFallbackTasksServerHoldsNoPatAndItsToolsDecline : Test := do
  let some auth := (decide true none pat none).toOption
    | TestM.fail "a read-only task was refused"
  let st := serverState auth
  TestM.assertEqual st.pat "" (msg := "the fallback task's server holds no PAT")
  let some installed := (decide true none pat (some (42, appToken))).toOption
    | TestM.fail "an installed owner was refused"
  TestM.assertEqual (serverState installed).pat pat (msg := "an installed task's server keeps it")
  -- Each of these would reach GitHub — as the PAT's owner, or as the daemon user's `gh` login —
  -- if it did not decline first; none of them gets that far here.
  let calls : List (String × Server.ToolCall) := [
    ("comment", .comment (.issue "hello")),
    ("comment review", .comment (.review "looks fine" #[])),
    ("comment reply", .comment (.replyInline "thanks" 1)),
    ("create_pr upstream", .createPr "t" "b" "branch" "main" .upstream),
    ("create_pr fork", .createPr "t" "b" "branch" "main" .fork),
    ("merge_pr", .mergePr 7 .squash false),
    ("label_issue", .labelIssue 7 ["x"] []),
    ("get_pr_comments", .getPrComments 7 false false),
    ("refresh_token", .refreshToken)]
  for (name, call) in calls do
    match refusal (← Server.evalToolCall st call) with
    | none => TestM.fail s!"{name} was served for a task with no installation"
    | some text =>
      TestM.assert (mentions text "no GitHub PAT" || mentions text "no GitHub App installation")
        s!"{name} declines for want of a credential: {text}"

/-! ## Ambient credentials an anonymous fetch must not pick up -/

/-- An HTTP server on the loopback that answers every request `401` with a Basic challenge and
    writes every `Authorization` header it is sent to `log`. -/
private def challengeServer : String := "import http.server, os, sys
log, portfile = sys.argv[1], sys.argv[2]
class H(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        a = self.headers.get('Authorization')
        if a:
            with open(log, 'a') as f:
                f.write(a + '\\n')
        self.send_response(401)
        self.send_header('WWW-Authenticate', 'Basic realm=\"t\"')
        self.send_header('Content-Length', '0')
        self.end_headers()
    def log_message(self, *args):
        pass
s = http.server.HTTPServer(('127.0.0.1', 0), H)
with open(portfile + '.tmp', 'w') as f:
    f.write(str(s.server_address[1]))
os.rename(portfile + '.tmp', portfile)
s.serve_forever()
"

/-- `git ls-remote` against the challenge server, run as `Repo.runGit` runs it with `token`, from
    a daemon whose environment carries a `~/.netrc` and an askpass program that both hold a
    credential for it. The `Authorization` headers the server was sent. -/
private def headersSent (token : Option String) : IO (Option (Array String)) := do
  -- A directory per call: the port file of an earlier server would otherwise name a dead port.
  let dir := (← Dirs.dataBase) / s!"ambient-{token.isSome}"
  let home := dir / "home"
  IO.FS.createDirAll home
  IO.FS.writeFile (home / ".netrc") "machine 127.0.0.1 login netrcuser password netrcsecret\n"
  let askpass := dir / "askpass.sh"
  IO.FS.writeFile askpass "#!/bin/sh\necho askpass-secret\n"
  let _ ← IO.Process.output { cmd := "chmod", args := #["700", askpass.toString] }
  let script := dir / "server.py"
  IO.FS.writeFile script challengeServer
  let log := dir / "auth.log"
  let portFile := dir / "port"
  let args := #["-I", script.toString, log.toString, portFile.toString]
  let server ← try
      some <$> IO.Process.spawn
        { cmd := "python3", args, stdin := .null, stdout := .null, stderr := .null }
    catch _ => pure none
  let some server := server | return none
  try
    let mut waited := 0
    while !(← portFile.pathExists) && waited < 10000 do
      IO.sleep 50
      waited := waited + 50
    let port := (← IO.FS.readFile portFile).trimAscii.toString
    let ambient : Array (String × Option String) :=
      #[("HOME", some home.toString), ("GIT_ASKPASS", some askpass.toString),
        ("SSH_ASKPASS", some askpass.toString)]
    let _ ← IO.Process.output {
      cmd := "git"
      args := Repo.hardeningArgs ++ Repo.credentialArgs token ++
        #["ls-remote", s!"http://127.0.0.1:{port}/r.git"]
      cwd := dir
      env := ambient ++ (← Repo.hardeningEnv dir) ++ Repo.tokenEnv token }
    if ← log.pathExists then
      return some ((← IO.FS.readFile log).splitOn "\n" |>.filter (· != "") |>.toArray)
    return some #[]
  finally
    server.kill

@[test]
def anAnonymousFetchIgnoresNetrcAndAskpass : Test := do
  let r ← Orchestra.withTempData "installation-fallback-ambient" do
    return (← headersSent (some ""), ← headersSent none)
  match r with
  | (none, _) | (_, none) => TestM.skip "python3 is not available to stand in for GitHub"
  | (some anonymous, some legacy) =>
    TestM.assertEqual anonymous #[] (msg := "an anonymous fetch sends no credential at all")
    -- The control: the same git, not anonymous, does find `~/.netrc`, so the fixture would see a
    -- credential if the anonymous one sent any.
    TestM.assert (!legacy.isEmpty) "the fixture's ~/.netrc is found by a git that is not anonymous"
    TestM.assert (!legacy.any (mentions · "askpass")) "though no askpass is ever asked"

end OrchestraTest.InstallationFallback