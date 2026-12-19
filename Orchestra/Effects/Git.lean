import Orchestra.Repo

/-!
# Git, as a capability

`MonadGit m` is the right to run git, as the daemon, in a repository on this machine: clone and
fetch, look at what a tree holds and where it stands, switch it to another commit or branch, set
its configuration, commit what is in it and push. Every operation names the repository by its
directory.

The `IO` instance is `Repo.runGit` (and `Repo.runGitOutput` where the output's leading space
matters), so every git it runs is the daemon's hardened one: no system or global configuration,
no hooks, no repository discovery above the directory, the daemon's own committer
(`Repo.hardeningEnv`). An operation that reaches a remote takes the token it runs with as an
argument, as `Repo` does: `none` is the daemon's own environment, `some ""` an anonymous
invocation, anything else a GitHub token for this call only (`Repo.tokenEnv`). Which token is the
task's decision, made before (`TaskRunner.TaskGitHubAuth`).

Command level rather than `Repo`'s level on purpose. `MonadWorkspace`
(`Orchestra.Effects.Workspace`) has the workspace's lifecycle at `Repo`'s level, where the
hardening decisions are made and tested against the real git (`RepoHardeningTest`,
`CheckoutTest`); this class is for code above that, which asks a tree what it holds and moves it,
and for the fake world's agent, which edits, commits and pushes in a fake tree.
-/

namespace Orchestra

/-- Running git in a repository on this machine. -/
class MonadGit (m : Type → Type) where
  /-- Clone `url` into `dest`, which must not exist yet, on the remote's default branch, with
      `origin` pointing at `url`. -/
  gitClone : (url : String) → (dest : System.FilePath) → (token : Option String) → m Unit
  /-- Fetch `refspecs` (all of the remote's branches, as `refs/remotes/<remote>/*`, when empty)
      from `remote`, a remote's name or a URL. -/
  gitFetch : (dir : System.FilePath) → (remote : String) → (refspecs : Array String) →
    (token : Option String) → m Unit
  /-- The commit `rev` names (`HEAD`, a branch, a commit), or `none` when it names none. -/
  gitRevParse : (dir : System.FilePath) → (rev : String) → m (Option String)
  /-- The branch `HEAD` is on, or `none` on a detached `HEAD`. -/
  gitCurrentBranch : (dir : System.FilePath) → m (Option String)
  /-- Switch the tree to `rev` (a branch, which `HEAD` is then on, or a commit, detached),
      discarding uncommitted changes to tracked files. Untracked files stay. -/
  gitCheckout : (dir : System.FilePath) → (rev : String) → m Unit
  /-- Create (or move) branch `name` at `start` and switch to it. Uncommitted changes stay in the
      tree; when they would be overwritten by `start`'s, nothing changes and this throws. -/
  gitCreateBranch : (dir : System.FilePath) → (name start : String) → m Unit
  /-- The repository's own configuration value for `key`, or `none` when it has none. -/
  gitConfigGet : (dir : System.FilePath) → (key : String) → m (Option String)
  /-- Set the repository's own configuration value for `key`. -/
  gitConfigSet : (dir : System.FilePath) → (key value : String) → m Unit
  /-- What differs between the tree and `HEAD`, one `git status --porcelain` line per path:
      ` M path` changed, ` D path` deleted, `?? path` untracked, sorted by path. Empty for a
      clean tree. -/
  gitStatus : (dir : System.FilePath) → m (Array String)
  /-- The tracked paths whose content in the tree differs from commit `base`, sorted. -/
  gitDiffNames : (dir : System.FilePath) → (base : String) → m (Array String)
  /-- Commit everything in the tree, untracked files included, as the daemon, with `message`; the
      new commit, or `none` when there was nothing to commit. -/
  gitCommitAll : (dir : System.FilePath) → (message : String) → m (Option String)
  /-- Push `refspec` (`branch`, or `src:dst`) to `remote`, a remote's name or a URL. Throws when
      the remote refuses: a branch that would not move forward is refused unless `force`. -/
  gitPush : (dir : System.FilePath) → (remote refspec : String) → (token : Option String) →
    (force : Bool) → m Unit

export MonadGit (gitClone gitFetch gitRevParse gitCurrentBranch gitCheckout gitCreateBranch
  gitConfigGet gitConfigSet gitStatus gitDiffNames gitCommitAll gitPush)

/-- The URL of `dir`'s remote `name`, or `none` when it has none. -/
def gitRemoteUrl [MonadGit m] (dir : System.FilePath) (name : String := "origin") :
    m (Option String) :=
  gitConfigGet dir s!"remote.{name}.url"

namespace Git

/-- The lines of `out`, without the empty ones. -/
private def linesOf (out : String) : Array String :=
  ((out.splitOn "\n").filter (!·.isEmpty)).toArray

/-- `runGit`, or `none` when git fails. -/
private def gitMaybe (args : Array String) (dir : System.FilePath) : IO (Option String) := do
  try some <$> Repo.runGit args dir catch _ => pure none

def cloneIO (url : String) (dest : System.FilePath) (token : Option String) : IO Unit :=
  discard <| Repo.runGit #["clone", "--quiet", "--", url, dest.toString] none token

def fetchIO (dir : System.FilePath) (remote : String) (refspecs : Array String)
    (token : Option String) : IO Unit :=
  discard <| Repo.runGit (#["fetch", "--quiet", "--", remote] ++ refspecs) dir token

def revParseIO (dir : System.FilePath) (rev : String) : IO (Option String) :=
  gitMaybe #["rev-parse", "--verify", "--quiet", "--end-of-options", s!"{rev}^\{commit}"] dir

def currentBranchIO (dir : System.FilePath) : IO (Option String) :=
  gitMaybe #["symbolic-ref", "--quiet", "--short", "HEAD"] dir

def checkoutIO (dir : System.FilePath) (rev : String) : IO Unit :=
  discard <| Repo.runGit #["checkout", "--quiet", "--force", rev, "--"] dir

def createBranchIO (dir : System.FilePath) (name start : String) : IO Unit :=
  discard <| Repo.runGit #["checkout", "--quiet", "-B", name, start, "--"] dir

def configGetIO (dir : System.FilePath) (key : String) : IO (Option String) :=
  gitMaybe #["config", "--local", "--get", key] dir

def configSetIO (dir : System.FilePath) (key value : String) : IO Unit :=
  discard <| Repo.runGit #["config", "--local", key, value] dir

def statusIO (dir : System.FilePath) : IO (Array String) := do
  let lines := linesOf (← Repo.runGitOutput #["status", "--porcelain", "--untracked-files=all"] dir)
  return lines.qsort fun a b => a.drop 3 < b.drop 3

def diffNamesIO (dir : System.FilePath) (base : String) : IO (Array String) := do
  let names := linesOf (← Repo.runGitOutput #["diff", "--name-only", base, "--"] dir)
  return names.qsort (· < ·)

def commitAllIO (dir : System.FilePath) (message : String) : IO (Option String) := do
  discard <| Repo.runGit #["add", "--all"] dir
  if (← statusIO dir).isEmpty then return none
  discard <| Repo.runGit #["commit", "--quiet", "--no-verify", "-m", message] dir
  revParseIO dir "HEAD"

def pushIO (dir : System.FilePath) (remote refspec : String) (token : Option String)
    (force : Bool) : IO Unit :=
  discard <| Repo.runGit
    (#["push", "--quiet"] ++ (if force then #["--force"] else #[]) ++ #["--", remote, refspec])
    dir token

end Git

instance : MonadGit IO where
  gitClone := Git.cloneIO
  gitFetch := Git.fetchIO
  gitRevParse := Git.revParseIO
  gitCurrentBranch := Git.currentBranchIO
  gitCheckout := Git.checkoutIO
  gitCreateBranch := Git.createBranchIO
  gitConfigGet := Git.configGetIO
  gitConfigSet := Git.configSetIO
  gitStatus := Git.statusIO
  gitDiffNames := Git.diffNamesIO
  gitCommitAll := Git.commitAllIO
  gitPush := Git.pushIO

instance (priority := low) (m n) [MonadLift m n] [MonadGit m] : MonadGit n where
  gitClone url dest token := liftM (gitClone url dest token : m Unit)
  gitFetch dir remote refspecs token := liftM (gitFetch dir remote refspecs token : m Unit)
  gitRevParse dir rev := liftM (gitRevParse dir rev : m (Option String))
  gitCurrentBranch dir := liftM (gitCurrentBranch dir : m (Option String))
  gitCheckout dir rev := liftM (gitCheckout dir rev : m Unit)
  gitCreateBranch dir name start := liftM (gitCreateBranch dir name start : m Unit)
  gitConfigGet dir key := liftM (gitConfigGet dir key : m (Option String))
  gitConfigSet dir key value := liftM (gitConfigSet dir key value : m Unit)
  gitStatus dir := liftM (gitStatus dir : m (Array String))
  gitDiffNames dir base := liftM (gitDiffNames dir base : m (Array String))
  gitCommitAll dir message := liftM (gitCommitAll dir message : m (Option String))
  gitPush dir remote refspec token force := liftM (gitPush dir remote refspec token force : m Unit)

end Orchestra
