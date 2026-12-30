import Orchestra.Config
import Orchestra.Effects.Process
import Orchestra.Utils.Tree
import Std.Data.HashMap
import Std.Sync

namespace Orchestra.Repo

open Orchestra.Utils (pathKind removeTree writeFileReplacing refuseEscapingSymlinks)

/-- The `HOME` an anonymous `git` runs with: a path that does not exist, so no `~/.netrc` is found
    there. -/
def anonymousHome : String := "/nonexistent/orchestra-anonymous-fetch"

/-- Environment carrying a GitHub token for one `git`/`gh` invocation: usually the task's App
    installation token, or the PAT a read-only task is checked out with when the App has no
    installation on its repository's owner (`TaskRunner.TaskGitHubAuth`).

    Per-process rather than a global `gh auth login`: the queue daemon runs several tasks
    concurrently, each holding its own installation token, and a token written to
    `~/.config/gh/hosts.yml` is shared by all of them — whichever task authenticated last
    would silently supply the credentials for every other task's clone, fetch and push.

    `some ""` is an anonymous invocation: both variables are removed rather than set, so neither
    the daemon's own environment nor the credential helper (`credentialArgs`) can supply one. And
    `HOME` points at a directory that does not exist (`anonymousHome`): git's HTTP transport (curl)
    reads `~/.netrc` and sends whatever it holds for the host, which would make an anonymous fetch
    one with the daemon user's own credentials. Git itself reads nothing from `HOME` here: global
    configuration is already `/dev/null` (`hardeningEnv`).

    Not private, so a test can run `git credential fill` exactly as `runGit` would; `runGit` has no
    standard input to ask it through. -/
def tokenEnv (token : Option String) : Array (String × Option String) :=
  match token with
  | none    => #[]
  | some "" => #[("GH_TOKEN", none), ("GITHUB_TOKEN", none), ("HOME", some anonymousHome),
                 ("XDG_CONFIG_HOME", none)]
  | some t  => #[("GH_TOKEN", some t), ("GITHUB_TOKEN", some t)]

/-- The credential helper used for HTTPS GitHub remotes.

    Prefers `GH_TOKEN` from the environment of the invocation it runs under, so nothing about
    it is process-global and concurrent tasks cannot see each other's credentials. Falls back
    to `gh auth git-credential` — what `gh auth setup-git` would have installed globally — so
    that interactive CLI commands, which have no installation token of their own, keep working
    off the user's own `gh` login. -/
private def credentialHelperScript : String :=
  "!f() { if [ -n \"$GH_TOKEN\" ]; then echo username=x-access-token; \
echo \"password=$GH_TOKEN\"; else gh auth git-credential \"$@\"; fi; }; f"

/-- Config key the helper is installed under.

    Deliberately scoped to `https://github.com` rather than the bare `credential.helper`. The
    helper hands `$GH_TOKEN` to whoever invokes it, and the slot it is installed in is mounted
    read-write into the agent's sandbox — so under the bare key a `git push
    https://elsewhere.example/x`, whether a typo or a URL an agent was talked into, would ship
    the installation token to that host. Git matches this key against the remote's URL and
    simply does not invoke the helper for anything else, which is a stronger guarantee than
    parsing the `host=` line inside the script. -/
private def credentialConfigKey : String :=
  "credential.https://github.com.helper"

/-- `-c` overrides installing `credentialHelperScript` for a single `git` invocation.
    The empty values clear any helper inherited from `~/.gitconfig` — under either the bare or
    the scoped key — so a stale global helper left by an earlier `gh auth setup-git` cannot
    take precedence and feed git a different task's token.

    For an anonymous invocation (`some ""`) only the clearing values: no helper at all, so not the
    one `resetLocalConfig` writes into a clone either, whose `gh auth git-credential` fallback would
    otherwise present whatever `gh` login the daemon's user has.

    Not private, for the reason `tokenEnv` is not. -/
def credentialArgs (token : Option String) : Array String :=
  match token with
  | none    => #[]
  | some "" => #["-c", "credential.helper=", "-c", s!"{credentialConfigKey}="]
  | some _  => #["-c", "credential.helper=",
                 "-c", s!"{credentialConfigKey}=",
                 "-c", s!"{credentialConfigKey}={credentialHelperScript}"]

/-! ## Git the daemon runs in a tree an agent wrote

Every clone orchestra prepares is handed to an agent read-write, `.git` included (on the kubernetes
backend, a copy of it in the pod), and the daemon runs `git` in it again afterwards, unsandboxed, as
the operator: the next task's `resetSlot`, a continuation's fetch. Git
executes things its configuration names — hooks, `core.fsmonitor`, `core.askPass`, filter and diff
drivers, `ext::` transports — and the repository's own `.git/config` is configuration. So two layers,
either of which stops a planted `core.fsmonitor` from running on the next reset:

* **Every daemon-side git runs with the dangerous settings pinned** (`hardeningArgs`,
  `hardeningEnv`): no hooks, no fsmonitor, no askpass, no `ext::` transport, no implicit bare
  repository, no replacement objects, no system or global configuration, no prompting, and no
  walking up out of the directory it was pointed at. The pins go in as `-c` flags on our own
  invocations and through `GIT_CONFIG_COUNT` in the environment, so the git that `gh` runs on our
  behalf gets them too. `runGit` is the one place a daemon-side git is spawned.
* **The repository's own configuration is rewritten from scratch** before the daemon works in a
  clone an agent may have touched (`resetLocalConfig`): a handful of harmless keys are carried over
  and everything else — includes, filter and diff drivers, `core.worktree`, remotes, credential
  helpers — is dropped, then orchestra's own remotes and helper are written back. A `.git` that is
  not a plain directory, or that points somewhere else (`commondir`), is not reused at all
  (`isGitRepo`).

`safe.directory` is deliberately left alone: every repository the daemon works in is one it made,
owned by its own user, so git's ownership check passes without it, and a repository that fails the
check is one the daemon should not be working in. -/

/-- The settings pinned on every git the daemon runs; see the section above. -/
def hardeningConfig : Array (String × String) := #[
  ("core.hooksPath", "/dev/null"),
  ("core.fsmonitor", "false"),
  -- Empty means "do not ask": git skips an askpass program that is set to nothing.
  ("core.askPass", ""),
  ("protocol.ext.allow", "never"),
  ("safe.bareRepository", "explicit"),
  -- No new reflogs: the daemon's ref updates are not history anyone reads, and a reflog is a file
  -- in the agent's `.git` the daemon would append to. (It does not stop appends to one that exists;
  -- `isGitRepo` is what keeps those from going anywhere but the repository.)
  ("core.logAllRefUpdates", "false")]

/-- `hardeningConfig` as `-c` flags. -/
def hardeningArgs : Array String :=
  hardeningConfig.foldl (init := #[]) fun acc (k, v) => acc.push "-c" |>.push s!"{k}={v}"

/-- The environment every daemon-side git runs with, including the git `gh` runs on our behalf:
    `hardeningConfig` through `GIT_CONFIG_COUNT`, no system or global configuration (a global
    `core.hooksPath`, `insteadOf` or filter would otherwise reach in), no system attributes, no
    replacement objects (an agent's `refs/replace/<sha>` would otherwise change what a commit the
    daemon asks for contains), no prompting or askpass program, none of the variables that would
    point git at another repository or work tree — and, when `cwd` is given, no repository
    discovery above it: an agent that deleted a slot's `.git` would otherwise have the next
    `git reset --hard` find whatever repository encloses the data directory, the operator's home
    among them.

    And an identity of the daemon's own, which overrides any `user.name` and `user.email` in a
    repository's configuration. The daemon commits nothing, but every ref update writes the
    committer into a reflog line, and a name an agent chose (`x;echo${IFS}PWNED;#`) has no business
    in a line the daemon writes — wherever that line ends up. -/
def hardeningEnv (cwd : Option System.FilePath := none) : IO (Array (String × Option String)) := do
  let mut env : Array (String × Option String) := #[
    ("GIT_CONFIG_NOSYSTEM", some "1"), ("GIT_CONFIG_GLOBAL", some "/dev/null"),
    ("GIT_ATTR_NOSYSTEM", some "1"), ("GIT_NO_REPLACE_OBJECTS", some "1"),
    ("GIT_TERMINAL_PROMPT", some "0"),
    -- `core.askPass` is pinned empty above, but either variable beats it: an askpass program in
    -- the daemon's environment would be asked for a credential a fetch was meant to go without.
    ("GIT_ASKPASS", none), ("SSH_ASKPASS", none),
    ("GIT_COMMITTER_NAME", some "orchestra"), ("GIT_COMMITTER_EMAIL", some "orchestra@localhost"),
    ("GIT_AUTHOR_NAME", some "orchestra"), ("GIT_AUTHOR_EMAIL", some "orchestra@localhost"),
    ("GIT_DIR", none), ("GIT_WORK_TREE", none), ("GIT_COMMON_DIR", none),
    ("GIT_INDEX_FILE", none), ("GIT_OBJECT_DIRECTORY", none),
    ("GIT_ALTERNATE_OBJECT_DIRECTORIES", none), ("GIT_CONFIG", none),
    ("GIT_CONFIG_COUNT", some (toString hardeningConfig.size))]
  for h : i in [0:hardeningConfig.size] do
    let (k, v) := hardeningConfig[i]
    env := env.push (s!"GIT_CONFIG_KEY_{i}", some k) |>.push (s!"GIT_CONFIG_VALUE_{i}", some v)
  if let some dir := cwd then
    -- Resolved, because git compares the ceiling with the real working directory.
    let real ← try IO.FS.realPath dir catch _ => pure dir
    if let some parent := real.parent then
      env := env.push ("GIT_CEILING_DIRECTORIES", some parent.toString)
  return env

/-- Run `git args` in `cwd` as the daemon, with `hardeningArgs` and `hardeningEnv` and, given a
    token, the credential helper (`credentialArgs`); its standard output as it is, or a throw
    carrying its standard error. Every git the daemon runs goes through here.

    Given `timeoutMs`, a git still running after that long is killed, and the call throws. -/
def runGitOutput (args : Array String) (cwd : Option System.FilePath := none)
    (token : Option String := none) (timeoutMs : Option Nat := none) : IO String := do
  let out ← Process.runProcessIO {
    cmd := "git"
    args := hardeningArgs ++ credentialArgs token ++ args
    cwd
    env := (← hardeningEnv cwd) ++ tokenEnv token
  } "" timeoutMs
  if out.timedOut then
    throw (.userError s!"git {args[0]!} did not finish within {timeoutMs.getD 0} ms; killed")
  if out.exitCode != 0 then
    throw (.userError s!"git {args[0]!} failed (exit {out.exitCode}):\n{out.stderr}")
  return out.stdout

/-- `runGitOutput`, its standard output trimmed. -/
def runGit (args : Array String) (cwd : Option System.FilePath := none)
    (token : Option String := none) (timeoutMs : Option Nat := none) : IO String :=
  return (← runGitOutput args cwd token timeoutMs).trimAscii.toString

/-- `runGit` for binary input and output: `input` on standard input, standard output returned as
    bytes, untrimmed. For reading and hashing objects (`readVerified`). -/
private def runGitBytes (args : Array String) (cwd : System.FilePath)
    (input : ByteArray := .empty) : IO ByteArray := do
  let child ← IO.Process.spawn {
    cmd := "git", args := hardeningArgs ++ args, cwd
    env := ← hardeningEnv cwd
    stdin := .piped, stdout := .piped, stderr := .piped }
  let (stdin, child) ← child.takeStdin
  -- Written whole before anything is read: the inputs here are single objects, and the one command
  -- given any (`hash-object --stdin`) reads all of it before it writes a byte.
  stdin.write input
  stdin.flush
  -- The handle is dropped here, which is the end of input git waits for.
  let stderrTask ← IO.asTask (prio := .dedicated) child.stderr.readToEnd
  let stdout ← child.stdout.readBinToEnd
  let stderr ← IO.ofExcept (← IO.wait stderrTask)
  let code ← child.wait
  if code != 0 then
    throw (.userError s!"git {args[0]!} failed (exit {code}):\n{stderr}")
  return stdout

private def runGit' (args : Array String) (cwd : Option System.FilePath := none)
    (token : Option String := none) : IO Unit := do
  let _ ← runGit args cwd token

private def gitOk (args : Array String) (cwd : System.FilePath) : IO Bool := do
  try runGit' args cwd; pure true catch _ => pure false

private def runGh (args : Array String) (cwd : Option System.FilePath := none)
    (token : Option String := none) : IO String := do
  let out ← Process.runProcessIO {
    cmd := "gh"
    args
    cwd
    -- The git `gh` runs is pinned like the daemon's own.
    env := (← hardeningEnv cwd) ++ tokenEnv token
  } "" none
  if out.exitCode != 0 then
    throw (.userError s!"gh {args[0]!} failed (exit {out.exitCode}):\n{out.stderr}")
  return out.stdout.trimAscii.toString

private def runGh' (args : Array String) (cwd : Option System.FilePath := none)
    (token : Option String := none) : IO Unit := do
  let _ ← runGh args cwd token

/-- Base directory for all agent work. -/
def workDir : IO System.FilePath :=
  return (← Dirs.dataBase) / "repos"

/-- Build a plain GitHub HTTPS URL (no credentials). -/
private def githubUrl (repo : Repository) : String :=
  s!"https://github.com/{repo}.git"

/-- True when everything under `dir`, at any depth, is a plain file or a directory: no symlink, no
    FIFO, socket or device. Stops at the first entry that is anything else. A directory that cannot
    be read (an agent's `chmod 000`) is not vouched for either: false, never a throw, so the caller
    clones afresh rather than failing. -/
partial def onlyFilesAndDirs (dir : System.FilePath) : IO Bool := do
  let entries ← match ← dir.readDir.toBaseIO with
    | .ok es => pure es
    | .error _ => return false
  for e in entries do
    match ← pathKind e.path with
    | some .file => pure ()
    | some .dir => unless ← onlyFilesAndDirs e.path do return false
    | _ => return false
  return true

/-- True when a file under `gitDir` has more than one hard link — or when that cannot be found
    out. A hard link is a second name for a file that may live anywhere on the same filesystem,
    and git appending a reflog line to `logs/HEAD`, or truncating `FETCH_HEAD`, writes into that
    file as surely as through a symlink. `objects/` is only looked at with `objects`: git never
    writes into an object file it has — a new object is a new file renamed into place — and the
    cache clone's object files are still linked from slots an older orchestra cloned with hard
    links, which must not make the cache look tampered with. A slot is looked at whole
    (`ensureSlot`).

    Lean's `IO.FS.Metadata` has no link count, so this asks `find`. -/
def hasHardLinks (gitDir : System.FilePath) (objects : Bool := false) : IO Bool := do
  let prune := if objects then #[] else #["-path", (gitDir / "objects").toString, "-prune", "-o"]
  let out ← try
      IO.Process.output {
        cmd := "find"
        args := #[gitDir.toString] ++ prune ++ #["-type", "f", "-links", "+1", "-print", "-quit"] }
    catch _ => return true
  return out.exitCode != 0 || !out.stdout.trimAscii.isEmpty

/-- A git directory the daemon's git may write in: nothing in it but plain files and directories
    (`onlyFilesAndDirs`), none of them a second name for a file elsewhere (`hasHardLinks`, which
    looks in `objects/` too with `objects`). -/
def cleanGitDir (gitDir : System.FilePath) (objects : Bool := false) : IO Bool := do
  unless ← onlyFilesAndDirs gitDir do return false
  return !(← hasHardLinks gitDir objects)

/-- Return true if `path` is a git repository orchestra can work in: a real `.git` directory (not
    a symlink, not a `gitdir:` file), with a real `config` file in it, that is not a linked
    worktree of some other repository (`commondir`), and that holds nothing but plain files and
    directories, none of them hard linked outside `objects/` (`cleanGitDir`). Anything else in a
    slot was put there by an agent, and the slot is cloned afresh rather than trusted.

    The last check is what keeps daemon-side git from writing *through* the repository. Git opens
    the files it updates by name: `git fetch` truncates and rewrites `FETCH_HEAD`, and every ref
    update appends a line to `logs/HEAD` and `logs/refs/...` — lines that carry the committer
    identity and branch names, both the agent's to choose. A link an agent left at one of those
    names, or at a directory like `objects/pack` or `refs/heads`, would have the daemon's next
    `resetSlot` overwrite, or append shell code to, whatever file it points at. No pinned option
    stops that (git appends to a reflog that exists whatever `core.logAllRefUpdates` says), so
    such a repository is not used at all. A hard link does the same as a symlink; a FIFO would
    hang the daemon's git instead; a directory the daemon cannot read is one it cannot vouch for.
    Git itself never puts a symlink, a FIFO or a device in `.git`, and hard links only objects.
    With `objects`, an object file with a second name is refused as well (`hasHardLinks`). -/
def isGitRepo (path : System.FilePath) (objects : Bool := false) : IO Bool := do
  let gitDir := path / ".git"
  -- One step at a time: a `(← …)` inside `&&` runs whether or not the left side held.
  unless (← pathKind gitDir) == some .dir do return false
  unless (← pathKind (gitDir / "config")) == some .file do return false
  unless (← pathKind (gitDir / "commondir")).isNone do return false
  cleanGitDir gitDir objects

/-- Keys of a repository's own configuration that `resetLocalConfig` carries over. None of them
    names a program, a path git would read or write, or a place to fetch from; everything else in
    the file can, or could in a future git, and is dropped. `user.name` and `user.email` go too:
    they are written into every reflog line, and the daemon's git does not carry an identity an
    agent chose. -/
private def keptLocalConfig : Array String := #[
  "core.repositoryformatversion", "core.filemode", "core.ignorecase",
  "core.precomposeunicode", "core.symlinks", "extensions.objectformat", "extensions.refstorage"]

/-- Rewrite `path`'s own git configuration from scratch: `keptLocalConfig` carried over, `origin`
    the fork and `upstream` the upstream over HTTPS, orchestra's credential helper, and nothing
    else.

    The helper is repository-local rather than global for two reasons. `gh auth setup-git` writes
    `~/.gitconfig`, which every concurrent task shares. And the sandboxed agent needs a helper too —
    it pushes from inside the sandbox with the `GH_TOKEN` that `Sandbox` injects for its own task,
    and the repository is mounted while `~/.gitconfig` may not be. It is installed under
    `credentialConfigKey`, so it only ever fires for github.com remotes.

    An agent has had `.git` read-write. What it may have left there for the daemon's next git to
    find — `include.path`, `core.worktree` pointing the next `git clean -fd` at the operator's home,
    a filter driver the next checkout runs, an askpass or credential helper, a remote URL of its
    choosing — is in this file or in one this file names, so the file is replaced rather than
    edited. So are the other places git reads configuration-like state from a repository:
    `config.worktree`, `info/attributes` and `objects/info/alternates`.

    Reading the old file runs nothing: `git config --file` reads one file and follows no includes.
    The new one is written next to it and renamed over it, so a failure half way leaves the old
    one, never a truncated one, and a `config` that is a symlink is replaced, not written through.
    A repository that is not one orchestra can work in (`isGitRepo`) — a `.git` that is a link, or
    that holds one — is refused: the removals below would follow a linked `info` or `objects`.

    `alternates`, when given, is written back as the one entry of `objects/info/alternates` once
    the old file is gone: the object store of the cache clone a per-task checkout borrows from
    (`ensureTaskCheckout`). The daemon names it; nothing an agent wrote there survives. -/
def resetLocalConfig (path : System.FilePath) (fork upstream : Repository)
    (alternates : Option System.FilePath := none) : IO Unit := do
  unless ← isGitRepo path do
    throw (.userError s!"{path} is not a repository orchestra can work in (a `.git` that is not a \
plain directory, or that holds a symlink or a special file); refusing to touch it")
  let gitDir := path / ".git"
  let cfg := gitDir / "config"
  let fresh := gitDir / "config.orchestra-new"
  removeTree fresh
  let set (k v : String) : IO Unit := runGit' #["config", "--file", fresh.toString, k, v]
  for k in keptLocalConfig do
    match ← (try some <$> runGit #["config", "--file", cfg.toString, "--get", k]
             catch _ => pure none) with
    | some v => set k v
    | none   => pure ()
  set "core.bare" "false"
  set "remote.origin.url" (githubUrl fork)
  set "remote.origin.fetch" "+refs/heads/*:refs/remotes/origin/*"
  set "remote.upstream.url" (githubUrl upstream)
  set "remote.upstream.fetch" "+refs/heads/*:refs/remotes/upstream/*"
  set credentialConfigKey credentialHelperScript
  IO.FS.rename fresh cfg
  for extra in [gitDir / "config.worktree", gitDir / "info" / "attributes",
                gitDir / "objects" / "info" / "alternates"] do
    removeTree extra
  if let some objects := alternates then
    IO.FS.createDirAll (gitDir / "objects" / "info")
    IO.FS.writeFile (gitDir / "objects" / "info" / "alternates") s!"{objects}\n"

/-- Fetch the upstream's branches and tags into `path`, by URL rather than by remote name: what the
    daemon fetches is decided here, not by a `remote.upstream.*` an agent may have edited since
    `resetLocalConfig` last wrote it. -/
private def fetchUpstream (path : System.FilePath) (url : String) (token : Option String) :
    IO Unit :=
  runGit' #["fetch", "--quiet", "--no-write-fetch-head", url, "+refs/heads/*:refs/remotes/upstream/*",
            "+refs/tags/*:refs/tags/*"] path token

/--
Ensure the fork is cloned and the upstream remote is configured.
Returns the path to the local repository.
When `interactive` is false (e.g. queue mode), user prompts are suppressed and
an error is thrown instead.
Cloning is performed via `gh repo clone`; `token`, when given, authenticates it and every
subsequent network operation through this invocation's environment only. Passing `none`
falls back to whatever ambient `gh` credentials exist, which is only appropriate for
single-task CLI commands. `some ""` is anonymous: a plain `git clone`, and no credential at all
(`tokenEnv`, `credentialArgs`), which reaches public repositories only.
`forkToken` is what the fork's clone runs with instead, when it differs from the upstream's: a
task whose App installation is on the fork's owner fetches an upstream it may not see with the PAT
(`TaskRunner.TaskGitHubAuth`).
-/
def ensureCloned (fork upstream : Repository) (interactive : Bool := true)
    (token : Option String := none) (forkToken : Option String := token) :
    IO System.FilePath := do
  let base ← workDir
  let repoPath := base / fork.owner / fork.name
  let clone : IO Unit := do
    removeTree repoPath
    IO.FS.createDirAll repoPath
    -- `gh` has no anonymous mode: without a token it falls back to the login in
    -- `~/.config/gh`, which is not ours to spend. An anonymous clone is git's own, over HTTPS.
    if forkToken == some "" then
      runGit' #["clone", "--quiet", githubUrl fork, repoPath.toString] (token := forkToken)
    else
      runGh' #["repo", "clone", fork.toString, repoPath.toString] (token := forkToken)
  if ← repoPath.pathExists then
    let entries ← repoPath.readDir
    if entries.isEmpty then
      -- Empty directory left over from a failed clone: remove and retry
      IO.println s!"  Directory '{repoPath}' is empty; removing and re-cloning..."
      clone
    -- Not one orchestra can work in: debris, or a `.git` that is a link or points elsewhere
    -- (`isGitRepo`). `orchestra interactive` runs its agent in this clone.
    else if !(← isGitRepo repoPath) then
      if !interactive then
        throw (IO.userError s!"Directory '{repoPath}' exists but is not a valid git repository. Remove it manually and try again.")
      IO.eprint s!"Directory '{repoPath}' exists but is not a valid git repository.\nDelete it and re-clone? [y/N] "
      let stdin ← IO.getStdin
      let answer := (← stdin.getLine).trimAscii.toString.toLower
      if answer == "y" || answer == "yes" then
        clone
      else
        throw (IO.userError s!"Directory '{repoPath}' is not a valid git repository. Remove it manually and try again.")
  else
    clone
  -- An existing clone may be one an agent worked in (`orchestra interactive` runs it in the cache
  -- clone itself), so its configuration is rewritten rather than trusted: the remotes come back as
  -- the fork and the upstream over HTTPS, with orchestra's credential helper, and nothing an agent
  -- planted survives. See `resetLocalConfig`.
  resetLocalConfig repoPath fork upstream
  -- Fetch upstream to keep remote tracking branches up to date
  IO.println "  Fetching upstream..."
  fetchUpstream repoPath (githubUrl upstream) token
  return repoPath

/-- Path for the main clone of a fork repository. -/
def clonePath (fork : Repository) : IO System.FilePath := do
  return (← workDir) / fork.owner / fork.name

/-- Path of task slot `slot` for a fork repository. -/
def slotPath (fork : Repository) (slot : Nat) : IO System.FilePath := do
  return (← workDir) / fork.owner / s!"{fork.name}-slot-{slot}"

/-- File recording which task's working tree currently sits in a slot.

    Beside the slot (`<slot>.occupant`), not in it: the slot is the agent's to write, `.git`
    included, and a marker inside it would be one the agent could replace with a link that the
    daemon's next write follows (see `writeFileReplacing`). An older daemon kept it in
    `.git/orchestra-occupant`, which is no longer read: such a slot reads as having no recorded
    occupant, and a continuation onto it resets rather than resumes — the safe direction. -/
private def slotOccupantPath (slot : System.FilePath) : System.FilePath :=
  System.FilePath.mk (slot.toString ++ ".occupant")

/-- Where `RepoConfig.runInitIfNeeded` records that the repository's `init.sh` has run for the tree
    at `tree`: beside it (`<tree>.orchestra-initialized`), for the same reason as the occupant. -/
def initMarkerPath (tree : System.FilePath) : System.FilePath :=
  System.FilePath.mk (tree.toString ++ ".orchestra-initialized")

/-- Read an occupant marker.

    `none` covers a slot that does not exist yet, one created before this bookkeeping existed,
    and one whose marker could not be read — all of which mean the same thing to a caller: do
    not assume the tree is anybody's in particular. -/
private def readOccupant (path : System.FilePath) : IO (Option String) := do
  try
    let s := (← IO.FS.readFile path).trimAscii.toString
    return if s.isEmpty then none else some s
  catch _ => return none

/-- The task whose working tree currently sits in slot `slot` of `fork`, if it is known. -/
def slotOccupant (fork : Repository) (slot : Nat) : IO (Option String) := do
  readOccupant (slotOccupantPath (← slotPath fork slot))

/-- Record `occupant` as the owner of the tree now sitting in `slot`. -/
private def setSlotOccupant (slot : System.FilePath) (occupant : Option String) : IO Unit := do
  let path := slotOccupantPath slot
  try
    match occupant with
    | some o => writeFileReplacing path o
    | none   => removeTree path
  catch e =>
    -- Losing the marker is not fatal on its own: a slot with no recorded occupant reads as
    -- "provenance unknown", which makes a later continuation reset rather than resume — the
    -- safe direction.
    if occupant.isSome then
      IO.eprintln s!"  Warning: could not record the slot occupant in {slot}: {e}"

/-- Which slot a task runs in, and what should become of the tree already sitting there. -/
structure SlotAssignment where
  /-- Index of the per-repo clone slot. -/
  slot : Nat
  /-- Identifier stamped into the slot once it is prepared, naming this task as the owner of
      the working tree it leaves behind. A later continuation checks it before concluding the
      tree is still the one its predecessor left. -/
  occupant : Option String := none
  /-- When set, keep the working tree instead of resetting it — but only if the slot's
      recorded occupant is still this identifier. Slots are reused across tasks, so a
      predecessor's slot being *free* is not evidence that its tree is still there: an
      unrelated task may have taken the slot and reset it in between. Resuming onto that
      tree would hand the agent someone else's branch and working state while its context
      describes edits that are gone. -/
  resumeFrom : Option String := none
  deriving Inhabited

/-- Serialises first-time creation of the shared cache clone: two tasks starting at once
    on a never-cloned repository would otherwise both run `gh repo clone` into the same
    directory. Held only around the existence check, the configuration rewrite and the clone
    itself, so a repository that is already cloned blocks for a few local `git config` runs. -/
private initialize cloneMutex : Std.BaseMutex ← Std.BaseMutex.new

/-- Ensure the shared cache clone for `fork` exists, and return its path.

    Unlike `ensureCloned` this does not fetch when the clone is already present. The queue
    never works in the cache clone — it exists only as an object source for `ensureSlot`'s
    `git clone --local` — and every slot fetches `upstream` itself, so refreshing here
    would only add ref-lock contention between parallel tasks in order to retrieve objects
    the slot's own fetch retrieves anyway.

    The cache clone is keyed by `fork` alone, whoever's task it was made or used for. After a task
    whose upstream is private and fetched with the PAT (`TaskRunner.TaskGitHubAuth`), it holds that
    upstream's objects and `refs/remotes/upstream/*`. What keeps them from a later task on the same
    fork that may not read the upstream is the order here: a slot or task checkout made from the
    cache clone reaches an agent only after `resetSlot` has fetched the upstream with that task's
    own token, and that fetch fails for a task the PAT is not vouched for, so the task fails before
    its agent starts. Confidentiality relies on this; a change that hands an agent a tree from the
    cache clone without that fetch must keep the upstream's objects out of it some other way. -/
private def ensureCacheClone (fork upstream : Repository) (token : Option String)
    (forkToken : Option String := token) : IO System.FilePath := do
  let mainPath ← clonePath fork
  cloneMutex.lock
  try
    -- Re-checked under the lock: another worker may have cloned it while we waited. An existing
    -- clone is not trusted either: `orchestra interactive` runs an agent in it, and every slot is
    -- `git clone --local`d from it, so its configuration is rewritten as a slot's is. That is a
    -- handful of local `git config` runs, and the rename keeps a concurrent clone from it seeing
    -- half a file.
    if ← isGitRepo mainPath then
      resetLocalConfig mainPath fork upstream
      return mainPath
    -- Anything else at the path — debris from an interrupted clone, or a clone whose `.git` an
    -- agent planted a link in (`isGitRepo`) — is removed and cloned afresh, as `ensureSlot` does
    -- with a slot. Nothing of it is used: what it holds is in the fork.
    if (← pathKind mainPath).isSome then
      IO.println s!"  Removing {mainPath}, which is not a repository orchestra can work in; re-cloning..."
      removeTree mainPath
    ensureCloned fork upstream (interactive := false) (token := token) (forkToken := forkToken)
  finally
    cloneMutex.unlock

/-- The upstream's default branch and the commit at its tip, as the upstream at `url` says now:
    `git ls-remote --symref <url> HEAD`.

    Asked of the upstream rather than read from the clone's refs. `refs/remotes/origin/HEAD` and
    `refs/remotes/upstream/*` are files in a `.git` an agent has had read-write, and a slot whose
    `origin/HEAD` an agent pointed at a branch of its own would otherwise base the next task — and
    take the repository's scripts (`snapshotScripts`) — from a commit the agent wrote. -/
def upstreamHead (path : System.FilePath) (url : String) (token : Option String := none) :
    IO (String × String) := do
  let out ← runGit #["ls-remote", "--symref", url, "HEAD"] path token
  let lines := out.splitOn "\n"
  let branch? := lines.findSome? fun line =>
    if line.startsWith "ref: refs/heads/" then
      some ((line.drop 16).toString.takeWhile (· != '\t')).toString
    else none
  let sha? := lines.findSome? fun line =>
    match line.splitOn "\t" with
    | [sha, "HEAD"] => if sha.startsWith "ref:" then none else some sha
    | _ => none
  match branch?, sha? with
  | some b, some c =>
    unless !b.isEmpty && c.length ≥ 40 && c.all (fun ch => ch.isDigit || ('a' ≤ ch && ch ≤ 'f')) do
      throw (.userError s!"the upstream's HEAD is not a branch at a commit: {out}")
    return (b, c)
  | _, _ => throw (.userError s!"could not determine the upstream's default branch from: {out}")

/-- Bring a task slot, or any clone the daemon prepares for a task, back to a clean state on an
    up-to-date default branch of the upstream at `url`.

    Deliberately `git clean -fd` *without* `-x`: reusing slots rather than recreating them
    exists precisely so that gitignored build output (`.lake/`, `target/`, `node_modules/`)
    survives between tasks. The previous task's tracked modifications and untracked scratch
    files do not.

    Every git here is `runGit`'s, so nothing the previous task's agent left in `.git` runs; the
    caller has already rewritten the configuration (`resetLocalConfig`). A `.git` holding a link or
    a special file is refused here as well (`isGitRepo`): the fetch and the ref updates below would
    write through it. -/
def resetSlot (slotPath : System.FilePath) (url : String) (token : Option String := none) :
    IO Unit := do
  unless ← isGitRepo slotPath do
    throw (.userError s!"{slotPath} is not a repository orchestra can work in (a `.git` that is \
not a plain directory, or that holds a symlink or a special file); refusing to reset it")
  -- Discard the previous task's work before switching branches: a leftover untracked file
  -- that also exists on the target branch would otherwise abort the checkout.
  try runGit' #["reset", "--hard"] slotPath catch _ => pure ()
  try runGit' #["clean", "-fd"] slotPath catch _ => pure ()
  -- A failed fetch is fatal rather than a warning: everything below bases the task on
  -- `upstream/<default>`, so continuing would silently start work from whatever commit the
  -- slot last saw — for a task that will open a pull request, branching off a week-old base
  -- is worse than not running at all.
  let (branch, _) ← try upstreamHead slotPath url token
    catch e => throw (.userError s!"could not determine the default branch of the upstream for \
{slotPath}; refusing to start a task on an unknown base commit: {e}")
  fetchUpstream slotPath url token
  -- `-B` rather than `--detach`: a slot is an independent clone with its own ref namespace, so
  -- the real branch can be checked out without colliding with any other slot, and the agent sees
  -- an ordinary repository on the default branch. The start point is the ref the fetch just
  -- forced, so it is the upstream's whatever the agent had made of it.
  runGit' #["checkout", "--force", "-B", branch, s!"refs/remotes/upstream/{branch}"] slotPath

/-- Point a clone made from the cache at the fork and the upstream, with the credential helper
    every checkout orchestra prepares carries, and nothing else (`resetLocalConfig`). Shared by the
    pooled slots and by the per-task checkouts of a backend that keeps workspaces itself; the
    latter pass the cache's object store they borrow from as `alternates`. -/
private def configureClone (fork upstream : Repository) (path : System.FilePath)
    (alternates : Option System.FilePath := none) : IO Unit :=
  resetLocalConfig path fork upstream alternates

/-- Ensure task slot `slot` of `fork` exists and is clean, and return its path.

    A slot is an independent clone with its own `.git`, and therefore its own ref
    namespace: two concurrent tasks on one repository can create identically named
    branches without git refusing, which is what a shared worktree layout cannot offer.
    Its objects are copies of the cache clone's, not hard links to them (`--no-hardlinks`), so
    nothing written in a slot can change the cache every later task is cloned from.

    Slots are reused across tasks rather than created per task so that gitignored build
    output survives; see `resetSlot`.

    `assign.resumeFrom` keeps the working tree exactly as the previous task left it. The queue
    passes this for a `continuesFrom` entry, whose agent resumes a conversation full of
    references to files it had just edited and would otherwise wake up to a wiped tree. The
    tree is only kept when the slot's recorded occupant still matches; see `SlotAssignment`. -/
def ensureSlot (fork upstream : Repository) (assign : SlotAssignment)
    (token : Option String := none) (forkToken : Option String := token) :
    IO System.FilePath := do
  let slot := assign.slot
  let mainPath ← ensureCacheClone fork upstream token forkToken
  let sPath ← slotPath fork slot
  -- `objects`: a slot whose object files are hard links into the cache — one an older orchestra
  -- cloned — is cloned again, once, so that it stops sharing them.
  if ← isGitRepo sPath (objects := true) then
    IO.println s!"  Reusing slot {slot} at {sPath}"
  else
    -- A directory that is not a repository is debris from an interrupted clone, or a slot that
    -- shares files with another; it cannot be reused and `git clone` refuses to write into it.
    if ← sPath.pathExists then
      IO.println s!"  Removing slot directory {sPath}, which cannot be reused..."
      removeTree sPath
    IO.println s!"  Creating slot {slot} at {sPath}..."
    -- `--no-hardlinks` copies the object files rather than linking them. A hard link would be
    -- the same inode as the cache clone's file, and the sandbox grants the slot `--rwx` by path,
    -- so an agent writing into `.git/objects` would be writing into the cache that every later
    -- task's slot is cloned from. `--shared` (alternates) would leave the cache's objects on the
    -- slot's path as well. A copy costs the size of the pack again on disk and about a second
    -- per 1 GiB of it in time (a 512 MiB pack: 1.25 s against 0.6–1 s linked); slots are
    -- pooled, so that is paid once per slot, not per task.
    runGit' #["clone", "--local", "--no-hardlinks", mainPath.toString, sPath.toString]
  -- Remote repair runs for reused slots too, not just freshly created ones. A slot whose
  -- `remote add upstream` failed after the clone succeeded, or one left by an older layout,
  -- would otherwise never grow the remote and fail every fetch from then on.
  configureClone fork upstream sPath
  -- A continuation only inherits the tree if the slot still holds *its predecessor's* tree.
  -- Slots are pooled and reset between tasks, so "the slot is free" is not the same claim.
  let keepTree ← match assign.resumeFrom with
    | none      => pure false
    | some pred =>
      match ← slotOccupant fork slot with
      | some cur =>
        if cur == pred then pure true
        else do
          IO.eprintln s!"  Warning: slot {slot} was last used by {cur}, not {pred}; \
resetting it. The resumed agent will not find the working tree its session refers to."
          pure false
      | none => do
        IO.eprintln s!"  Warning: slot {slot} has no recorded occupant, so the tree {pred} \
left cannot be confirmed; resetting it. The resumed agent will not find the working tree \
its session refers to."
        pure false
  if keepTree then
    let pred := assign.resumeFrom.getD "?"
    IO.println s!"  Keeping slot {slot} as-is (continuation of {pred})"
  else
    resetSlot sPath (githubUrl upstream) token
  -- Stamped after preparation, so a task that dies during `resetSlot` does not leave the slot
  -- claiming to hold a tree it never produced.
  setSlotOccupant sPath assign.occupant
  return sPath


/-- The object store of the cache clone at `mainPath`: what a per-task checkout borrows
    (`ensureTaskCheckout`). -/
def cacheObjectsPath (mainPath : System.FilePath) : System.FilePath :=
  mainPath / ".git" / "objects"

/-- The object store of `fork`'s cache clone by its real path, with every link resolved: what a
    per-task checkout's `objects/info/alternates` names (`ensureTaskCheckout`), and what the task
    runner tells the backend the checkout borrows (`Exec.SessionSpec.borrowedObjects`). The real
    path, so that a data directory reached through a symlink names the same store in both. As
    configured when the store is not there to resolve. -/
def cacheObjectsDir (fork : Repository) : IO System.FilePath := do
  let objects := cacheObjectsPath (← clonePath fork)
  try IO.FS.realPath objects catch _ => pure objects

/-- Where a single task's checkout is prepared, for a backend that keeps the workspace itself
    (`Exec.Backend.persistentWorkspaces`). One directory per task rather than a pooled slot: the
    tree is only what the task's own workspace is filled from, and is removed when the task ends. -/
def taskCheckoutPath (fork : Repository) (taskId : String) : IO System.FilePath := do
  return (← workDir) / fork.owner / s!"{fork.name}-tasks" / taskId

/-- Where build output carried from one task chain to the next is kept for a repository, for the
    same backends (`TaskVolumes.seedPaths` in the kubernetes backend). -/
def seedPath (fork : Repository) : IO System.FilePath := do
  return (← workDir) / fork.owner / s!"{fork.name}-seed"

/-- Clone the cache clone at `mainPath` into `path` borrowing its objects (`git clone --shared`),
    and point the clone at `fork` and `upstream` (`configureClone`). `resetLocalConfig` removes
    every `alternates` it finds, and writes back only the cache's object store, by its real path:
    the one the backend staging the checkout expects (`cacheObjectsDir`), even when the data
    directory is reached through a symlink. -/
def cloneBorrowing (fork upstream : Repository) (mainPath path : System.FilePath) : IO Unit := do
  runGit' #["clone", "--local", "--shared", mainPath.toString, path.toString]
  configureClone fork upstream path
    (alternates := some (← IO.FS.realPath (cacheObjectsPath mainPath)))

/-- A fresh checkout of `fork` for task `taskId`, on an up-to-date default branch: what `ensureSlot`
    produces for a reset slot, without the pool. A leftover directory of the same name — a task
    that died before it was removed — is replaced.

    It borrows the cache clone's objects instead of holding a copy of them: `git clone --shared`,
    which records the cache's object store in `objects/info/alternates` and copies nothing. What the
    checkout's own git adds — the upstream's newer commits — lands in its own `objects/`; git never
    writes into an alternate. A pack the size of mathlib4's is then on the daemon's disk once, not
    once per task (measured on a 512 MiB pack: the clone's `.git` takes 172 KiB against 512 MiB
    copied, and is made in 12–16 ms against 0.8–1.2 s).

    That is safe here and would not be in a slot. Only a backend that keeps workspaces itself
    (`Exec.Backend.persistentWorkspaces`, the kubernetes backend with task volumes) asks for such
    a checkout, and no agent ever runs on this machine with it: the checkout is copied into the
    pod (`Exec.Kubernetes.stageIn`, which copies the borrowed objects in as well, so the pod's
    repository is whole and borrows nothing), and what comes back out never includes `.git`
    (`unpackFromPod` with `dropGit`). The checkout's `.git` is written by the daemon's own git
    alone, which reads an alternate and never writes one; so is the cache, except on a host where
    `orchestra interactive` or `orchestra run` works in it locally. The cache is not fetched again
    once it exists (`ensureCacheClone`): what is newer lands in each checkout's own objects, and a
    fetch of the daemon's never repacks or prunes the store under its borrowers. A pooled slot is
    granted to an agent on this machine read-write, by path; one that borrowed from the cache
    would need the cache's object store granted to the agent too, and so slots keep copies
    (`ensureSlot`). -/
def ensureTaskCheckout (fork upstream : Repository) (taskId : String)
    (token : Option String := none) (forkToken : Option String := token) : IO System.FilePath := do
  let mainPath ← ensureCacheClone fork upstream token forkToken
  let path ← taskCheckoutPath fork taskId
  removeTree path
  if let some parent := path.parent then IO.FS.createDirAll parent
  IO.println s!"  Preparing a checkout for {taskId} at {path}..."
  cloneBorrowing fork upstream mainPath path
  resetSlot path (githubUrl upstream) token
  return path

/-! ## A task's checkout at a commit (`Config.CheckoutSpec`)

A task that names a commit is never prepared in a pooled slot. Everything about it is built from a
repository only the daemon ever touches, fetched from the upstream's URL for this task alone:

1. `prepareCheckoutSource` makes that repository (`<fork>-tasks/<task>.src`), fetches the upstream's
   branches and the `fetch_ref` into it, checks that the commit is reachable from what it just
   fetched, and copies the default branch's `.orchestra/` (and `.agent/`) into
   `<fork>-tasks/<task>.config`, which is what the task's configuration and hooks are read from.
2. `buildCheckoutTree` makes the tree the task runs in (`<fork>-tasks/<task>`) from that source: an
   ordinary repository with the upstream's branches on a detached `HEAD` at the commit, or with
   `isolate`, one holding the commit and its history and nothing else (`isolateCheckout`).

Why not the slot. A slot is mounted into the agent's sandbox read-write whenever a task is not
read-only, and survives from one task to the next, so anything in it may have been written by an
earlier agent: a ref under `refs/remotes/upstream/` that makes a fork-only commit look like the
upstream's, a `refs/replace/` or an `info/grafts` that rewrites which commits are a commit's parents
— and with them what a pack built from it contains — a hook that runs on the next checkout, a
`url.*.insteadOf` that sends a fetch elsewhere. A repository made for one task and never granted to
any agent has none of those, and every `git` run against it is also told to ignore replacements,
grafts, hooks and every configuration file but its own (`runGit`).

Why the configuration comes from the default branch. A commit named by an API client or an agent
carries an `.orchestra/` of its author's choosing, and `init.sh`, `before.sh`, `validation.sh` and
`after.sh` run outside the agent's sandbox, and `execution.image` decides where it runs. The task
reviews the commit; it runs under the upstream's own configuration.

Costs: the source is a fresh fetch of the upstream's history over the network for each such task,
which for a large repository is a large pack, and the tree starts without the gitignored build
output a reused slot would have kept. -/

/-- The daemon-only source repository of task `taskId`'s checkout. -/
def checkoutSourcePath (fork : Repository) (taskId : String) : IO System.FilePath :=
  taskCheckoutPath fork s!"{taskId}.src"

/-- Where the default branch's `.orchestra/` of task `taskId` is copied, for every task with a
    repository (`prepareCheckoutSource` for a checkout task, `prepareScripts` for any other). Beside
    the per-task checkout, under `<fork>-tasks/`, which no agent is granted. -/
def checkoutConfigPath (fork : Repository) (taskId : String) : IO System.FilePath :=
  taskCheckoutPath fork s!"{taskId}.config"

/-- The scratch directory a task with a repository gets instead of the shared `/tmp`, on a backend
    that runs the agent on this machine. -/
def checkoutTmpPath (fork : Repository) (taskId : String) : IO System.FilePath :=
  taskCheckoutPath fork s!"{taskId}.tmp"

/-- Everything a checkout task leaves: its tree, its source, its configuration copy and its
    scratch directory. -/
def removeCheckoutDirs (fork : Repository) (taskId : String) : IO Unit := do
  for p in [← taskCheckoutPath fork taskId, ← checkoutSourcePath fork taskId,
            ← checkoutConfigPath fork taskId, ← checkoutTmpPath fork taskId,
            initMarkerPath (← taskCheckoutPath fork taskId)] do
    try removeTree p
    catch e => IO.eprintln s!"  Warning: could not remove {p}: {e}"

private def freshDir (p : System.FilePath) : IO Unit := do
  removeTree p
  IO.FS.createDirAll p

/-! ## The repository's scripts, from the default branch

`init.sh`, `before.sh`, `validation.sh`, `after.sh` and `config.json` are never read from a task's
tree: the tree is the agent's to write, `.orchestra/` included, and a task checked out at a pull
request's head or some other commit carries whatever `.orchestra/` that commit's author wrote. They
are copied out of the default branch's tip, as the upstream names it, into a directory only the
daemon writes (`Repo.checkoutConfigPath`), before any agent runs; `RepoConfig` reads them from there
and nowhere else. One mechanism for every task: a checkout task's copy comes out of its daemon-only
source repository (`prepareCheckoutSource`), every other task's out of its slot or clone
(`snapshotScripts`).

A slot's object store is as much the agent's as the rest of `.git`: an agent could rewrite the
object file of the blob holding `validation.sh`, and git reads an object without checking that its
contents still hash to its name. So the copy is made by reading each object it needs — the commit,
the trees down to `.orchestra/`, every blob in it — checking it hashes to the name it was asked for
by, and writing out *those* bytes (`readVerified`). Nothing an agent did to the store, the refs, the
configuration or the replacement refs can change what comes out without breaking a hash. -/

/-- Lowercase hex of `bytes`. -/
private def hexOf (bytes : ByteArray) : String := Id.run do
  let digits := "0123456789abcdef".toList.toArray
  let mut out := ""
  for b in bytes.toList do
    out := out.push digits[b.toNat / 16]! |>.push digits[b.toNat % 16]!
  return out

/-- Object `oid` of type `ty` in `repo`, read whole and checked to hash to `oid`. -/
private def readVerified (repo : System.FilePath) (oid ty : String) : IO ByteArray := do
  -- Named, not discovered: `repo` may be a bare repository (`prepareCheckoutSource`'s), which
  -- `safe.bareRepository=explicit` only lets git use when it is told to.
  let gitDir := if (← Utils.pathKind (repo / ".git")) == some .dir then repo / ".git" else repo
  let g := #["--git-dir", gitDir.toString]
  let bytes ← runGitBytes (g ++ #["cat-file", ty, oid]) repo
  let h ← runGitBytes (g ++ #["hash-object", "-t", ty, "--literally", "--stdin"]) repo bytes
  let h := (String.fromUTF8? h).getD "" |>.trimAscii.toString
  unless h == oid do
    throw (.userError s!"object {oid} in {repo} does not hash to its name (got {h}); refusing to \
take the repository's scripts from a tampered object store")
  return bytes

/-- One entry of a tree object. -/
private structure TreeEntry where
  mode : String
  name : String
  oid : String

/-- Parse a raw tree object whose object names are `hashLen` bytes long. -/
private def parseTree (bytes : ByteArray) (hashLen : Nat) : Except String (Array TreeEntry) := do
  let mut out := #[]
  let mut i := 0
  let n := bytes.size
  while i < n do
    let mut j := i
    while j < n && bytes[j]! != 0x20 do j := j + 1
    let mut k := j + 1
    while k < n && bytes[k]! != 0 do k := k + 1
    if k + 1 + hashLen > n then throw "truncated tree entry"
    let some mode := String.fromUTF8? (bytes.extract i j) | throw "bad mode"
    let some name := String.fromUTF8? (bytes.extract (j + 1) k) | throw "a name that is not UTF-8"
    out := out.push { mode, name, oid := hexOf (bytes.extract (k + 1) (k + 1 + hashLen)) }
    i := k + 1 + hashLen
  return out

/-- Write the tree `treeOid` of `repo` out into `dest`, every object verified (`readVerified`):
    directories, files (executable where git says so), symlinks; submodules skipped. -/
private partial def writeTree (repo : System.FilePath) (treeOid : String) (dest : System.FilePath)
    (depth : Nat := 0) : IO Unit := do
  if depth > 32 then throw (.userError s!"{dest}: nested too deep")
  IO.FS.createDirAll dest
  let entries ← IO.ofExcept ((parseTree (← readVerified repo treeOid "tree") (treeOid.length / 2)).mapError
    fun e => IO.userError s!"tree {treeOid}: {e}")
  for e in entries do
    if e.name.isEmpty || e.name == "." || e.name == ".." || e.name.any (fun c => c == '/' || c == '\x00') then
      throw (.userError s!"tree {treeOid} names an entry {e.name.quote}")
    let path := dest / e.name
    match e.mode with
    | "40000" => writeTree repo e.oid path (depth + 1)
    | "100644" | "100755" | "100664" =>
      IO.FS.writeBinFile path (← readVerified repo e.oid "blob")
      let x := e.mode == "100755"
      IO.setAccessRights path
        { user := { read := true, write := true, execution := x }
          group := { read := true, execution := x }
          other := { read := true, execution := x } }
    | "120000" =>
      let some target := String.fromUTF8? (← readVerified repo e.oid "blob")
        | throw (.userError s!"{path}: a symlink whose target is not UTF-8")
      let out ← IO.Process.output { cmd := "ln", args := #["-s", "--", target, path.toString] }
      unless out.exitCode == 0 do throw (.userError s!"{path}: {out.stderr}")
    | _ => pure ()

/-- Copy the repository's script directory — `.orchestra/`, or the legacy `.agent/` — as commit
    `commit` of `repo` has it, into `dest/.orchestra` (or `dest/.agent`), every object verified.
    `dest` is emptied first. Returns which of the two it was; `none` when the commit has neither,
    leaving `dest` empty. Throws on a symlink in the copy that leads outside it: the hooks are run
    from here, and such a link would run a file the copy does not hold under a trusted name. -/
def copyScripts (repo : System.FilePath) (commit : String) (dest : System.FilePath) :
    IO (Option String) := do
  removeTree dest
  IO.FS.createDirAll dest
  let commitBytes ← readVerified repo commit "commit"
  let header := (String.fromUTF8? (commitBytes.extract 0 (min commitBytes.size 200))).getD ""
  let some rootTree := (header.splitOn "\n").head?.bind fun l =>
      if l.startsWith "tree " then some (l.drop 5).toString else none
    | throw (.userError s!"commit {commit} names no tree")
  let entries ← IO.ofExcept ((parseTree (← readVerified repo rootTree "tree") (rootTree.length / 2)).mapError
    fun e => IO.userError s!"tree {rootTree}: {e}")
  for name in [".orchestra", ".agent"] do
    if let some e := entries.find? (fun e => e.name == name && e.mode == "40000") then
      writeTree repo e.oid (dest / name)
      refuseEscapingSymlinks dest s!"the default branch's {name}/"
      return some name
  return none

/-- Copy the repository's scripts, as the tip of the upstream's default branch has them, out of
    the clone at `path` into `dest` (`copyScripts`). The upstream at `url` is asked which branch and
    commit that is (`upstreamHead`), and the commit fetched if the clone does not have it yet.
    Returns which script directory the default branch has, if any. -/
def snapshotScripts (path : System.FilePath) (url : String) (dest : System.FilePath)
    (token : Option String := none) : IO (Option String) := do
  let (branch, commit) ← upstreamHead path url token
  unless ← gitOk #["cat-file", "-e", s!"{commit}^\{commit}"] path do
    try runGit' #["fetch", "--quiet", "--no-tags", "--no-write-fetch-head", url,
          s!"+refs/heads/{branch}:refs/remotes/upstream/{branch}"] path token
    catch _ => pure ()
    -- The branch moved on between the two questions: ask for the commit itself.
    unless ← gitOk #["cat-file", "-e", s!"{commit}^\{commit}"] path do
      runGit' #["fetch", "--quiet", "--no-tags", "--no-write-fetch-head", url, commit] path token
  copyScripts path commit dest

/-- Copy the default branch's scripts for task `taskId`, which works in the clone at `repoPath`,
    into `checkoutConfigPath` (`snapshotScripts`), and return that directory: what `RepoConfig`
    reads the task's configuration and hooks from. `url` is the upstream's, unless a test points it
    at a repository on this disk. -/
def prepareScripts (fork upstream : Repository) (taskId : String) (repoPath : System.FilePath)
    (token : Option String := none) (url : Option String := none) : IO System.FilePath := do
  let config ← checkoutConfigPath fork taskId
  try
    discard <| snapshotScripts repoPath (url.getD (githubUrl upstream)) config token
  catch e =>
    try removeTree config catch _ => pure ()
    throw (.userError s!"could not take the repository's scripts from its default branch: {e}")
  return config

/-- Make the daemon-only repository at `source` for a checkout of `spec`, fetched from `url`, and
    copy the upstream default branch's `.orchestra/` and `.agent/` into `config`. Throws, naming the
    commit, when it is not to be had — a task that asked for a commit and ran on another would
    review the wrong code or see the answer it is being scored against.

    The commit has to be **reachable from what this fetch wrote**: the `fetch_ref`, or without one
    one of the upstream's branches. That is what makes a commit named by an API client or an agent
    safe to check out: it can only ever name code the upstream has published. It is never fetched
    by name alone, which git would skip if the object were already local; here nothing is local to
    begin with, but the rule is the one that holds wherever the objects came from. -/
def prepareCheckoutSource (url : String) (spec : CheckoutSpec) (source config : System.FilePath)
    (token : Option String := none) : IO Unit := do
  let sha := spec.commit
  freshDir source
  runGit' #["init", "--quiet", "--bare", source.toString]
  let symref ← try runGit #["--git-dir", source.toString, "ls-remote", "--symref", url, "HEAD"] source token
    catch e => throw (.userError s!"checkout: could not reach the upstream: {e}")
  let some defaultBranch := (symref.splitOn "\n").findSome? fun line =>
      if line.startsWith "ref: refs/heads/" then
        some ((line.drop 16).toString.takeWhile (· != '\t')).toString
      else none
    | throw (.userError "checkout: the upstream names no default branch")
  let heads := "refs/orchestra/fetch/heads"
  let refspecs := #[s!"+refs/heads/*:{heads}/*"] ++
    (spec.fetchRef.map (fun r => #[s!"+{r}:refs/orchestra/fetch/ref"])).getD #[]
  let source' := spec.fetchRef.getD "the upstream's branches"
  try runGit' (#["--git-dir", source.toString, "fetch", "--quiet", "--no-tags", "--no-write-fetch-head", url] ++ refspecs) source token
  catch e => throw (.userError s!"checkout: could not fetch {source'} to find commit {sha}: {e}")
  let present ← gitOk #["--git-dir", source.toString, "cat-file", "-e", s!"{sha}^\{commit}"] source
  let reachable ← if !present then pure false else match spec.fetchRef with
    | some _ => gitOk #["--git-dir", source.toString, "merge-base", "--is-ancestor", sha, "refs/orchestra/fetch/ref"] source
    | none => do
      let refs ← runGit #["--git-dir", source.toString, "for-each-ref", "--format=%(refname)", s!"--contains={sha}",
        s!"{heads}/"] source
      pure !refs.isEmpty
  unless reachable do
    throw (.userError s!"checkout: commit {sha} is not reachable from {source'} on the upstream; \
the task asked to run on it and will not run on anything else")
  -- The upstream's own configuration, never the commit's: the same copy every task gets.
  let tip ← runGit #["--git-dir", source.toString, "rev-parse", "--verify", s!"{heads}/{defaultBranch}^\{commit}"] source
  discard <| copyScripts source tip config
  IO.println s!"  Verified {sha} against {source'}; configuration from {defaultBranch}"

/-- Make `dest` a repository of its own holding the commit `commit` of `source` and nothing else:
    every object reachable from it, a detached `HEAD` on it, and no refs, no reflog, no
    `FETCH_HEAD` or `ORIG_HEAD` — so `git log --all`, `git branch -a`, `git tag` and `git reflog`
    reach nothing that came after it, and neither does `git cat-file --batch-all-objects`. What
    came *before* it is still there, through its parents: that is the history the commit has, and
    a task that sees the commit sees how it was reached.

    Filled by a fetch over the local path, which runs `upload-pack` on `source` with the hardened
    environment: a pack of what is reachable from the commit, with no replacement or graft able to
    add a parent it does not have. -/
def isolateCheckout (source dest : System.FilePath) (commit : String) : IO Unit := do
  freshDir dest
  let format ← try runGit #["--git-dir", source.toString, "rev-parse", "--show-object-format"] source catch _ => pure "sha1"
  runGit' #["init", "--quiet", s!"--object-format={format}", dest.toString]
  let tmp := "refs/orchestra/isolate"
  runGit' #["--git-dir", source.toString, "update-ref", tmp, commit] source
  try
    runGit' #["fetch", "--no-tags", "--quiet", "--no-write-fetch-head", source.toString, tmp] dest
  finally
    try runGit' #["--git-dir", source.toString, "update-ref", "-d", tmp] source catch _ => pure ()
  runGit' #["checkout", "--detach", "--quiet", commit] dest
  let refs ← runGit #["for-each-ref", "--format=%(refname)"] dest
  for ref in refs.splitOn "\n" do
    unless ref.isEmpty do runGit' #["update-ref", "-d", ref] dest
  for f in ["FETCH_HEAD", "ORIG_HEAD"] do
    let p := dest / ".git" / f
    if ← p.pathExists then IO.FS.removeFile p
  try runGit' #["reflog", "expire", "--expire=now", "--all"] dest catch _ => pure ()
  let logs := dest / ".git" / "logs"
  removeTree logs
  let head ← runGit #["rev-parse", "HEAD"] dest
  unless head == commit do
    throw (.userError s!"checkout: the isolated checkout's HEAD is {head}, not {commit}")
  IO.println s!"  Isolated {commit} at {dest}: no other refs, no reflog"

/-- Make `dest` the tree task runs in, from the verified `source` (`prepareCheckoutSource`).

    With `isolate`, `isolateCheckout`. Otherwise an ordinary repository: the upstream's branches as
    `upstream/*`, the fork and the upstream as remotes with the credential helper a slot has, and a
    detached `HEAD` at the commit, checked to be it. -/
def buildCheckoutTree (fork upstream : Repository) (source dest : System.FilePath)
    (spec : CheckoutSpec) : IO Unit := do
  if spec.isolate then
    isolateCheckout source dest spec.commit
    return
  freshDir dest
  let format ← try runGit #["--git-dir", source.toString, "rev-parse", "--show-object-format"] source catch _ => pure "sha1"
  runGit' #["init", "--quiet", s!"--object-format={format}", dest.toString]
  let refspecs := #["+refs/orchestra/fetch/heads/*:refs/remotes/upstream/*"] ++
    (if spec.fetchRef.isSome then #["+refs/orchestra/fetch/ref:refs/orchestra/checkout"] else #[])
  runGit' (#["fetch", "--no-tags", "--quiet", "--no-write-fetch-head", source.toString] ++ refspecs) dest
  runGit' #["checkout", "--detach", "--quiet", "--force", spec.commit] dest
  try runGit' #["update-ref", "-d", "refs/orchestra/checkout"] dest catch _ => pure ()
  let head ← runGit #["rev-parse", "HEAD"] dest
  unless head == spec.commit do
    throw (.userError s!"checkout: HEAD is {head} after checking out {spec.commit}")
  runGit' #["remote", "add", "origin", githubUrl fork] dest
  configureClone fork upstream dest
  IO.println s!"  Checked out {spec.commit} at {dest} on a detached HEAD"

/-- Prepare task `taskId`'s checkout of `spec` from scratch (see the section docs) and return the
    tree it runs in and the directory its configuration is read from. `url` is the upstream's,
    unless a test points it at a repository on this disk. -/
def prepareCheckout (fork upstream : Repository) (taskId : String) (spec : CheckoutSpec)
    (token : Option String := none) (url : Option String := none) (buildTree : Bool := true) :
    IO (System.FilePath × System.FilePath) := do
  let source ← checkoutSourcePath fork taskId
  let config ← checkoutConfigPath fork taskId
  let tree ← taskCheckoutPath fork taskId
  try
    prepareCheckoutSource (url.getD (githubUrl upstream)) spec source config token
    -- Without a tree, for a continuation whose backend hands it its predecessor's workspace: an
    -- empty directory stands where the tree would, for what reads the path.
    if buildTree then buildCheckoutTree fork upstream source tree spec else freshDir tree
  catch e =>
    removeCheckoutDirs fork taskId
    throw e
  -- The source has served its purpose; only the tree and the configuration are used from here.
  try removeTree source catch _ => pure ()
  return (tree, config)

/-- Rewrite the configuration file of the git directory `gitDir` without its `include.*` and
    `includeIf.*` entries and without `extensions.worktreeConfig`, keeping everything else as it
    was, and remove `config.worktree`.

    For a git that has to run in a repository *before* `resetLocalConfig` can (`clearOrchestraRefs`,
    at startup, which does not know whose clone a slot is): any git reads the repository's own
    configuration, and with it every file an `include.path` names — which can be a FIFO in a shared
    `/tmp` that nobody ever writes to, so that the git, and daemon startup with it, hangs on the
    open. Reading the file here follows no include (`git config --file`), and `cleanGitDir` /
    `isGitRepo` have made sure it is a plain file. The new file is written beside it and renamed
    over it, as in `resetLocalConfig`.

    `config.worktree` is a second file git reads, with its own includes, once
    `extensions.worktreeConfig` is set (in a repository with `core.repositoryformatversion = 1`).
    It goes, as `resetLocalConfig` removes it, and so does the extension. -/
def dropConfigIncludes (gitDir : System.FilePath) : IO Unit := do
  removeTree (gitDir / "config.worktree")
  let cfg := gitDir / "config"
  unless (← pathKind cfg) == some .file do return
  let fresh := gitDir / "config.orchestra-new"
  removeTree fresh
  -- `-z`: each entry is `key\nvalue` and ends in a NUL, so a value with a newline in it stays one.
  let listed ← runGit #["config", "--file", cfg.toString, "--list", "-z"]
  let entries := (listed.splitOn "\x00").filter (!·.isEmpty) |>.map fun e =>
    match e.splitOn "\n" with
    | k :: rest => (k, if rest.isEmpty then none else some (String.intercalate "\n" rest))
    | [] => (e, none)
  let included (k : String) : Bool :=
    let k := k.toLower
    k.startsWith "include." || k.startsWith "includeif." || k == "extensions.worktreeconfig"
  unless entries.any (included ·.1) do return
  IO.FS.writeFile fresh ""
  for (k, v) in entries do
    unless included k do
      -- A key with no `=` is git's spelling of `true`.
      runGit' #["config", "--file", fresh.toString, "--add", k, v.getD "true"]
  IO.FS.rename fresh cfg

/-- How long `clearOrchestraRefs` lets each of its gits run. -/
def clearRefsTimeoutMs : Nat := 30000

/-- Remove every `refs/orchestra/*` a crash left in `repo`: the temporary refs a checkout uses
    while it runs, which nothing should find afterwards. Best effort.

    Run at startup over clones and checkouts agents have had, so it holds `repo` to what every other
    daemon-side git does: a non-bare repository orchestra can work in (`isGitRepo`), or a bare one
    (a checkout's `.src`) that is a real directory holding nothing but plain files and directories
    (`cleanGitDir`). Anything else is skipped. Its configuration loses its includes, and its
    `config.worktree`, first (`dropConfigIncludes`), and each git runs under a time limit. A ref deletion appends to `logs/HEAD` when `HEAD`
    points at the ref, and an agent can make it point there and link `logs/HEAD` anywhere.
    `--no-deref`, so a `refs/orchestra/*` that is a symbolic ref is what is deleted, not the branch
    it names. -/
def clearOrchestraRefs (repo : System.FilePath) : IO Unit := do
  try
    -- The repository at `repo` and no other: named by `--git-dir`, so git's discovery cannot climb
    -- out of a directory that is not one into an enclosing repository — a git-tracked `$HOME`.
    -- One step at a time: a `(← …)` inside `&&` runs whether or not the left side held, and
    -- `cleanGitDir` walks the whole tree.
    unless (← pathKind repo) == some .dir do return
    let mut gitDir := repo / ".git"
    if (← pathKind gitDir).isSome then
      unless ← isGitRepo repo do return
    else
      gitDir := repo
      unless (← pathKind (repo / "HEAD")) == some .file do return
      unless (← pathKind (repo / "objects")) == some .dir do return
      unless (← pathKind (repo / "commondir")).isNone do return
      unless ← cleanGitDir repo do return
    -- The agent's configuration is what the git below would read first, includes and all.
    dropConfigIncludes gitDir
    let g := #["--git-dir", gitDir.toString]
    -- And a time limit on every git, should git ever read some other file an agent can name:
    -- daemon start does not wait on one repository.
    let limit := some clearRefsTimeoutMs
    let refs ← runGit (g ++ #["for-each-ref", "--format=%(refname)", "refs/orchestra/"]) repo
      (timeoutMs := limit)
    for ref in refs.splitOn "\n" do
      unless ref.isEmpty do
        discard <| runGit (g ++ #["update-ref", "--no-deref", "-d", ref]) repo (timeoutMs := limit)
  catch _ => pure ()

/-- Base directory for the scratch workspaces repository-independent tasks run in.

    A sibling of `workDir` rather than a directory inside it: everything under `workDir` is a
    clone or a slot of one, and `listClones` walks it expecting exactly that shape. -/
def workspaceBase : IO System.FilePath :=
  return (← Dirs.dataBase) / "workspaces"

/-- Directory name of workspace slot `slot`. -/
private def workspaceSlotName (slot : Nat) : String := s!"slot-{slot}"

/-- Directory name of the workspace a run outside the queue uses.

    Kept apart from the numbered slots the daemon pools, the way a CLI run works in the shared
    cache clone rather than in one of them: preparing a workspace *empties* it, so sharing a name
    with the daemon would let `orchestra run` delete the files out from under a task the daemon is
    in the middle of.

    Two runs outside the queue do still share it, and this is where the analogy with the cache
    clone stops: `ensureCloned` leaves an existing checkout in place, while this deletes one. A
    second `orchestra run` or `orchestra interactive` with no repository, started while the first
    is still going, takes the directory and empties it. Nothing guards that — running several at
    once is what the queue is for, and there each gets a pooled slot of its own. -/
private def adhocWorkspaceName : String := "adhoc"

/-- The workspace base a call works under: an explicit one where the caller supplied it, and the
    installation's own otherwise.

    The override exists for the tests. Preparing a workspace *empties* it, and the directory a test
    would otherwise land on is the very one `orchestra run` and `orchestra interactive` share — so
    a test suite that reached the real base would delete the scratch files of a repository-
    independent run happening to be in progress, and leave its own occupant marker behind for the
    next continuation to trip over. Nothing outside the tests passes it. -/
private def resolveWorkspaceBase : Option System.FilePath → IO System.FilePath
  | some b => pure b
  | none   => workspaceBase

/-- File recording which task's files currently sit in the workspace named `name`.

    Beside the workspace rather than inside it, because the whole directory is handed to the
    agent and wiped between tasks — a marker within it would be both visible to the agent and
    destroyed by the next reset. -/
private def workspaceOccupantPath (base : System.FilePath) (name : String) : System.FilePath :=
  base / s!"{name}.occupant"

/-- The task whose files currently sit in workspace slot `slot`, if it is known. -/
def workspaceOccupant (slot : Nat) (base : Option System.FilePath := none)
    : IO (Option String) := do
  readOccupant (workspaceOccupantPath (← resolveWorkspaceBase base) (workspaceSlotName slot))

/-- Who holds slot `slot` of the pool `fork` names, or of the shared repository-independent
    pool when `fork` is `none`. The one entry point the queue asks, so that a continuation is
    checked the same way whether or not its predecessor had a repository. -/
def poolOccupant (fork : Option Repository) (slot : Nat) : IO (Option String) := do
  match fork with
  | some f => slotOccupant f slot
  | none   => workspaceOccupant slot

/-- Ensure the workspace named `name` exists and is empty, and return its path.

    The counterpart of `ensureSlot` for a repository-independent task: same pooling, same
    occupant bookkeeping, same continuation rule — only with nothing to check out. The agent
    gets an empty directory it can write in, and reaches whatever it needs (other repositories,
    the issue tracker) through the tools it was granted.

    Reset means *emptied*, not cleaned selectively. A clone slot keeps gitignored build output
    between tasks because git can say which files those are; a workspace has nothing that could
    draw that line, so one task's scratch files would otherwise turn up in the next task's
    directory with no way to tell them apart from its own. Anything meant to outlive a run
    belongs in a memory directory, which is mounted separately and persists on purpose. -/
private def prepareWorkspace (base : System.FilePath) (name : String) (assign : SlotAssignment)
    : IO System.FilePath := do
  let path := base / name
  let marker := workspaceOccupantPath base name
  -- Same rule as `ensureSlot`: a continuation only inherits the directory if the predecessor's
  -- files are still the ones sitting in it. Workspaces are pooled, so a free slot is not
  -- evidence of that.
  let keep ← match assign.resumeFrom with
    | none      => pure false
    | some pred =>
      match ← readOccupant marker with
      | some cur =>
        if cur == pred then pure true
        else do
          IO.eprintln s!"  Warning: workspace {name} was last used by {cur}, not {pred}; \
emptying it. The resumed agent will not find the files its session refers to."
          pure false
      | none => do
        IO.eprintln s!"  Warning: workspace {name} has no recorded occupant, so the files {pred} \
left cannot be confirmed; emptying it. The resumed agent will not find the files its session \
refers to."
        pure false
  -- Errors are reported, not raised, on both ends: failing to write the marker costs a
  -- continuation its files, while failing to prepare the directory costs the run itself, and the
  -- second is not worth risking for the first.
  let writeMarker (occupant : Option String) : IO Unit := do
    try
      match occupant with
      | some o => IO.FS.writeFile marker o
      | none   => if ← marker.pathExists then IO.FS.removeFile marker
    catch e =>
      IO.eprintln s!"  Warning: could not record the occupant of workspace {name}: {e}"
  if keep then
    IO.println s!"  Keeping workspace {name} as-is (continuation of {assign.resumeFrom.getD "?"})"
  else
    -- Cleared *before* the directory is emptied, not merely overwritten afterwards. A run that
    -- died between the two would otherwise leave an empty directory under a marker still naming
    -- the previous occupant — and the next continuation of *that* task would match it, take the
    -- branch above, and wake up in an empty directory with nothing on the way to say why.
    -- Cleared first, the same crash leaves the workspace nobody's, which is the answer every
    -- caller already handles.
    writeMarker none
    if ← path.pathExists then
      removeTree path
  IO.FS.createDirAll path
  -- Stamped after preparation, for the same reason as `ensureSlot`: a task that dies while the
  -- directory is being emptied must not leave it claiming to hold files it never wrote.
  writeMarker assign.occupant
  return path

/-- Ensure workspace slot `slot` of the repository-independent pool exists and is empty. -/
def ensureWorkspace (assign : SlotAssignment) (base : Option System.FilePath := none)
    : IO System.FilePath := do
  prepareWorkspace (← resolveWorkspaceBase base) (workspaceSlotName assign.slot) assign

/-- Ensure the workspace for a repository-independent run outside the queue exists, and empty it
    unless `resumeFrom` names the task whose files are still in it.

    `resumeFrom` is what makes `orchestra continue` on a repository-independent task work: the
    resumed agent's session describes files it wrote, and without it every continuation would wake
    up to an emptied directory. It is checked against the recorded occupant like the pooled path's
    is, so a continuation whose files were taken by an unrelated run in between is told so rather
    than resumed onto somebody else's.

    See `adhocWorkspaceName` for why this is not one of the pooled slots. -/
def ensureAdhocWorkspace (occupant : Option String := none)
    (resumeFrom : Option String := none) (base : Option System.FilePath := none)
    : IO System.FilePath := do
  prepareWorkspace (← resolveWorkspaceBase base) adhocWorkspaceName
    { slot := 0, occupant, resumeFrom }

/-- An empty scratch directory for one repository-independent task, for the same backends. -/
def ensureTaskWorkspace (taskId : String) (base : Option System.FilePath := none)
    : IO System.FilePath := do
  let path := (← resolveWorkspaceBase base) / "tasks" / taskId
  removeTree path
  IO.FS.createDirAll path
  return path

/-- The scratch workspace of a session without a repository — a resident — on a backend that runs
    the agent on this machine: `<workspaces>/sessions/<id>`. Created if missing and never emptied,
    unlike every other workspace here: a resident's session does not end, and what it left in its
    workspace yesterday is part of the conversation it is still having. -/
def ensureSessionWorkspace (id : String) (base : Option System.FilePath := none)
    : IO System.FilePath := do
  let path := (← resolveWorkspaceBase base) / "sessions" / id
  IO.FS.createDirAll path
  return path

/-- Remove a per-task checkout or workspace. Never throws: what is left behind is replaced the next
    time the same id is prepared, and costs disk, not correctness. -/
def removeTaskDir (path : System.FilePath) : IO Unit := do
  try
    removeTree path
    removeTree (initMarkerPath path)
  catch e => IO.eprintln s!"  Warning: could not remove {path}: {e}"

/-- Remove per-task checkouts and workspaces left behind by tasks that never got to remove their
    own — a daemon that crashed, a task that failed before its environment was opened. Anything
    older than a day: no task holds its checkout that long, since the checkout is only what its
    workspace is filled from at the start. Best effort. -/
def sweepTaskDirs : IO Unit := do
  try
    let work ← workDir
    let ws := (← workspaceBase) / "tasks"
    let q (s : String) : String := "'" ++ s.replace "'" "'\\''" ++ "'"
    let script := s!"for d in {q work.toString}/*/*-tasks {q ws.toString}; do \
[ -d \"$d\" ] && find \"$d\" -mindepth 1 -maxdepth 1 -mmin +1440 -exec rm -rf {"{}"} +; done; true"
    let _ ← IO.Process.output { cmd := "/bin/sh", args := #["-c", script] }
  catch _ => pure ()

/-- Every scratch workspace that currently exists, in name order. -/
def listWorkspaces (base : Option System.FilePath := none) : IO (Array System.FilePath) := do
  let base ← resolveWorkspaceBase base
  if !(← base.pathExists) then return #[]
  let entries ← base.readDir
  let dirs ← entries.filterM (fun e => e.path.isDir)
  return dirs.map (·.path) |>.qsort (fun a b => decide (a.toString < b.toString))

/-- Split a slot directory name into the repository it belongs to, e.g.
    `mathlib4-slot-2` ↦ `mathlib4`. Returns none for a non-slot directory.

    Only the trailing `-slot-<digits>` counts, so a repository genuinely named
    `my-slot-repo` is not mistaken for slot `repo` of some repository `my`. -/
def slotBaseName (name : String) : Option String :=
  let parts := name.splitOn "-slot-"
  if parts.length < 2 then none
  else
    let idx := parts.getLast!
    if !idx.isEmpty && idx.all Char.isDigit then
      some (String.intercalate "-slot-" parts.dropLast)
    else none

/-- List all cache clones under the work directory, together with the task slots belonging
    to each. Returns an array of (cacheClonePath, slotPaths). -/
def listClones : IO (Array (System.FilePath × Array System.FilePath)) := do
  let base ← workDir
  if !(← base.pathExists) then return #[]
  let mut result : Array (System.FilePath × Array System.FilePath) := #[]
  for ownerEntry in ← base.readDir do
    let ownerPath := ownerEntry.path
    -- A stray regular file under the work directory is not an owner directory; skipping it
    -- keeps `cleanup list` from throwing on `readDir`.
    if !(← ownerPath.isDir) then continue
    let entries ← ownerPath.readDir
    -- Group the slots by the repository they belong to in one pass, rather than rescanning
    -- the owner directory once per repository.
    let slotsByRepo := entries.foldl (init := ({} : Std.HashMap String (Array System.FilePath)))
      fun m s =>
        match slotBaseName s.fileName with
        | some base => m.insert base ((m.getD base #[]).push s.path)
        | none      => m
    for e in entries do
      let name := e.fileName
      -- Slots are listed under their repository, never as repositories of their own.
      if (slotBaseName name).isSome then continue
      if !(← isGitRepo e.path) then continue
      let slots := slotsByRepo.getD name #[]
      result := result.push (e.path, slots.qsort (fun a b => decide (a.toString < b.toString)))
  return result

/-- Remove the `refs/orchestra/*` a crash left behind, at startup and whatever their age: in every
    cache clone and slot (an earlier version made checkouts there), and in every per-task
    checkout — the source a checkout was verified in, its tree, an isolated one. A task the next
    daemon picks up again loses nothing by it: those refs only live while a checkout is being
    made. Best effort. -/
def clearCrashLeftovers : IO Unit := do
  try
    for (clone, slots) in ← listClones do
      clearOrchestraRefs clone
      for slot in slots do clearOrchestraRefs slot
    let base ← workDir
    if ← base.pathExists then
      for ownerEntry in ← base.readDir do
        if !(← ownerEntry.path.isDir) then continue
        for e in ← ownerEntry.path.readDir do
          unless e.fileName.endsWith "-tasks" && (← e.path.isDir) do continue
          for t in ← e.path.readDir do
            if ← t.path.isDir then clearOrchestraRefs t.path
  catch _ => pure ()

/-- Remove all cloned repositories, task slots and scratch workspaces. -/
def cleanup : IO Unit := do
  let mut removed := false
  for base in [← workDir, ← workspaceBase] do
    if ← base.pathExists then
      removeTree base
      IO.println s!"Removed {base}"
      removed := true
  if !removed then
    IO.println "Nothing to clean up"

end Orchestra.Repo
