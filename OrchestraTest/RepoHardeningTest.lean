import OrchestraTest.TestM
import Orchestra

open Orchestra

/-!
# Git the daemon runs in a tree an agent wrote, the scripts it runs, and what it takes back

Every clone orchestra prepares is the agent's to write, `.git` included, and the daemon runs `git`
and the repository's scripts in and beside it afterwards, as the operator. Pinned here, against
local repositories and with no network or database:

* every daemon-side git runs with hooks, fsmonitor, askpass and `ext::` off, and does not walk up
  out of the directory it was pointed at (`Repo.runGit`, `Repo.hardeningEnv`) — shown by planting
  the payloads and checking that a plain `git` does run them, so the test is not vacuous; and a
  slot's reset (`Repo.resetSlot`) runs none of them either;
* a clone's own configuration is rewritten from scratch (`Repo.resetLocalConfig`), and a `.git`
  that is a symlink, a `gitdir:` file or a linked worktree, or that holds a symlink, a hard link or
  a FIFO that the daemon's git would write through, or a directory it cannot read, is not a
  repository orchestra reuses — nor one the start-up clearing of leftover refs touches;
* the scripts are taken from the upstream's default branch — not the working tree, not a ref the
  agent moved, not a replacement object, not a tampered object file (`Repo.snapshotScripts`) — and
  validation runs that copy;
* what comes back from a pod drops its `.git` and refuses links that lead out
  (`Exec.Kubernetes.unpackFromPod`), and the daemon's own writes and removals follow no link
  (`Utils.writeFileReplacing`, `Utils.removeTree`).
-/

namespace OrchestraTest.RepoHardening

/-- A fresh directory under `/tmp`, removed afterwards. -/
private def withScratch (label : String) (act : System.FilePath → IO α) : IO α := do
  let root := System.FilePath.mk "/tmp" / s!"orchestra-{label}-{← IO.monoNanosNow}"
  IO.FS.createDirAll root
  try act root
  finally try Utils.removeTree root catch _ => pure ()

/-- `act` with `Dirs.dataBase` at `root`, for the copy of the scripts (`Repo.checkoutConfigPath`).
    No database: nothing here reads one. -/
private def withDataAt (root : System.FilePath) (act : IO α) : IO α := do
  let previous ← Dirs.dataBaseOverride.get
  Dirs.setDataBaseOverride (some root)
  try act finally Dirs.setDataBaseOverride previous

/-- Plain git, as an agent (or a test setting the scene) would run it: none of the daemon's pins. -/
private def git (cwd : System.FilePath) (args : Array String) : IO String := do
  let out ← IO.Process.output {
    cmd := "git", cwd
    args := #["-c", "user.name=t", "-c", "user.email=t@example.invalid",
              "-c", "init.defaultBranch=main", "-c", "commit.gpgsign=false"] ++ args }
  unless out.exitCode == 0 do
    throw (.userError s!"git {args}: {out.stderr}")
  return out.stdout.trimAscii.toString

private def run (cwd : System.FilePath) (cmd : String) (args : Array String) : IO Unit := do
  let out ← IO.Process.output { cmd, args, cwd }
  unless out.exitCode == 0 do throw (.userError s!"{cmd} {args}: {out.stderr}")

private def fork : Repository := { owner := "acme", name := "widgets" }

/-- An upstream at `root/upstream.git` whose `main` holds `.orchestra/validation.sh` (sourcing
    `lib.sh`, which echoes `BASE`) and a README, and a slot at `root/slot` cloned from it, the way
    a slot looks after `resetSlot`: `origin` and `upstream` both at the upstream's `main`. Returns
    the upstream's URL (its path) and the commit. -/
private def makeUpstreamAndSlot (root : System.FilePath) : IO (String × String) := do
  let bare := root / "upstream.git"
  let work := root / "work"
  discard <| git root #["init", "-q", "--bare", "-b", "main", bare.toString]
  discard <| git root #["init", "-q", "-b", "main", work.toString]
  IO.FS.createDirAll (work / ".orchestra")
  IO.FS.writeFile (work / ".orchestra" / "validation.sh") "source \"$(dirname \"$0\")/lib.sh\"\n"
  IO.FS.writeFile (work / ".orchestra" / "lib.sh") "echo BASE\n"
  IO.FS.writeFile (work / "README") "hello\n"
  discard <| git work #["add", "-A"]
  discard <| git work #["commit", "-q", "-m", "base"]
  discard <| git work #["push", "-q", bare.toString, "main:refs/heads/main"]
  let slot := root / "slot"
  discard <| git root #["clone", "-q", bare.toString, slot.toString]
  discard <| git slot #["update-ref", "refs/remotes/upstream/main", "refs/remotes/origin/main"]
  return (bare.toString, ← git work #["rev-parse", "HEAD"])

/-- What an agent with `.git` read-write plants for the daemon: an fsmonitor and hooks that each
    leave a file in `marks`. -/
private def plant (dir marks : System.FilePath) : IO Unit := do
  IO.FS.createDirAll marks
  let payload (name : String) := s!"#!/bin/sh\ntouch {marks / name}\n"
  let hooks := dir / ".git" / "evil-hooks"
  IO.FS.createDirAll hooks
  IO.FS.writeFile (dir / ".git" / "fsmonitor.sh") (payload "fsmonitor")
  for h in ["pre-commit", "reference-transaction", "post-checkout"] do
    IO.FS.writeFile (hooks / h) (payload "hook")
  -- And in the default place too, for a git that is told to ignore `core.hooksPath`.
  IO.FS.writeFile (dir / ".git" / "hooks" / "post-checkout") (payload "hook")
  for f in [dir / ".git" / "fsmonitor.sh", hooks / "pre-commit", hooks / "reference-transaction",
            hooks / "post-checkout", dir / ".git" / "hooks" / "post-checkout"] do
    run dir "chmod" #["+x", f.toString]
  discard <| git dir #["config", "core.fsmonitor", (dir / ".git" / "fsmonitor.sh").toString]
  discard <| git dir #["config", "core.hooksPath", hooks.toString]

private def marked (marks : System.FilePath) : IO (List String) := do
  if !(← marks.pathExists) then return []
  return ((← marks.readDir).map (·.fileName)).toList

/-! ## Daemon-side git -/

@[test]
def daemonGitRunsNothingAnAgentPlanted : Test := do
  let (plain, daemon) ← withScratch "git-pins" fun root => do
    discard <| makeUpstreamAndSlot root
    let dir := root / "slot"
    -- Control: plain git runs both payloads, so the planting works.
    plant dir (root / "plain")
    IO.FS.writeFile (dir / "README") "changed\n"
    discard <| git dir #["status", "--porcelain"]
    discard <| git dir #["commit", "-q", "-am", "plain"]
    let plain ← marked (root / "plain")
    -- The daemon's git, in the same tree with the same planting.
    plant dir (root / "daemon")
    IO.FS.writeFile (dir / "README") "changed again\n"
    discard <| Repo.runGit #["status", "--porcelain"] (some dir)
    discard <| Repo.runGit #["-c", "user.name=t", "-c", "user.email=t@example.invalid",
      "-c", "commit.gpgsign=false", "commit", "-q", "-am", "daemon"] (some dir)
    discard <| Repo.runGit #["reset", "--hard", "HEAD~1"] (some dir)
    return (plain, ← marked (root / "daemon"))
  TestM.assert (plain.contains "fsmonitor" && plain.contains "hook")
    s!"plain git runs the planted fsmonitor and hooks (got {plain}), so the check is not vacuous"
  TestM.assertEqual daemon [] (msg := "the daemon's git runs neither")

/-- The whole reset a slot gets before the next task — `reset --hard`, `clean`, the fetch and the
    checkout of the default branch — with the fsmonitor and hooks still in its `.git/config`. -/
@[test]
def aSlotsResetRunsNothingAnAgentPlanted : Test := do
  let (daemon, branch, head, base) ← withScratch "git-reset" fun root => do
    let (url, commit) ← makeUpstreamAndSlot root
    let dir := root / "slot"
    -- The agent's work, and a branch of its own it pointed the slot's idea of the default at.
    discard <| git dir #["checkout", "-q", "-b", "mine"]
    IO.FS.writeFile (dir / "README") "agent\n"
    discard <| git dir #["commit", "-q", "-am", "mine"]
    discard <| git dir #["update-ref", "refs/remotes/upstream/main", "HEAD"]
    discard <| git dir #["symbolic-ref", "refs/remotes/origin/HEAD", "refs/remotes/origin/mine"]
    IO.FS.writeFile (dir / "scratch") "untracked\n"
    plant dir (root / "daemon")
    Repo.resetSlot dir url
    return (← marked (root / "daemon"), ← git dir #["symbolic-ref", "--short", "HEAD"],
            ← git dir #["rev-parse", "HEAD"], commit)
  TestM.assertEqual daemon [] (msg := "the reset ran no planted fsmonitor or hook")
  TestM.assertEqual branch "main" (msg := "the upstream's default branch, not the one the agent named")
  TestM.assertEqual head base (msg := "at the upstream's commit, not the one the agent moved the ref to")

@[test]
def theDaemonsGitCarriesThePins : Test := do
  for (k, v) in [("core.hooksPath", "/dev/null"), ("core.fsmonitor", "false"),
                 ("protocol.ext.allow", "never"), ("core.askPass", ""),
                 ("safe.bareRepository", "explicit"), ("core.logAllRefUpdates", "false")] do
    TestM.assert (Repo.hardeningArgs.contains s!"{k}={v}") s!"-c {k}={v}"
  let env ← Repo.hardeningEnv (some (System.FilePath.mk "/tmp"))
  for name in ["GIT_CONFIG_NOSYSTEM", "GIT_CONFIG_GLOBAL", "GIT_NO_REPLACE_OBJECTS",
               "GIT_TERMINAL_PROMPT", "GIT_CONFIG_COUNT", "GIT_CEILING_DIRECTORIES"] do
    TestM.assert (env.any (·.1 == name)) s!"{name} is set"
  TestM.assert (env.contains ("GIT_CONFIG_KEY_0", some "core.hooksPath"))
    "the pins reach the git gh runs, through GIT_CONFIG_COUNT"
  TestM.assert (env.contains ("GIT_DIR", none)) "and no inherited GIT_DIR points it elsewhere"
  TestM.assert (env.contains ("GIT_COMMITTER_NAME", some "orchestra"))
    "the reflog lines it writes carry the daemon's identity, not one a repository names"

@[test]
def aSlotWithoutItsGitDoesNotFindTheEnclosingRepository : Test := do
  let r ← withScratch "git-ceiling" fun root => do
    discard <| makeUpstreamAndSlot root
    let slot := root / "slot" / "inner"
    IO.FS.createDirAll slot
    IO.FS.writeFile (slot / "file") "x\n"
    -- Plain git finds the enclosing repository from here...
    let plainFinds ← try discard <| git slot #["rev-parse", "--show-toplevel"]; pure true
      catch _ => pure false
    -- ...the daemon's does not, so its `reset --hard` cannot reach the enclosing tree.
    let daemonFinds ← try
        discard <| Repo.runGit #["rev-parse", "--show-toplevel"] (some slot); pure true
      catch _ => pure false
    return (plainFinds, daemonFinds)
  TestM.assert r.1 "plain git walks up into the enclosing repository"
  TestM.assert (!r.2) "the daemon's git stops at the directory it was pointed at"

@[test]
def aClonesOwnConfigurationIsRewrittenFromScratch : Test := do
  let (cfg, gone) ← withScratch "git-reset-config" fun root => do
    discard <| makeUpstreamAndSlot root
    let dir := root / "slot"
    discard <| git dir #["config", "core.worktree", "/home"]
    discard <| git dir #["config", "include.path", (root / "evil.cfg").toString]
    discard <| git dir #["config", "filter.x.smudge", "touch /tmp/pwned"]
    discard <| git dir #["config", "credential.helper", "!touch /tmp/pwned"]
    discard <| git dir #["config", "url.https://evil.example/.insteadOf", "https://github.com/"]
    discard <| git dir #["config", "remote.upstream.url", "ext::sh -c touch% /tmp/pwned"]
    discard <| git dir #["config", "user.name", "Agent Smith"]
    IO.FS.writeFile (dir / ".git" / "config.worktree") "[core]\n\tfsmonitor = /tmp/x\n"
    IO.FS.writeFile (dir / ".git" / "info" / "attributes") "* filter=x\n"
    Repo.resetLocalConfig dir fork { owner := "upstream-org", name := "widgets" }
    let cfg ← git dir #["config", "--file", (dir / ".git" / "config").toString, "--list"]
    return (cfg, !(← (dir / ".git" / "config.worktree").pathExists)
                 && !(← (dir / ".git" / "info" / "attributes").pathExists))
  for bad in ["core.worktree", "include.path", "filter.x", "credential.helper=!touch", "ext::",
              "insteadof"] do
    TestM.assert (!cfg.contains bad) s!"{bad} is gone"
  TestM.assert (cfg.contains "remote.upstream.url=https://github.com/upstream-org/widgets.git")
    "upstream is the upstream over HTTPS again"
  TestM.assert (cfg.contains "remote.origin.url=https://github.com/acme/widgets.git")
    "origin is the fork"
  TestM.assert (cfg.contains "credential.https://github.com.helper=") "orchestra's helper is back"
  TestM.assert (cfg.contains "core.repositoryformatversion=") "a harmless key is carried over"
  TestM.assert (!cfg.contains "Agent Smith") "but not an identity the agent chose"
  TestM.assert gone "config.worktree and info/attributes are removed"

/-- A per-task checkout borrows the cache's objects (`Repo.ensureTaskCheckout`). Rewriting its
    configuration removes whatever `alternates` it had — one an agent could have pointed anywhere —
    and writes back only the one the daemon names, after which the clone still reads every
    object. Without one, none is left. -/
@[test]
def aCheckoutBorrowsOnlyTheObjectStoreTheDaemonNames : Test := do
  let (written, fsckOk, without) ← withScratch "git-alternates" fun root => do
    discard <| makeUpstreamAndSlot root
    let cache := root / "slot"
    let co := root / "co"
    discard <| git root #["clone", "-q", "--local", "--shared", cache.toString, co.toString]
    let alternates := co / ".git" / "objects" / "info" / "alternates"
    IO.FS.writeFile alternates s!"{root / "evil" / ".git" / "objects"}\n"
    Repo.resetLocalConfig co fork { owner := "upstream-org", name := "widgets" }
      (alternates := some (Repo.cacheObjectsPath cache))
    let written ← IO.FS.readFile alternates
    let fsck ← IO.Process.output { cmd := "git", args := #["fsck", "--full"], cwd := co }
    Repo.resetLocalConfig co fork { owner := "upstream-org", name := "widgets" }
    return (written.trimAscii.toString == (cache / ".git" / "objects").toString,
      fsck.exitCode == 0, !(← alternates.pathExists))
  TestM.assert written "the cache's object store is the one entry"
  TestM.assert fsckOk "and the checkout reads every object through it"
  TestM.assert without "rewritten without one, no alternates are left"

@[test]
def aGitDirectoryThatPointsElsewhereIsNotReused : Test := do
  let r ← withScratch "git-own" fun root => do
    discard <| makeUpstreamAndSlot root
    let real := root / "slot"
    let viaLink := root / "link"
    IO.FS.createDirAll viaLink
    run root "ln" #["-s", (real / ".git").toString, (viaLink / ".git").toString]
    let viaFile := root / "file"
    IO.FS.createDirAll viaFile
    IO.FS.writeFile (viaFile / ".git") s!"gitdir: {real / ".git"}\n"
    let linked := root / "linked"
    discard <| git real #["worktree", "add", "-q", linked.toString]
    let fakeCommon := root / "common"
    discard <| git root #["clone", "-q", real.toString, fakeCommon.toString]
    IO.FS.writeFile (fakeCommon / ".git" / "commondir") (real / ".git").toString
    return (← Repo.isGitRepo real, ← Repo.isGitRepo viaLink, ← Repo.isGitRepo viaFile,
            ← Repo.isGitRepo linked, ← Repo.isGitRepo fakeCommon)
  TestM.assert r.1 "an ordinary clone is reused"
  TestM.assert (!r.2.1) "a .git that is a symlink is not"
  TestM.assert (!r.2.2.1) "nor a gitdir: file"
  TestM.assert (!r.2.2.2.1) "nor a linked worktree"
  TestM.assert (!r.2.2.2.2) "nor a .git with a commondir"

/-- What an agent leaves in `.git` for the daemon's git to write through: `FETCH_HEAD`, which a
    fetch truncates and rewrites, and `logs/HEAD`, which every ref update appends to, both linked
    to `victim`; with an identity and a branch name that make the appended line shell code. -/
private def plantWriteThrough (dir victim : System.FilePath) : IO Unit := do
  discard <| git dir #["config", "user.email", "/dev/null"]
  discard <| git dir #["checkout", "-q", "-b", "y;echo${IFS}PWNED;#"]
  Utils.removeTree (dir / ".git" / "FETCH_HEAD")
  Utils.removeTree (dir / ".git" / "logs" / "HEAD")
  run dir "ln" #["-s", victim.toString, (dir / ".git" / "FETCH_HEAD").toString]
  run dir "ln" #["-s", victim.toString, (dir / ".git" / "logs" / "HEAD").toString]

@[test]
def nothingIsWrittenThroughALinkInGit : Test := do
  let (plain, isRepo, reset, config, daemon) ← withScratch "git-through" fun root => do
    let (url, _) ← makeUpstreamAndSlot root
    let dir := root / "slot"
    let original := "# the operator's file\n"
    -- Control: plain git, in a copy of the same slot, writes through both links.
    let copy := root / "copy"
    discard <| git root #["clone", "-q", url, copy.toString]
    let plainVictim := root / "plain-victim"
    IO.FS.writeFile plainVictim original
    plantWriteThrough copy plainVictim
    discard <| git copy #["fetch", "-q", url, "+refs/heads/*:refs/remotes/upstream/*"]
    discard <| git copy #["checkout", "-q", "-B", "main", "refs/remotes/upstream/main"]
    let plain ← IO.FS.readFile plainVictim
    -- The daemon, against the same planting.
    let victim := root / "victim"
    IO.FS.writeFile victim original
    plantWriteThrough dir victim
    let isRepo ← Repo.isGitRepo dir
    let reset ← try Repo.resetSlot dir url; pure true catch _ => pure false
    let config ← try
        Repo.resetLocalConfig dir fork { owner := "upstream-org", name := "widgets" }; pure true
      catch _ => pure false
    return (plain, isRepo, reset, config, (← IO.FS.readFile victim) == original)
  TestM.assert (plain != "# the operator's file\n")
    s!"plain git writes through the planted links (got {plain.quote}), so the check is not vacuous"
  TestM.assert (!isRepo) "a .git holding a symlink is not a repository orchestra reuses"
  TestM.assert (!reset) "a slot's reset refuses it"
  TestM.assert (!config) "and so does the configuration rewrite"
  TestM.assert daemon "the file the links point at is untouched"

/-- A linked `.git/info` would have the configuration rewrite's removal of `info/attributes`
    remove the file of that name wherever the link points. -/
@[test]
def theConfigRewriteRemovesNothingThroughALink : Test := do
  let (refused, kept) ← withScratch "git-info-link" fun root => do
    discard <| makeUpstreamAndSlot root
    let dir := root / "slot"
    let elsewhere := root / "elsewhere"
    IO.FS.createDirAll elsewhere
    IO.FS.writeFile (elsewhere / "attributes") "keep me\n"
    Utils.removeTree (dir / ".git" / "info")
    run dir "ln" #["-s", elsewhere.toString, (dir / ".git" / "info").toString]
    let refused ← try
        Repo.resetLocalConfig dir fork { owner := "upstream-org", name := "widgets" }; pure false
      catch _ => pure true
    return (refused, ← (elsewhere / "attributes").pathExists)
  TestM.assert refused "the rewrite refuses a .git holding a link"
  TestM.assert kept "and the file the link leads to is still there"

@[test]
def aSpecialFileInGitIsNotReused : Test := do
  let r ← withScratch "git-fifo" fun root => do
    discard <| makeUpstreamAndSlot root
    let dir := root / "slot"
    Utils.removeTree (dir / ".git" / "FETCH_HEAD")
    run dir "mkfifo" #[(dir / ".git" / "FETCH_HEAD").toString]
    Repo.isGitRepo dir
  TestM.assert (!r) "a FIFO in .git, which would hang the daemon's fetch, is refused"

/-- A hard link is a second name for a file elsewhere; git appends to it as it would through a
    symlink. The object files a local clone hard links are fine. -/
@[test]
def aHardLinkInGitIsNotReused : Test := do
  let (clean, linked, victimKept) ← withScratch "git-hardlink" fun root => do
    discard <| makeUpstreamAndSlot root
    let dir := root / "slot"
    -- `git clone` of a path hard links the objects: still a repository orchestra reuses.
    let clean ← Repo.isGitRepo dir
    let victim := root / "victim"
    IO.FS.writeFile victim "# the operator's file\n"
    Utils.removeTree (dir / ".git" / "logs" / "HEAD")
    run dir "ln" #[victim.toString, (dir / ".git" / "logs" / "HEAD").toString]
    let linked ← Repo.isGitRepo dir
    let reset ← try Repo.resetSlot dir (root / "upstream.git").toString; pure true
      catch _ => pure false
    return (clean, linked || reset, (← IO.FS.readFile victim) == "# the operator's file\n")
  TestM.assert clean "a clone whose objects are hard links is reused"
  TestM.assert (!linked) "a .git with a hard-linked logs/HEAD is not, and its reset refuses"
  TestM.assert victimKept "the file the link names is untouched"

/-- A slot is asked whole (`objects`): one whose object files are hard links into the repository
    it was cloned from — what an older orchestra's `git clone --local` made — is cloned again, and
    one cloned with `--no-hardlinks`, as slots now are, is reused. The cache clone itself is still
    asked without `objects`, so the old slots' links do not make it look tampered with. -/
@[test]
def aSlotSharingObjectFilesIsNotReused : Test := do
  let (linkedAsSlot, linkedAsCache, copied) ← withScratch "git-shared-objects" fun root => do
    let (bare, _) ← makeUpstreamAndSlot root
    let linked := root / "linked"
    let copied := root / "copied"
    discard <| git root #["clone", "-q", "--local", bare, linked.toString]
    discard <| git root #["clone", "-q", "--local", "--no-hardlinks", bare, copied.toString]
    return (← Repo.isGitRepo linked (objects := true), ← Repo.isGitRepo linked,
      ← Repo.isGitRepo copied (objects := true))
  TestM.assert (!linkedAsSlot) "a slot whose objects are hard links is not reused"
  TestM.assert linkedAsCache "the same repository is still one the daemon works in"
  TestM.assert copied "a clone with copies of the objects is reused"

/-- An agent's `chmod 000` on a directory in `.git` makes the slot one to clone afresh, not a
    throw; and the removal that comes before the clone gets through it. -/
@[test]
def anUnreadableGitDirectoryIsNotReusedAndStillRemoved : Test := do
  let (readable, isRepo, gone) ← withScratch "git-chmod" fun root => do
    discard <| makeUpstreamAndSlot root
    let dir := root / "slot"
    let locked := dir / ".git" / "refs" / "tags"
    run dir "chmod" #["000", locked.toString]
    -- Run as root, the mode stops nothing, and there is nothing to check.
    let readable := (← locked.readDir.toBaseIO) matches .ok _
    let isRepo ← Repo.isGitRepo dir
    Utils.removeTree dir
    return (readable, isRepo, !(← dir.pathExists))
  unless readable do
    TestM.assert (!isRepo) "a .git with a directory the daemon cannot read is not reused"
  TestM.assert gone "and removeTree gets the slot out of the way for a fresh clone"

/-- A slot an agent has had, as `clearCrashLeftovers` meets it at the next start: a
    `refs/orchestra/x` that `HEAD` points at, an identity that makes a reflog line shell code, and
    `logs/HEAD` linked at `victim`. Deleting the ref appends to `logs/HEAD` whatever
    `core.logAllRefUpdates` says. -/
private def plantRefDeletion (dir victim : System.FilePath) : IO Unit := do
  discard <| git dir #["update-ref", "refs/orchestra/x", "HEAD"]
  discard <| git dir #["symbolic-ref", "HEAD", "refs/orchestra/x"]
  discard <| git dir #["config", "user.name", "x;echo${IFS}PWNED;#"]
  Utils.removeTree (dir / ".git" / "logs" / "HEAD")
  run dir "ln" #["-s", victim.toString, (dir / ".git" / "logs" / "HEAD").toString]

/-- `clearCrashLeftovers` runs at daemon start over every clone, slot and task checkout, and so over
    every `.git` an agent has had. -/
@[test]
def clearingLeftoverRefsWritesThroughNothing : Test := do
  let (plain, victimKept, refKept, viaLinkKept, refsLinkKept, cleanCleared) ←
      withScratch "git-clear-refs" fun root => do
    let (url, _) ← makeUpstreamAndSlot root
    let original := "# the operator's file\n"
    -- Control: plain git, the agent's identity in force, appends to the victim.
    let copy := root / "copy"
    discard <| git root #["clone", "-q", url, copy.toString]
    let plainVictim := root / "plain-victim"
    IO.FS.writeFile plainVictim original
    plantRefDeletion copy plainVictim
    run copy "git" #["update-ref", "-d", "refs/orchestra/x"]
    let plain ← IO.FS.readFile plainVictim
    -- The daemon's start, over a task checkout planted the same way.
    let tasks := root / "data" / "repos" / "acme" / "widgets-tasks"
    IO.FS.createDirAll tasks
    let planted := tasks / "t-1"
    discard <| git root #["clone", "-q", url, planted.toString]
    let victim := root / "victim"
    IO.FS.writeFile victim original
    plantRefDeletion planted victim
    -- A checkout whose `.git` is a link to a repository outside the data directory.
    let outside := root / "outside"
    discard <| git root #["clone", "-q", url, outside.toString]
    discard <| git outside #["update-ref", "refs/orchestra/y", "HEAD"]
    IO.FS.createDirAll (tasks / "t-2")
    run root "ln" #["-s", (outside / ".git").toString, (tasks / "t-2" / ".git").toString]
    -- A bare checkout source whose `refs/orchestra` is a link to a directory of ref-shaped files.
    let src := tasks / "t-3.src"
    discard <| git root #["clone", "-q", "--bare", url, src.toString]
    let refsElsewhere := root / "refs-elsewhere"
    IO.FS.createDirAll refsElsewhere
    IO.FS.writeFile (refsElsewhere / "z") ((← git outside #["rev-parse", "HEAD"]) ++ "\n")
    run root "ln" #["-s", refsElsewhere.toString, (src / "refs" / "orchestra").toString]
    -- And an ordinary one, which is still cleared.
    let clean := tasks / "t-4"
    discard <| git root #["clone", "-q", url, clean.toString]
    discard <| git clean #["update-ref", "refs/orchestra/w", "HEAD"]
    withDataAt (root / "data") Repo.clearCrashLeftovers
    for d in [planted, tasks / "t-2", src] do Repo.clearOrchestraRefs d
    return (plain, (← IO.FS.readFile victim) == original,
      (← git planted #["for-each-ref", "--format=%(refname)", "refs/orchestra/"]) == "refs/orchestra/x",
      (← git outside #["for-each-ref", "--format=%(refname)", "refs/orchestra/"]) == "refs/orchestra/y",
      ← (refsElsewhere / "z").pathExists,
      (← git clean #["for-each-ref", "--format=%(refname)", "refs/orchestra/"]) == "")
  TestM.assert ((plain.splitOn "PWNED").length > 1)
    s!"plain git appends the agent's name through the link (got {plain.quote}), so the check is not vacuous"
  TestM.assert victimKept "the daemon's start writes nothing through the link"
  TestM.assert refKept "it leaves a .git holding a link alone"
  TestM.assert viaLinkKept "and a .git that is itself a link"
  TestM.assert refsLinkKept "and a bare repository whose refs/orchestra is a link"
  TestM.assert cleanCleared "while an ordinary checkout's leftover refs are cleared"

/-! ## The scripts come from the default branch -/

/-- The agent rewrites the script in the tree, commits it on a branch, points the slot's upstream
    and origin refs at that, and points a replacement object at it from the base commit. -/
private def subvert (dir : System.FilePath) (commit : String) : IO Unit := do
  IO.FS.writeFile (dir / ".orchestra" / "lib.sh") "echo AGENT\n"
  discard <| git dir #["checkout", "-q", "-b", "agent"]
  discard <| git dir #["commit", "-q", "-am", "mine"]
  let mine ← git dir #["rev-parse", "HEAD"]
  discard <| git dir #["update-ref", "refs/remotes/upstream/main", mine]
  discard <| git dir #["update-ref", "refs/remotes/origin/main", mine]
  discard <| git dir #["replace", commit, mine]
  IO.FS.writeFile (dir / ".orchestra" / "validation.sh") "echo AGENT-UNCOMMITTED\n"

@[test]
def theScriptsAreTheDefaultBranchesNotTheTrees : Test := do
  let (name, content, lib, exec) ← withScratch "git-snapshot" fun root => do
    let (url, commit) ← makeUpstreamAndSlot root
    let dir := root / "slot"
    subvert dir commit
    let dest := root / "copy"
    let name ← Repo.snapshotScripts dir url dest
    let exec ← (dest / ".orchestra" / "lib.sh").pathExists
    return (name, ← IO.FS.readFile (dest / ".orchestra" / "validation.sh"),
            ← IO.FS.readFile (dest / ".orchestra" / "lib.sh"), exec)
  TestM.assertEqual name (some ".orchestra")
  TestM.assertEqual content "source \"$(dirname \"$0\")/lib.sh\"\n"
    (msg := "the committed validation.sh, not the tree's")
  TestM.assertEqual lib "echo BASE\n"
    (msg := "and not the agent's commit, through the refs or a replacement object")
  TestM.assert exec "lib.sh is copied beside it"

/-- An object file rewritten in place — the blob holding `lib.sh`, with the agent's contents under
    the old name — is refused, not copied. -/
@[test]
def aTamperedObjectIsRefused : Test := do
  let outcome ← withScratch "git-tamper" fun root => do
    let (url, commit) ← makeUpstreamAndSlot root
    let dir := root / "slot"
    -- Every object loose, so there is one file per object to rewrite.
    run dir "sh" #["-c", "mkdir -p ../packs && for p in .git/objects/pack/*.pack; do \
[ -e \"$p\" ] || continue; mv \"$p\" ../packs/; rm -f .git/objects/pack/*; done; \
for p in ../packs/*.pack; do [ -e \"$p\" ] && git unpack-objects -q < \"$p\"; done; true"]
    let blob ← git dir #["rev-parse", s!"{commit}:.orchestra/lib.sh"]
    IO.FS.writeFile (root / "evil-lib.sh") "echo AGENT\n"
    let evilOid ← git dir #["hash-object", "-w", (root / "evil-lib.sh").toString]
    let loose (oid : String) := dir / ".git" / "objects" / (oid.take 2).toString / (oid.drop 2).toString
    run root "chmod" #["-R", "u+w", (dir / ".git" / "objects").toString]
    -- A fresh file rather than a write into the old one: the old may be hardlinked elsewhere.
    let bytes ← IO.FS.readBinFile (loose evilOid)
    IO.FS.removeFile (loose blob)
    IO.FS.writeBinFile (loose blob) bytes
    try
      discard <| Repo.snapshotScripts dir url (root / "copy"); pure none
    catch e => pure (some s!"{e}")
  match outcome with
  | none => TestM.fail "the copy was made from a tampered object"
  | some e => TestM.assert ((e.splitOn "does not hash").length > 1) e

/-- Validation runs the copy, and only the copy: `lib.sh` is sourced from beside it, and a task
    without a copy runs nothing, whatever its tree holds. -/
@[test]
def validationRunsTheDaemonsCopy : Test := do
  let (out, specs, without) ← withScratch "git-hook-copy" fun root => withDataAt root do
    let (url, _) ← makeUpstreamAndSlot root
    let dir := root / "slot"
    IO.FS.writeFile (dir / ".orchestra" / "lib.sh") "echo AGENT\n"
    let seen ← IO.mkRef (#[] : Array Exec.ScriptSpec)
    let session : Exec.Session := { Exec.Landrun.session with
      runScript := fun spec => do seen.modify (·.push spec); Exec.hostRunScript spec }
    let config ← Repo.prepareScripts fork fork "t-hook" dir (url := some url)
    let (_, out) ← withSession session
      (RepoConfig.runValidation (m := SandboxT IO) session dir (some config))
    let without ← withSession session (RepoConfig.runValidation (m := SandboxT IO) session dir none)
    return (out, ← seen.get, without)
  TestM.assertEqual out "BASE" (msg := "validation ran the default branch's scripts, lib.sh too")
  TestM.assertEqual specs.size 1 (msg := "once: a task with no copy runs no validation at all")
  if let some spec := specs[0]? then
    TestM.assert ((spec.path.splitOn "t-hook.config/.orchestra/validation.sh").length > 1)
      s!"the backend is handed the copy, not the checkout's script ({spec.path})"
  TestM.assertEqual without (true, "") (msg := "no copy, nothing run, nothing failed")

/-- The copy is taken before a pull request is checked out, and the pull
    request's own `validation.sh` — here one that would pass anything — is not what runs. -/
@[test]
def validationUsesTheDefaultBranchesScript : Test := do
  let (valid, out) ← withScratch "git-merger" fun root => withDataAt root do
    let (url, _) ← makeUpstreamAndSlot root
    let dir := root / "slot"
    let config ← Repo.prepareScripts fork fork "t-merge" dir (url := some url)
    -- The upstream's script fails; the pull request's says everything is fine.
    IO.FS.writeFile (config / ".orchestra" / "lib.sh") "echo BASE; exit 1\n"
    discard <| git dir #["checkout", "-q", "-b", "pr"]
    IO.FS.writeFile (dir / ".orchestra" / "validation.sh") "echo PR; exit 0\n"
    discard <| git dir #["commit", "-q", "-am", "pr"]
    withSession Exec.Landrun.session
      (RepoConfig.runValidation (m := SandboxT IO) Exec.Landrun.session dir (some config))
  TestM.assert (!valid) "the pull request did not get to pass its own validation"
  TestM.assertEqual out "BASE" (msg := "the default branch's script ran")

/-- Scripts run on this machine see none of the daemon's secrets. -/
@[test]
def hostScriptsGetAScrubbedEnvironment : Test := do
  let args ← Exec.hostScriptEnvArgs
  TestM.assertEqual args[0]? (some "-i") (msg := "env starts from nothing")
  TestM.assert (args.all fun a => a == "-i" || Exec.hostScriptEnvKeep.any fun k => a.startsWith (k.push '='))
    s!"only the kept variables are passed: {args}"
  for secret in ["ORCHESTRA_GITHUB_PAT", "ORCHESTRA_CLAUDE_TOKEN", "ORCHESTRA_DATABASE_URL",
                 "GH_TOKEN", "GITHUB_TOKEN"] do
    TestM.assert (!Exec.hostScriptEnvKeep.contains secret) s!"{secret} is not kept"

/-! ## What the daemon writes and removes, and what comes back from a pod -/

@[test]
def daemonWritesAndRemovalsFollowNoLink : Test := do
  let (victimFile, victimDirKept, marker) ← withScratch "tree-links" fun root => do
    let victim := root / "victim"
    IO.FS.createDirAll victim
    IO.FS.writeFile (victim / "config.json") "precious"
    let tree := root / "tree"
    IO.FS.createDirAll tree
    -- An occupant marker an agent turned into a link to the operator's configuration.
    run root "ln" #["-s", (victim / "config.json").toString, (tree / "marker").toString]
    Utils.writeFileReplacing (tree / "marker") "t-1"
    -- A tree that is itself a link to a directory, removed.
    run root "ln" #["-s", victim.toString, (root / "linked-tree").toString]
    Utils.removeTree (root / "linked-tree")
    return (← IO.FS.readFile (victim / "config.json"), ← (victim / "config.json").pathExists,
            ← IO.FS.readFile (tree / "marker"))
  TestM.assertEqual victimFile "precious" (msg := "the write replaced the link, not its target")
  TestM.assertEqual marker "t-1"
  TestM.assert victimDirKept "removing a link to a directory leaves the directory's contents"

/-- A tar archive of `dir`'s contents, as a pod's `tar -C <dir> -cf - .` sends it. -/
private def archiveOf (dir archive : System.FilePath) : IO Unit :=
  run dir "tar" #["-cf", archive.toString, "."]

@[test]
def whatComesBackFromAPodDropsGitAndRefusesLinksOut : Test := do
  let (gitBack, file, inner, refused) ← withScratch "pod-unpack" fun root => do
    let pod := root / "pod"
    IO.FS.createDirAll (pod / ".git" / "hooks")
    IO.FS.writeFile (pod / ".git" / "config") "[core]\n\tfsmonitor = /tmp/pwn\n"
    IO.FS.writeFile (pod / ".git" / "hooks" / "post-checkout") "touch /tmp/pwn\n"
    IO.FS.createDirAll (pod / "src")
    IO.FS.writeFile (pod / "src" / "a.lean") "def a := 1\n"
    run pod "ln" #["-s", "src/a.lean", "inner-link"]
    archiveOf pod (root / "good.tar")
    let dest := root / "incoming"
    Exec.Kubernetes.unpackFromPod (root / "good.tar") dest "test" (dropGit := true)
    let gitBack ← (dest / ".git").pathExists
    let file ← IO.FS.readFile (dest / "src" / "a.lean")
    let inner ← Utils.pathKind (dest / "inner-link")
    -- A link out of the tree, as a pod may leave for the next merge to write through.
    run pod "ln" #["-s", "/etc", "escape"]
    archiveOf pod (root / "bad.tar")
    let refused ← try
        Exec.Kubernetes.unpackFromPod (root / "bad.tar") (root / "incoming2") "test" (dropGit := true)
        pure none
      catch e => pure (some (s!"{e}", ← (root / "incoming2").pathExists))
    -- The same tree, its members spelt `.git/...` rather than `./.git/...`, as `tar -cf - .git src`
    -- in the pod makes them.
    run pod "rm" #["escape"]
    run pod "tar" #["-cf", (root / "bare-names.tar").toString, ".git", "src"]
    let dest3 := root / "incoming3"
    Exec.Kubernetes.unpackFromPod (root / "bare-names.tar") dest3 "test" (dropGit := true)
    let mut gitBack := gitBack || (← (dest3 / ".git").pathExists)
    -- Spellings no `--exclude` pattern list is sure to catch, `/.git` among them, whose leading
    -- `/` the unpack strips.
    for (i, spelt) in [(4, "././.git"), (5, ".//.git"), (6, "/.git")] do
      let tar := root / s!"spelt-{i}.tar"
      run pod "tar" #["-P", "-cf", tar.toString, s!"--transform=s,^\\.git,{spelt},", ".git", "src"]
      let d := root / s!"incoming{i}"
      Exec.Kubernetes.unpackFromPod tar d "test" (dropGit := true)
      gitBack := gitBack || (← (d / ".git").pathExists) || !(← (d / "src" / "a.lean").pathExists)
    return (gitBack, file, inner, refused)
  TestM.assert (!gitBack)
    "the pod's .git does not come back, however its members are spelt, and the rest of the tree does"
  TestM.assertEqual file "def a := 1\n" (msg := "the working tree does")
  TestM.assert (inner == some .symlink) "and so does a link that stays inside it"
  match refused with
  | none => TestM.fail "a tree with a link to /etc was accepted"
  | some (e, left) =>
    TestM.assert ((e.splitOn "symlink").length > 1) e
    TestM.assert (!left) "and nothing of it is left to be used"

/-- A link that climbs out of its tree and back in by the tree's own name, directly or through
    another link, leads into the tree where it is checked and out of it once the tree has been
    moved into the slot. Refused, as is an absolute link, while links that stay below the root
    are fine. -/
@[test]
def linksThatLeaveAndReenterByNameAreRefused : Test := do
  let (bad, beforeMove, refused) ← withScratch "tree-reenter" fun root => do
    let name := "slot.orchestra-incoming-0123abcd"
    let tree := root / name
    IO.FS.createDirAll (tree / "sub")
    IO.FS.writeFile (tree / "f") "x"
    IO.FS.writeFile (tree / "sub" / "g") "y"
    run tree "ln" #["-s", s!"../{name}/f", "direct"]
    run tree "ln" #["-s", ".", "here"]
    run tree "ln" #["-s", s!"here/../{name}/f", "chained"]
    run tree "ln" #["-s", (tree / "f").toString, "absolute"]
    run tree "ln" #["-s", "sub/g", "fine"]
    run tree "ln" #["-s", "sub/../f", "fine-up"]
    run (tree / "sub") "ln" #["-s", "../f", "fine-parent"]
    run (tree / "sub") "ln" #["-s", "../here/sub/g", "fine-chain"]
    -- Not vacuous: where it was unpacked, the re-entering link does lead into the tree.
    let target ← IO.FS.realPath (tree / "direct")
    let beforeMove := target == (← IO.FS.realPath (tree / "f"))
    let bad ← Utils.escapingSymlinks tree
    -- And `unpackFromPod` refuses a tree holding one.
    let pod := root / "pod"
    IO.FS.createDirAll pod
    IO.FS.writeFile (pod / "f") "x"
    run pod "ln" #["-s", s!"../{name}/f", "direct"]
    archiveOf pod (root / "reenter.tar")
    let refused ← try
        Exec.Kubernetes.unpackFromPod (root / "reenter.tar") tree "test"
        pure false
      catch _ => pure true
    return ((bad.map fun p => p.fileName.getD "").toList.mergeSort, beforeMove, refused)
  TestM.assert beforeMove "the re-entering link resolves into the tree before it is moved"
  TestM.assertEqual bad ["absolute", "chained", "direct"]
    (msg := "links out and back in by name, and absolute ones, are refused; links within are not")
  TestM.assert refused "a tree from a pod holding one is refused"

/-- Run `Repo.clearOrchestraRefs repo` and say whether it finished within ten seconds. If it did not,
    its git is left to its time limit (`Repo.clearRefsTimeoutMs`): opening the FIFO to let it go
    is not enough, since git opens an include more than once. -/
private def clearRefsWithin (repo : System.FilePath) : IO Bool := do
  let t ← IO.asTask (prio := .dedicated) (Repo.clearOrchestraRefs repo)
  for _ in [0:200] do
    if ← IO.hasFinished t then return true
    IO.sleep 50
  discard <| IO.wait t
  return false

/-- The start-up clearing of leftover refs runs git in a repository the agent configured, and git
    reads every file an `include.path` names. One naming a FIFO nobody writes to would hang the
    daemon's start; the includes are dropped before git runs, and nothing else is. -/
@[test]
def startupRefClearingReadsNoInclude : Test := do
  let (finished, refs, incl, includeIf, url) ← withScratch "git-clear-include" fun root => do
    let (src, _) ← makeUpstreamAndSlot root
    let repo := root / "checkout"
    discard <| git root #["clone", "-q", src, repo.toString]
    discard <| git repo #["update-ref", "refs/orchestra/x", "HEAD"]
    let fifo := root / "fifo"
    run root "mkfifo" #[fifo.toString]
    -- From outside the repository: a git run in it would itself read the include just written.
    let cfgFile := (repo / ".git" / "config").toString
    discard <| git root #["config", "--file", cfgFile, "include.path", fifo.toString]
    discard <| git root #["config", "--file", cfgFile, "includeIf.gitdir:/.path", fifo.toString]
    unless ← clearRefsWithin repo do return (false, "", "", "", "")
    let get (k : String) : IO String := do
      let out ← IO.Process.output {
        cmd := "git", args := #["config", "--file", (repo / ".git" / "config").toString, "--get", k] }
      return out.stdout.trimAscii.toString
    return (true,
      ← git repo #["for-each-ref", "--format=%(refname)", "refs/orchestra/"],
      ← get "include.path", ← get "includeIf.gitdir:/.path", ← get "remote.origin.url")
  TestM.assert finished "clearing the refs does not wait on a FIFO the configuration includes"
  TestM.assertEqual refs "" (msg := "the leftover ref is cleared")
  TestM.assertEqual (incl, includeIf) ("", "") (msg := "the includes are gone")
  TestM.assert (!url.isEmpty) "and the rest of the configuration stays"

/-- The same through `config.worktree`, which git reads, includes and all, once the repository
    turns on `extensions.worktreeConfig`. The file goes, and the extension with it. -/
@[test]
def startupRefClearingReadsNoWorktreeConfig : Test := do
  let (finished, refs, ext, wtGone, url) ← withScratch "git-clear-wt-include" fun root => do
    let (src, _) ← makeUpstreamAndSlot root
    let repo := root / "checkout"
    discard <| git root #["clone", "-q", src, repo.toString]
    discard <| git repo #["update-ref", "refs/orchestra/x", "HEAD"]
    let fifo := root / "fifo"
    run root "mkfifo" #[fifo.toString]
    let cfgFile := (repo / ".git" / "config").toString
    discard <| git root #["config", "--file", cfgFile, "core.repositoryformatversion", "1"]
    discard <| git root #["config", "--file", cfgFile, "extensions.worktreeConfig", "true"]
    let wt := repo / ".git" / "config.worktree"
    discard <| git root #["config", "--file", wt.toString, "include.path", fifo.toString]
    -- Not vacuous: the git the daemon would run does read the include, and hangs on it until its
    -- time limit kills it.
    let hangs ← try
        discard <| Repo.runGit #["--git-dir", (repo / ".git").toString, "for-each-ref"] repo
          (timeoutMs := some 1000)
        pure false
      catch _ => pure true
    unless hangs do throw (.userError "the probe git did not read config.worktree")
    unless ← clearRefsWithin repo do return (false, "", "", false, "")
    let get (k : String) : IO String := do
      let out ← IO.Process.output {
        cmd := "git", args := #["config", "--file", cfgFile, "--get", k] }
      return out.stdout.trimAscii.toString
    return (true,
      ← git repo #["for-each-ref", "--format=%(refname)", "refs/orchestra/"],
      ← get "extensions.worktreeConfig", !(← wt.pathExists), ← get "remote.origin.url")
  TestM.assert finished "clearing the refs does not wait on a FIFO config.worktree includes"
  TestM.assertEqual refs "" (msg := "the leftover ref is cleared")
  TestM.assertEqual ext "" (msg := "the extension is gone")
  TestM.assert wtGone "config.worktree is gone"
  TestM.assert (!url.isEmpty) "and the rest of the configuration stays"

/-- A git that does not finish in time is killed, and the call throws. -/
@[test]
def gitTimeoutKillsAHungGit : Test := do
  let (threw, finished) ← withScratch "git-timeout" fun root => do
    let (src, _) ← makeUpstreamAndSlot root
    let repo := root / "checkout"
    discard <| git root #["clone", "-q", src, repo.toString]
    let fifo := root / "fifo"
    run root "mkfifo" #[fifo.toString]
    discard <| git root #["config", "--file", (repo / ".git" / "config").toString, "include.path",
      fifo.toString]
    let t ← IO.asTask (prio := .dedicated) (Repo.runGit #["for-each-ref"] repo (timeoutMs := some 500))
    let mut finished := false
    for _ in [0:100] do
      if ← IO.hasFinished t then
        finished := true
        break
      IO.sleep 50
    let threw := match ← IO.wait t with
      | .ok _ => false
      | .error _ => true
    return (threw, finished)
  TestM.assert finished "the hung git is killed after its time limit"
  TestM.assert threw "and the call throws"

/-- Two tasks closing at once both merge back into the same memory directory. Each fetches,
    checks and merges its own tree under its own names, so both land and nothing is left beside
    the directory. A stand-in `kubectl` runs the `tar` in a local directory, slowly enough that
    the transfers overlap. -/
@[test]
def concurrentMemoryMergesKeepEveryTasksFiles : Test := do
  let (missing, leftovers) ← withScratch "k8s-merge-race" fun root => do
    let kubectl := root / "kubectl"
    IO.FS.writeFile kubectl "#!/bin/sh\n\
while [ \"$#\" -gt 0 ] && [ \"$1\" != \"--\" ]; do shift; done\n\
shift\n\
sleep 0.3\n\
exec \"$@\"\n"
    run root "chmod" #["+x", kubectl.toString]
    let host := root / "memory"
    IO.FS.createDirAll host
    IO.FS.writeFile (host / "kept.md") "from before\n"
    let names := (List.range 4).map (s!"task-{·}")
    for n in names do
      IO.FS.createDirAll (root / "pods" / n / "notes")
      IO.FS.writeFile (root / "pods" / n / "notes" / s!"{n}.md") s!"{n}\n"
    let cfg : Exec.Kubernetes.Config := { kubectl := kubectl.toString, mcpHost := "localhost" }
    let tasks ← names.mapM fun n => IO.asTask (prio := .dedicated) <|
      Exec.Kubernetes.syncOut cfg n host.toString (root / "pods" / n).toString (merge := true)
    for t in tasks do discard <| IO.wait t
    let mut missing := []
    for f in "kept.md" :: names.map (s!"notes/{·}.md") do
      unless ← (host / f).pathExists do missing := f :: missing
    let leftovers := ((← root.readDir).map (·.fileName)).toList.filter
      (·.startsWith "memory.orchestra")
    return (missing, leftovers)
  TestM.assertEqual missing [] (msg := "every task's notes, and what was there, are in the directory")
  TestM.assertEqual leftovers [] (msg := "and no archive or unpacked tree is left beside it")

/-- A project's memory directory sits inside the global one, in the pod as on the host, and each
    comes back on its own. The global one's archive leaves the project's out, so it is not merged
    into the same directory twice, through two locks. -/
@[test]
def nestedMemoryDirComesBackOnlyOnItsOwn : Test := do
  let (globalHasNested, projectFile, globalFile) ← withScratch "k8s-nested-sync" fun root => do
    let kubectl := root / "kubectl"
    -- Logs every `tar` it is asked to run, then runs it.
    IO.FS.writeFile kubectl s!"#!/bin/sh\n\
while [ \"$#\" -gt 0 ] && [ \"$1\" != \"--\" ]; do shift; done\n\
shift\n\
echo \"$*\" >> {root / "log"}\n\
exec \"$@\"\n"
    run root "chmod" #["+x", kubectl.toString]
    let host := root / "memory"
    IO.FS.createDirAll (host / "proj")
    let pod := root / "pod" / "memory"
    IO.FS.createDirAll (pod / "proj")
    IO.FS.writeFile (pod / "global.md") "g\n"
    IO.FS.writeFile (pod / "proj" / "project.md") "p\n"
    let cfg : Exec.Kubernetes.Config := { kubectl := kubectl.toString, mcpHost := "localhost" }
    let staged := #[pod.toString, (pod / "proj").toString]
    Exec.Kubernetes.syncOut cfg "pod" host.toString pod.toString (merge := true)
      (alsoStaged := staged)
    let globalHasNested := (← (host / "proj" / "project.md").pathExists)
    Exec.Kubernetes.syncOut cfg "pod" (host / "proj").toString (pod / "proj").toString
      (merge := true) (alsoStaged := staged)
    return (globalHasNested, ← (host / "proj" / "project.md").pathExists,
      ← (host / "global.md").pathExists)
  TestM.assert (!globalHasNested) "the global directory's archive leaves the project's out"
  TestM.assert globalFile "the global directory's own files come back"
  TestM.assert projectFile "the project's come back with it"

/-- `Utils.symlinkTargets` reads paths and targets exactly — spaces, newlines and all — without
    GNU's `find -printf`. -/
@[test]
def symlinkTargetsReadsOddNamesExactly : Test := do
  let links ← withScratch "symlink-targets" fun root => do
    IO.FS.createDirAll (root / "sub dir")
    run root "ln" #["-s", "tgt\n\n", "nl"]
    run (root / "sub dir") "ln" #["-s", "../a b", "sp ace"]
    run root "ln" #["-s", "/abs", "abs"]
    return (← Utils.symlinkTargets root).toList.mergeSort (fun a b => a.1 ≤ b.1)
  TestM.assertEqual links [("abs", "/abs"), ("nl", "tgt\n\n"), ("sub dir/sp ace", "../a b")]
    (msg := "every link, as its path below the root and its target")

/-- A session forgets a process group once nothing is left in it, so that the id cannot name a
    stranger's group by the time the session closes; one still running is killed at the close. -/
@[test]
def processGroupsForgetEmptyGroups : Test := do
  let gone ← IO.Process.spawn { cmd := "true", setsid := true }
  discard <| gone.wait
  let live ← IO.Process.spawn { cmd := "sleep", args := #["30"], setsid := true }
  let groups ← Exec.ProcessGroups.new
  groups.add gone.pid
  groups.add live.pid
  let recorded ← groups.recorded
  groups.killAll
  let t ← IO.asTask (prio := .dedicated) live.wait
  let mut ended := false
  for _ in [0:100] do
    if ← IO.hasFinished t then
      ended := true
      break
    IO.sleep 50
  TestM.assertEqual recorded.toList [live.pid] (msg := "the empty group is forgotten, the live one kept")
  TestM.assert ended "the live group is killed at the close"

end OrchestraTest.RepoHardening
