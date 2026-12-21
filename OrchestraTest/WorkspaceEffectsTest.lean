import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra

/-!
# Git and a task's workspace, against the fake GitHub and for real

`MonadGit`'s contract in the fake world: a clone on the remote's default branch, what the tree
holds against `HEAD`, a commit, a branch and its push, a push that would not move forward, a
checkout that keeps untracked files. `MonadWorkspace`'s: the trees `Repo` makes for a task, the
configuration copy, a slot kept for its own continuation, and their removal. Then `MonadGit` in
`IO`, on a temporary repository and a bare one standing in for the remote.
-/

namespace OrchestraTest.WorkspaceEffects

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

private def files : List (String × String) :=
  [("README.md", "orchestra\n"), (".orchestra/config.json", "{}"), (".orchestra/init.sh", "true")]

/-- The fake GitHub with the upstream and its fork, both at the same first commit. -/
private def world : Fake.World :=
  let w := Fake.withRemote (Fake.urlOf upstream) files {}
  let first := w.gitCommits[0]!.id
  { w with gitRemotes := w.gitRemotes ++ [{ url := Fake.urlOf fork, branches := [("main", first)] }] }

private def dir : System.FilePath := "work"

/-! ## Git, in the fake world -/

@[test]
def git_cloneCommitBranchAndPushLandOnTheRemote : Test := do
  let (r, w) ← runFake (do
      gitClone (Fake.urlOf fork) dir (some "ghs-task")
      let clean ← gitStatus dir
      Fake.writeFile dir "README.md" "orchestra, edited\n"
      Fake.writeFile dir "NOTES.md" "new\n"
      let dirty ← gitStatus dir
      gitCreateBranch dir "fix-readme" "HEAD"
      let c ← gitCommitAll dir "edit the readme"
      let again ← gitCommitAll dir "nothing"
      gitPush dir "origin" "fix-readme" (some "ghs-task") false
      return (clean, dirty, c, again, ← gitCurrentBranch dir, ← gitRemoteUrl dir))
    world
  let some (clean, dirty, c, again, branch, url) := r | return
  TestM.assertEqual clean #[]
  TestM.assertEqual dirty #["?? NOTES.md", " M README.md"]
  TestM.assert c.isSome "a commit was made"
  TestM.assertEqual again none (msg := "nothing left to commit")
  TestM.assertEqual branch (some "fix-readme")
  TestM.assertEqual url (some (Fake.urlOf fork))
  TestM.assertEqual (w.gitPushes.map fun p => (p.url, p.branch, some p.commit, p.token))
    #[(Fake.urlOf fork, "fix-readme", c, some "ghs-task")]
  TestM.assertEqual (Fake.remoteBranch w (Fake.urlOf fork) "fix-readme") c
  let pushed := (c.bind (Fake.commitOf w ·)).map (·.files.lookup "NOTES.md")
  TestM.assertEqual pushed (some (some "new\n"))

@[test]
def git_aPushThatWouldNotMoveForwardIsRefusedUnlessForced : Test := do
  let push (force : Bool) : Fake.M Unit := do
    gitClone (Fake.urlOf fork) dir none
    -- Somebody else moved `main` on meanwhile.
    gitClone (Fake.urlOf fork) "other" none
    Fake.writeFile "other" "A.md" "a"
    discard <| gitCommitAll "other" "theirs"
    gitPush "other" "origin" "main" none false
    Fake.writeFile dir "B.md" "b"
    discard <| gitCommitAll dir "mine"
    gitPush dir "origin" "main" none force
  let (e, w) := errorOf (push false) world
  TestM.assert (mentions e "non-fast-forward") e
  TestM.assertEqual w.gitPushes.size 1 (msg := "only theirs landed")
  let (_, w) ← runFake (push true) world
  TestM.assertEqual (w.gitPushes.map (·.force)) #[false, true]

@[test]
def git_checkoutSwitchesTheTreeAndKeepsWhatIsUntracked : Test := do
  let (r, _) ← runFake (do
      gitClone (Fake.urlOf upstream) dir none
      let first ← gitRevParse dir "HEAD"
      Fake.writeFile dir "README.md" "changed"
      discard <| gitCommitAll dir "change"
      Fake.writeFile dir "scratch.txt" "mine"
      gitCheckout dir (first.getD "")
      return (← gitCurrentBranch dir, ← gitStatus dir, ← gitDiffNames dir "main",
        ← gitRevParse dir "nonsense"))
    world
  TestM.assertEqual r (some (none, #["?? scratch.txt"], #["README.md"], none))
  let (e, _) := errorOf (do gitClone (Fake.urlOf upstream) dir none; gitCheckout dir "nowhere") world
  TestM.assert (mentions e "did not match") e

@[test]
def git_aFailingRemoteChangesNothing : Test := do
  let (e, w) := errorOf (gitClone (Fake.urlOf upstream) dir none)
    { world with gitFailure := some "could not resolve host: github.com" }
  TestM.assertEqual e "could not resolve host: github.com"
  TestM.assertEqual w.dirs.length 0
  let (e, _) := errorOf (gitClone "https://github.com/nobody/nothing.git" dir none) world
  TestM.assert (mentions e "not found") e

/-! ## The workspace, in the fake world -/

@[test]
def workspace_aTaskCheckoutIsTheDefaultBranchWithItsOwnConfigurationCopy : Test := do
  let (r, w) ← runFake (do
      let tree ← ensureTaskCheckout fork upstream "t1" (some "ghs") none
      let config ← prepareScripts fork upstream "t1" tree (some "ghs")
      let tmp ← ensureCheckoutTmp fork "t1"
      return (tree, config, tmp, ← gitRemoteUrl tree, ← gitCurrentBranch tree))
    world
  let some (tree, config, tmp, url, branch) := r | return
  TestM.assertEqual url (some (Fake.urlOf fork))
  TestM.assertEqual branch (some "main")
  TestM.assertEqual ((w.dirs.lookup tree.toString).map (·.files.length)) (some 3)
  TestM.assertEqual ((w.dirs.lookup config.toString).map (·.files.map (·.1)))
    (some [".orchestra/config.json", ".orchestra/init.sh"]) (msg := "the scripts and nothing else")
  let (gone, w) ← runFake (do
      removeCheckoutDirs fork "t1"
      return (← workspacePathExists tree, ← workspacePathExists config, ← workspacePathExists tmp))
    w
  TestM.assertEqual gone (some (false, false, false))
  TestM.assertEqual w.workspaceCalls
    #["ensureTaskCheckout chrisflav-agents/orchestra t1", "prepareScripts chrisflav-agents/orchestra t1",
      "removeCheckoutDirs chrisflav-agents/orchestra t1"]

@[test]
def workspace_aSlotIsKeptOnlyForTheContinuationOfItsOccupant : Test := do
  let (r, w) ← runFake (do
      let p ← ensureSlot fork upstream { slot := 0, occupant := some "t1" } none none
      Fake.writeFile p "WIP.md" "t1's work"
      let kept ← ensureSlot fork upstream { slot := 0, occupant := some "t2", resumeFrom := some "t1" } none none
      let keptWip ← workspacePathExists (kept / "WIP.md")
      let reset ← ensureSlot fork upstream { slot := 0, occupant := some "t3", resumeFrom := some "t1" } none none
      return (keptWip, ← workspacePathExists (reset / "WIP.md"), ← poolOccupant (some fork) 0))
    world
  TestM.assertEqual r (some (true, false, some "t3"))
  TestM.assertEqual w.removedDirs.size 1 (msg := "the reset, and only it")

@[test]
def workspace_aCheckoutTaskGetsItsCommitDetachedOrNothingForAnUnknownCommit : Test := do
  let first := world.gitCommits[0]!.id
  let (r, w) ← runFake (do
      let (tree, config) ← prepareCheckout fork upstream "t1" { commit := first } none true
      return (← gitRevParse tree "HEAD", ← gitCurrentBranch tree, config))
    world
  TestM.assertEqual r (some (some first, none, "repos/chrisflav-agents/orchestra-tasks/t1.config"))
  TestM.assertEqual w.dirs.length 2
  let (_, w) ← runFake (prepareCheckout fork upstream "t1" { commit := first } none false) world
  TestM.assertEqual w.dirs.length 1 (msg := "no tree built, the configuration copied")
  let (e, _) := errorOf (prepareCheckout fork upstream "t1" { commit := String.ofList (List.replicate 40 'f') } none true) world
  TestM.assert (mentions e "is not a commit") e

/-! ## Git, in `IO` -/

/-- `git` with an identity of its own, for building the fixture. -/
private def git (cwd : System.FilePath) (args : Array String) : IO String := do
  let out ← IO.Process.output
    { cmd := "git"
      args := #["-c", "user.name=t", "-c", "user.email=t@example.org", "-c", "commit.gpgsign=false",
                "-c", "init.defaultBranch=main"] ++ args
      cwd }
  if out.exitCode != 0 then throw (.userError s!"git {args} failed: {out.stderr}")
  return out.stdout.trimAscii.toString

@[test]
def io_git_cloneCommitBranchAndPushToARepositoryOnThisDisk : Test := do
  let root ← IO.FS.createTempDir
  try
    let remote := root / "remote.git"
    let seed := root / "seed"
    discard <| git root #["init", "--quiet", "--bare", remote.toString]
    IO.FS.createDirAll seed
    discard <| git seed #["init", "--quiet"]
    IO.FS.writeFile (seed / "README.md") "orchestra\n"
    discard <| git seed #["add", "README.md"]
    discard <| git seed #["commit", "--quiet", "-m", "first"]
    discard <| git seed #["push", "--quiet", remote.toString, "main"]
    let work := root / "work"
    gitClone (m := IO) remote.toString work none
    TestM.assertEqual (← gitCurrentBranch (m := IO) work) (some "main")
    TestM.assertEqual (← gitStatus (m := IO) work) #[]
    TestM.assertEqual (← gitRemoteUrl (m := IO) work) (some remote.toString)
    IO.FS.writeFile (work / "README.md") "edited\n"
    IO.FS.writeFile (work / "NOTES.md") "new\n"
    TestM.assertEqual (← gitStatus (m := IO) work) #["?? NOTES.md", " M README.md"]
    gitCreateBranch (m := IO) work "feature" "HEAD"
    let c ← gitCommitAll (m := IO) work "the daemon's commit"
    TestM.assert c.isSome "committed"
    TestM.assertEqual (← gitCommitAll (m := IO) work "again") none
    TestM.assertEqual (← gitRevParse (m := IO) work "HEAD") c
    TestM.assertEqual (← gitDiffNames (m := IO) work "main") #["NOTES.md", "README.md"]
    gitPush (m := IO) work "origin" "feature" none false
    TestM.assertEqual (some (← git root #["--git-dir", remote.toString, "rev-parse", "feature"])) c
    gitCheckout (m := IO) work "main"
    TestM.assertEqual (← IO.FS.readFile (work / "README.md")) "orchestra\n"
    gitConfigSet (m := IO) work "orchestra.task" "t1"
    TestM.assertEqual (← gitConfigGet (m := IO) work "orchestra.task") (some "t1")
    TestM.assertEqual (← gitConfigGet (m := IO) work "orchestra.none") none
  finally
    IO.FS.removeDirAll root

end OrchestraTest.WorkspaceEffects
