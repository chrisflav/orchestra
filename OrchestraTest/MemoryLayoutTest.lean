import OrchestraTest.TestM
import Orchestra

open Orchestra

/-!
# The memory directories: one per repository, none inside another

`MemoryDir.relPath` maps a repository to `memory/<owner>/<name>` and global memory to
`memory/_global`, and `MemoryLayout.migrate` moves a tree of the old layout (global memory at the
root, `<owner>-<name>` directories inside it) into that shape.
-/

namespace OrchestraTest.MemoryLayout

private def repo (s : String) : Repository :=
  match Repository.parse s with
  | .ok r => r
  | .error e => panic! e

@[test]
def repositoryParse_holdsBothHalvesToGitHubsCharacters : Test := do
  TestM.assert (Repository.parse "chrisflav/orchestra").toBool
  TestM.assert (Repository.parse "a-b/c.d_e").toBool
  TestM.assert (Repository.parse "org/*").toBool (msg := "a policy's wildcard")
  for bad in ["../x", "a/..", "a/.", "-a/b", "_a/b", "a b/c", "a/b c", "a/b\nc", "a/", "/b",
              "a/b/c", "ä/b", "a/b:c"] do
    TestM.assert (!(Repository.parse bad).toBool) (msg := s!"'{bad}' is refused")

@[test]
def memoryDirs_areDisjointAndInjective : Test := do
  let p (d : MemoryDir) : String := (d.relPath.toOption.map toString).getD "refused"
  TestM.assertEqual (p .global) "memory/_global"
  TestM.assertEqual (p (.project (repo "Chrisflav/Orchestra"))) "memory/chrisflav/orchestra"
    (msg := "one repository, however it is spelt")
  TestM.assert (p (.project (repo "a-b/c")) != p (.project (repo "a/b-c")))
    (msg := "the old layout gave these one directory")
  TestM.assertEqual (p (.project (repo "org/*"))) "refused"
    (msg := "a wildcard names no directory")
  TestM.assertEqual (p (.project { owner := "..", name := "x" })) "refused"
    (msg := "a repository that did not come through `parse` is checked again")

private def withTempDir (label : String) (act : System.FilePath → IO α) : IO α := do
  let dir := System.FilePath.mk "/tmp" / s!"orchestra-{label}-{← IO.monoNanosNow}"
  IO.FS.createDirAll dir
  try act dir finally IO.FS.removeDirAll dir

@[test]
def migrate_movesAnOldTreeApart : Test := do
  let (log, layout) ← withTempDir "memory-migrate" fun base => do
    let mem := base / "memory"
    IO.FS.createDirAll (mem / "chrisflav-orchestra")
    IO.FS.writeFile (mem / "chrisflav-orchestra" / "note.md") "project"
    IO.FS.createDirAll (mem / "a-b-c")
    IO.FS.writeFile (mem / "a-b-c" / "note.md") "ambiguous"
    IO.FS.createDirAll (mem / "build-notes")
    IO.FS.writeFile (mem / "global.md") "global"
    let known := [repo "chrisflav/orchestra", repo "a-b/c", repo "a/b-c"]
    let log ← MemoryLayout.migrate mem known
    let again ← MemoryLayout.migrate mem known
    let read (p : System.FilePath) : IO String := do
      if ← p.pathExists then IO.FS.readFile p else pure "missing"
    return (log.size + again.size, #[
      ← read (mem / "chrisflav" / "orchestra" / "note.md"),
      ← read (mem / "_global" / "global.md"),
      toString (← (mem / "_global" / "build-notes").isDir),
      ← read (mem / "_unclaimed" / "a-b-c" / "note.md"),
      toString (← (mem / "chrisflav-orchestra").pathExists),
      toString (← (mem / "_migrating").pathExists),
      toString (← MemoryDir.layoutCurrent mem)])
  TestM.assertEqual log 4 (msg := "four entries moved, and nothing on the second run")
  TestM.assertEqual layout
    #["project", "global", "true", "ambiguous", "false", "false", "true"]

/-- A crash after the entries were staged is picked up where it stopped: the staged entries are
    placed, and a new-layout directory is not mistaken for old global memory. -/
@[test]
def migrate_resumesAfterACrash : Test := do
  let placed ← withTempDir "memory-migrate-resume" fun base => do
    let mem := base / "memory"
    IO.FS.createDirAll (mem / "_migrating" / "chrisflav-orchestra")
    IO.FS.writeFile (mem / "_migrating" / ".staged") ""
    IO.FS.writeFile (mem / "_migrating" / "global.md") "global"
    -- What the interrupted run had already placed.
    IO.FS.createDirAll (mem / "o" / "r")
    discard <| MemoryLayout.migrate mem [repo "chrisflav/orchestra"]
    return #[← (mem / "chrisflav" / "orchestra").isDir, ← (mem / "_global" / "global.md").pathExists,
             ← (mem / "o" / "r").isDir, ← (mem / "_global" / "o").pathExists]
  TestM.assertEqual placed #[true, true, true, false]

/-- A crash while the staging directory is removed leaves it next to a current marker. The rerun
    removes it and moves nothing. -/
@[test]
def migrate_finishesAnInterruptedCleanup : Test := do
  let (log, state) ← withTempDir "memory-migrate-cleanup" fun base => do
    let mem := base / "memory"
    IO.FS.createDirAll (mem / "_global")
    IO.FS.writeFile (mem / "_global" / "g.md") "global"
    IO.FS.createDirAll (mem / "acme" / "secret")
    IO.FS.writeFile (mem / "acme" / "secret" / "p.md") "project"
    IO.FS.createDirAll (mem / "_migrating")
    IO.FS.writeFile (mem / "_migrating" / ".staged") ""
    IO.FS.writeFile (mem / MemoryDir.layoutMarker) MemoryDir.layoutVersion
    let log ← MemoryLayout.migrate mem [repo "acme/secret"]
    return (log.size, #[← (mem / "_migrating").pathExists,
      ← (mem / "acme" / "secret" / "p.md").pathExists, ← (mem / "_global" / "g.md").pathExists,
      ← (mem / "_global" / "acme").pathExists])
  TestM.assertEqual log 0
  TestM.assertEqual state #[false, true, true, false]

/-- A tree in the new layout whose marker is missing (an empty staging directory beside it, say) is
    not merged into global memory: `_global`, `_unclaimed` and the owners' directories stay. -/
@[test]
def migrate_leavesANewLayoutTreeWithoutMarkerInPlace : Test := do
  let state ← withTempDir "memory-migrate-nomarker" fun base => do
    let mem := base / "memory"
    IO.FS.createDirAll (mem / "_global" / "notes")
    IO.FS.createDirAll (mem / "_unclaimed" / "a-b-c")
    IO.FS.createDirAll (mem / "acme" / "secret")
    IO.FS.writeFile (mem / "acme" / "secret" / "p.md") "project"
    IO.FS.createDirAll (mem / "_migrating")
    discard <| MemoryLayout.migrate mem [repo "acme/secret"]
    return #[← (mem / "acme" / "secret" / "p.md").pathExists, ← (mem / "_global" / "notes").isDir,
      ← (mem / "_unclaimed" / "a-b-c").isDir, ← (mem / "_global" / "acme").pathExists,
      ← (mem / "_global" / "_global").pathExists, ← (mem / "_migrating").pathExists,
      ← MemoryDir.layoutCurrent mem]
  TestM.assertEqual state #[true, true, true, false, false, false, true]

/-- Creating a memory directory in a tree that was never migrated is refused rather than mixing
    the two layouts; an empty or new tree just gets the marker. -/
@[test]
def ensureLayout_refusesAnUnmigratedTree : Test := do
  let (fresh, refused) ← withTempDir "memory-ensure" fun base => do
    MemoryDir.ensureLayout (base / "new")
    let fresh ← MemoryDir.layoutCurrent (base / "new")
    IO.FS.createDirAll (base / "old")
    IO.FS.writeFile (base / "old" / "note.md") "x"
    let refused ← try MemoryDir.ensureLayout (base / "old"); pure false catch _ => pure true
    return (fresh, refused)
  TestM.assert fresh (msg := "a new tree is in the current layout")
  TestM.assert refused (msg := "an old tree is refused until it is migrated")

/-- A data directory without `memory/` gets the layout marker instead of a read error (#305). -/
@[test]
def ensureAt_missingMemoryDirGetsMarker : Test := do
  let current ← withTempDir "memory-ensure-missing" fun base => do
    MemoryLayout.ensureAt (base / "memory")
    MemoryDir.layoutCurrent (base / "memory")
  TestM.assert current (msg := "a missing memory directory is created in the current layout")

end OrchestraTest.MemoryLayout
