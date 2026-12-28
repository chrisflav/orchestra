import Orchestra.Config
import Orchestra.Dirs
import Orchestra.Utils.Files

/-!
# The memory directories, as a capability

`MonadMemoryDirs m` is the right to create the directories a task is given as its memory, under
`<data>`: the global one, one per upstream repository, and one per identity. It is one authority
because it is one kind of thing: a directory a sandbox gets read-write and that outlives the task.
Which of them a task gets is `TaskRunner`'s generic code (`resolveMemoryDirs`), so a fake runs it.

Not part of `MonadIdentityStore`, though an identity's memory is reached by naming the identity:
that class reads `<config>/identities`, and this one creates directories under `<data>`, where the
shared memories are too. The `IO` instance is the code `TaskRunner` and `Identity` had inline
before, over the same layout, which moved here with it.
-/

namespace Orchestra

/-- One memory directory a task can be given. -/
inductive MemoryDir where
  /-- The global memory, `<data>/memory/_global`, shared by every task whose `memory` asks for
      it. -/
  | global
  /-- An upstream repository's memory, `<data>/memory/<owner>/<name>` (lowercased). -/
  | project (upstream : Repository)
  /-- An identity's own memory, `<data>/identities/<name>/memory` (`Orchestra.Identity` says why
      not under `<data>/memory`). -/
  | identity (name : String)
deriving BEq, Repr

namespace Identity

/-- The root of one identity's own data: `<data>/identities/<name>`. -/
def identityDataDir (name : String) : IO System.FilePath := do
  Utils.ensureConfigName "identity" name
  return (← Dirs.dataBase) / "identities" / name

/-- The identity's memory directory. Not created — see `ensureMemoryDir`. -/
def memoryDir (name : String) : IO System.FilePath := do
  return (← identityDataDir name) / "memory"

/-- The identity's memory directory, created if this is the first task to run as it. -/
def ensureMemoryDir (name : String) : IO System.FilePath := do
  let dir ← memoryDir name
  IO.FS.createDirAll dir
  return dir

end Identity

/-! ## The layout under `<data>/memory`

```
<data>/memory/_global/          -- global memory (`memory: global` or `both`)
<data>/memory/<owner>/<name>/   -- one upstream repository's memory, both halves lowercased
<data>/memory/.layout           -- the layout marker, written once the tree is in this shape
```

No memory directory is inside another, so a task given one reaches only that one. The mapping
from a repository to its directory is injective: owner and name are separate path components,
`Repository.validOwner`/`validName` keep both to characters that cannot form a separator or a
dot-segment, and an owner cannot begin with `_`, so no repository's directory is `_global`.
Lowercasing follows GitHub, for which `Owner/Repo` and `owner/repo` are one repository.

Before this layout, global memory was `<data>/memory` itself and a repository's was
`<data>/memory/<owner>-<name>` inside it, which gave every task with global memory every
repository's, and let `a-b/c` and `a/b-c` share one. `Orchestra.MemoryLayout` moves an old tree
into this shape at start-up.
-/

/-- The global memory's directory name under `<data>/memory`. -/
def MemoryDir.globalName : String := "_global"

/-- The layout marker's file name under `<data>/memory`. -/
def MemoryDir.layoutMarker : String := ".layout"

/-- The current layout version, the contents of the marker. -/
def MemoryDir.layoutVersion : String := "2"

/-- Where `dir` is, relative to the data directory. Refuses a repository whose owner or name is
    not one GitHub allows (a policy's `owner/*`, say), and an identity name that is not a usable
    configuration name: either would otherwise be a path component naming something else. -/
def MemoryDir.relPath : MemoryDir → Except String System.FilePath
  | .global => .ok (System.FilePath.mk "memory" / MemoryDir.globalName)
  | .project upstream =>
    if Repository.validOwner upstream.owner && Repository.validName upstream.name then
      .ok (System.FilePath.mk "memory" / upstream.owner.toLower / upstream.name.toLower)
    else .error s!"'{upstream}' is not a repository a memory directory can be named after"
  | .identity name => do
    Utils.checkConfigName "identity" name
    return System.FilePath.mk "identities" / name / "memory"

/-- Whether `memBase` (`<data>/memory`) is in the current layout. -/
def MemoryDir.layoutCurrent (memBase : System.FilePath) : IO Bool := do
  let marker := memBase / MemoryDir.layoutMarker
  if !(← marker.pathExists) then return false
  return (← IO.FS.readFile marker).trimAscii.toString == MemoryDir.layoutVersion

/-- Make sure `memBase` is in the current layout before a directory is created in it: a tree that
    does not exist yet, or is empty, simply gets the marker. One with content and no marker is an
    old tree that `Orchestra.MemoryLayout.migrate` has not moved yet; creating directories in it
    would mix the two layouts, so that is refused. The daemon and `orchestra run` migrate at
    start-up, before anything gets here. -/
def MemoryDir.ensureLayout (memBase : System.FilePath) : IO Unit := do
  if ← MemoryDir.layoutCurrent memBase then return
  IO.FS.createDirAll memBase
  unless (← memBase.readDir).isEmpty do
    throw (.userError s!"{memBase} is in the old memory layout and has not been migrated; \
start the daemon (or `orchestra run`), which migrates it")
  Utils.writeFileAtomically (memBase / MemoryDir.layoutMarker) MemoryDir.layoutVersion

/-- Whether `path` is one of the memory directories under the data directory `base`, in the current
    layout: the global one, a repository's (`<owner>/<name>`, lowercased, each half one GitHub
    allows) or an identity's. Spelt exactly as `MemoryDir.relPath` spells it — no `.` or `..`
    segment, no doubled or trailing separator — since what is checked here is a path read back from
    outside the daemon (`Kubernetes.salvageMemory`) before anything is written into it. -/
def MemoryDir.isMemoryDirPath (base : System.FilePath) (path : String) : Bool :=
  let root := base.toString
  let root := if root.endsWith "/" then (root.dropEnd 1).toString else root
  if root.isEmpty || !path.startsWith (root ++ "/") then false
  else match ((path.drop (root.length + 1)).toString.splitOn "/") with
    | ["memory", g] => g == MemoryDir.globalName
    | ["memory", owner, name] =>
      Repository.validOwner owner && Repository.validName name
        && owner == owner.toLower && name == name.toLower
    | ["identities", name, "memory"] => Utils.validConfigName name
    | _ => false

/-- `MemoryDir.isMemoryDirPath` against this process's data directory. -/
def MemoryDir.isDaemonMemoryDir (path : String) : IO Bool := do
  return MemoryDir.isMemoryDirPath (← Dirs.dataBase) path

/-- The memory directories under the data directory `base` that exist (`MemoryDir.isMemoryDirPath`):
    the global one, every repository's and every identity's. Read without following a link. -/
def MemoryDir.existingDirs (base : System.FilePath) : IO (Array System.FilePath) := do
  let isDir (p : System.FilePath) : IO Bool := do
    match ← p.symlinkMetadata.toBaseIO with
    | .ok md => return md.type == .dir
    | .error _ => return false
  let list (p : System.FilePath) : IO (Array System.FilePath) := do
    if !(← isDir p) then return #[]
    return (← p.readDir).map (·.path)
  let mut found := #[]
  for owner in ← list (base / "memory") do
    if ← isDir owner then
      if MemoryDir.isMemoryDirPath base owner.toString then found := found.push owner
      else
        for repo in ← list owner do
          if MemoryDir.isMemoryDirPath base repo.toString && (← isDir repo) then
            found := found.push repo
  for ident in ← list (base / "identities") do
    let mem := ident / "memory"
    if MemoryDir.isMemoryDirPath base mem.toString && (← isDir mem) then found := found.push mem
  return found

/-- Creating the memory directories. -/
class MonadMemoryDirs (m : Type → Type) where
  /-- Where `dir` is, created if this is the first task to be given it. Throws when it cannot be
      created, or when an identity's name is not a usable configuration name. -/
  ensureMemoryDir : (dir : MemoryDir) → m System.FilePath

export MonadMemoryDirs (ensureMemoryDir)

instance : MonadMemoryDirs IO where
  ensureMemoryDir
    | .identity name => Identity.ensureMemoryDir name
    | dir => do
      let rel ← match dir.relPath with
        | .ok r => pure r
        | .error e => throw (IO.userError e)
      let base ← Dirs.dataBase
      MemoryDir.ensureLayout (base / "memory")
      let path := base / rel
      IO.FS.createDirAll path
      return path

instance (priority := low) (m n) [MonadLift m n] [MonadMemoryDirs m] : MonadMemoryDirs n where
  ensureMemoryDir dir := liftM (ensureMemoryDir dir : m System.FilePath)

end Orchestra
