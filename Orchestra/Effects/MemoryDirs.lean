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
  /-- The global memory, `<data>/memory`, shared by every task whose `memory` asks for it. -/
  | global
  /-- An upstream repository's memory, `<data>/memory/<owner>-<name>`. -/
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

/-- The name of an upstream's directory under `<data>/memory`. -/
def MemoryDir.projectName (upstream : Repository) : String :=
  s!"{upstream.owner}-{upstream.name}"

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
      let memBase := (← Dirs.dataBase) / "memory"
      let path := match dir with
        | .project upstream => memBase / MemoryDir.projectName upstream
        | _ => memBase
      IO.FS.createDirAll path
      return path

instance (priority := low) (m n) [MonadLift m n] [MonadMemoryDirs m] : MonadMemoryDirs n where
  ensureMemoryDir dir := liftM (ensureMemoryDir dir : m System.FilePath)

end Orchestra
