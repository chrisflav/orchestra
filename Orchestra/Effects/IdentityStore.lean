import Orchestra.Config
import Orchestra.Dirs
import Orchestra.Utils.Files

/-!
# The identities directory, as a capability

`MonadIdentityStore m` is the right to read the identity records under
`<config>/identities`: which identities there are, one's `identity.json` and its `AGENTS.md`.
The store answers the records as text, as the queue store answers rows (`docs/effects.md`, §3.2):
parsing a record, checking it against the name it is stored under, and what a listing does with
one that does not parse, are `Orchestra.Identity`'s generic code, so a fake store runs them.

The `IO` instance is the code `Identity` had inline before, over the same directory layout,
which moved here with it. It reads the process's own directory; `IdentityDirT` reads one given as
a value (`Identity.Dir`), which is how a test runs `IO` code on identities of its own.
-/

namespace Orchestra

namespace Identity

/-! ## Filesystem layout -/

/-- Where the identities live: `<config>/identities`. -/
def identitiesDir : IO System.FilePath :=
  return (← Dirs.configBase) / "identities"

/-- Where a store of identity records is. The default, `none`, is the process's own,
    `identitiesDir`, found again at each read as `Dirs.configBase` finds it; a test names a
    directory of its own (`withIdentityDir`). -/
structure Dir where
  path? : Option System.FilePath := none

/-- The directory `d` names. -/
def Dir.resolve (d : Dir) : IO System.FilePath :=
  match d.path? with
  | some p => return p
  | none   => identitiesDir

/-- One identity's directory: `<config>/identities/<name>`. -/
def identityDir (name : String) (d : Dir := {}) : IO System.FilePath := do
  Utils.ensureConfigName "identity" name
  return (← d.resolve) / name

def identityFile (name : String) (d : Dir := {}) : IO System.FilePath := do
  return (← identityDir name d) / "identity.json"

/-- The identity's standing instructions. Absent is fine — an identity is a memory and a name
    before it is a set of instructions. -/
def agentsFile (name : String) (d : Dir := {}) : IO System.FilePath := do
  return (← identityDir name d) / "AGENTS.md"

end Identity

/-- Reading the identity records. -/
class MonadIdentityStore (m : Type → Type) where
  /-- Where the identities are kept, for a message naming it (`Identity.identitiesDir`). -/
  identitiesLocation : m System.FilePath
  /-- The names of the identities with a record: every entry of the identities directory whose
      name is a usable configuration name and that holds an `identity.json`, in the order the
      directory lists them. None when there is no directory. -/
  identityNames : m (Array String)
  /-- Identity `name`'s record: where it is, and its text with every `{{key}}` reference to
      `secrets.json` replaced (`applySecrets`). `none` when there is no record. Throws when
      `name` is not a usable configuration name, or the secrets file or the record cannot be
      read; the secrets file is read only when there is a record. -/
  identityRecord : (name : String) → m (Option (System.FilePath × String))
  /-- Identity `name`'s `AGENTS.md`, as is; `none` when it has none. -/
  identityAgents : (name : String) → m (Option String)

export MonadIdentityStore (identitiesLocation identityNames identityRecord identityAgents)

/-! ## The `IO` instance

Each operation is a named function of the directory, compiled once here and called from the
instances (`docs/effects.md` §6.10). -/

namespace Identity

private def identityNamesIn (d : Dir) : IO (Array String) := do
  let dir ← d.resolve
  if !(← dir.pathExists) then return #[]
  let mut names : Array String := #[]
  for entry in ← System.FilePath.readDir dir do
    -- A directory holding a record. Anything else under `identities/` — a stray file, a
    -- directory somebody made and did not finish — is not an identity and is passed over in
    -- silence, the way the skill store passes over a directory with no `SKILL.md`.
    if !Utils.validConfigName entry.fileName then continue
    if ← (entry.path / "identity.json").pathExists then names := names.push entry.fileName
  return names

private def identityRecordIn (d : Dir) (name : String) :
    IO (Option (System.FilePath × String)) := do
  let path ← identityFile name d
  if !(← path.pathExists) then return none
  let secrets ← loadSecrets
  return some (path, applySecrets secrets (← IO.FS.readFile path))

private def identityAgentsIn (d : Dir) (name : String) : IO (Option String) := do
  let agentsPath ← agentsFile name d
  if ← agentsPath.pathExists then some <$> IO.FS.readFile agentsPath else pure none

end Identity

/-- The process's own identities, `<config>/identities`. -/
instance : MonadIdentityStore IO where
  identitiesLocation := Identity.identitiesDir
  identityNames := Identity.identityNamesIn {}
  identityRecord name := Identity.identityRecordIn {} name
  identityAgents name := Identity.identityAgentsIn {} name

/-- Reading the identities in a directory given as a value: `IO` code that a test runs on a
    directory of its own (`Interactive.Manager`, the listeners a resident's feeds become) holds an
    `Identity.Dir` and reads through this. -/
abbrev IdentityDirT := ReaderT Identity.Dir

/-- Run `x` against the identities in `d`. -/
def withIdentityDir (d : Identity.Dir) (x : IdentityDirT m α) : m α := x.run d

instance [Monad m] [MonadLiftT IO m] : MonadIdentityStore (IdentityDirT m) where
  identitiesLocation := do liftM (← read).resolve
  identityNames := do liftM (Identity.identityNamesIn (← read))
  identityRecord name := do liftM (Identity.identityRecordIn (← read) name)
  identityAgents name := do liftM (Identity.identityAgentsIn (← read) name)

instance (priority := low) (m n) [MonadLift m n] [MonadIdentityStore m] :
    MonadIdentityStore n where
  identitiesLocation := liftM (identitiesLocation : m System.FilePath)
  identityNames := liftM (identityNames : m (Array String))
  identityRecord name := liftM (identityRecord name : m (Option (System.FilePath × String)))
  identityAgents name := liftM (identityAgents name : m (Option String))

end Orchestra
