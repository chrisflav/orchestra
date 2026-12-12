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
which moved here with it.
-/

namespace Orchestra

namespace Identity

/-! ## Filesystem layout -/

/-- Optional override for the identities directory (tests redirect this). -/
initialize identitiesDirOverride : IO.Ref (Option System.FilePath) ← IO.mkRef none

def setIdentitiesDirOverride (p : Option System.FilePath) : IO Unit :=
  identitiesDirOverride.set p

/-- Where the identities live: `<config>/identities`. -/
def identitiesDir : IO System.FilePath := do
  match ← identitiesDirOverride.get with
  | some p => return p
  | none   => return (← Dirs.configBase) / "identities"

/-- One identity's directory: `<config>/identities/<name>`. -/
def identityDir (name : String) : IO System.FilePath := do
  Utils.ensureConfigName "identity" name
  return (← identitiesDir) / name

def identityFile (name : String) : IO System.FilePath := do
  return (← identityDir name) / "identity.json"

/-- The identity's standing instructions. Absent is fine — an identity is a memory and a name
    before it is a set of instructions. -/
def agentsFile (name : String) : IO System.FilePath := do
  return (← identityDir name) / "AGENTS.md"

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

instance : MonadIdentityStore IO where
  identitiesLocation := Identity.identitiesDir
  identityNames := do
    let dir ← Identity.identitiesDir
    if !(← dir.pathExists) then return #[]
    let mut names : Array String := #[]
    for entry in ← System.FilePath.readDir dir do
      -- A directory holding a record. Anything else under `identities/` — a stray file, a
      -- directory somebody made and did not finish — is not an identity and is passed over in
      -- silence, the way the skill store passes over a directory with no `SKILL.md`.
      if !Utils.validConfigName entry.fileName then continue
      if ← (entry.path / "identity.json").pathExists then names := names.push entry.fileName
    return names
  identityRecord name := do
    let path ← Identity.identityFile name
    if !(← path.pathExists) then return none
    let secrets ← loadSecrets
    return some (path, applySecrets secrets (← IO.FS.readFile path))
  identityAgents name := do
    let agentsPath ← Identity.agentsFile name
    if ← agentsPath.pathExists then some <$> IO.FS.readFile agentsPath else pure none

instance (priority := low) (m n) [MonadLift m n] [MonadIdentityStore m] :
    MonadIdentityStore n where
  identitiesLocation := liftM (identitiesLocation : m System.FilePath)
  identityNames := liftM (identityNames : m (Array String))
  identityRecord name := liftM (identityRecord name : m (Option (System.FilePath × String)))
  identityAgents name := liftM (identityAgents name : m (Option String))

end Orchestra
