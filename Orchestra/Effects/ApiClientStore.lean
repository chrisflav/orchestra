import Orchestra.Config
import Orchestra.Dirs
import Orchestra.Utils.Files

/-!
# The API clients directory, as a capability

`MonadApiClientStore m` is the right to read the API client files under `<config>/clients`:
which clients there are and one's `<name>.json`. As for identities
(`Orchestra.Effects.IdentityStore`), the store answers text: parsing a client, resolving its
token from `secrets.json` (`MonadSecrets`), and which client a token belongs to, are
`Orchestra.ApiClient`'s generic code.

The `IO` instance is the code `ApiClient` had inline before, over the same directory, which moved
here with it.
-/

namespace Orchestra

namespace ApiClient

/-- Optional override for the clients directory (tests redirect this, as they do for
    identities). -/
initialize clientsDirOverride : IO.Ref (Option System.FilePath) ← IO.mkRef none

def setClientsDirOverride (p : Option System.FilePath) : IO Unit :=
  clientsDirOverride.set p

/-- Where the clients live: `<config>/clients`. -/
def clientsDir : IO System.FilePath := do
  match ← clientsDirOverride.get with
  | some p => return p
  | none   => return (← Dirs.configBase) / "clients"

end ApiClient

/-- Reading the API client files. -/
class MonadApiClientStore (m : Type → Type) where
  /-- The names of the clients with a file: every `<name>.json` in the clients directory whose
      `<name>` is a usable configuration name, in the order the directory lists them. None when
      there is no directory. -/
  clientNames : m (Array String)
  /-- Client `name`'s file: where it is, and its text as is. `none` when there is none. `name`
      is a usable configuration name. Throws when the file cannot be read. -/
  clientRecord : (name : String) → m (Option (System.FilePath × String))

export MonadApiClientStore (clientNames clientRecord)

instance : MonadApiClientStore IO where
  clientNames := do
    let dir ← ApiClient.clientsDir
    if !(← dir.pathExists) then return #[]
    let mut out := #[]
    for entry in ← dir.readDir do
      let some stem := entry.fileName.dropSuffix? ".json" | continue
      let name := stem.toString
      unless Utils.validConfigName name do continue
      out := out.push name
    return out
  clientRecord name := do
    Utils.ensureConfigName "client" name
    let path := (← ApiClient.clientsDir) / s!"{name}.json"
    if !(← path.pathExists) then return none
    return some (path, ← IO.FS.readFile path)

instance (priority := low) (m n) [MonadLift m n] [MonadApiClientStore m] :
    MonadApiClientStore n where
  clientNames := liftM (clientNames : m (Array String))
  clientRecord name := liftM (clientRecord name : m (Option (System.FilePath × String)))

end Orchestra
