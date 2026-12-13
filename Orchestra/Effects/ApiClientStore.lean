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
here with it. It reads the process's own directory; `ClientsDirT` reads one given as a value
(`ApiClient.Dir`).
-/

namespace Orchestra

namespace ApiClient

/-- Where the clients live: `<config>/clients`. -/
def clientsDir : IO System.FilePath :=
  return (← Dirs.configBase) / "clients"

/-- Where a store of client files is. The default, `none`, is the process's own, `clientsDir`,
    found again at each read as `Dirs.configBase` finds it; a test names a directory of its own
    (`withClientsDir`). -/
structure Dir where
  path? : Option System.FilePath := none

/-- The directory `d` names. -/
def Dir.resolve (d : Dir) : IO System.FilePath :=
  match d.path? with
  | some p => return p
  | none   => clientsDir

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

/-! ## The `IO` instance

Each operation is a named function of the directory, compiled once here and called from the
instances (`docs/effects.md` §6.10). -/

namespace ApiClient

private def clientNamesIn (d : Dir) : IO (Array String) := do
  let dir ← d.resolve
  if !(← dir.pathExists) then return #[]
  let mut out := #[]
  for entry in ← dir.readDir do
    let some stem := entry.fileName.dropSuffix? ".json" | continue
    let name := stem.toString
    unless Utils.validConfigName name do continue
    out := out.push name
  return out

private def clientRecordIn (d : Dir) (name : String) :
    IO (Option (System.FilePath × String)) := do
  Utils.ensureConfigName "client" name
  let path := (← d.resolve) / s!"{name}.json"
  if !(← path.pathExists) then return none
  return some (path, ← IO.FS.readFile path)

end ApiClient

/-- The process's own clients, `<config>/clients`. -/
instance : MonadApiClientStore IO where
  clientNames := ApiClient.clientNamesIn {}
  clientRecord name := ApiClient.clientRecordIn {} name

/-- Reading the client files in a directory given as a value, as `IdentityDirT` does for
    identities. -/
abbrev ClientsDirT := ReaderT ApiClient.Dir

/-- Run `x` against the client files in `d`. -/
def withClientsDir (d : ApiClient.Dir) (x : ClientsDirT m α) : m α := x.run d

instance [Monad m] [MonadLiftT IO m] : MonadApiClientStore (ClientsDirT m) where
  clientNames := do liftM (ApiClient.clientNamesIn (← read))
  clientRecord name := do liftM (ApiClient.clientRecordIn (← read) name)

instance (priority := low) (m n) [MonadLift m n] [MonadApiClientStore m] :
    MonadApiClientStore n where
  clientNames := liftM (clientNames : m (Array String))
  clientRecord name := liftM (clientRecord name : m (Option (System.FilePath × String)))

end Orchestra
