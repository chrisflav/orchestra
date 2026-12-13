import Orchestra.Config

/-!
# Reading a configuration file again, as a capability

`MonadConfig m` is the right to read a configuration file that is not the one the process was
started with: the `config_path` a queue entry names, which the daemon reads when it decides on the
entry (the authentication sources it may run on, whether a resume runs under the daemon's own
execution backend), and the process's own `config.json` read again, which the dashboard does per
request so that a source added to it shows without a restart. Only that. The configuration a
function works under is still passed as a value (`docs/effects.md` §3.4); this class is for the
places that load one, so a test can hand them a configuration without a file. The `IO` instance is
`loadAppConfig`, which the daemon, the queue and the dashboard called inline before.
-/

namespace Orchestra

/-- Reading configuration files. -/
class MonadConfig (m : Type → Type) where
  /-- The configuration in the file at `path` (`~` expanded), with `secrets.json` applied. Throws
      when it cannot be read or does not parse. -/
  loadConfigAt : (path : System.FilePath) → m AppConfig
  /-- The configuration in `<config>/config.json`, with `secrets.json` applied. Throws when it
      cannot be read or does not parse. -/
  loadDefaultConfig : m AppConfig

export MonadConfig (loadConfigAt loadDefaultConfig)

/-- The configuration at `path`, or the default one (`loadAppConfig path`). -/
def loadConfigOrDefault [MonadConfig m] : Option System.FilePath → m AppConfig
  | some path => loadConfigAt path
  | none => loadDefaultConfig

instance : MonadConfig IO where
  loadConfigAt path := loadAppConfig (some path)
  loadDefaultConfig := loadAppConfig none

instance (priority := low) (m n) [MonadLift m n] [MonadConfig m] : MonadConfig n where
  loadConfigAt path := liftM (loadConfigAt path : m AppConfig)
  loadDefaultConfig := liftM (loadDefaultConfig : m AppConfig)

end Orchestra
