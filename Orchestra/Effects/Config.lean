import Orchestra.Config

/-!
# Reading a configuration file again, as a capability

`MonadConfig m` is the right to read a configuration file that is not the one the process was
started with: the `config_path` a queue entry names, which the daemon reads when it decides on the
entry (the authentication sources it may run on, whether a resume runs under the daemon's own
execution backend). Only that. The configuration a function works under is still passed as a
value (`docs/effects.md` §3.4); this class is for the places that load one, so a test can hand
them a configuration without a file. The `IO` instance is `loadAppConfig`, which the daemon and
the queue called inline before.
-/

namespace Orchestra

/-- Reading configuration files. -/
class MonadConfig (m : Type → Type) where
  /-- The configuration in the file at `path` (`~` expanded), with `secrets.json` applied. Throws
      when it cannot be read or does not parse. -/
  loadConfigAt : (path : System.FilePath) → m AppConfig

export MonadConfig (loadConfigAt)

instance : MonadConfig IO where
  loadConfigAt path := loadAppConfig (some path)

instance (priority := low) (m n) [MonadLift m n] [MonadConfig m] : MonadConfig n where
  loadConfigAt path := liftM (loadConfigAt path : m AppConfig)

end Orchestra
