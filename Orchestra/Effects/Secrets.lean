import Orchestra.Config

/-!
# `secrets.json`, as a capability

`MonadSecrets m` is the right to read the secrets file, whose values the `{{key}}` references in
the configuration and in a task's `kleis_token` name. Its `IO` instance is `loadSecrets`.
-/

namespace Orchestra

/-- Reading `secrets.json`: the values `{{key}}` references name. -/
class MonadSecrets (m : Type → Type) where
  /-- Every secret, as `(key, value)` pairs; none when there is no file. Throws when the file
      cannot be read or is not an object of strings (`loadSecrets`). -/
  secretValues : m (List (String × String))

export MonadSecrets (secretValues)

instance : MonadSecrets IO where
  secretValues := loadSecrets

instance (priority := low) (m n) [MonadLift m n] [MonadSecrets m] : MonadSecrets n where
  secretValues := liftM (secretValues : m (List (String × String)))

end Orchestra
