import Orchestra.Config

/-!
# `secrets.json`, as a capability

`MonadSecrets m` is the right to read the secrets file, whose values the `{{key}}` references in
the configuration and in a task's `kleis_token` name. Its `IO` instance is `loadSecrets`, unless
a test has set `secretsOverride`.
-/

namespace Orchestra

/-- Reading `secrets.json`: the values `{{key}}` references name. -/
class MonadSecrets (m : Type → Type) where
  /-- Every secret, as `(key, value)` pairs; none when there is no file. Throws when the file
      cannot be read or is not an object of strings (`loadSecrets`). -/
  secretValues : m (List (String × String))

export MonadSecrets (secretValues)

/-- Secrets the `IO` instance answers instead of reading `secrets.json`. For tests that go through
    code which only runs in `IO`, such as the dashboard over HTTP; generic code takes a fake
    `MonadSecrets` instead. -/
initialize secretsOverride : IO.Ref (Option (List (String × String))) ← IO.mkRef none

def setSecretsOverride (s : Option (List (String × String))) : IO Unit :=
  secretsOverride.set s

instance : MonadSecrets IO where
  secretValues := do
    match ← secretsOverride.get with
    | some s => return s
    | none   => loadSecrets

instance (priority := low) (m n) [MonadLift m n] [MonadSecrets m] : MonadSecrets n where
  secretValues := liftM (secretValues : m (List (String × String)))

end Orchestra
