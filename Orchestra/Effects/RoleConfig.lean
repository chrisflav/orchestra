import Orchestra.Project.Role

/-!
# Reading role definitions, as a capability

`MonadRoleConfig m` reads the role files a dispatcher chooses from: a project's own `roles/`
directory over the global one, or the global one alone. They are read on every tick rather than
passed in as a value (`docs/effects.md`, §3.4), so that an edited role takes effect without a
restart; the class is what lets a test hand the dispatcher roles without a config directory.

In `IO` the operations are `Project.loadAllRoles` and `Project.loadGlobalRoles`.
-/

namespace Orchestra

/-- Reading the role definitions. -/
class MonadRoleConfig (m : Type → Type) where
  /-- The roles available to project `pid`: its own, then every global one it does not shadow by
      name. In no particular order. -/
  projectRoles : (pid : Taxis.IssueId) → m (Array Project.Role)
  /-- The global roles alone, in no particular order. -/
  globalRoles : m (Array Project.Role)

export MonadRoleConfig (projectRoles globalRoles)

instance : MonadRoleConfig IO where
  projectRoles := Project.loadAllRoles
  globalRoles := Project.loadGlobalRoles

instance (priority := low) (m n) [MonadLift m n] [MonadRoleConfig m] : MonadRoleConfig n where
  projectRoles p := liftM (projectRoles p : m (Array Project.Role))
  globalRoles := liftM (globalRoles : m (Array Project.Role))

end Orchestra
