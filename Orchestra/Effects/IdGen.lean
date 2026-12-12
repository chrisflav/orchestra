import Orchestra.Config

/-!
# Minting record ids, as a capability

`MonadIdGen m` is what a function needs to name a new record: a queue entry, a task, a concert
run. In `IO` an id is `uniqueToken` (sixteen digits of the monotonic clock and a counter), which
is what `TaskStore.generateId` answered before the class existed. A test monad counts, so the ids
a test sees are known in advance and still sort in the order they were minted. See
`docs/effects.md`.
-/

namespace Orchestra

/-- Minting ids for new records. -/
class MonadIdGen (m : Type → Type) where
  /-- A fresh id, distinct from every id minted before in this process, and sorting after them
      within one boot of the host (`uniqueToken` says when it does not). -/
  freshId : m String

export MonadIdGen (freshId)

instance : MonadIdGen IO where
  freshId := uniqueToken

instance (priority := low) (m n) [MonadLift m n] [MonadIdGen m] : MonadIdGen n where
  freshId := liftM (freshId : m String)

end Orchestra
