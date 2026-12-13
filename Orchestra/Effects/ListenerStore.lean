import Std.Sync
import Orchestra.Store

/-!
# What the listeners have seen, as a capability

The `listener_state` table: one row per listener, holding what it has already dispatched, when it
last looked, whether it is enabled and the dispatches its rate limits still count
(`Orchestra.Listener.ListenerState`). `MonadListenerStore m` is the right to read and write it.
Its `IO` instance is the PostgreSQL code that used to sit inline in `Listener.lean`, unchanged,
and so is the lock its read-modify-write takes; a test monad keeps the rows in an array.

The operations are on rows: converting one, and what to do with a row this build cannot read, is
`Listener`'s logic. Checking the listener's name is too.
-/

namespace Orchestra

/-- Reading and writing the listeners' state. -/
class MonadListenerStore (m : Type → Type) where
  /-- The row of listener `name`: at most one. -/
  listenerStateRows : (name : String) → m (Array Store.ListenerStateRow)
  /-- Insert or replace the row keyed by its `name`. One statement. -/
  saveListenerStateRow : Store.ListenerStateRow → m Unit
  /-- Read the row of listener `name`, write `f` of it, and answer the row read: atomically with
      respect to every other `modifyListenerStateRow` (not to `saveListenerStateRow`). -/
  modifyListenerStateRow : (name : String) →
    (f : Option Store.ListenerStateRow → Store.ListenerStateRow) → m (Option Store.ListenerStateRow)
  /-- Remove the row of listener `name`, if there is one. -/
  deleteListenerStateRow : (name : String) → m Unit

export MonadListenerStore
  (listenerStateRows saveListenerStateRow modifyListenerStateRow deleteListenerStateRow)

namespace Listener

/-- Serialises every read-modify-write of a listener's state in this process. Every writer is in
    the daemon — the poll fibers, a feed's runner, the API's enable switch — and a blind write of
    the whole row from a copy read a moment earlier would put back whatever another writer changed
    meanwhile: a feed runner recording its checkpoint undid a `disable` issued while it held the
    copy. -/
initialize listenerStateLock : Std.BaseMutex ← Std.BaseMutex.new

end Listener

open Db.Query.DSL in
/-- The row of listener `name`, as `Listener` read it. -/
private def fetchListenerStateRows (name : String) : IO (Array Store.ListenerStateRow) :=
  Store.run <| HasModel.fetch <| query% do
    let s ← from Store.ListenerStateRow
    guard s.name = name
    select s

/-! ### The `IO` instance

Each operation is a named function, compiled once here and called from the instance, rather
than a body written into it that every `IO` specialisation of a generic caller would inline and
specialise again (`docs/effects.md` §6.10). -/

section
open Db.Query.DSL

private def saveListenerStateRowIO (row : Store.ListenerStateRow) : IO Unit :=
  Store.run <| HasModel.save row

private def modifyListenerStateRowIO (name : String) (f : Option Store.ListenerStateRow → Store.ListenerStateRow) : IO (Option Store.ListenerStateRow) := do
  Listener.listenerStateLock.lock
  try
    let prev := (← fetchListenerStateRows name)[0]?
    Store.run <| HasModel.save (f prev)
    return prev
  finally Listener.listenerStateLock.unlock

private def deleteListenerStateRowIO (name : String) : IO Unit := do
  let _ ← Store.run <| HasModel.delete (α := Store.ListenerStateRow)
    (.eq (.var Store.ListenerStateRowIndex.name .text) (.text name))

end

instance : MonadListenerStore IO where
  listenerStateRows name := fetchListenerStateRows name
  saveListenerStateRow := saveListenerStateRowIO
  modifyListenerStateRow := modifyListenerStateRowIO
  deleteListenerStateRow := deleteListenerStateRowIO

instance (priority := low) (m n) [MonadLift m n] [MonadListenerStore m] : MonadListenerStore n where
  listenerStateRows name := liftM (listenerStateRows name : m _)
  saveListenerStateRow r := liftM (saveListenerStateRow r : m Unit)
  modifyListenerStateRow name f := liftM (modifyListenerStateRow name f : m _)
  deleteListenerStateRow name := liftM (deleteListenerStateRow name : m Unit)

end Orchestra
