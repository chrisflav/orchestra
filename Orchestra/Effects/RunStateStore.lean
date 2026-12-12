import Orchestra.Store
import Orchestra.TaskStore

/-!
# Where running tasks have got to, as a capability

The `task_run_state` table: one row per task a daemon is carrying, written before each step of the
task loop and removed when the task ends (`Orchestra.RunState`). `MonadRunStateStore m` is the
right to read and write it. Its `IO` instance is the PostgreSQL code that used to sit inline in
`RunState.lean`, unchanged; a test monad keeps the rows in an array.

The operations are on rows: encoding the record as JSON, and deciding what a row this build
cannot read means, stays in `RunState`.
-/

namespace Orchestra

/-- Reading and writing the run state of tasks. -/
class MonadRunStateStore (m : Type → Type) where
  /-- Insert or replace the row of task `taskId`, stamped with the time of the write: the step it
      is at, the attempt, and the whole record as JSON. One statement. -/
  saveRunStateRow : (taskId phase : String) → (attempt : Nat) → (state : String) → m Unit
  /-- The row of task `taskId`: at most one. -/
  runStateRows : (taskId : String) → m (Array Store.TaskRunStateRow)
  /-- Remove the row of task `taskId`, if there is one. -/
  deleteRunStateRow : (taskId : String) → m Unit
  /-- Every row, in no particular order. -/
  allRunStateRows : m (Array Store.TaskRunStateRow)

export MonadRunStateStore (saveRunStateRow runStateRows deleteRunStateRow allRunStateRows)

open Db.Query.DSL in
instance : MonadRunStateStore IO where
  saveRunStateRow taskId phase attempt state := do
    let row : Store.TaskRunStateRow := {
      task_id := taskId
      updated_at := ← TaskStore.currentIso8601
      phase := phase
      attempt := attempt
      state := state }
    Store.run <| HasModel.save row
  runStateRows taskId :=
    Store.run <| HasModel.fetch <| query% do
      let r ← from Store.TaskRunStateRow
      guard r.task_id = taskId
      select r
  deleteRunStateRow taskId := do
    let _ ← Store.run <| HasModel.delete (α := Store.TaskRunStateRow)
      (.eq (.var Store.TaskRunStateRowIndex.task_id .text) (.text taskId))
  allRunStateRows :=
    Store.run <| HasModel.fetch <| query% do
      let r ← from Store.TaskRunStateRow
      select r

instance (priority := low) (m n) [MonadLift m n] [MonadRunStateStore m] : MonadRunStateStore n where
  saveRunStateRow t p a s := liftM (saveRunStateRow t p a s : m Unit)
  runStateRows t := liftM (runStateRows t : m _)
  deleteRunStateRow t := liftM (deleteRunStateRow t : m Unit)
  allRunStateRows := liftM (allRunStateRows : m _)

end Orchestra
