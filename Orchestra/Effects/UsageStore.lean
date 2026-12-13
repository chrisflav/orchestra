import Orchestra.Store

/-!
# The usage-limit store, as a capability

The rows `Orchestra.Usage` keeps about each authentication source: one `usage_source` row of
current state, and a sequence of `usage_window` rows of history. `MonadUsageStore m` is the
right to read and write those two tables and no others. Its `IO` instance is the PostgreSQL code
that used to sit inline in `Usage.lean`, unchanged; a test monad keeps the rows in a structure.

The operations are on rows, not on `Usage.SourceState`: converting a row, and deciding what to do
with one that does not convert, is `Usage`'s logic, and a fake store at this level runs that logic
instead of replacing it. Each operation is one statement or one transaction in `IO`, so an
instance is not asked to provide atomicity across two of them, which the database version never
provided either (see "Recording outcomes" in `Usage.lean`).
-/

namespace Orchestra

/-- Reading and writing the `usage_source` and `usage_window` tables. -/
class MonadUsageStore (m : Type → Type) where
  /-- The state row of the source `(backend, label)`, if there is one. -/
  usageSourceRow : (backend label : String) → m (Option Store.UsageSourceRow)
  /-- Insert or replace the state row keyed by the row's `(backend, label)`. -/
  saveUsageSourceRow : Store.UsageSourceRow → m Unit
  /-- Every history row of the source `(backend, label)`, oldest first (by `id`). -/
  usageWindowRows : (backend label : String) → m (Array Store.UsageWindowRow)
  /-- In one transaction: delete the rows with ids in `drop`; for each row of `change`, overwrite
      the row with that `id`'s `reset_epoch`, `last_epoch`, `peak_percent`, `last_percent` and
      `samples` (its other columns never change); and insert `add` in order, each taking a fresh
      id greater than every existing one. -/
  writeUsageWindowRows :
    (drop : Array Int) → (change : Array Store.UsageWindowRow) → (add : Array Store.UsageWindowRow) →
      m Unit
  /-- In one transaction: replace every history row of `(backend, label)` with `rows`, in order. -/
  replaceUsageWindowRows : (backend label : String) → Array Store.UsageWindowRow → m Unit

export MonadUsageStore
  (usageSourceRow saveUsageSourceRow usageWindowRows writeUsageWindowRows replaceUsageWindowRows)

/-! ### The `IO` instance

Each operation is a named function, compiled once here and called from the instance, rather
than a body written into it that every `IO` specialisation of a generic caller would inline and
specialise again (`docs/effects.md` §6.10). -/

section
open Db.Query.DSL

private def usageSourceRowIO (backend label : String) : IO (Option Store.UsageSourceRow) := do
  let rows ← Store.run <| HasModel.fetch <| query% do
    let s ← from Store.UsageSourceRow
    guard s.backend = backend
    guard s.label = label
    select s
  return rows[0]?

private def saveUsageSourceRowIO (row : Store.UsageSourceRow) : IO Unit :=
  Store.run <| HasModel.save row

private def usageWindowRowsIO (backend label : String) : IO (Array Store.UsageWindowRow) :=
  Store.run <| HasModel.fetch <| query% do
    let w ← from Store.UsageWindowRow
    guard w.backend = backend
    guard w.label = label
    select w
    order_by w.id

private def writeUsageWindowRowsIO (drop : Array Int) (change add : Array Store.UsageWindowRow) : IO Unit :=
  Store.transaction do
    unless drop.isEmpty do
      let _ ← HasModel.delete (α := Store.UsageWindowRow)
        (.inList (.var Store.UsageWindowRowIndex.id .int) drop.toList)
    for r in change do
      let _ ← HasModel.update (α := Store.UsageWindowRow)
        { value
            | .reset_epoch  => some (match r.reset_epoch with
                                     | some e => .int e
                                     | none   => .null .int)
            | .last_epoch   => some (.int r.last_epoch)
            | .peak_percent => some (.int r.peak_percent)
            | .last_percent => some (.int r.last_percent)
            | .samples      => some (.int r.samples)
            | _             => none
          condition := .eq (.var Store.UsageWindowRowIndex.id .int) (.int r.id) }
    for r in add do
      HasModel.insert r

private def replaceUsageWindowRowsIO (backend label : String) (rows : Array Store.UsageWindowRow) : IO Unit :=
  Store.transaction do
    let _ ← HasModel.delete (α := Store.UsageWindowRow)
      (.and (.eq (.var Store.UsageWindowRowIndex.backend .text) (.text backend))
            (.eq (.var Store.UsageWindowRowIndex.label .text) (.text label)))
    for r in rows do
      HasModel.insert r

end

instance : MonadUsageStore IO where
  usageSourceRow := usageSourceRowIO
  saveUsageSourceRow := saveUsageSourceRowIO
  usageWindowRows := usageWindowRowsIO
  writeUsageWindowRows := writeUsageWindowRowsIO
  replaceUsageWindowRows := replaceUsageWindowRowsIO

instance (priority := low) (m n) [MonadLift m n] [MonadUsageStore m] : MonadUsageStore n where
  usageSourceRow b l := liftM (usageSourceRow b l : m _)
  saveUsageSourceRow r := liftM (saveUsageSourceRow r : m Unit)
  usageWindowRows b l := liftM (usageWindowRows b l : m _)
  writeUsageWindowRows d c a := liftM (writeUsageWindowRows d c a : m Unit)
  replaceUsageWindowRows b l rs := liftM (replaceUsageWindowRows b l rs : m Unit)

end Orchestra
