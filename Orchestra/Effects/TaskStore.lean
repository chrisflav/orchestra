import Orchestra.Store
import Orchestra.Effects.Clock

/-!
# The task records, as a capability

The rows `Orchestra.TaskStore` keeps: the `task` table, one row per run the daemon started, and
the `series` table, which names the latest run of each series. `MonadTaskRead m` is the right to
read them, `MonadTaskStore m` the right to write them too. Their `IO` instance is the PostgreSQL
code that used to sit inline in `TaskStore.lean`, unchanged; a test monad keeps the rows in
arrays.

The operations are on rows, not on `TaskStore.TaskRecord`: converting a row, and reporting one
that does not convert, is `TaskStore`'s logic, so a fake store at this level runs it.

Which records a read selects is a `TaskQuery`, one case per statement `TaskStore` makes, so that
the `IO` instance keeps each statement exactly as it was. Each operation is one statement, or two
on one connection (`taskPage`), as before.
-/

namespace Orchestra

/-- Which `task` rows a read selects. "Newest first" is by `created_at`, then `id`, both
    descending. -/
inductive TaskQuery where
  /-- Every record, newest first. -/
  | all
  /-- The record with this id: at most one row. -/
  | byId (id : String)
  /-- The records of the series with this name, newest first. -/
  | series (name : String)
  /-- The record with this number (`orchestra#n`): at most one row. -/
  | byNumber (n : Nat)
deriving Repr, Inhabited

/-- Reading the task records and the series pointers. -/
class MonadTaskRead (m : Type → Type) where
  /-- The rows `q` selects, in the order its case documents. -/
  taskRows : (q : TaskQuery) → m (Array Store.TaskRow)
  /-- The `n` newest rows, newest first. -/
  recentTaskRows : (n : Nat) → m (Array Store.TaskRow)
  /-- How many rows there are. -/
  countTaskRows : m Nat
  /-- The rows created at or after `bound` (an ISO 8601 instant, compared as text; `""` bounds
      nothing), newest first, after the first `skip`, at most `take` of them, and how many there
      are in all (before the window). Read on one connection. -/
  taskPage : (bound : String) → (skip take : Nat) → m (Array Store.TaskRow × Nat)
  /-- The series pointer with this name: at most one row. -/
  seriesRowsNamed : (name : String) → m (Array Store.SeriesRow)
  /-- Every series pointer, by name. -/
  seriesRows : m (Array Store.SeriesRow)

/-- Writing the task records and the series pointers, and reading them. -/
class MonadTaskStore (m : Type → Type) extends MonadTaskRead m where
  /-- Insert or replace the row keyed by its `id`. The row's `number` is the one on record when
      there is one, the row's own otherwise, and failing both a new one from the `record_number`
      sequence (`Orchestra.RecordNumber`): a number, once given, is never changed or cleared. The
      read of the row on record and the write share a connection but not a transaction. -/
  saveTaskRow : Store.TaskRow → m Unit
  /-- Insert or replace the series pointer keyed by its `name`. -/
  saveSeriesRow : Store.SeriesRow → m Unit

export MonadTaskRead (taskRows recentTaskRows countTaskRows taskPage seriesRowsNamed seriesRows)
export MonadTaskStore (saveTaskRow saveSeriesRow)

open Db.Query.DSL in
/-- The statement behind each `TaskQuery`, exactly as `TaskStore` made it. -/
private def TaskQuery.querySet : TaskQuery → QuerySet Store.TaskRow
  | .all => query% do
    let t ← from Store.TaskRow
    select t
    order_by_desc t.created_at
    order_by_desc t.id
  | .byId id => query% do
    let t ← from Store.TaskRow
    guard t.id = id
    select t
  | .series seriesName => query% do
    let t ← from Store.TaskRow
    guard t.series = some seriesName
    select t
    order_by_desc t.created_at
    order_by_desc t.id
  | .byNumber n => query% do
    let t ← from Store.TaskRow
    guard t.number = some (Int.ofNat n)
    select t

open Db.Query.DSL in
/-- The number a record written as `recordId` keeps: `recorded`, the one already on its row, when
    there is one; else `carried`, the one the write brings; else the one the `record_number`
    sequence hands out to `recordId` as a `kind` (`task` or `queue_entry`) at `now`.

    Reading the row and writing it are two statements, so two first writes of one record can both
    get here with nothing recorded. The allocation is `INSERT … ON CONFLICT DO NOTHING` against
    the unique `(kind, record_id)` of `record_number`, then a `SELECT` of that row: whichever
    write inserts it, both read back the one number. -/
def Store.recordNumberFor (recordId kind now : String) (recorded carried : Option Int) :
    PostgreSQL.M (Option Int) := do
  if let some n := recorded <|> carried then return some n
  let _ ← HasModel.insertIfAbsent
    ({ id := 0, record_id := recordId, kind, allocated_at := now } : Store.RecordNumberRow)
  let rows ← HasModel.fetch <| query% do
    let r ← from Store.RecordNumberRow
    guard r.kind = kind
    guard r.record_id = recordId
    select r
  return rows[0]?.map (·.id : Store.RecordNumberRow → Int)

/-- Write `row` over whatever is under its `id`, as `HasModel.save` does, except that a `number`
    already on the stored row stays: the upsert sets it to `COALESCE(<table>.number,
    EXCLUDED.number)`. So a write never replaces a record's number, even one racing the write
    that gave it.

    Run a second time if it fails, for the first writes of one record that race each other.
    `recordNumberFor` gives them one number, but `ON CONFLICT` names only `id`: while neither row
    is committed, PostgreSQL inserts both, and then fails the second on the unique index on
    `number` (the first one has the same number) instead of turning it into an update. By then
    the first is committed, so the same statement again finds it under `id` and updates it,
    keeping its number. Any other failure fails the same way again, and that one is the
    caller's. -/
def Store.saveKeepingNumber {α : Type} [HasModel α] (row : α) : PostgreSQL.M Unit := do
  let ins := SQL.Insert.fromInsert (HasModel.insertData row)
  let set := ins.values.map (·.1) |>.filter fun c => c != "id" && c != "number"
  let table := SQL.quoteIdent ins.intoTable
  let upsert := PostgreSQL.execCounting <|
    (({ ins with onConflict := .update ["id"] set } : SQL.Insert).toString .postgres) ++
      s!", \"number\" = COALESCE({table}.\"number\", excluded.\"number\")"
  let _ ← tryCatch upsert fun _ => upsert

/-! ### The `IO` instance

Each operation is a named function, compiled once here and called from the instance, rather
than a body written into it that every `IO` specialisation of a generic caller would inline and
specialise again (`docs/effects.md` §6.10). -/

section
open Db.Query.DSL

private def taskRowsIO (q : TaskQuery) : IO (Array Store.TaskRow) :=
  Store.run <| HasModel.fetch q.querySet

private def recentTaskRowsIO (n : Nat) : IO (Array Store.TaskRow) :=
  Store.run <| HasModel.fetch <| (query% do
    let t ← from Store.TaskRow
    select t
    order_by_desc t.created_at
    order_by_desc t.id).limit n

private def countTaskRowsIO : IO Nat := do
  let n ← Store.run <| HasModel.count (QuerySet.all (α := Store.TaskRow))
  return n.toNat

private def taskPageIO (bound : String) (skip take : Nat) : IO (Array Store.TaskRow × Nat) := do
  let matching : QuerySet Store.TaskRow := query% do
    let t ← from Store.TaskRow
    guard t.created_at ≥ bound
    select t
    order_by_desc t.created_at
    order_by_desc t.id
  let (rows, total) ← Store.run do
    let rows ← HasModel.fetch (matching.offset skip |>.limit take)
    let total ← HasModel.count matching
    pure (rows, total)
  return (rows, total.toNat)

private def seriesRowsNamedIO (seriesName : String) : IO (Array Store.SeriesRow) :=
  Store.run <| HasModel.fetch <| query% do
    let s ← from Store.SeriesRow
    guard s.name = seriesName
    select s

private def seriesRowsIO : IO (Array Store.SeriesRow) :=
  Store.run <| HasModel.fetch <| query% do
    let s ← from Store.SeriesRow
    select s
    order_by s.name

private def saveTaskRowIO (row : Store.TaskRow) : IO Unit := do
  let now := Time.secsToIso8601 (← epochSecs)
  Store.run do
    let prev ← HasModel.fetch <| query% do
      let t ← from Store.TaskRow
      guard t.id = row.id
      select t
    let number ← Store.recordNumberFor row.id "task" now (prev[0]?.bind (·.number)) row.number
    Store.saveKeepingNumber { row with number }

private def saveSeriesRowIO (row : Store.SeriesRow) : IO Unit :=
  Store.run <| HasModel.save row

end

instance : MonadTaskStore IO where
  taskRows := taskRowsIO
  recentTaskRows := recentTaskRowsIO
  countTaskRows := countTaskRowsIO
  taskPage := taskPageIO
  seriesRowsNamed := seriesRowsNamedIO
  seriesRows := seriesRowsIO
  saveTaskRow := saveTaskRowIO
  saveSeriesRow := saveSeriesRowIO

instance (priority := low) (m n) [MonadLift m n] [MonadTaskRead m] : MonadTaskRead n where
  taskRows q := liftM (taskRows q : m _)
  recentTaskRows k := liftM (recentTaskRows k : m _)
  countTaskRows := liftM (countTaskRows : m _)
  taskPage b s t := liftM (taskPage b s t : m _)
  seriesRowsNamed name := liftM (seriesRowsNamed name : m _)
  seriesRows := liftM (seriesRows : m _)

instance (priority := low) (m n) [MonadLift m n] [MonadTaskStore m] : MonadTaskStore n where
  saveTaskRow r := liftM (saveTaskRow r : m Unit)
  saveSeriesRow r := liftM (saveSeriesRow r : m Unit)

end Orchestra
