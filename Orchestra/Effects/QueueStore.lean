import Orchestra.Store
import Orchestra.TaskStore

/-!
# The queue store, as a capability

The rows `Orchestra.Queue` keeps: the `queue_entry` table with its `queue_entry_event` history, the
`concert_run` table, and the list of entries a startup sweep interrupted (`<data>/queue/interrupted`,
one id per line). `MonadQueueRead m` is the right to read them, `MonadQueueStore m` the right to
write them too. Their `IO` instance is the PostgreSQL and file code that used to sit inline in
`Queue.lean`, unchanged; a test monad keeps the rows in arrays.

The operations are on rows, not on `Queue.QueueEntry`: converting a row, and deciding what to do
with one that does not convert, is `Queue`'s logic, and so is deciding whether a write is a status
change worth recording. A fake store at this level runs that logic instead of replacing it.

Which entries a read selects is a `QueueEntryQuery`, one case per statement `Queue` makes, so that
the `IO` instance keeps each statement exactly as it was. Each operation is one statement, or
several on one connection, as before; none promises a transaction the database version did not
have.

The pid file and the socket stay in `IO`: they belong to the daemon's process, not to the queue's
records (`docs/effects.md`, §9).
-/

namespace Orchestra

/-- Which `queue_entry` rows a read selects. Every status is the column's value
    (`Store.enumColumn` of a `Queue.QueueStatus`). "Newest first" is by `created_at`, then `id`,
    both descending. -/
inductive QueueEntryQuery where
  /-- Every entry, newest first. -/
  | all
  /-- The entry with this id: at most one row. -/
  | byId (id : String)
  /-- The entries in `status`: newest first when `newestFirst`, otherwise in no particular order. -/
  | status (status : String) (newestFirst : Bool)
  /-- The entries in either status, newest first. -/
  | statusEither (a b : String)
  /-- The entries whose run became task `taskId`, newest first. -/
  | task (taskId : String)
  /-- The entries whose own id or task id is `id`, newest first. -/
  | idOrTask (id : String)
  /-- The entries task `taskId` put on the queue (`spawned_by`), in no particular order. -/
  | spawnedBy (taskId : String)
  /-- The entry API client `client` queued under `externalId`: at most one row. -/
  | external (client externalId : String)
  /-- The entries that continue run `taskId` (`continues_from`), newest first. -/
  | continuing (taskId : String)
  /-- API client `client`'s entries in either status, in no particular order. -/
  | clientStatusEither (client a b : String)
  /-- The steps of concert run `concertId`, newest first. -/
  | concert (concertId : String)
  /-- The entries created at or after `bound` (an ISO 8601 instant, compared as text; `""` bounds
      nothing), and in `status?` when it is given. Newest first. -/
  | since (bound : String) (status? : Option String)
  /-- The entry with this number (`orchestra#n`): at most one row. -/
  | byNumber (n : Nat)
deriving Repr, Inhabited

/-- Who changed an entry's status and why, as `queue_entry_event` records it. -/
structure QueueEntryChange where
  actor : Option String := none
  reason : Option String := none
deriving Repr, BEq, Inhabited

/-- Reading the queue's records. -/
class MonadQueueRead (m : Type → Type) where
  /-- The rows `q` selects, in the order its case documents. -/
  queueEntryRows : (q : QueueEntryQuery) → m (Array Store.QueueEntryRow)
  /-- How many rows each query selects, in the order given, read on one connection. -/
  countQueueEntries : Array QueueEntryQuery → m (Array Nat)
  /-- The rows `q` selects after the first `skip`, at most `take` of them, and how many it selects
      in all (before the window). -/
  queueEntryPage : (q : QueueEntryQuery) → (skip take : Nat) → m (Array Store.QueueEntryRow × Nat)
  /-- The recorded status changes of entry `entryId`, oldest first (by `id`). -/
  queueEntryEventRows : (entryId : String) → m (Array Store.QueueEntryEventRow)
  /-- The concert run with this id: at most one row. -/
  concertRunRowsWithId : (id : String) → m (Array Store.ConcertRunRow)
  /-- Every concert run, newest first (by `started_at`, then `id`, descending). -/
  concertRunRows : m (Array Store.ConcertRunRow)
  /-- The concert runs started at or after `bound` (as `QueueEntryQuery.since`), newest first,
      after the first `skip`, at most `take` of them, and how many there are in all. -/
  concertRunPage : (bound : String) → (skip take : Nat) → m (Array Store.ConcertRunRow × Nat)
  /-- How many concert runs are in status `status`. -/
  concertRunCount : (status : String) → m Nat
  /-- The entry ids recorded as interrupted by a startup sweep and not yet decided, in the order
      recorded. Empty when there is no list. -/
  interruptedEntryIds : m (Array String)
  /-- The recorded status changes of every entry with an id after `after`, oldest first (by
      `id`), at most `limit` of them. -/
  queueEventRowsAfter : (after limit : Nat) → m (Array Store.QueueEntryEventRow)
  /-- The newest recorded status changes of every entry, newest first (by `id`), at most `n`. -/
  latestQueueEventRows : (n : Nat) → m (Array Store.QueueEntryEventRow)
  /-- The recorded status changes of every entry stamped from `lo` to `hi` (ISO 8601 instants,
      compared as text), both included, in no particular order. -/
  queueEventRowsBetween : (lo hi : String) → m (Array Store.QueueEntryEventRow)

/-- Writing the queue's records, and reading them. -/
class MonadQueueStore (m : Type → Type) extends MonadQueueRead m where
  /-- Insert or replace the entry row keyed by its `id`. `change` is given the status the row had
      before (`none` for a new entry); when it answers a change, one `queue_entry_event` is
      inserted for the row's new status, stamped with the time of the write. The row's `number` is
      kept as `saveTaskRow` keeps a task's: the one on record, else the row's own, else a new one
      from the sequence. The read and the write share a connection but not a transaction
      (`Queue.saveEntry`). -/
  saveQueueEntryRow :
    Store.QueueEntryRow → (change : Option String → Option QueueEntryChange) → m Unit
  /-- Insert or replace the concert run row keyed by its `id`. -/
  saveConcertRunRow : Store.ConcertRunRow → m Unit
  /-- Add `ids` to the end of the interrupted list, creating it if needed. Throws when it cannot
      be written. -/
  appendInterruptedEntryIds : Array String → m Unit
  /-- Replace the interrupted list with `ids`. Throws when it cannot be written. -/
  writeInterruptedEntryIds : Array String → m Unit
  /-- Remove the interrupted list. Never throws: a list that cannot be removed is left. -/
  clearInterruptedEntryIds : m Unit

export MonadQueueRead
  (queueEntryRows countQueueEntries queueEntryPage queueEntryEventRows concertRunRowsWithId
   concertRunRows concertRunPage concertRunCount interruptedEntryIds queueEventRowsAfter
   latestQueueEventRows queueEventRowsBetween)
export MonadQueueStore
  (saveQueueEntryRow saveConcertRunRow appendInterruptedEntryIds writeInterruptedEntryIds
   clearInterruptedEntryIds)

namespace Queue

/-- `<data>/queue`, which no longer holds the entries — those are rows in the `queue_entry`
    table. What is still here is the daemon's own furniture: its pid file, its socket and its
    log, none of which is a record. -/
def queueDir : IO System.FilePath :=
  return (← Dirs.dataBase) / "queue"

/-- Where the ids of the entries a startup sweep interrupted are kept until the daemon has decided
    whether to resume them (`resumeInterrupted`). One id per line.

    A file beside the pid file rather than anything in the entry: an entry swept here and an entry
    a usage limit or an exhausted budget left `unfinished` look exactly alike in the database —
    both `unfinished`, both with a session id — and only the first may be resumed, since resuming
    the second would spend the budget it ran out of again. Written before the entries are, so a
    daemon that dies between the sweep and the resume still leaves the next one the list. -/
def interruptedFile : IO System.FilePath :=
  return (← queueDir) / "interrupted"

end Queue

open Db.Query.DSL in
/-- The statement behind each `QueueEntryQuery`, exactly as `Queue` made it. -/
private def QueueEntryQuery.querySet : QueueEntryQuery → QuerySet Store.QueueEntryRow
  | .all => query% do
    let e ← from Store.QueueEntryRow
    select e
    order_by_desc e.created_at
    order_by_desc e.id
  | .byId i => query% do
    let e ← from Store.QueueEntryRow
    guard e.id = i
    select e
  | .status st false => query% do
    let e ← from Store.QueueEntryRow
    guard e.status = st
    select e
  | .status st true => query% do
    let e ← from Store.QueueEntryRow
    guard e.status = st
    select e
    order_by_desc e.created_at
    order_by_desc e.id
  | .statusEither a b => query% do
    let e ← from Store.QueueEntryRow
    guard e.status = a ∨ e.status = b
    select e
    order_by_desc e.created_at
    order_by_desc e.id
  | .task taskId => query% do
    let e ← from Store.QueueEntryRow
    guard e.task_id = some taskId
    select e
    order_by_desc e.created_at
    order_by_desc e.id
  | .idOrTask i => query% do
    let e ← from Store.QueueEntryRow
    guard e.id = i ∨ e.task_id = some i
    select e
    order_by_desc e.created_at
    order_by_desc e.id
  | .spawnedBy taskId => query% do
    let e ← from Store.QueueEntryRow
    guard e.spawned_by = some taskId
    select e
  | .external client externalId => query% do
    let e ← from Store.QueueEntryRow
    guard e.api_client = some client
    guard e.external_id = some externalId
    select e
  | .continuing taskId => query% do
    let e ← from Store.QueueEntryRow
    guard e.continues_from = some taskId
    select e
    order_by_desc e.created_at
    order_by_desc e.id
  | .clientStatusEither client a b => query% do
    let e ← from Store.QueueEntryRow
    guard e.api_client = some client
    guard e.status = a ∨ e.status = b
    select e
  | .concert concertId => query% do
    let e ← from Store.QueueEntryRow
    guard e.concert_id = some concertId
    select e
    order_by_desc e.created_at
    order_by_desc e.id
  | .since bound none => query% do
    let e ← from Store.QueueEntryRow
    guard e.created_at ≥ bound
    select e
    order_by_desc e.created_at
    order_by_desc e.id
  | .since bound (some st) => query% do
    let e ← from Store.QueueEntryRow
    guard e.created_at ≥ bound
    guard e.status = st
    select e
    order_by_desc e.created_at
    order_by_desc e.id
  | .byNumber n => query% do
    let e ← from Store.QueueEntryRow
    guard e.number = some (Int.ofNat n)
    select e

/-- The event table's key is an `Int` underneath; the cursor compares it as one. -/
private instance : LT AutoKey := inferInstanceAs (LT Int)

/-! ### The `IO` instance

Each operation is a named function, compiled once here and called from the instance, rather
than a body written into it that every `IO` specialisation of a generic caller would inline and
specialise again (`docs/effects.md` §6.10). -/

section
open Db.Query.DSL

private def queueEventRowsAfterIO (after limit : Nat) : IO (Array Store.QueueEntryEventRow) := do
  let key : AutoKey := (Int.ofNat after : Int)
  Store.run <| HasModel.fetch <| (query% do
      let ev ← from Store.QueueEntryEventRow
      guard ev.id > key
      select ev
      order_by ev.id).limit limit

private def latestQueueEventRowsIO (n : Nat) : IO (Array Store.QueueEntryEventRow) :=
  Store.run <| HasModel.fetch <| (query% do
      let ev ← from Store.QueueEntryEventRow
      select ev
      order_by_desc ev.id).limit n

private def queueEventRowsBetweenIO (lo hi : String) : IO (Array Store.QueueEntryEventRow) :=
  Store.run <| HasModel.fetch <| query% do
      let ev ← from Store.QueueEntryEventRow
      guard ev.changed_at ≥ lo
      guard ev.changed_at ≤ hi
      select ev

private def queueEntryRowsIO (q : QueueEntryQuery) : IO (Array Store.QueueEntryRow) :=
  Store.run <| HasModel.fetch q.querySet

private def countQueueEntriesIO (qs : Array QueueEntryQuery) : IO (Array Nat) :=
  Store.run do
    let mut out : Array Nat := #[]
    for q in qs do
      out := out.push (← HasModel.count q.querySet).toNat
    pure out

private def queueEntryPageIO (q : QueueEntryQuery) (skip take : Nat) : IO (Array Store.QueueEntryRow × Nat) := do
  let matching := q.querySet
  let (rows, total) ← Store.run do
    let rows ← HasModel.fetch (matching.offset skip |>.limit take)
    let total ← HasModel.count matching
    pure (rows, total)
  return (rows, total.toNat)

private def queueEntryEventRowsIO (entryId : String) : IO (Array Store.QueueEntryEventRow) :=
  Store.run <| HasModel.fetch <| query% do
    let ev ← from Store.QueueEntryEventRow
    guard ev.entry_id = entryId
    select ev
    order_by ev.id

private def concertRunRowsWithIdIO (id : String) : IO (Array Store.ConcertRunRow) :=
  Store.run <| HasModel.fetch <| query% do
    let c ← from Store.ConcertRunRow
    guard c.id = id
    select c

private def concertRunRowsIO : IO (Array Store.ConcertRunRow) :=
  Store.run <| HasModel.fetch <| query% do
    let c ← from Store.ConcertRunRow
    select c
    order_by_desc c.started_at
    order_by_desc c.id

private def concertRunCountIO (status : String) : IO Nat := do
  let n ← Store.run <| HasModel.count <| query% do
    let c ← from Store.ConcertRunRow
    guard c.status = status
    select c
  return n.toNat

private def concertRunPageIO (bound : String) (skip take : Nat) : IO (Array Store.ConcertRunRow × Nat) := do
  let matching : QuerySet Store.ConcertRunRow := query% do
    let c ← from Store.ConcertRunRow
    guard c.started_at ≥ bound
    select c
    order_by_desc c.started_at
    order_by_desc c.id
  let (rows, total) ← Store.run do
    let rows ← HasModel.fetch (matching.offset skip |>.limit take)
    let total ← HasModel.count matching
    pure (rows, total)
  return (rows, total.toNat)

private def interruptedEntryIdsIO : IO (Array String) := do
  let f ← Queue.interruptedFile
  unless ← f.pathExists do return #[]
  let lines := (← IO.FS.readFile f).splitOn "\n" |>.map (·.trimAscii.toString)
  return (lines.filter (!·.isEmpty)).toArray

private def saveQueueEntryRowIO (row : Store.QueueEntryRow) (change : Option String → Option QueueEntryChange) : IO Unit := do
  let now ← TaskStore.currentIso8601
  Store.run do
    let prev ← HasModel.fetch <| query% do
      let e ← from Store.QueueEntryRow
      guard e.id = row.id
      select e
    let number ← Store.recordNumberFor row.id "queue_entry" now
      (prev[0]?.bind (·.number)) row.number
    let row := { row with number }
    Store.saveKeepingNumber row
    if let some t := change (prev[0]?.map (·.status)) then
      HasModel.insert ({ id := 0, entry_id := row.id, changed_at := now, status := row.status
                         actor := t.actor, reason := t.reason } : Store.QueueEntryEventRow)

private def saveConcertRunRowIO (row : Store.ConcertRunRow) : IO Unit :=
  Store.run <| HasModel.save row

private def appendInterruptedEntryIdsIO (ids : Array String) : IO Unit := do
  IO.FS.createDirAll (← Queue.queueDir)
  let h ← IO.FS.Handle.mk (← Queue.interruptedFile) .append
  for id in ids do h.putStrLn id
  h.flush

private def writeInterruptedEntryIdsIO (ids : Array String) : IO Unit := do
  IO.FS.writeFile (← Queue.interruptedFile) (String.intercalate "\n" ids.toList ++ "\n")

private def clearInterruptedEntryIdsIO : IO Unit := do
  try IO.FS.removeFile (← Queue.interruptedFile) catch _ => pure ()

end

instance : MonadQueueStore IO where
  queueEventRowsAfter := queueEventRowsAfterIO
  latestQueueEventRows := latestQueueEventRowsIO
  queueEventRowsBetween := queueEventRowsBetweenIO
  queueEntryRows := queueEntryRowsIO
  countQueueEntries := countQueueEntriesIO
  queueEntryPage := queueEntryPageIO
  queueEntryEventRows := queueEntryEventRowsIO
  concertRunRowsWithId := concertRunRowsWithIdIO
  concertRunRows := concertRunRowsIO
  concertRunPage := concertRunPageIO
  concertRunCount := concertRunCountIO
  interruptedEntryIds := interruptedEntryIdsIO
  saveQueueEntryRow := saveQueueEntryRowIO
  saveConcertRunRow := saveConcertRunRowIO
  appendInterruptedEntryIds := appendInterruptedEntryIdsIO
  writeInterruptedEntryIds := writeInterruptedEntryIdsIO
  clearInterruptedEntryIds := clearInterruptedEntryIdsIO

instance (priority := low) (m n) [MonadLift m n] [MonadQueueRead m] : MonadQueueRead n where
  queueEntryRows q := liftM (queueEntryRows q : m _)
  countQueueEntries qs := liftM (countQueueEntries qs : m _)
  queueEntryPage q s t := liftM (queueEntryPage q s t : m _)
  queueEntryEventRows id := liftM (queueEntryEventRows id : m _)
  concertRunRowsWithId id := liftM (concertRunRowsWithId id : m _)
  concertRunRows := liftM (concertRunRows : m _)
  concertRunPage b s t := liftM (concertRunPage b s t : m _)
  concertRunCount st := liftM (concertRunCount st : m _)
  interruptedEntryIds := liftM (interruptedEntryIds : m _)
  queueEventRowsAfter a l := liftM (queueEventRowsAfter a l : m _)
  latestQueueEventRows n := liftM (latestQueueEventRows n : m _)
  queueEventRowsBetween lo hi := liftM (queueEventRowsBetween lo hi : m _)

instance (priority := low) (m n) [MonadLift m n] [MonadQueueStore m] : MonadQueueStore n where
  saveQueueEntryRow r c := liftM (saveQueueEntryRow r c : m Unit)
  saveConcertRunRow r := liftM (saveConcertRunRow r : m Unit)
  appendInterruptedEntryIds ids := liftM (appendInterruptedEntryIds ids : m Unit)
  writeInterruptedEntryIds ids := liftM (writeInterruptedEntryIds ids : m Unit)
  clearInterruptedEntryIds := liftM (clearInterruptedEntryIds : m Unit)

end Orchestra
