import Orchestra.Store
import Orchestra.TaskStore

/-!
# A resident's data, as a capability

The tables a resident adds to the record database (`docs/design/resident-sessions.md`): its inbox
(`resident_inbox`), what it spent per budget day (`resident_spend`), the daily budget an operator
set for it (`resident_budget`), what the delivery loop keeps about it (`resident_runtime`), its
scheduled wake-ups (`resident_schedule`) and the Zulip topics it watches (`resident_watch`).
`MonadResidentStore m` is the right to read and write them. Its `IO` instance is the PostgreSQL code
that used to sit inline in `Resident/Inbox.lean`, `Resident/Schedule.lean` and
`Resident/Watch.lean`, unchanged; a test monad keeps the rows in arrays.

The operations are on rows: turning one into an `InboxItem`, a `Schedule` or a `Watch`, and
deciding what is ready, due or lapsed, stays in `Orchestra.Resident`. An operation is one
statement, or one transaction where the code it came from had one: inserting an inbox item and
reading back its id, adding to a day's spend, adding a schedule under the limit, adding or
updating a watch.
-/

namespace Orchestra

/-- Which `resident_inbox` rows a read selects. -/
inductive InboxQuery where
  /-- The items of this resident not yet confirmed, oldest first (by id). -/
  | ready (resident : String)
  /-- The item with this id: at most one row. -/
  | byId (id : Nat)
deriving Repr, Inhabited

/-- Which `resident_schedule` rows a read selects. -/
inductive ScheduleQuery where
  /-- Every schedule of this resident, by id. -/
  | resident (name : String)
  /-- Every schedule that is on, of every resident, by id. -/
  | enabled
  /-- Every schedule that is off, of every resident, in no particular order. -/
  | disabled
deriving Repr, Inhabited

/-- What adding a schedule came to. -/
inductive ScheduleAdd where
  /-- Added; the row as stored, with its id. -/
  | added (row : Store.ResidentScheduleRow)
  /-- Not added: the resident already has `on` schedules on, at least the limit. -/
  | full (on : Nat)
  /-- Added, but no row the resident did not have before could be read back. -/
  | unreadable

/-- Reading and writing a resident's inbox, spend, budget, runtime, schedules and watches. -/
class MonadResidentStore (m : Type → Type) where
  /-- Insert an inbox item, stamped with the time of the write, unless the same
      `(resident, source, eventId)` is there already; answers its id, or `none` when it was. One
      transaction. -/
  insertInboxRow : (resident source eventId : String) → (trusted : Bool) → (payload : String) →
    m (Option Nat)
  /-- The rows `q` selects, in the order its case documents. -/
  inboxRows : (q : InboxQuery) → m (Array Store.ResidentInboxRow)
  /-- The newest `atMost` items of `resident`, newest first (by id), and how many it has in all.
      Read on one connection. -/
  recentInboxRows : (resident : String) → (atMost : Nat) → m (Array Store.ResidentInboxRow × Nat)
  /-- Mark the items `ids` (not empty) as written into turn `turn`, whose text is at seq `seq`. -/
  markInboxRowsSent : (ids : List Nat) → (turn seq : Nat) → m Unit
  /-- Confirm the items of `resident` sent in turn `turn` and not yet confirmed; answers how many. -/
  confirmInboxRows : (resident : String) → (turn : Nat) → m Nat
  /-- Take the automatic reply to item `id` of `resident`, a message with event id `eventId`: mark
      the item, and answer whether the reply is the caller's to send. It is not when the item is
      marked already or confirmed, or when another item of the same message — same event id, a
      source beginning with `sourcePrefix` — is marked. With a `limit`, nor is it when that row is
      there already; the item is marked all the same, so that no later pause takes it up, and
      otherwise the row is added, and those of `resident`'s other pauses go. One transaction, and
      of two at once only one can add the row. -/
  claimAutoReplyRow : (resident : String) → (id : Nat) → (sourcePrefix eventId : String) →
    (limit : Option Store.ResidentAutoReplyRow) → m Bool
  /-- Remove every item of `resident`; answers how many there were. -/
  deleteInboxRows : (resident : String) → m Nat
  /-- The spend of `resident` on budget day `day`: at most one row. -/
  spendRows : (resident day : String) → m (Array Store.ResidentSpendRow)
  /-- Add `usd` to the spend of `resident` on `day`, read and written in one transaction. -/
  addSpendRow : (resident day : String) → (usd : Float) → m Unit
  /-- The daily budget an operator set for `resident`: at most one row. -/
  budgetRows : (resident : String) → m (Array Store.ResidentBudgetRow)
  /-- Insert or replace the daily budget of `resident`, stamped with the time of the write. -/
  saveBudgetRow : (resident : String) → (usdPerDay : Float) → m Unit
  /-- Remove the daily budget set for `resident`; answers how many rows went. -/
  deleteBudgetRow : (resident : String) → m Nat
  /-- The runtime of `resident`: at most one row. -/
  runtimeRows : (resident : String) → m (Array Store.ResidentRuntimeRow)
  /-- Insert or replace the runtime keyed by its `resident`. -/
  saveRuntimeRow : Store.ResidentRuntimeRow → m Unit
  /-- The rows `q` selects, in the order its case documents. -/
  scheduleRows : (q : ScheduleQuery) → m (Array Store.ResidentScheduleRow)
  /-- Add `row` (its `id` is ignored, its `created_at` is the time of the write) unless its resident
      already has `limit` or more schedules on, and read it back. One transaction. -/
  addScheduleRow : (row : Store.ResidentScheduleRow) → (limit : Nat) → m ScheduleAdd
  /-- Remove schedule `id` if it is `resident`'s; answers how many rows went. -/
  deleteScheduleRow : (resident : String) → (id : Nat) → m Nat
  /-- Set whether schedule `id`, if it is `resident`'s, is delivered trusted; answers how many rows
      changed. -/
  setScheduleTrustRow : (resident : String) → (id : Nat) → (trusted : Bool) → m Nat
  /-- Set schedule `id`'s next run, whether it is on, and (when `fired` is given) when it last
      fired — only if it is still due at `due`. One statement. -/
  recordScheduleFire : (id : Nat) → (due : Int) → (next : Option Int) → (enabled : Bool) →
    (fired : Option Int) → m Unit
  /-- Remove the schedules with these ids. -/
  deleteScheduleRows : (ids : List Int) → m Unit
  /-- Every watch of `resident`, by id. -/
  watchRows : (resident : String) → m (Array Store.ResidentWatchRow)
  /-- Add a watch of `key` (as JSON text) on `feed`, stamped with the time of the write, or — when
      one is there — replace its note and expiry; answers whether it is new. One transaction. -/
  saveWatchRow : (resident feed key : String) → (note expiresAt : Option String) → m Bool
  /-- Remove the watch of `key` on `feed` of `resident`; answers how many rows went. -/
  deleteWatchRow : (resident feed key : String) → m Nat
  /-- Remove the watches with these ids. -/
  deleteWatchRows : (ids : List Int) → m Unit

export MonadResidentStore (insertInboxRow inboxRows recentInboxRows markInboxRowsSent
  confirmInboxRows claimAutoReplyRow deleteInboxRows
  spendRows addSpendRow budgetRows saveBudgetRow deleteBudgetRow
  runtimeRows saveRuntimeRow scheduleRows
  addScheduleRow deleteScheduleRow setScheduleTrustRow recordScheduleFire deleteScheduleRows watchRows saveWatchRow
  deleteWatchRow deleteWatchRows)

open Db.Query.DSL in
/-- The statement behind each `InboxQuery`, exactly as `Resident.Inbox` made it. -/
private def InboxQuery.querySet : InboxQuery → QuerySet Store.ResidentInboxRow
  | .ready name => query% do
    let r ← from Store.ResidentInboxRow
    guard r.resident = name
    guard r.confirmed = false
    select r
    order_by r.id
  | .byId id =>
    let key : Int := Int.ofNat id
    query% do
      let r ← from Store.ResidentInboxRow
      guard r.id = key
      select r

open Db.Query.DSL in
/-- The statement behind each `ScheduleQuery`, exactly as `Resident.Schedule` made it. -/
private def ScheduleQuery.querySet : ScheduleQuery → QuerySet Store.ResidentScheduleRow
  | .resident name => query% do
    let s ← from Store.ResidentScheduleRow
    guard s.resident = name
    select s
    order_by s.id
  | .enabled => query% do
    let s ← from Store.ResidentScheduleRow
    guard s.enabled = true
    select s
    order_by s.id
  | .disabled => query% do
    let s ← from Store.ResidentScheduleRow
    guard s.enabled = false
    select s

/-! The `IO` instance's operations, each a function of its own so that the code generic over the
class, specialised at `IO` in every module that calls it, calls them rather than carrying a copy
of each statement (`docs/effects.md` §6.10). -/

open Db.Query.DSL in
private def insertInboxRowIO (resident source eventId : String) (trusted : Bool)
    (payload : String) : IO (Option Nat) := do
  let now ← TaskStore.currentIso8601
  let row : Store.ResidentInboxRow := {
    id := 0, resident, source, event_id := eventId, trusted, received_at := now
    payload, sent_in := none, sent_seq := none, confirmed := false
    auto_replied := none }
  Store.transaction do
    let inserted ← HasModel.insertIfAbsent row
    if !inserted then return none
    -- Read back by its key, the only way to learn the id the database assigned.
    let rows ← HasModel.fetch <| query% do
      let r ← from Store.ResidentInboxRow
      guard r.resident = resident
      guard r.source = source
      guard r.event_id = eventId
      select r
    return rows[0]?.map (·.id.toNat)

private def inboxRowsIO (q : InboxQuery) : IO (Array Store.ResidentInboxRow) :=
  Store.run <| HasModel.fetch q.querySet

open Db.Query.DSL in
private def recentInboxRowsIO (resident : String) (atMost : Nat) :
    IO (Array Store.ResidentInboxRow × Nat) := do
  let (rows, total) ← Store.run do
    let matching := query% do
      let r ← from Store.ResidentInboxRow
      guard r.resident = resident
      select r
      order_by_desc r.id
    let rows ← HasModel.fetch (matching.limit atMost)
    let total ← HasModel.count matching
    pure (rows, total)
  return (rows, total.toNat)

private def markInboxRowsSentIO (ids : List Nat) (turn seq : Nat) : IO Unit := do
  let _ ← Store.run <| HasModel.update (α := Store.ResidentInboxRow)
    { value
        | .sent_in  => some (.int (Int.ofNat turn))
        | .sent_seq => some (.int (Int.ofNat seq))
        | _         => none
      condition := .inList (.var Store.ResidentInboxRowIndex.id .int) (ids.map Int.ofNat) }

private def confirmInboxRowsIO (resident : String) (turn : Nat) : IO Nat :=
  Store.run <| HasModel.update (α := Store.ResidentInboxRow)
    { value
        | .confirmed => some .true
        | _          => none
      condition := .and (.eq (.var Store.ResidentInboxRowIndex.resident .text) (.text resident))
        (.and (.eq (.var Store.ResidentInboxRowIndex.sent_in .int) (.int (Int.ofNat turn)))
              (.eq (.var Store.ResidentInboxRowIndex.confirmed .bool) .false)) }

open Db.Query.DSL in
private def claimAutoReplyRowIO (resident : String) (id : Nat) (sourcePrefix eventId : String)
    (limit : Option Store.ResidentAutoReplyRow) : IO Bool :=
  Store.transaction do
    let same ← HasModel.fetch <| query% do
      let r ← from Store.ResidentInboxRow
      guard r.resident = resident
      guard r.event_id = eventId
      select r
    let same := same.filter (·.source.startsWith sourcePrefix)
    if same.any (·.auto_replied == some true) then return false
    unless same.any (fun r => r.id.toNat == id && !r.confirmed) do return false
    let n ← HasModel.update (α := Store.ResidentInboxRow)
      { value
          | .auto_replied => some .true
          | _             => none
        -- Asked again here: another transaction may have marked it since the rows were read.
        condition := .and (.eq (.var Store.ResidentInboxRowIndex.id .int) (.int (Int.ofNat id)))
          (.and (.eq (.var Store.ResidentInboxRowIndex.confirmed .bool) .false)
            (.isNull (.var Store.ResidentInboxRowIndex.auto_replied .bool))) }
    if n == 0 then return false
    let some row := limit | return true
    let _ ← HasModel.delete (α := Store.ResidentAutoReplyRow)
      (.and (.eq (.var Store.ResidentAutoReplyRowIndex.resident .text) (.text resident))
        (.ne (.var Store.ResidentAutoReplyRowIndex.pause .text) (.text row.pause)))
    HasModel.insertIfAbsent row

private def deleteInboxRowsIO (resident : String) : IO Nat :=
  Store.run <| HasModel.delete (α := Store.ResidentInboxRow)
    (.eq (.var Store.ResidentInboxRowIndex.resident .text) (.text resident))

open Db.Query.DSL in
private def spendRowsIO (resident day : String) : IO (Array Store.ResidentSpendRow) :=
  Store.run <| HasModel.fetch <| query% do
    let r ← from Store.ResidentSpendRow
    guard r.resident = resident
    guard r.day = day
    select r

open Db.Query.DSL in
private def addSpendRowIO (resident day : String) (usd : Float) : IO Unit :=
  Store.transaction do
    let rows ← HasModel.fetch <| query% do
      let r ← from Store.ResidentSpendRow
      guard r.resident = resident
      guard r.day = day
      select r
    let before := rows[0]?.map (·.usd) |>.getD 0.0
    HasModel.save ({ resident, day, usd := Store.floatColumn (before + usd) } :
      Store.ResidentSpendRow)

open Db.Query.DSL in
private def budgetRowsIO (resident : String) : IO (Array Store.ResidentBudgetRow) :=
  Store.run <| HasModel.fetch <| query% do
    let r ← from Store.ResidentBudgetRow
    guard r.resident = resident
    select r

private def saveBudgetRowIO (resident : String) (usdPerDay : Float) : IO Unit := do
  let now ← TaskStore.currentIso8601
  Store.run <| HasModel.save ({ resident, usd_per_day := Store.floatColumn usdPerDay
                                set_at := now } : Store.ResidentBudgetRow)

private def deleteBudgetRowIO (resident : String) : IO Nat :=
  Store.run <| HasModel.delete (α := Store.ResidentBudgetRow)
    (.eq (.var Store.ResidentBudgetRowIndex.resident .text) (.text resident))

open Db.Query.DSL in
private def runtimeRowsIO (resident : String) : IO (Array Store.ResidentRuntimeRow) :=
  Store.run <| HasModel.fetch <| query% do
    let r ← from Store.ResidentRuntimeRow
    guard r.resident = resident
    select r

private def saveRuntimeRowIO (row : Store.ResidentRuntimeRow) : IO Unit :=
  Store.run <| HasModel.save row

private def scheduleRowsIO (q : ScheduleQuery) : IO (Array Store.ResidentScheduleRow) :=
  Store.run <| HasModel.fetch q.querySet

open Db.Query.DSL in
private def addScheduleRowIO (row : Store.ResidentScheduleRow) (limit : Nat) : IO ScheduleAdd := do
  let createdAt ← TaskStore.currentIso8601
  let row := { row with created_at := createdAt }
  let resident := row.resident
  Store.transaction do
    let mine ← HasModel.fetch <| query% do
      let s ← from Store.ResidentScheduleRow
      guard s.resident = resident
      select s
    let on := (mine.filter (·.enabled)).size
    if on ≥ limit then
      return .full on
    HasModel.insert row
    let after ← HasModel.fetch <| query% do
      let s ← from Store.ResidentScheduleRow
      guard s.resident = resident
      select s
    let known := mine.map (·.id)
    match after.toList.filter (fun r => !known.contains r.id) with
    | r :: _ => return .added r
    | [] => return .unreadable

private def deleteScheduleRowIO (resident : String) (id : Nat) : IO Nat :=
  Store.run <| HasModel.delete (α := Store.ResidentScheduleRow)
    (.and (.eq (.var Store.ResidentScheduleRowIndex.resident .text) (.text resident))
          (.eq (.var Store.ResidentScheduleRowIndex.id .int) (.int (Int.ofNat id))))

private def setScheduleTrustRowIO (resident : String) (id : Nat) (trusted : Bool) : IO Nat :=
  Store.run <| HasModel.update (α := Store.ResidentScheduleRow)
    { value
        | .trusted => some (if trusted then .true else .false)
        | _        => none
      condition := .and (.eq (.var Store.ResidentScheduleRowIndex.resident .text) (.text resident))
        (.eq (.var Store.ResidentScheduleRowIndex.id .int) (.int (Int.ofNat id))) }

private def recordScheduleFireIO (id : Nat) (due : Int) (next : Option Int) (enabled : Bool)
    (fired : Option Int) : IO Unit := do
  let _ ← Store.run <| HasModel.update (α := Store.ResidentScheduleRow)
    { value
        | .next_fire  => some (match next with | some t => .int t | none => .null .int)
        | .enabled    => some (if enabled then .true else .false)
        | .last_fired => fired.map .int
        | _           => none
      condition := .and (.eq (.var Store.ResidentScheduleRowIndex.id .int) (.int (Int.ofNat id)))
        (.eq (.var Store.ResidentScheduleRowIndex.next_fire .int) (.int due)) }

private def deleteScheduleRowsIO (ids : List Int) : IO Unit := do
  let _ ← Store.run <| HasModel.delete (α := Store.ResidentScheduleRow)
    (.inList (.var Store.ResidentScheduleRowIndex.id .int) ids)

open Db.Query.DSL in
private def watchRowsIO (resident : String) : IO (Array Store.ResidentWatchRow) :=
  Store.run <| HasModel.fetch <| query% do
    let w ← from Store.ResidentWatchRow
    guard w.resident = resident
    select w
    order_by w.id

private def saveWatchRowIO (resident feed keyStr : String) (note expiresAt : Option String) :
    IO Bool := do
  let now ← TaskStore.currentIso8601
  let row : Store.ResidentWatchRow := {
    id := 0, resident, feed, key := keyStr, note, created_at := now, expires_at := expiresAt }
  Store.transaction do
    if ← HasModel.insertIfAbsent row then return true
    let _ ← HasModel.update (α := Store.ResidentWatchRow)
      { value
          | .note       => some (match note with | some n => .text n | none => .null .text)
          | .expires_at => some (match expiresAt with | some e => .text e | none => .null .text)
          | _           => none
        condition := .and (.eq (.var Store.ResidentWatchRowIndex.resident .text) (.text resident))
          (.and (.eq (.var Store.ResidentWatchRowIndex.feed .text) (.text feed))
                (.eq (.var Store.ResidentWatchRowIndex.key .text) (.text keyStr))) }
    return false

private def deleteWatchRowIO (resident feed keyStr : String) : IO Nat :=
  Store.run <| HasModel.delete (α := Store.ResidentWatchRow)
    (.and (.eq (.var Store.ResidentWatchRowIndex.resident .text) (.text resident))
      (.and (.eq (.var Store.ResidentWatchRowIndex.feed .text) (.text feed))
            (.eq (.var Store.ResidentWatchRowIndex.key .text) (.text keyStr))))

private def deleteWatchRowsIO (ids : List Int) : IO Unit := do
  let _ ← Store.run <| HasModel.delete (α := Store.ResidentWatchRow)
    (.inList (.var Store.ResidentWatchRowIndex.id .int) ids)

instance : MonadResidentStore IO where
  insertInboxRow := insertInboxRowIO
  inboxRows := inboxRowsIO
  recentInboxRows := recentInboxRowsIO
  markInboxRowsSent := markInboxRowsSentIO
  confirmInboxRows := confirmInboxRowsIO
  claimAutoReplyRow := claimAutoReplyRowIO
  deleteInboxRows := deleteInboxRowsIO
  spendRows := spendRowsIO
  addSpendRow := addSpendRowIO
  budgetRows := budgetRowsIO
  saveBudgetRow := saveBudgetRowIO
  deleteBudgetRow := deleteBudgetRowIO
  runtimeRows := runtimeRowsIO
  saveRuntimeRow := saveRuntimeRowIO
  scheduleRows := scheduleRowsIO
  addScheduleRow := addScheduleRowIO
  deleteScheduleRow := deleteScheduleRowIO
  setScheduleTrustRow := setScheduleTrustRowIO
  recordScheduleFire := recordScheduleFireIO
  deleteScheduleRows := deleteScheduleRowsIO
  watchRows := watchRowsIO
  saveWatchRow := saveWatchRowIO
  deleteWatchRow := deleteWatchRowIO
  deleteWatchRows := deleteWatchRowsIO

instance (priority := low) (m n) [MonadLift m n] [MonadResidentStore m] : MonadResidentStore n where
  insertInboxRow r s e t p := liftM (insertInboxRow r s e t p : m _)
  inboxRows q := liftM (inboxRows q : m _)
  recentInboxRows r k := liftM (recentInboxRows r k : m _)
  markInboxRowsSent ids t s := liftM (markInboxRowsSent ids t s : m Unit)
  confirmInboxRows r t := liftM (confirmInboxRows r t : m Nat)
  claimAutoReplyRow r i p e l := liftM (claimAutoReplyRow r i p e l : m Bool)
  deleteInboxRows r := liftM (deleteInboxRows r : m Nat)
  spendRows r d := liftM (spendRows r d : m _)
  addSpendRow r d u := liftM (addSpendRow r d u : m Unit)
  budgetRows r := liftM (budgetRows r : m _)
  saveBudgetRow r u := liftM (saveBudgetRow r u : m Unit)
  deleteBudgetRow r := liftM (deleteBudgetRow r : m Nat)
  runtimeRows r := liftM (runtimeRows r : m _)
  saveRuntimeRow row := liftM (saveRuntimeRow row : m Unit)
  scheduleRows q := liftM (scheduleRows q : m _)
  addScheduleRow row k := liftM (addScheduleRow row k : m _)
  deleteScheduleRow r i := liftM (deleteScheduleRow r i : m Nat)
  setScheduleTrustRow r i t := liftM (setScheduleTrustRow r i t : m Nat)
  recordScheduleFire i d n e f := liftM (recordScheduleFire i d n e f : m Unit)
  deleteScheduleRows ids := liftM (deleteScheduleRows ids : m Unit)
  watchRows r := liftM (watchRows r : m _)
  saveWatchRow r f k n e := liftM (saveWatchRow r f k n e : m Bool)
  deleteWatchRow r f k := liftM (deleteWatchRow r f k : m Nat)
  deleteWatchRows ids := liftM (deleteWatchRows ids : m Unit)

end Orchestra
