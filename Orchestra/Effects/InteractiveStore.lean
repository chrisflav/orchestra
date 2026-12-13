import Orchestra.Store
import Orchestra.TaskStore

/-!
# Where a session is kept, as a capability

The rows `Orchestra.Interactive.Store` keeps: the `interactive_session` table, one record per
session, the `interactive_event` table, one row per transcript line, and the `session_token`
table, the kleis tokens a session holds until they are revoked. `MonadInteractiveStore m` is the
right to read and write them. Its `IO` instance is the PostgreSQL code that used to sit inline in
`Interactive/Store.lean`, unchanged; a test monad keeps the rows in arrays.

The operations are on rows, not on `SessionRecord`: converting a row, reporting one that does not
convert, and refusing an id that is not a name stay in `Interactive.Store`, so a fake store at
this level runs them.
-/

namespace Orchestra

/-- Which `interactive_session` rows a read selects. -/
inductive SessionQuery where
  /-- The record with this id: at most one row. -/
  | byId (id : String)
  /-- The session of the resident with this name: at most one row, the column being unique. -/
  | resident (name : String)
  /-- Every resident's session, by resident name. -/
  | residents
  /-- Every record, newest first: by `created_at`, then `id`, both descending. -/
  | all
deriving Repr, Inhabited

/-- Reading and writing the interactive sessions, their transcripts and the tokens they hold. -/
class MonadInteractiveStore (m : Type → Type) where
  /-- The rows `q` selects, in the order its case documents. -/
  sessionRows : (q : SessionQuery) → m (Array Store.InteractiveSessionRow)
  /-- The records created at or after `bound` (an ISO 8601 instant, compared as text; `""` bounds
      nothing), newest first, after the first `skip`, at most `take` of them, and how many there
      are in all (before the window). Read on one connection. -/
  sessionPage : (bound : String) → (skip take : Nat) →
    m (Array Store.InteractiveSessionRow × Nat)
  /-- Insert or replace the record keyed by its `id`. One statement. -/
  saveSessionRow : Store.InteractiveSessionRow → m Unit
  /-- Insert or replace the transcript line keyed by `(session_id, seq)`. One statement. -/
  saveEventRow : Store.InteractiveEventRow → m Unit
  /-- The transcript lines of session `id` whose seq is above `afterSeq`, by seq, at most `atMost`
      of them, and how many there are in all above `afterSeq`. Read on one connection. -/
  eventRows : (id : String) → (afterSeq : Int) → (atMost : Nat) →
    m (Array Store.InteractiveEventRow × Nat)
  /-- Record that session `sessionId` holds the token with `revocationId`, stamped with the time of
      the write. One statement. -/
  saveSessionTokenRow : (sessionId revocationId : String) → m Unit
  /-- Remove the token with `revocationId`, if it is recorded. -/
  deleteSessionTokenRow : (revocationId : String) → m Unit
  /-- Every token recorded, in no particular order. -/
  sessionTokenRows : m (Array Store.SessionTokenRow)

export MonadInteractiveStore (sessionRows sessionPage saveSessionRow saveEventRow eventRows
  saveSessionTokenRow deleteSessionTokenRow sessionTokenRows)

open Db.Query.DSL in
/-- The statement behind each `SessionQuery`, exactly as `Interactive.Store` made it. -/
private def SessionQuery.querySet : SessionQuery → QuerySet Store.InteractiveSessionRow
  | .byId id => query% do
    let s ← from Store.InteractiveSessionRow
    guard s.id = id
    select s
  | .resident name => query% do
    let s ← from Store.InteractiveSessionRow
    guard s.resident = name
    select s
  | .residents => query% do
    let s ← from Store.InteractiveSessionRow
    guard s.resident.isSome
    select s
    order_by s.resident
  | .all => query% do
    let s ← from Store.InteractiveSessionRow
    select s
    order_by_desc s.created_at
    order_by_desc s.id

/-! The `IO` instance's operations, each a function of its own so that the code generic over the
class, specialised at `IO` in every module that calls it, calls them rather than carrying a copy
of each statement (`docs/effects.md` §6.10). -/

open Db.Query.DSL in
private def sessionRowsIO (q : SessionQuery) : IO (Array Store.InteractiveSessionRow) :=
  Store.run <| HasModel.fetch q.querySet

open Db.Query.DSL in
private def sessionPageIO (bound : String) (skip take : Nat) :
    IO (Array Store.InteractiveSessionRow × Nat) := do
  let matching : QuerySet Store.InteractiveSessionRow := query% do
    let s ← from Store.InteractiveSessionRow
    guard s.created_at ≥ bound
    select s
    order_by_desc s.created_at
    order_by_desc s.id
  let (rows, total) ← Store.run do
    let rows ← HasModel.fetch (matching.offset skip |>.limit take)
    let total ← HasModel.count matching
    pure (rows, total)
  return (rows, total.toNat)

private def saveSessionRowIO (row : Store.InteractiveSessionRow) : IO Unit :=
  Store.run <| HasModel.save row

private def saveEventRowIO (row : Store.InteractiveEventRow) : IO Unit :=
  Store.run <| HasModel.save row

open Db.Query.DSL in
private def eventRowsIO (id : String) (afterSeq : Int) (atMost : Nat) :
    IO (Array Store.InteractiveEventRow × Nat) := do
  let (rows, total) ← Store.run do
    let matching := query% do
      let e ← from Store.InteractiveEventRow
      guard e.session_id = id
      guard e.seq > afterSeq
      select e
      order_by e.seq
    let rows ← HasModel.fetch (matching.limit atMost)
    let total ← HasModel.count matching
    return (rows, total)
  return (rows, total.toNat)

private def saveSessionTokenRowIO (sessionId revocationId : String) : IO Unit := do
  let now ← TaskStore.currentIso8601
  Store.run <| HasModel.save
    ({ revocation_id := revocationId, session_id := sessionId, recorded_at := now } :
      Store.SessionTokenRow)

private def deleteSessionTokenRowIO (revocationId : String) : IO Unit := do
  let _ ← Store.run <| HasModel.delete (α := Store.SessionTokenRow)
    (.eq (.var Store.SessionTokenRowIndex.revocation_id .text) (.text revocationId))

open Db.Query.DSL in
private def sessionTokenRowsIO : IO (Array Store.SessionTokenRow) :=
  Store.run <| HasModel.fetch <| query% do
    let t ← from Store.SessionTokenRow
    select t

instance : MonadInteractiveStore IO where
  sessionRows := sessionRowsIO
  sessionPage := sessionPageIO
  saveSessionRow := saveSessionRowIO
  saveEventRow := saveEventRowIO
  eventRows := eventRowsIO
  saveSessionTokenRow := saveSessionTokenRowIO
  deleteSessionTokenRow := deleteSessionTokenRowIO
  sessionTokenRows := sessionTokenRowsIO

instance (priority := low) (m n) [MonadLift m n] [MonadInteractiveStore m] :
    MonadInteractiveStore n where
  sessionRows q := liftM (sessionRows q : m _)
  sessionPage b s t := liftM (sessionPage b s t : m _)
  saveSessionRow r := liftM (saveSessionRow r : m Unit)
  saveEventRow r := liftM (saveEventRow r : m Unit)
  eventRows i a k := liftM (eventRows i a k : m _)
  saveSessionTokenRow s r := liftM (saveSessionTokenRow s r : m Unit)
  deleteSessionTokenRow r := liftM (deleteSessionTokenRow r : m Unit)
  sessionTokenRows := liftM (sessionTokenRows : m _)

end Orchestra
