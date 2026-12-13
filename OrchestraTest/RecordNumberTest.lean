import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra
open Lean (Json)

/-!
# Record numbers: `orchestra#1234` for tasks and queue entries

The long ids stay the keys; what is added is a number per record, from one sequence the store
keeps for entries and tasks together (`Orchestra.RecordNumber`). Pinned here: what a reference
reads as, that the store hands numbers out in order and never changes one, that the migration
numbers the records already there in the order they were created, that every lookup a person
reaches answers to a number as well as to an id, and that what the CLI prints is the number.
-/

namespace OrchestraTest.RecordNumber

private def withTempData (act : IO α) : IO α := Orchestra.withTempData "record-number" act

private def entry (id : String) (createdAt : String := "2026-12-12T10:00:00Z") :
    Queue.QueueEntry :=
  { id, createdAt, repo := none, prompt := s!"work {id}" }

private def task (id : String) (createdAt : String := "2026-12-12T10:00:00Z") :
    TaskStore.TaskRecord :=
  { id, createdAt, repo := none, prompt := s!"run {id}" }

/-! ## Spelling -/

@[test]
def aReferenceReadsAsANumberOnlyWhenItSpellsOne : Test := do
  TestM.assertEqual (RecordNumber.parse? "orchestra#1234") (some 1234)
  TestM.assertEqual (RecordNumber.parse? "#1234") (some 1234)
  TestM.assertEqual (RecordNumber.parse? "1234") (some 1234)
  TestM.assertEqual (RecordNumber.parse? " 7 ") (some 7) (msg := "surrounding blanks")
  TestM.assertEqual (RecordNumber.parse? "orchestra#") none
  TestM.assertEqual (RecordNumber.parse? "orchestra#12a") none
  TestM.assertEqual (RecordNumber.parse? "4756257945906700000d") none (msg := "a long id")
  TestM.assertEqual (RecordNumber.parse? "47562579459067000000") none
    (msg := "a long id that happens to be all digits is still an id")
  TestM.assertEqual (RecordNumber.parse? "999999999999999999") (some 999999999999999999)
    (msg := "eighteen digits fit a bigint")
  TestM.assertEqual (RecordNumber.parse? "orchestra#9999999999999999999") none
    (msg := "nineteen do not always, so they are no number")
  TestM.assertEqual (RecordNumber.parse? "#99999999999999999999") none
  TestM.assertEqual (RecordNumber.parse? "9999999999999999999") none
  TestM.assertEqual (RecordNumber.format 1234) "orchestra#1234"
  TestM.assertEqual (RecordNumber.label "abc" (some 5)) "orchestra#5"
  TestM.assertEqual (RecordNumber.label "abc" none) "abc" (msg := "no number yet: the id")

/-! ## The store hands them out -/

@[test]
def entriesAndTasksShareOneSequenceAndKeepTheirNumbers : Test := do
  let (e1, t1, e2, e1Again, t1Again) ← withTempData do
    Queue.saveEntry (entry "q-1")
    TaskStore.saveTask (task "t-1")
    Queue.saveEntry (entry "q-2")
    -- Written again from the snapshot that has no number, as the daemon's workers write: the
    -- number on record stays.
    Queue.saveEntry { entry "q-1" with status := .running }
    TaskStore.saveTask { task "t-1" with status := .completed }
    -- And a snapshot carrying some other number does not move it either.
    Queue.saveEntry { entry "q-1" with status := .running, number := some 99 }
    pure ((← Queue.loadEntry "q-1").bind (·.number), (← TaskStore.loadTask "t-1").bind (·.number),
          (← Queue.loadEntry "q-2").bind (·.number),
          (← Queue.loadEntry "q-1").map (·.status == .running),
          (← TaskStore.loadTask "t-1").map (·.status == .completed))
  TestM.assertEqual (e1, t1, e2) (some 1, some 2, some 3)
    (msg := "one sequence, in the order of first writes")
  TestM.assertEqual (e1Again, t1Again) (some true, some true) (msg := "the later writes landed")

@[test]
def everyLookupAPersonReachesAnswersToTheNumber : Test := do
  let r ← withTempData do
    Queue.saveEntry (entry "q-1")
    TaskStore.saveTask (task "t-1")
    Queue.saveEntry { entry "q-1" with taskId := some "t-1", status := .running }
    Queue.saveEntry (entry "q-2")
    let ids (o : Option Queue.QueueEntry) := o.map (·.id)
    pure (ids (← Queue.resolveEntry "orchestra#1"), ids (← Queue.resolveEntry "#3"),
          ids (← Queue.resolveEntry "3"), ids (← Queue.resolveEntry "q-2"),
          ids (← Queue.resolveEntry "orchestra#2"),
          (← TaskStore.resolveTask "orchestra#2").map (·.id),
          (← TaskStore.resolveTask "t-1").map (·.label),
          ids (← Queue.findEntry "orchestra#2"), ids (← Queue.findEntry "1"),
          ids (← Queue.findEntry "orchestra#9"))
  let (e1, e3, e3plain, byId, notAnEntry, t, tLabel, viaTask, viaEntry, nothing) := r
  TestM.assertEqual e1 (some "q-1")
  TestM.assertEqual (e3, e3plain, byId) (some "q-2", some "q-2", some "q-2")
  TestM.assertEqual notAnEntry none (msg := "a task's number names no entry for resolveEntry")
  TestM.assertEqual t (some "t-1")
  TestM.assertEqual tLabel (some "orchestra#2")
  TestM.assertEqual viaTask (some "q-1")
    (msg := "findEntry, which answers to a task's id, answers to its number too")
  TestM.assertEqual viaEntry (some "q-1")
  TestM.assertEqual nothing none

/-- The records a deployment already has are numbered by the migration in the order they were
    made: by `created_at`, then id, entries and tasks interleaved. Run here on rows written as
    the build before it wrote them — no number — with the migration's own statements. -/
@[test]
def theMigrationNumbersExistingRecordsInCreationOrder : Test := do
  let numbers ← withTempData do
    let unnumbered (row : Store.QueueEntryRow) := { row with number := none }
    Store.run do
      HasModel.insert (unnumbered (entry "q-late" "2026-12-12T12:00:00Z").toRow)
      HasModel.insert (unnumbered (entry "q-early" "2026-12-12T09:00:00Z").toRow)
      HasModel.insert ({ (task "t-mid" "2026-12-12T10:00:00Z").toRow with number := none })
      HasModel.insert ({ (task "t-tie-b" "2026-12-12T11:00:00Z").toRow with number := none })
      HasModel.insert ({ (task "t-tie-a" "2026-12-12T11:00:00Z").toRow with number := none })
    for step in Store.Migrations.migration_0021_record_numbers.steps do
      if let .rawSql stmt := step then
        Store.run <| PostgreSQL.execIgnoring (stmt .postgres)
    -- What the store hands out next continues after them.
    Queue.saveEntry (entry "q-new" "2026-12-12T13:00:00Z")
    let e (id : String) := do return (← Queue.loadEntry id).bind (·.number)
    let t (id : String) := do return (← TaskStore.loadTask id).bind (·.number)
    pure [← e "q-early", ← t "t-mid", ← t "t-tie-a", ← t "t-tie-b", ← e "q-late", ← e "q-new"]
  TestM.assertEqual numbers [some 1, some 2, some 3, some 4, some 5, some 6]

/-- Two first writes of one record race: each reads the row before the other has written it, so
    each finds no number and allocates one. Both get the same one, and a write never replaces a
    number already on the row. The interleaving is spelled out step by step on the real store
    (`Store.recordNumberFor`, then `Store.saveKeepingNumber`), because two writes started at once
    meet in that window only by luck; `firstWritesRacingEachOtherKeepOneNumber` runs them at once
    as well. -/
@[test]
def twoFirstWritesOfOneRecordKeepOneNumber : Test := do
  let (a, b, kept, other) ← withTempData do
    let now := "2026-12-12T10:00:00Z"
    -- Both read the row before either wrote it: nothing recorded, nothing carried.
    let a ← Store.run <| Store.recordNumberFor "t-1" "task" now none none
    let b ← Store.run <| Store.recordNumberFor "t-1" "task" now none none
    Store.run <| Store.saveKeepingNumber { (task "t-1").toRow with number := a }
    -- A write bringing some other number, as a lost race that allocated before the index could:
    -- the number on the row stays.
    Store.run <| Store.saveKeepingNumber
      { { task "t-1" with status := .completed }.toRow with number := some 99 }
    let other ← Store.run <| Store.recordNumberFor "q-1" "queue_entry" now none none
    pure (a, b, (← TaskStore.loadTask "t-1").map (fun t => (t.number, t.status == .completed)),
          other)
  TestM.assertEqual (a, b) (some 1, some 1) (msg := "both allocations read back one number")
  TestM.assertEqual kept (some (some 1, true))
    (msg := "the row keeps it; the rest of the write lands")
  -- Not necessarily 2: the insert that found the row already there still drew from the
  -- sequence, which leaves a gap.
  TestM.assert (other.getD 0 > 1) s!"another record gets a later number: {other}"

/-- The same race with the writes really started at once: however they interleave, the record
    ends with one number, the one `record_number` holds for it. -/
@[test]
def firstWritesRacingEachOtherKeepOneNumber : Test := do
  let (numbers, ledger) ← withTempData do
    let writes ← (List.range 8).mapM fun k =>
      IO.asTask (TaskStore.saveTask { task "t-race" with prompt := s!"write {k}" })
    -- Every write waited for before any failure is thrown: one still running when the throw
    -- leaves `withTempData` would go on writing into the schema it drops.
    let results ← writes.mapM fun w => (IO.wait w : IO _)
    for r in results do
      if let .error e := r then throw e
    let ledger ← Store.run <| HasModel.fetch (QuerySet.all (α := Store.RecordNumberRow))
    pure ((← TaskStore.loadTask "t-race").bind (·.number), ledger.map fun r => (r.id : Int))
  -- Which number it is depends on the interleaving: an insert that lost the race still drew
  -- from the sequence.
  TestM.assertEqual ledger.size 1 (msg := s!"one number handed out: {ledger}")
  TestM.assertEqual (numbers.map Int.ofNat) ledger[0]?
    (msg := "and it is the one the record carries")

/-- `0022_record_number_unique` clears what races before it left: of a record's several rows it
    keeps the one its `task` or `queue_entry` row carries, else the smallest. -/
@[test]
def theUniqueMigrationKeepsTheNumberARecordCarries : Test := do
  let rows ← withTempData do
    Store.run <| PostgreSQL.execIgnoring "DROP INDEX idx_record_number_kind_record_id"
    let n (id kind : String) : Store.RecordNumberRow :=
      { id := 0, record_id := id, kind, allocated_at := "2026-12-12T10:00:00Z" }
    Store.run do
      for r in [n "t-1" "task", n "t-1" "task", n "q-1" "queue_entry", n "q-1" "queue_entry",
                n "t-2" "task"] do
        HasModel.insert r
      -- t-1 carries the second of its two (2); q-1 has no row at all, so keeps its smallest (3).
      HasModel.insert ({ (task "t-1").toRow with number := some 2 })
    for step in Store.Migrations.migration_0022_record_number_unique.steps do
      if let .rawSql stmt := step then
        Store.run <| PostgreSQL.execIgnoring (stmt .postgres)
    Store.run <| PostgreSQL.execIgnoring
      "CREATE UNIQUE INDEX idx_record_number_kind_record_id ON record_number (kind, record_id)"
    let rows ← Store.run <| HasModel.fetch (QuerySet.all (α := Store.RecordNumberRow))
    pure (rows.map (fun r => ((r.id : Int), r.record_id)) |>.qsort (·.1 < ·.1)).toList
  TestM.assertEqual rows [(2, "t-1"), (3, "q-1"), (5, "t-2")]

/-! ## Numbers over HTTP -/

private def pmTok : String := "pm-token-0123456789abcdef0123456789"
private def otherTok : String := "other-token-0123456789abcdef01234567"

private def clientFile (secret : String) : String :=
  "{\"token\": \"{{" ++ secret ++ "}}\", \"backend\": \"claude\", \"model\": \"sonnet\",
    \"queue_policy\": {\"repos\": [\"acme/widgets\"], \"models\": [\"sonnet\"], \"max_budget\": 3.0}}"

/-- The client a token belongs to, as `ApiClient.authenticate` finds it among the files `pm.json`
    and `other.json`, in the fake world: what the server is given to look its clients up with. -/
private def clientFor (token : String) : IO (Option ApiClient.ApiClient) :=
  let w : Fake.World := { clients := [("pm", clientFile "pm_token"), ("other", clientFile "other_token")]
                          secrets := [("pm_token", pmTok), ("other_token", otherTok)] }
  match Fake.run (ApiClient.authenticate token) w with
  | (.ok c, _)    => pure c
  | (.error e, _) => throw e

/-- `GET /api/v1/queue/orchestra%23N` against a running server: a client reads its own entry by
    number in every spelling; another client's entry by number, a number no record has and one
    past the range of the column are all a `404`, never a `500`. -/
@[test]
def aClientReachesItsOwnEntryByNumberOverHttpAndNoOneElses : Test := do
  let got : List (String × String) ← withTempData do
    Queue.saveEntry { entry "q-own" with apiClient := some "pm" }
    Queue.saveEntry { entry "q-other" with apiClient := some "other" }
    let ((port : UInt16), (stop : IO Unit)) ←
      Dashboard.serve { password := "operator-password-0123456789", port := 0, clientFor }
    -- The status, and the label the answer gives, if any.
    let get (path : String) : IO (String × String) := do
      let out ← IO.Process.output { cmd := "curl", args := #["-s", "-w", "\n%{http_code}",
        "-m", "5", "-H", s!"Authorization: Bearer {pmTok}", s!"http://127.0.0.1:{port}{path}"] }
      let lines := out.stdout.trimAscii.toString.splitOn "\n"
      let code := lines.getLast?.getD ""
      let body := "\n".intercalate lines.dropLast
      let label := match Json.parse body with
        | .ok j => (j.getObjValAs? String "label").toOption.getD ""
        | .error _ => ""
      pure (code, label)
    tryFinally (["/api/v1/queue/orchestra%231", "/api/v1/queue/%231", "/api/v1/queue/1",
        "/api/v1/queue/orchestra%232", "/api/v1/queue/orchestra%2377",
        "/api/v1/queue/orchestra%239999999999999999999", "/api/v1/queue/9999999999999999999",
        "/api/v1/queue/orchestra%2399999999999999999999/log"].mapM get) stop
  TestM.assertEqual got
    [("200", "orchestra#1"), ("200", "orchestra#1"), ("200", "orchestra#1"),
     ("404", ""), ("404", ""), ("404", ""), ("404", ""), ("404", "")]

/-- A number past what the column holds names nothing, wherever it is looked up. -/
@[test]
def aNumberPastTheColumnsRangeNamesNothing : Test := do
  let r ← withTempData do
    Queue.saveEntry (entry "q-1")
    TaskStore.saveTask (task "t-1")
    pure ((← Queue.resolveEntry "orchestra#9223372036854775808").map (·.id),
          (← Queue.findEntry "99999999999999999999").map (·.id),
          (← TaskStore.resolveTask "#10000000000000000000").map (·.id))
  TestM.assertEqual r (none, none, none)

/-! ## In the fake store -/

@[test]
def theFakeStoreNumbersAsTheRealOneDoes : Test := do
  let x : Fake.M _ := do
    Queue.saveEntry (entry "q-1")
    TaskStore.saveTask (task "t-1")
    Queue.saveEntry { entry "q-1" with status := .running }
    pure ((← Queue.loadEntry "q-1").bind (·.number), (← TaskStore.loadTask "t-1").bind (·.number),
          (← Queue.resolveEntry "orchestra#1").map (·.id))
  match Fake.run x {} with
  | (.ok r, w) =>
    TestM.assertEqual r (some 1, some 2, some "q-1")
    TestM.assertEqual w.recordNumberRows.toList [("queue_entry", "q-1", 1), ("task", "t-1", 2)]
      (msg := "one row per record in the fake's record_number")
  | (.error e, _) => TestM.fail s!"the fake run threw: {e}"

/-! ## What people see -/

@[test]
def theCliShowsTheNumber : Test := do
  let e := (Dashboard.queueEntryJson { entry "4756257945906700000d" with
      number := some 12, taskId := some "4756360618162202003f", status := .running
      prompt := "fix the flaky test" })
    |>.setObjVal! "taskLabel" (.str "orchestra#13")
  let line := Client.entryListLine e
  TestM.assert (line.startsWith "orchestra#12  running") s!"the entry by its number: {line}"
  TestM.assert ((line.splitOn "task orchestra#13").length > 1) s!"and its run by its own: {line}"
  TestM.assert ((line.splitOn "4756").length == 1) s!"no long id in the list: {line}"
  -- From a server that sends no label, the id.
  TestM.assertEqual (Client.label (Json.mkObj [("id", .str "q-1")])) "q-1"

end OrchestraTest.RecordNumber
