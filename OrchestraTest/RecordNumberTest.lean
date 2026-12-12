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
  | (.ok r, _) => TestM.assertEqual r (some 1, some 2, some "q-1")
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
