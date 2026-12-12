import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra
open Orchestra.TaskStore

/-!
# Task records and run states, end to end, in a fake world

`TaskStoreTest`, `StaleTaskTest` and `RunStateTest` cover these stores against PostgreSQL, and so
need a database for every case. The logic above the rows — which records the startup repair
touches, how far back a session is looked for along a chain of restart resumes, what a row this
build cannot read does to a listing — runs here in `Fake.M` (`OrchestraTest.Fake`), where each
table is an array.
-/

namespace OrchestraTest.TaskEffects

/-- 2026-07-24T00:00:00Z. -/
private def t0 : Int := 1784851200

private def record (id : String) (createdAt : String := "2026-07-23T10:00:00Z")
    (status : TaskStatus := .running) (prompt : String := s!"work {id}")
    (sessionId continuesFrom series : Option String := none) : TaskRecord :=
  { id, createdAt, repo := none, prompt, status, sessionId, continuesFrom, series }

private def runFake (x : Fake.M α) (w : Fake.World := { epoch := t0 }) :
    TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

private def worldWith (records : List TaskRecord) : Fake.World :=
  match Fake.run (records.forM (saveTask ·)) { epoch := t0 } with
  | (_, w) => w

private def statusOf (w : Fake.World) (id : String) : Option String :=
  match Fake.run (loadTask id) w with
  | (.ok r, _) => r.map (Store.enumColumn ·.status)
  | _ => none

/-! ## The startup repair -/

@[test]
def markTaskUnfinished_touchesOnlyARunningRecord : Test := do
  let w := worldWith [record "t-run", record "t-done" (status := .completed)]
  let (r, w) ← runFake (do
    pure (← Queue.markTaskUnfinished "t-run", ← Queue.markTaskUnfinished "t-done",
          ← Queue.markTaskUnfinished "t-missing")) w
  TestM.assertEqual r (some (true, false, false))
  TestM.assertEqual (statusOf w "t-run") (some "unfinished")
  TestM.assertEqual (statusOf w "t-done") (some "completed")
    (msg := "a verdict already written is not overwritten")

@[test]
def reconcileStaleTaskRecords_repairsWhatNoRunningEntryExplains : Test := do
  let entry (id : String) (status : Queue.QueueStatus) (taskId : String) : Queue.QueueEntry :=
    { id, createdAt := "2026-07-23T10:00:00Z", repo := none, prompt := "p", status
      taskId := some taskId }
  let w := worldWith [record "t-1", record "t-2", record "t-3", record "t-4" (status := .failed),
                      record "t-orphan"]
  let (n, w) ← runFake (do
    for e in [entry "q-1" .unfinished "t-1", entry "q-2" .running "t-2",
              entry "q-3" .cancelled "t-3", entry "q-4" .done "t-4"] do
      Queue.saveEntry e
    Queue.reconcileStaleTaskRecords) w
  TestM.assertEqual n (some 2)
  TestM.assertEqual ([ "t-1", "t-2", "t-3", "t-4", "t-orphan"].map (statusOf w))
    [some "unfinished", some "running", some "unfinished", some "failed", some "running"]
    (msg := "a running entry's record, a landed record and a record no entry owns are left")

/-! ## Following a chain of runs -/

@[test]
def sessionOwner_walksBackThroughRestartResumesOnly : Test := do
  let resume (id from_ : String) (sessionId : Option String := none) :=
    record id (prompt := Queue.restartResumePrompt) (continuesFrom := some from_) (sessionId := sessionId)
  let w := worldWith [
    record "t-1" (sessionId := some "s-1"),
    resume "t-2" "t-1",
    resume "t-3" "t-2",
    record "t-4" (continuesFrom := some "t-3"),
    resume "t-5" "t-4" ]
  let (owner, _) ← runFake (Queue.sessionOwner "t-3") w
  TestM.assertEqual owner (some (some ("t-1", "s-1"))) (msg := "back to the owner")
  let (session, _) ← runFake (Queue.sessionFor "t-2") w
  TestM.assertEqual session (some (some "s-1"))
  let (handQueued, _) ← runFake (Queue.sessionOwner "t-5") w
  TestM.assertEqual handQueued (some none) (msg := "not past a hand-queued run")
  let (limited, _) ← runFake (Queue.sessionOwner "t-3" (limit := 2)) w
  TestM.assertEqual limited (some none) (msg := "not past the limit")

@[test]
def chainPrompts_stopsAtALoopAMissingRecordAndTheLimit : Test := do
  let w := worldWith [
    record "t-a" (prompt := "a") (continuesFrom := some "t-b"),
    record "t-b" (prompt := "b") (continuesFrom := some "t-a"),
    record "t-c" (prompt := "c") (continuesFrom := some "t-gone") ]
  let (r, _) ← runFake (do
    pure (← Queue.chainPrompts "t-a", ← Queue.chainPrompts "t-c", ← Queue.chainPrompts "t-a" 1)) w
  TestM.assertEqual r (some (["a", "b"], ["c"], ["a"]))

/-! ## Listings -/

@[test]
def loadAllTasks_leavesAnUnreadableRowOutAndSaysSo : Test := do
  let w := worldWith [record "t-old" (createdAt := "2026-07-01T00:00:00Z"),
                      record "t-new" (createdAt := "2026-07-20T00:00:00Z")]
  let bad := { (record "t-bad").toRow with status := "exploded" }
  let w := { w with tasks := w.tasks.push bad }
  let (all, w') ← runFake loadAllTasks w
  TestM.assertEqual ((all.getD #[]).map (·.id)).toList ["t-new", "t-old"]
    (msg := "newest first, the unreadable row left out")
  TestM.assertEqual w'.log.size 1
  let (n, _) ← runFake count w
  TestM.assertEqual n (some 3) (msg := "the count is of rows")

@[test]
def page_windowsTheMatchingRecordsAndCountsThemAll : Test := do
  let w := worldWith ((List.range 5).map fun i =>
    record s!"t-{i}" (createdAt := s!"2026-07-2{i}T00:00:00Z"))
  let since := Time.parseIso8601 "2026-07-21T00:00:00Z"
  let (p, _) ← runFake (page since 1 2) w
  TestM.assertEqual ((p.map (·.1.map (·.id))).getD #[]).toList ["t-3", "t-2"]
  TestM.assertEqual (p.map (·.2)) (some 4)

@[test]
def series_pointerAndMembers : Test := do
  let w := worldWith [record "t-1" (series := some "nightly") (createdAt := "2026-07-01T00:00:00Z"),
                      record "t-2" (series := some "nightly") (createdAt := "2026-07-02T00:00:00Z"),
                      record "t-3" (series := some "other")]
  let (_, w) ← runFake (do
    updateSeriesPointer "nightly" "t-1"
    updateSeriesPointer "nightly" "t-2"
    updateSeriesPointer "b-series" "t-3") w
  let (latest, _) ← runFake (latestInSeries "nightly") w
  TestM.assertEqual latest (some (some "t-2")) (msg := "the pointer is replaced")
  let (none_, _) ← runFake (latestInSeries "none") w
  TestM.assertEqual none_ (some none)
  let (members, _) ← runFake (tasksInSeries "nightly") w
  TestM.assertEqual ((members.getD #[]).map (·.id)) #["t-2", "t-1"]
  let (all, _) ← runFake allSeries w
  TestM.assertEqual all (some #[("b-series", "t-3"), ("nightly", "t-2")]) (msg := "by name")

/-! ## Run state -/

private def runState : RunState.RunState :=
  { phase := .attempt, attempt := 2, backend := "kubernetes", session := Lean.Json.mkObj []
    repoPath := "/data/repos/x", mcpPort := 4100, mcpToken := some "tok" }

@[test]
def runState_roundTripsAndAnUnreadableRowIsAnError : Test := do
  let (r, w) ← runFake (do
    RunState.save "t-1" runState
    Fake.advance 30
    RunState.save "t-1" { runState with attempt := 3 }
    RunState.save "t-2" { runState with phase := .closing }
    pure (← RunState.load "t-1", ← RunState.load "t-none"))
  TestM.assert (match r with
    | some (some (.ok s), _) => s == { runState with attempt := 3 }
    | _ => false) "read back as written"
  TestM.assert (r.map (·.2.isNone) == some true) "nothing recorded is none"
  TestM.assertEqual (w.runStates.map (·.updated_at)).toList
    [Time.secsToIso8601 (t0 + 30), Time.secsToIso8601 (t0 + 30)]
    (msg := "stamped with the time of the write, one row per task")
  let w := { w with runStates := w.runStates.map fun r =>
    if r.task_id == "t-2" then { r with state := "{" } else r }
  let (r, w) ← runFake (do
    let bad ← RunState.load "t-2"
    RunState.delete "t-1"
    pure (bad.map (·.isOk), ← RunState.allTaskIds)) w
  TestM.assertEqual r (some (some false, #["t-2"]))
  TestM.assertEqual w.runStates.size 1

end OrchestraTest.TaskEffects
