import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra
open Orchestra.Queue

/-!
# The queue store, end to end, in a fake world

`ParallelQueueTest`, `RebootOrderingTest` and the rest cover the queue's pure decisions — the
claim order, the slot choice, the put-back delay — over literal arrays. `QueryTest`,
`QueueInspectTest` and `ReattachTest` cover the store, against PostgreSQL. What sat between them was
reachable only through PostgreSQL: whether an entry put back survives a round trip through its
row with its hold intact, which status changes `saveEntry` records and as whom, what the cancel
cascade reaches, what the startup sweep writes and in which order. Here those run in `Fake.M`
(`OrchestraTest.Fake`), where the queue is an array of rows, the clock is a number, and a write
of the interrupted list can be made to fail.
-/

namespace OrchestraTest.QueueEffects

/-- 2026-07-24T00:00:00Z. -/
private def t0 : Int := 1784851200

private def entry (id : String) (createdAt : String := "2026-07-23T10:00:00Z")
    (status : QueueStatus := .pending) (continuesFrom taskId : Option String := none) :
    QueueEntry :=
  { id, createdAt, repo := some { upstream := { owner := "up", name := "r" }
                                  fork := { owner := "fk", name := "r" } }
    prompt := s!"work {id}", status, continuesFrom, taskId }

/-- Run `x` in `w`, failing the test if it threw. -/
private def runFake (x : Fake.M α) (w : Fake.World := { epoch := t0 }) :
    TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

/-- A world at `t0` holding `entries`, written as the queue writes them. -/
private def worldWith (entries : List QueueEntry) : Fake.World :=
  let w : Fake.World := { epoch := t0 }
  match Fake.run (entries.forM (saveEntry ·)) w with
  | (_, w') => { w' with queueEvents := #[] }

/-- The status entry `id` has in `w`, read back through its row, as its column spells it. -/
private def statusIn (w : Fake.World) (id : String) : Option String :=
  match Fake.run (loadEntry id) w with
  | (.ok e, _) => e.map (Store.enumColumn ·.status)
  | _ => none

/-! ## Recording who changed what -/

@[test]
def saveEntry_recordsTheFirstWriteAndEachChangeOfStatusOnly : Test := do
  let e := entry "q-1"
  let (_, w) ← runFake do
    saveEntry e
    Fake.advance 60
    saveEntry { e with slot := some 1 }
    saveEntry { e with status := .running } { actor := "daemon", reason := some "claimed" }
    Fake.advance 60
    saveEntry { e with status := .done }
  let (hist, _) ← runFake (entryHistory "q-1") w
  let hist := hist.getD #[]
  TestM.assertEqual (hist.map (·.status)).toList ["pending", "running", "done"]
    (msg := "a write that keeps the status records nothing")
  TestM.assertEqual (hist.map (·.actor)).toList [some "operator", some "daemon", none]
    (msg := "the first write is the submitter's, a change is its writer's, or nobody's")
  TestM.assertEqual (hist[0]?.bind (·.reason)) (some "queued")
  TestM.assertEqual (hist.map (·.changedAt)).toList
    [Time.secsToIso8601 t0, Time.secsToIso8601 (t0 + 60), Time.secsToIso8601 (t0 + 120)]
    (msg := "each change is stamped with the time of its write")

/-! ## Putting back and claiming -/

@[test]
def putBack_theHoldSurvivesTheRowAndLiftsOnTime : Test := do
  -- Put back three times in a row while its node is away: held 5, then 10, then 20 minutes.
  let (_, w) ← runFake do
    saveEntry { entry "q-away" with status := .running }
    for _ in [0:3] do
      let some cur ← loadEntry "q-away" | throw (IO.userError "entry gone")
      saveEntry (cur.putBackFor (away := true) (← epochSecs))
        { actor := "daemon", reason := some "put back" }
  let (e, _) ← runFake (loadEntry "q-away") w
  let e := e.join
  TestM.assertEqual (e.bind (·.notBefore)) (some (t0 + 20 * 60))
    (msg := "the third put-back in a row holds it for 20 minutes, as read back from its row")
  TestM.assertEqual (e.map (·.putBacks)) (some 3)
  let older := entry "q-old" (createdAt := "2026-07-23T09:00:00Z")
  let w := { w with queueEntries := w.queueEntries.push older.toRow }
  let candidatesAt (secs : Int) : TestM (List String) := do
    let (r, _) ← runFake (do
      let pending ← pendingEntries
      return (pendingCandidates pending {} 4 (some secs)).map (·.id)) w
    return (r.getD #[]).toList
  TestM.assertEqual (← candidatesAt (t0 + 19 * 60)) ["q-old"]
    (msg := "held: only the other entry may be claimed")
  TestM.assertEqual (← candidatesAt (t0 + 20 * 60)) ["q-old", "q-away"]
    (msg := "once the hold is over it is claimable again, in its turn by age")
  -- Put back for a busy node instead: the count and the hold are cleared.
  let (_, w) ← runFake (do
    let some cur ← loadEntry "q-away" | throw (IO.userError "entry gone")
    saveEntry (cur.putBackFor (away := false) (← epochSecs))) w
  let (e, _) ← runFake (loadEntry "q-away") w
  let e := e.join
  TestM.assertEqual (e.map fun e => (e.putBacks, e.notBefore)) (some (0, none))

@[test]
def pendingEntries_areInClaimOrderWhateverTheStoreAnswers : Test := do
  -- Ids minted after a reboot are smaller than ones minted before it; `created_at` decides.
  let w := worldWith [
    entry "0009" (createdAt := "2026-07-23T08:00:00Z"),
    entry "0001" (createdAt := "2026-07-23T11:00:00Z"),
    { entry "0005" (createdAt := "2026-07-23T12:00:00Z") with priority := 50 },
    entry "0003" (createdAt := "2026-07-23T07:00:00Z") (status := .running)]
  let (r, _) ← runFake pendingEntries w
  TestM.assertEqual ((r.getD #[]).map (·.id)).toList ["0005", "0009", "0001"]
    (msg := "priority first, then oldest by created_at; running entries are not pending")

/-! ## The cancel cascade -/

@[test]
def cancelDependents_followsTheChainAndLeavesWhatAlreadyStarted : Test := do
  let w := worldWith [
    entry "a" (status := .unfinished) (taskId := some "t-a"),
    -- b ran once (it has a task) and is pending again; c continues b's run.
    entry "b" (continuesFrom := some "t-a") (taskId := some "t-b"),
    entry "c" (continuesFrom := some "t-b"),
    entry "d" (status := .running) (continuesFrom := some "t-a"),
    entry "e" (continuesFrom := some "t-other")]
  let (_, w) ← runFake (cancelDependents "t-a") w
  TestM.assertEqual (["a", "b", "c", "d", "e"].map (statusIn w))
    [some "unfinished", some "cancelled", some "cancelled", some "running", some "pending"]
  TestM.assertEqual (w.queueEvents.map (·.entry_id)).toList ["b", "c"]
    (msg := "one recorded change per cancelled entry")
  TestM.assert (w.queueEvents.all (·.actor == some "daemon")) "cancelled by the daemon"
  TestM.assert ((w.queueEvents[1]?.bind (·.reason)).any (·.contains "(t-b)"))
    "with the run it can no longer continue"

/-! ## The startup sweep -/

@[test]
def markStale_recordsTheInterruptedBeforeSweepingAndKeepsWhatIsAdopted : Test := do
  let w := { worldWith [
    entry "q-1" (status := .running) (taskId := some "t-1"),
    entry "q-2" (status := .running) (taskId := some "t-2") (createdAt := "2026-07-23T11:00:00Z"),
    entry "q-3" (status := .done)] with interrupted := some #["q-0"] }
  let (swept, w) ← runFake (markStaleRunningAsUnfinished (keep := #["q-1"])) w
  TestM.assertEqual ((swept.getD #[]).map (·.id)).toList ["q-2"]
  TestM.assertEqual w.interrupted (some #["q-0", "q-2"])
    (msg := "added to the list an earlier start left, not replacing it")
  TestM.assertEqual (["q-1", "q-2", "q-3"].map (statusIn w))
    [some "running", some "unfinished", some "done"]
  TestM.assertEqual (w.queueEvents.map (·.reason)).toList
    [some "interrupted: the daemon running it stopped"]

@[test]
def markStale_sweepsEvenWhenTheListCannotBeWritten : Test := do
  let w := { worldWith [entry "q-1" (status := .running)] with failInterruptedWrites := some "ENOSPC" }
  let (swept, w) ← runFake (markStaleRunningAsUnfinished) w
  TestM.assertEqual ((swept.getD #[]).map (·.id)).toList ["q-1"]
    (msg := "the sweep and the start go on")
  TestM.assertEqual (statusIn w "q-1") (some "unfinished")
  TestM.assert (w.log.any fun l => l.contains "will not be resumed" && l.contains "ENOSPC")
    "and the operator is told why these runs will not be resumed"
  TestM.assertEqual w.interrupted none

@[test]
def concerts_staleStepsAndRunsAreCancelledOnStartup : Test := do
  let w := worldWith [
    { entry "s-1" (status := .unfinished) with concertId := some "c-1", concertStepKey := some "k" },
    entry "s-2" (status := .unfinished),
    { entry "s-3" (status := .done) with concertId := some "c-1", concertStepKey := some "j" }]
  let runs : List ConcertRun := [
    { id := "c-1", startedAt := "2026-07-23T10:00:00Z", status := .running },
    { id := "c-2", startedAt := "2026-07-23T09:00:00Z", status := .done }]
  let (_, w) ← runFake (do
    runs.forM saveConcertRun
    cancelStaleConcertEntries
    cancelStaleRunningConcerts) w
  TestM.assertEqual (["s-1", "s-2", "s-3"].map (statusIn w))
    [some "cancelled", some "unfinished", some "done"]
    (msg := "only an unfinished concert step: a plain unfinished entry may still be resumed")
  let (all, _) ← runFake loadAllConcertRuns w
  TestM.assertEqual ((all.getD #[]).map fun r => (r.id, Store.enumColumn r.status)).toList
    [("c-1", "cancelled"), ("c-2", "done")]

/-! ## Reading -/

@[test]
def reads_anUnreadableRowIsReportedAndLeftOut : Test := do
  let w := worldWith [entry "good", entry "bad"]
  let w := { w with queueEntries := w.queueEntries.map fun r =>
    if r.id == "bad" then { r with status := "half-done" } else r }
  let (all, w) ← runFake loadAllEntries w
  TestM.assertEqual ((all.getD #[]).map (·.id)).toList ["good"]
  TestM.assert (w.log.any (·.startsWith "[orchestra] skipping queue entry 'bad'"))
    "the skipped row is named in the log"

@[test]
def reads_findEntryCountsAndPages : Test := do
  let w := worldWith [
    entry "q-1" (createdAt := "2026-07-23T08:00:00Z") (status := .done) (taskId := some "q-2"),
    entry "q-2" (createdAt := "2026-07-23T09:00:00Z"),
    { entry "q-3" (createdAt := "2026-07-23T10:00:00Z") (status := .running) with
        authSource := some "a", resolvedAuthSource := some "b" },
    { entry "q-4" (createdAt := "2026-07-23T11:00:00Z") (status := .running) with
        authSource := some "a" }]
  let (r, _) ← runFake (do
    let byOwnId ← findEntry "q-2"
    let counts ← countByStatus
    let (page, total) ← entriesPage (some (t0 - 15 * 3600)) 1 1
    let perSource ← runningPerAuthSource
    let carried ← carriedForContinuation "t-none"
    return (byOwnId.map (·.id), counts .running, counts .done, page.map (·.id), total,
            perSource "a", perSource "b", carried.authSource)) w
  match r with
  | none => pure ()
  | some (own, running, done, page, total, onA, onB, carried) =>
    TestM.assertEqual own (some "q-2") (msg := "an entry's own id wins over another's task id")
    TestM.assertEqual (running, done) (2, 1)
    TestM.assertEqual (page.toList, total) (["q-3"], 3)
      (msg := "the window is taken after the since filter, and the total counted before it")
    TestM.assertEqual (onA, onB) (1, 1)
      (msg := "a running entry counts on the source it was resolved to, else the one it asked for")
    TestM.assertEqual carried none

/-! ## Generic code in other stacks

The queue functions run in any monad over `IO` or `Fake.M`, through the lift instances. -/

example : ExceptT String IO (Array QueueEntry) := pendingEntries

example : ReaderT AppConfig Fake.M (Array QueueEntry) :=
  markStaleRunningAsUnfinished (keep := #[])

end OrchestraTest.QueueEffects
