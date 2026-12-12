import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra
open Orchestra.Listener

/-!
# A listener's tick, end to end, in a fake world

`ListenerRateLimitTest` covers the pure rules a tick applies — `rateLimitHit?`,
`pruneDispatches`, `nextProcessedIds` — over literal arrays, and `ConfigApiTest` the state's round
trip through PostgreSQL. The tick that applies the rules lived inline in the daemon's poll fiber,
so whether an event is dispatched once across restarts, whether a full window holds the rest of a
tick and offers it again later, and what a tick that dies part-way leaves behind could only be
seen by running a daemon. Here `runTick` runs in `Fake.M` (`OrchestraTest.Fake`), with a poll and
a dispatch the test writes, against a listener state that is a row in an array and a clock that
is a number.
-/

namespace OrchestraTest.ListenerEffects

/-- 2026-07-24T00:00:00Z. -/
private def t0 : Int := 1784851200

private def name : String := "watch"

private def cfg (limits : List RateLimit := [])
    (source : SourceConfig := .githubIssues [] [] "" []) : ListenerConfig :=
  { source, action := { promptTemplate := "" }, rateLimits := limits }

/-- A source showing `ids`, filtered by what the state has processed, as every source filters
    them. Each poll is logged, so a test can see whether one happened. -/
private def pollOf (ids : List String) (state : ListenerState) :
    Fake.M (Array (String × List (String × String)) × Option (Array String)) := do
  logLine "polled"
  return ((ids.filter (!state.processedIds.contains ·)).toArray.map fun i => (i, []), none)

/-- A dispatch that logs the event and counts it against `limits`. -/
private def dispatchAll (limits : List RateLimit) (eventId : String) (_ : List (String × String)) :
    StateT TickState Fake.M Unit := do
  logLine s!"dispatched {eventId}"
  noteDispatch name limits

private def say (line : String) : Fake.M Unit := logLine s!"say:{line}"

private def tick (ids : List String) (limits : List RateLimit := [])
    (source : SourceConfig := .githubIssues [] [] "" []) : Fake.M Unit :=
  runTick name (cfg limits source) say (pollOf ids) (dispatchAll limits)

private def runFake (x : Fake.M α) (w : Fake.World := { epoch := t0 }) :
    TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

private def stateIn (w : Fake.World) : ListenerState :=
  match Fake.run (loadListenerState name) w with
  | (.ok s, _) => s
  | _ => { lastChecked := "?", processedIds := #[] }

private def dispatched (w : Fake.World) : List String :=
  (w.log.filterMap fun l => if l.startsWith "dispatched " then some (l.drop 11).toString else none).toList

private def polls (w : Fake.World) : Nat := (w.log.filter (· == "polled")).size

private def says (w : Fake.World) : Nat := (w.log.filter (·.startsWith "say:")).size

/-! ## Deduplication -/

@[test]
def runTick_dispatchesEachEventOnceAcrossRestarts : Test := do
  let (_, w) ← runFake (tick ["a", "b"])
  TestM.assertEqual (dispatched w) ["a", "b"]
  TestM.assertEqual (stateIn w).processedIds #["a", "b"]
  TestM.assertEqual (stateIn w).lastChecked (Usage.secsToIso8601 t0)
    (msg := "lastChecked is the time of the tick")
  -- A new daemon is a new run against the same rows: nothing in memory carries over.
  let (_, w2) ← runFake (do Fake.advance 60; tick ["a", "b", "c"]) { w with log := #[] }
  TestM.assertEqual (dispatched w2) ["c"] (msg := "what was dispatched before is not again")
  TestM.assertEqual (stateIn w2).processedIds #["a", "b", "c"]
  TestM.assertEqual (stateIn w2).dispatches #[]
    (msg := "a listener with no rate limits keeps no stamps")

@[test]
def runTick_aDisabledListenerIsNotPolled : Test := do
  let w : Fake.World := { epoch := t0 }
  let (_, w) ← runFake (saveListenerState name { lastChecked := "", processedIds := #[], enabled := false }) w
  let (_, w) ← runFake (tick ["a"]) w
  TestM.assertEqual (polls w) 0
  TestM.assertEqual (dispatched w) []

/-! ## Rate limits -/

private def twoAnHour : List RateLimit := [{ max := 2, windowSeconds := 3600 }]

@[test]
def runTick_aFullWindowHoldsTheRestUntilItMoves : Test := do
  let (_, w) ← runFake (tick ["a", "b", "c", "d"] twoAnHour)
  TestM.assertEqual (dispatched w) ["a", "b"]
  TestM.assertEqual (stateIn w).processedIds #["a", "b"]
    (msg := "the held events are not marked processed")
  TestM.assertEqual (stateIn w).dispatches.size 2
  TestM.assertEqual (says w) 1 (msg := "the hold is said once, not once per event")
  -- Ten minutes on the window is still full: the tick skips the poll altogether.
  let (_, w) ← runFake (do Fake.advance 600; tick ["a", "b", "c", "d"] twoAnHour)
    { w with log := #[] }
  TestM.assertEqual (polls w) 0 (msg := "a full window does not poll")
  TestM.assertEqual (dispatched w) []
  TestM.assert (w.log.any (·.startsWith "say:  Listener 'watch': at its rate limit"))
  -- Once the window has moved, the held events come back.
  let (_, w) ← runFake (do Fake.advance 3001; tick ["a", "b", "c", "d"] twoAnHour)
    { w with log := #[] }
  TestM.assertEqual (dispatched w) ["c", "d"]
  TestM.assertEqual (stateIn w).processedIds #["a", "b", "c", "d"]
  TestM.assertEqual (stateIn w).dispatches.size 2
    (msg := "stamps that left every window are pruned")

@[test]
def runTick_aTimePagedSourceKeepsItsCursorWhenItHolds : Test := do
  let comments : SourceConfig := .githubComments [] [] "go" []
  let oneAnHour : List RateLimit := [{ max := 1, windowSeconds := 3600 }]
  let start := { lastChecked := "2026-07-23T00:00:00Z", processedIds := #[] : ListenerState }
  let w : Fake.World := { epoch := t0 }
  let (_, held) ← runFake (do saveListenerState name start; tick ["a", "b"] oneAnHour comments) w
  TestM.assertEqual (stateIn held).lastChecked start.lastChecked
    (msg := "a cursor past a held event would lose it")
  let (_, clear) ← runFake (do saveListenerState name start; tick ["a"] oneAnHour comments) w
  TestM.assertEqual (stateIn clear).lastChecked (Usage.secsToIso8601 t0)
  -- A source that re-derives its events moves on regardless.
  let (_, issues) ← runFake (do saveListenerState name start; tick ["a", "b"] oneAnHour) w
  TestM.assertEqual (stateIn issues).lastChecked (Usage.secsToIso8601 t0)

@[test]
def runTick_aTickThatDiesKeepsWhatItSpent : Test := do
  let limits : List RateLimit := [{ max := 5, windowSeconds := 3600 }]
  let failing (eventId : String) (vars : List (String × String)) : StateT TickState Fake.M Unit := do
    if eventId == "b" then throwThe IO.Error (IO.userError "queue write failed")
    dispatchAll limits eventId vars
  let (r, w) := Fake.run (runTick name (cfg limits) say (pollOf ["a", "b", "c"]) failing)
    { epoch := t0 }
  TestM.assert (match r with | .error _ => true | .ok _ => false) "the tick throws"
  TestM.assertEqual (dispatched w) ["a"]
  TestM.assertEqual (stateIn w).dispatches #[Usage.secsToIso8601 t0]
    (msg := "the dispatch before the failure is counted")
  TestM.assertEqual (stateIn w).processedIds #[]
    (msg := "nothing is marked processed, so the next tick offers it all again")
  TestM.assertEqual (stateIn w).lastChecked ""

@[test]
def runTick_aDisableDuringTheTickIsNotOverwritten : Test := do
  let disabling (eventId : String) (vars : List (String × String)) : StateT TickState Fake.M Unit := do
    dispatchAll [] eventId vars
    let _ ← modifyListenerState name fun s => { s with enabled := false }
  let (_, w) ← runFake (runTick name (cfg) say (pollOf ["a"]) disabling)
  TestM.assertEqual (stateIn w).enabled false
  TestM.assertEqual (stateIn w).processedIds #["a"]
  let (_, w) ← runFake (tick ["b"]) { w with log := #[] }
  TestM.assertEqual (polls w) 0

/-! ## The state row -/

@[test]
def listenerState_anUnreadableRowIsBlankAndSaid : Test := do
  let bad : Store.ListenerStateRow :=
    { name, last_checked := "x", enabled := false, processed_ids := "not json", dispatches := "[]"
      checkpoint := none, error := none, revocations := none }
  let w : Fake.World := { epoch := t0, listenerStates := #[bad] }
  let (s, w') ← runFake (loadListenerState name) w
  TestM.assertEqual (s.map (·.enabled)) (some true) (msg := "read as a blank state")
  TestM.assertEqual w'.log.size 1
  TestM.assert (w'.log.all (·.startsWith "[orchestra] listener 'watch': state row unreadable"))
  let (s, w') ← runFake (modifyListenerState name fun s => { s with processedIds := #["z"] }) w
  TestM.assertEqual (s.map (·.processedIds)) (some #["z"])
  TestM.assertEqual (stateIn w').processedIds #["z"] (msg := "the change applies to a blank state")
  TestM.assertEqual w'.log.size 1

@[test]
def listenerState_aNameNoConfigFileCouldHaveIsRefused : Test := do
  let (r, w) := Fake.run (saveListenerState "../escape" { lastChecked := "", processedIds := #[] })
    { epoch := t0 }
  TestM.assert (match r with | .error _ => true | .ok _ => false) "refused"
  TestM.assertEqual w.listenerStates.size 0

end OrchestraTest.ListenerEffects
