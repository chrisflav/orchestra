import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra
open Orchestra.Queue
open Orchestra.Daemon

/-!
# The daemon's decisions, in a fake world

What the queue daemon decides about one entry between its claim and the write that records how
its run ended (`Orchestra.Daemon.Decisions`), and which interrupted entries a start resumes
(`Queue.resumeInterrupted`), run here in `Fake.M` against the fake queue, task and usage stores,
configuration files and clock. `ParallelQueueTest` and `RebootOrderingTest` cover the pure claim
over literal arrays; before, the layer around it — the source an entry resolves to, what a claim
writes, a put-back, a cancel note, a restart resume — ran only inside `Daemon.run`.

The daemon's skeleton is played by the test: it reads no slot table and holds no lock, and a
"run" is what the test does between the claim and its outcome — a usage limit reported, a node
that is away.
-/

namespace OrchestraTest.DaemonEffects

/-- 2026-07-24T00:00:00Z. -/
private def t0 : Int := 1784851200

/-- One backend, `claude`, with an OAuth source per label, tried in order. -/
private def cfgWith (labels : List String) : AppConfig :=
  { appId := 1, privateKeyPath := ""
    agentAuthConfigs := #[{
      name := "claude"
      defaultAuthSources := labels
      authSources := labels.toArray.map fun l =>
        { label := l, kind := .oauthToken s!"tok-{l}" } }] }

private def appConfig : AppConfig := cfgWith ["a", "b"]

private def entry (id : String) (createdAt : String := "2026-07-23T10:00:00Z")
    (authSource continuesFrom configPath : Option String := none) : QueueEntry :=
  { id, createdAt, repo := none, prompt := s!"work {id}", authSource, continuesFrom, configPath }

/-- Room for four tasks, nothing running. -/
private def ctx : ClaimContext :=
  { occupiedSlots := {}, total := 0, exclusiveActive := false, parallelLimit := 4
    perRepoLimit := 2, parallelSafe := fun _ => true }

private abbrev ClaimM := StateT ClaimState Fake.M

/-- One claim as the daemon makes it, with `appConfig`: decided, then written `running`. Said lines
    go into the log as `said:<line>`. -/
private def claim (cfg : AppConfig := appConfig) : ClaimM (Option Claim) := do
  let some c ← decideClaim cfg ctx (fun _ _ => pure none) (fun l => logLine s!"said:{l}")
    | return none
  recordClaim c
  return some c

private def runFake (x : Fake.M α) (w : Fake.World) : TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

/-- A world at `t0` holding `entries`. -/
private def worldWith (entries : List QueueEntry) : Fake.World :=
  let w : Fake.World := { epoch := t0 }
  match Fake.run (entries.forM (saveEntry ·)) w with
  | (_, w') => { w' with queueEvents := #[] }

private def loaded (w : Fake.World) (id : String) : Option QueueEntry :=
  match Fake.run (loadEntry id) w with
  | (.ok e, _) => e
  | _ => none

private def said (w : Fake.World) : List String :=
  w.log.toList.filterMap fun l => if l.startsWith "said:" then some (l.drop 5).toString else none

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def noNote : Fake.M (Option Transition) := pure none

/-! ## Claims and sources -/

@[test]
def claim_writesTheEntryRunningOnTheSourceItResolvedToAndStampsItUsed : Test := do
  let (c, w) ← runFake ((claim).run' {}) (worldWith [entry "q-1"])
  TestM.assertEqual ((c.join).map fun c => (c.entry.id, c.slot, c.authSource))
    (some ("q-1", 0, some "a"))
  let some e := loaded w "q-1" | TestM.fail "the entry is gone"
  TestM.assertEqual (Store.enumColumn e.status) "running"
  TestM.assertEqual e.slot (some 0)
  TestM.assertEqual e.resolvedAuthSource (some "a")
  TestM.assertEqual e.authSource none (msg := "the request is kept apart from what it resolved to")
  TestM.assertEqual (w.queueEvents.map (·.reason)).toList
    [some "claimed into slot 0, on auth source a"]
  TestM.assert ((w.usageSources.find? (·.label == "a")).isSome)
    "the source is stamped used while the claim still holds the lock"

@[test]
def claim_anEntrysOwnConfigDecidesItsSourcesUnlessItCannotBeRead : Test := do
  let w := { worldWith [entry "q-1" (configPath := some "/etc/other.json")] with
    configFiles := [("/etc/other.json", cfgWith ["c"])] }
  let (c, _) ← runFake ((claim).run' {}) w
  TestM.assertEqual ((c.join).bind (·.authSource)) (some "c")
  let w := worldWith [entry "q-1" (configPath := some "/etc/gone.json")]
  let (c, _) ← runFake ((claim).run' {}) w
  TestM.assertEqual ((c.join).bind (·.authSource)) (some "a")
    (msg := "a file that cannot be read leaves the daemon's sources")

@[test]
def claim_anEntryPinnedToALimitedSourceWaitsSayingSoOnceAndRunsWhenItLifts : Test := do
  let x : ClaimM (List (Option String)) := do
    Usage.markLimited "claude" "a" none "the agent reported a usage limit"
    let first ← claim
    let second ← claim
    Fake.advance (Usage.defaultBackoffSecs + 1)
    let third ← claim
    return [first, second, third].map (·.map (·.entry.id))
  let (r, w) ← runFake (x.run' {}) (worldWith [entry "q-1" (authSource := some "a")])
  TestM.assertEqual r (some [none, none, some "q-1"])
  TestM.assertEqual (said w).length 1 (msg := s!"the wait is said once: {said w}")
  TestM.assert ((said w).all (mentions · "waiting on claude usage limits")) s!"{said w}"

/-! ## A source that hits its limit, end to end -/

@[test]
def scenario_aSourceHitsItsLimitMidRunAndTheNextClaimGoesToTheOther : Test := do
  let x : ClaimM (Option (String × Option Lean.Json) × Option Claim) := do
    let some c ← claim | throw (IO.userError "nothing claimed")
    announceTask c.entry "t-1"
    -- The run: the agent hits the usage limit, which `TaskRunner` records against its source.
    Usage.markLimited "claude" "a" none "agent reported a usage limit"
    let signal ← recordOutcome c.entry noNote "t-1" .unfinished none
      (fun l => logLine s!"said:{l}")
    return (signal, ← claim)
  let (r, w) ← runFake (x.run' {})
    (worldWith [entry "q-1", entry "q-2" (continuesFrom := some "t-1"),
      entry "q-3" (createdAt := "2026-07-23T11:00:00Z")])
  let some (signal, next) := r | return
  TestM.assertEqual (signal.map fun (k, o) => (k, o.isNone)) (some ("", true))
    (msg := "a concert step is told it ended without output")
  TestM.assertEqual ((loaded w "q-1").map (Store.enumColumn ·.status)) (some "unfinished")
    (msg := "the entry stays retryable")
  TestM.assertEqual ((loaded w "q-2").map (Store.enumColumn ·.status)) (some "cancelled")
    (msg := "what was queued to continue its session goes")
  TestM.assertEqual (next.map fun c => (c.entry.id, c.authSource)) (some ("q-3", some "b"))
    (msg := "the next entry runs on the other source")

@[test]
def scenario_anEntryPutBackWhileItsSourceRunsOutResumesOnAnother : Test := do
  let x : ClaimM (List (Option (String × Option String))) := do
    let some c ← claim | throw (IO.userError "nothing claimed")
    -- The run: its node is away, so the backend has nowhere to put it.
    putBack c.entry noNote (stopping := false) (away := true) "no room: the node is away"
      (fun l => logLine s!"said:{l}")
    -- Meanwhile another run reports source `a` spent for a day.
    Usage.markLimited "claude" "a" none "hit" (resetHint := some (Time.secsToIso8601 (t0 + 86400)))
    let held ← claim
    Fake.advance (Int.ofNat (putBackDelaySeconds 1) + 1)
    let after ← claim
    return [some (c.entry.id, c.authSource), held.map (·.entry.id, none)]
      ++ [after.map fun c => (c.entry.id, c.authSource)]
  let (r, w) ← runFake (x.run' {}) (worldWith [entry "q-1"])
  TestM.assertEqual r (some [some ("q-1", some "a"), none, some ("q-1", some "b")])
  TestM.assert ((said w).any (mentions · "not claimed again for 5 min")) s!"{said w}"
  TestM.assertEqual ((loaded w "q-1").bind (·.resolvedAuthSource)) (some "b")

@[test]
def putBack_anEntryWhoseNodeIsOnlyBusyIsClaimableAtOnce : Test := do
  let x : ClaimM (Option String) := do
    let some c ← claim | throw (IO.userError "nothing claimed")
    putBack c.entry noNote (stopping := false) (away := false) "no room: the node is full"
      (fun l => logLine s!"said:{l}")
    return (← claim).map (·.entry.id)
  let (r, w) ← runFake (x.run' {}) (worldWith [entry "q-1"])
  TestM.assertEqual r (some (some "q-1")) (msg := "claimed again on the next pass, not held")
  TestM.assertEqual (said w) ["  Queue entry orchestra#1 put back to pending: no room: the node is full"]
  let events := w.queueEvents.toList.map fun ev => (ev.status, ev.reason)
  TestM.assertEqual events
    [ ("running", some "claimed into slot 0, on auth source a")
    , ("pending", some "put back: no room to run it yet (no room: the node is full)")
    , ("running", some "claimed into slot 0, on auth source a") ]

@[test]
def putBack_whenTheDaemonIsStoppingTheEntryGoesBackAsItIsForTheNextStart : Test := do
  let note : ClaimM (Option Transition) := do
    logLine "note taken"
    return some { actor := "alice", reason := some "not needed" }
  let x : ClaimM Unit := do
    let some c ← claim | throw (IO.userError "nothing claimed")
    putBack c.entry note (stopping := true) (away := true) "no room: the node is away"
      (fun l => logLine s!"said:{l}")
  let (_, w) ← runFake (x.run' {}) (worldWith [entry "q-1"])
  let e := loaded w "q-1"
  TestM.assertEqual (e.map fun e => (Store.enumColumn e.status, e.putBacks, e.notBefore))
    (some ("pending", 0, none)) (msg := "pending, and not held although its node is away")
  TestM.assertEqual (said w) ["  Queue entry orchestra#1 put back to pending: no room: the node is away"]
  TestM.assertEqual (w.log.toList.filter (· == "note taken")).length 1
    (msg := "the cancel note is taken, as for any terminal write")
  TestM.assertEqual (w.queueEvents.back?.map fun ev => (ev.status, ev.actor, ev.reason))
    (some ("pending", some "daemon",
      some "put back: the daemon is stopping (no room: the node is away)"))
    (msg := "recorded as the daemon's, the note being no cancel's")

/-! ## How a run ends -/

@[test]
def recordOutcome_aCancelIsWhoeverPulledTheTokenAndANoteGoesEitherWay : Test := do
  let alice : Fake.M (Option Transition) := do
    logLine "note taken"
    return some { actor := "alice", reason := some "not needed" }
  let e := { entry "q-1" with concertStepKey := some "step-1" }
  let x : Fake.M (List (Option (String × Option Lean.Json))) := do
    let cancelled ← recordOutcome e alice "t-1" .cancelled (some (Lean.Json.num 1))
      (fun _ => pure ())
    let done ← recordOutcome e alice "t-1" .completed (some (Lean.Json.num 2)) (fun _ => pure ())
    return [cancelled, done]
  let (r, w) ← runFake x (worldWith [e])
  TestM.assertEqual (r.map (·.map (·.map fun (k, o) => (k, o.map (·.compress)))))
    (some [some ("step-1", some "1"), some ("step-1", some "2")])
  TestM.assertEqual (w.log.toList.filter (· == "note taken")).length 2
    (msg := "the note is taken whatever the status, so it does not outlive the run")
  TestM.assertEqual (w.queueEvents.map fun ev => (ev.status, ev.actor, ev.reason)).toList
    [ ("cancelled", some "alice", some "not needed")
    , ("done", some "daemon", some "the task completed") ]

@[test]
def announceTask_pointsTheEntryAtItsNewRunAndClosesTheOldOne : Test := do
  let x : Fake.M Unit := do
    TaskStore.saveTask { id := "t-1", createdAt := "2026-07-23T10:00:00Z", repo := none
                         prompt := "work", status := .running }
    announceTask (entry "q-1") "t-1"
    announceTask (entry "q-1") "t-2"
    -- An entry that cannot be read back is not written from the claim-time snapshot.
    announceTask (entry "q-gone") "t-3"
  let (_, w) ← runFake x (worldWith [entry "q-1"])
  TestM.assertEqual ((loaded w "q-1").bind (·.taskId)) (some "t-2")
  TestM.assertEqual ((loaded w "q-1").map (Store.enumColumn ·.status)) (some "pending")
  match Fake.run (TaskStore.loadTask "t-1") w with
  | (.ok (some t), _) => TestM.assertEqual (Store.enumColumn t.status) "unfinished"
  | _ => TestM.fail "the old run's record"
  TestM.assertEqual (loaded w "q-gone").isNone true

/-! ## Restart resumes -/

private def interrupted (id tid : String) (configPath : Option String := none) : QueueEntry :=
  { entry id (configPath := configPath) with status := .unfinished, taskId := some tid }

private def runRecord (id : String) : TaskStore.TaskRecord :=
  { id, createdAt := Time.secsToIso8601 (t0 - 600), repo := none, prompt := "work"
    status := .unfinished, sessionId := some s!"sess-{id}" }

@[test]
def resumeInterrupted_decidesEachRecordedEntryAgainstItsOwnConfig : Test := do
  let w := { worldWith [interrupted "q-1" "t-1", interrupted "q-2" "t-2" (some "/etc/k8s.json"),
               interrupted "q-3" "t-3" (some "/etc/gone.json")] with
    interrupted := some #["q-1", "q-2", "q-3", "q-missing"]
    configFiles :=
      [("/etc/k8s.json", { appConfig with execution := { backend := "kubernetes" } })] }
  let x : Fake.M Nat := do
    for id in ["t-1", "t-2", "t-3"] do TaskStore.saveTask (runRecord id)
    resumeInterrupted (fun l => logLine s!"said:{l}") {} t0
  let (n, w) ← runFake x w
  TestM.assertEqual n (some 1)
  let pending := (w.queueEntries.filterMap fun r =>
    if r.status == "pending" then some (r.id, r.continues_from, r.created_at) else none).toList
  TestM.assertEqual pending [("id-100001", some "t-1", Time.secsToIso8601 t0)]
    (msg := "the resume takes a fresh id and the clock's time")
  TestM.assertEqual (said w)
    [ "  Resuming interrupted entry q-1 (task t-1) as id-100001"
    , "  Not resuming entry q-2 (task t-2): its config_path names a different execution backend \
than the daemon's"
    , "  Not resuming entry q-3 (task t-3): its config_path names a different execution backend \
than the daemon's" ]
  TestM.assertEqual w.interrupted none (msg := "every id decided, so the list is cleared")

@[test]
def resumeInterrupted_onlyDecidesTheEntriesItIsGivenAndLeavesTheList : Test := do
  let w := { worldWith [interrupted "q-1" "t-1", interrupted "q-2" "t-2"] with
    interrupted := some #["q-2"] }
  let x : Fake.M Nat := do
    for id in ["t-1", "t-2"] do TaskStore.saveTask (runRecord id)
    resumeInterrupted (fun _ => pure ()) {} t0 (only := some #["q-1"])
  let (n, w) ← runFake x w
  TestM.assertEqual n (some 1)
  TestM.assertEqual w.interrupted (some #["q-2"])

end OrchestraTest.DaemonEffects
