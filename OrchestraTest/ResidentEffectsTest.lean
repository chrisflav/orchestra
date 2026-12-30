import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Lean (Json ToJson)
open Orchestra
open Orchestra.Resident
open Orchestra.TimeZone

/-!
# A resident's inbox, spend, schedules and watches, in a fake world

`Orchestra.Resident`'s store functions and the scheduler (`fireDue`) run here in `Fake.M` against
the fake resident store, zones and clock. `ResidentTest` and `ResidentScheduleTest` run the same
functions against PostgreSQL and the host's zone database; these need neither, so a schedule in
Europe/Berlin is tested on a host without one, and a week passes in no time.
-/

namespace OrchestraTest.ResidentEffects

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def iso (s : String) : Int := (Usage.parseIso8601 s).get!

private def berlin : Zone := (Zone.ofPosix "Europe/Berlin" "CET-1CEST,M3.5.0,M10.5.0/3").get!

private def runFake (x : Fake.M α) (w : Fake.World) : TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

private def text (s : String) : Json := Json.mkObj [("text", .str s)]

/-! ## The inbox -/

@[test]
def inbox_aTurnThatNeverFinishedCarriesItsItemsAgainUnderANote : Test := do
  let x : Fake.M _ := do
    let a ← insert "secretary" "human" "m-1" true (text "hello")
    let b ← insert "secretary" "listener:prs" "ev-7" false (text "a PR was opened")
    -- The listener's tick died after delivering and delivers again: inserted once.
    let again ← insert "secretary" "listener:prs" "ev-7" false (text "a PR was opened")
    let _ ← insert "planner" "human" "m-1" true (text "not the secretary's")
    let first ← ready "secretary"
    -- Turn 1 carries both, and its process dies before a result.
    markSent (first.toList.map (·.id)) 1 5
    let carried ← ready "secretary"
    -- Turn 2 carries them again and is answered.
    markSent (carried.toList.map (·.id)) 2 9
    let confirmedLate ← confirm "secretary" 1
    let confirmed ← confirm "secretary" 2
    return ([a, b, again], first.map (·.eventId), renderTurn carried, confirmedLate, confirmed,
      (← ready "secretary").size, (← ready "planner").size)
  let (r, _) ← runFake x { epoch := iso "2030-01-07T10:00:00Z" }
  let some (ids, first, turn, confirmedLate, confirmed, left, planners) := r | return
  TestM.assertEqual ids [some 1, some 2, none] (msg := "an event handed twice is inserted once")
  TestM.assertEqual first.toList ["m-1", "ev-7"] (msg := "oldest first")
  TestM.assert (mentions turn redeliveryNote) (msg := turn)
  TestM.assert (mentions turn "[not from a trusted source]") (msg := turn)
  TestM.assertEqual (confirmedLate, confirmed) (0, 2)
    (msg := "the interrupted turn confirms nothing; the one that was answered confirms both")
  TestM.assertEqual (left, planners) (0, 1) (msg := "another resident's inbox is its own")

@[test]
def inbox_recentIsNewestFirstAndClearForgetsOnlyThatResident : Test := do
  let x : Fake.M (List String × Nat × Option String × Nat × Nat × Nat) := do
    for i in [1, 2, 3] do
      let _ ← insert "secretary" "human" s!"m-{i}" true (text s!"message {i}")
    let _ ← insert "planner" "human" "m-1" true (text "theirs")
    let (latest, total) ← recent "secretary" 2
    let found ← find? 2
    let gone ← clear "secretary"
    return ((latest.map (·.text)).toList, total, found.map (·.text), gone, (← recent "secretary").2,
      (← recent "planner").2)
  let (r, w) ← runFake x {}
  let some (latest, total, found, gone, left, planners) := r | return
  TestM.assertEqual (latest, total) (["message 3", "message 2"], 3) (msg := "newest first")
  TestM.assertEqual found (some "message 2")
  TestM.assertEqual (gone, left, planners) (3, 0, 1)
  TestM.assertEqual (w.inbox.map (·.received_at)).toList [Time.secsToIso8601 0]
    (msg := "an item is stamped with the clock's time")

/-! ## Spend and runtime -/

@[test]
def spend_addsUpPerDayAndIgnoresWhatIsNoSpend : Test := do
  let x : Fake.M _ := do
    addSpend "secretary" "2030-01-07" 0.5
    addSpend "secretary" "2030-01-07" 0.25
    -- Nothing, a refund and a cost the agent could not report: none of them is spend.
    addSpend "secretary" "2030-01-07" 0.0
    addSpend "secretary" "2030-01-07" (-1.0)
    addSpend "secretary" "2030-01-07" (0.0 / 0.0)
    addSpend "secretary" "2030-01-08" 1.0
    return [← spentOn "secretary" "2030-01-07", ← spentOn "secretary" "2030-01-08",
      ← spentOn "planner" "2030-01-07"]
  let (r, w) ← runFake x {}
  TestM.assertEqual (r.map (·.map toString)) (some ["0.750000", "1.000000", "0.000000"])
  TestM.assertEqual w.spend.size 2

@[test]
def runtime_aRestartPicksUpTheBackoffAndForgetsStampsOlderThanAnHour : Test := do
  let now := iso "2030-01-07T10:00:00Z"
  let x : Fake.M _ := do
    saveRuntime "secretary"
      { failures := 2, retryAfter := now + 60, turnStamps := #[now - 4000, now - 100]
        tokenExpires := some (now + 3600), capacityWaits := 3 } now
    return (← loadRuntime "secretary", ← loadRuntime "planner")
  let (r, _) ← runFake x {}
  let some (rt, none') := r | return
  TestM.assertEqual (rt.failures, rt.retryAfter, rt.turnStamps.toList, rt.tokenExpires)
    (2, now + 60, [now - 100], some (now + 3600))
  TestM.assertEqual rt.capacityWaits 0 (msg := "waits for room are kept in memory only")
  TestM.assert (none' == {}) (msg := "a resident never recorded has the empty runtime")

/-! ## Schedules -/

private def limits : ScheduleLimits := { maxSchedules := 3, defaultTimezone := "Europe/Berlin" }

private def cronAtNine : ScheduleRequest :=
  { kind := "cron", spec := "0 9 * * *", prompt := "morning digest" }

@[test]
def schedule_aBerlinCronFiresAtNineLocalAcrossTheDaylightSavingChange : Test := do
  -- 2030: summer time begins on 31 March at 01:00 UTC. No zone database: Berlin is its rule.
  let x : Fake.M _ := do
    let s ← match ← addSchedule "secretary" cronAtNine "resident" limits true with
      | .ok s => pure s
      | .error e => throw (IO.userError e)
    let early ← fireDue ["secretary"] (iso "2030-03-30T07:59:00Z")
    let first ← fireDue ["secretary"] (iso "2030-03-30T08:00:30Z")
    -- The resident takes the wake-up and answers it.
    let items ← ready "secretary"
    markSent (items.toList.map (·.id)) 1 1
    let _ ← confirm "secretary" 1
    let afterChange ← fireDue ["secretary"] (iso "2030-03-31T07:00:10Z")
    let turns := ((← recent "secretary").1.reverse.map fun i => renderTurn #[i]).toList
    return (s.nextFire, early, first, afterChange, turns, (← listSchedules "secretary")[0]?)
  let (r, _) ← runFake x { epoch := iso "2030-03-29T12:00:00Z", zones := [berlin] }
  let some (next, early, first, afterChange, turns, after) := r | return
  TestM.assertEqual next (some (iso "2030-03-30T08:00:00Z")) (msg := "09:00 CET")
  TestM.assert early.isEmpty (msg := "not before it is due")
  TestM.assertEqual first.size 1
  TestM.assertEqual afterChange.size 1 (msg := s!"{afterChange}")
  TestM.assertEqual turns.length 2
  TestM.assert (turns.all fun t => mentions t "09:00 Europe/Berlin" && mentions t "morning digest")
    (msg := s!"{turns}")
  TestM.assertEqual (after.bind (·.nextFire)) (some (iso "2030-04-01T07:00:00Z"))
    (msg := "09:00 CEST")

/-- A schedule made in a turn that carried an untrusted item fires as an untrusted item, and its
    turn says so; one made in a trusted turn fires trusted. The schedule tool carries the turn's
    trust through. -/
@[test]
def schedule_firesWithTheTrustOfTheTurnThatMadeIt : Test := do
  let x : Fake.M _ := do
    let _ ← scheduleTool "secretary" limits "resident" false "schedule"
      (Json.mkObj [("cron", "0 9 * * *"), ("prompt", "asked by a stranger")])
    let _ ← addSchedule "planner" cronAtNine "resident" limits true
    let _ ← fireDue ["secretary", "planner"] (iso "2030-03-30T08:00:30Z")
    let mine ← ready "secretary"
    let theirs ← ready "planner"
    return ((← listSchedules "secretary").map (·.trusted), mine.map (·.trusted),
      theirs.map (·.trusted), mine.toList.map fun i => renderTurn #[i])
  let (r, _) ← runFake x { epoch := iso "2030-03-29T12:00:00Z", zones := [berlin] }
  let some (listed, mine, theirs, turns) := r | return
  TestM.assertEqual listed #[false]
  TestM.assertEqual mine #[false] (msg := "the untrusted turn's schedule fires untrusted")
  TestM.assertEqual theirs #[true]
  TestM.assert (turns.all (mentions · "[not from a trusted source]")) (msg := s!"{turns}")

@[test]
def schedule_anUnknownZoneIsRefusedAndAZoneThatVanishedIsReadInUtc : Test := do
  let x : Fake.M _ := do
    let refused ← addSchedule "secretary" { cronAtNine with timezone := some "Europe/Nowhere" }
      "resident" limits true
    let _ ← addSchedule "secretary" cronAtNine "operator" limits true
    -- The host's zone database loses Berlin before the schedule is due.
    modify fun w => { w with zones := [] }
    let fired ← fireDue ["secretary"] (iso "2030-01-08T08:00:30Z")
    return (refused.toOption.isNone, fired, (← ready "secretary").size)
  let (r, w) ← runFake x { epoch := iso "2030-01-07T12:00:00Z", zones := [berlin] }
  let some (refused, fired, inbox) := r | return
  TestM.assert refused (msg := "an unknown zone is refused")
  TestM.assertEqual w.schedules.size 1 (msg := "and nothing is written for it")
  TestM.assert (fired.any fun l => mentions l "unknown time zone 'Europe/Berlin'" &&
    mentions l "read in UTC") (msg := s!"{fired}")
  TestM.assertEqual inbox 1 (msg := "delivered all the same")

@[test]
def schedule_aNameThatIsNoZoneNameIsRefusedAsTheHostRefusesIt : Test := do
  let x : Fake.M _ := do
    let mut out := #[]
    for tz in ["../etc/passwd", "/Europe/Berlin", "Europe//Berlin", "Europe/Berlin "] do
      out := out.push (tz, ← addSchedule "secretary" { cronAtNine with timezone := some tz }
        "resident" limits true)
    return out
  let (r, w) ← runFake x { epoch := iso "2030-01-07T12:00:00Z", zones := [berlin] }
  let some out := r | return
  for (tz, res) in out.toList.take 3 do
    TestM.assert (match res with | .error e => mentions e "is not a time zone name" | _ => false)
      (msg := s!"{tz}: as `TimeZone.loadZone` says it")
  TestM.assert (out[3]?.any (·.2.toOption.isSome)) (msg := "a name is trimmed first, as there")
  TestM.assertEqual w.schedules.size 1

@[test]
def schedule_oneThatCannotBeReadBackIsReportedAsAnError : Test := do
  let x : Fake.M _ := addSchedule "secretary" cronAtNine "resident" limits true
  let (r, w) ← runFake x
    { epoch := iso "2030-01-07T12:00:00Z", zones := [berlin], scheduleReadBackFails := true }
  TestM.assertEqual (r.map fun r => match r with | .error e => e | .ok _ => "added")
    (some "the schedule could not be read back")
  TestM.assertEqual w.schedules.size 1 (msg := "the row was written; only the read back failed")

@[test]
def schedule_aOneShotIsListedDoneForAWeekAndThenPurged : Test := do
  let now := iso "2030-01-07T10:00:00Z"
  let x : Fake.M _ := do
    let _ ← addSchedule "secretary" { kind := "at", spec := "1h", prompt := "call back" }
      "resident" limits true
    let _ ← fireDue ["secretary"] (now + 3600 + 5)
    let done ← listSchedules "secretary"
    let _ ← fireDue ["secretary"] (now + 3600 + 6 * 86400)
    let stillDone ← listSchedules "secretary"
    let _ ← fireDue ["secretary"] (now + 3600 + 8 * 86400)
    return (done.map (·.state), stillDone.size, (← listSchedules "secretary").size)
  let (r, _) ← runFake x { epoch := now, zones := [berlin] }
  TestM.assertEqual r (some (#["done"], 1, 0))

@[test]
def schedule_theLimitCountsOnlySchedulesThatAreOn : Test := do
  let now := iso "2030-01-07T10:00:00Z"
  let x : Fake.M _ := do
    let _ ← addSchedule "secretary" { kind := "at", spec := "1h", prompt := "a" } "resident" limits true
    for p in ["b", "c"] do
      let _ ← addSchedule "secretary" { cronAtNine with prompt := p } "resident" limits true
    let full ← addSchedule "secretary" { cronAtNine with prompt := "d" } "resident" limits true
    let _ ← fireDue ["secretary"] (now + 3605)
    let room ← addSchedule "secretary" { cronAtNine with prompt := "d" } "resident" limits true
    let planners ← addSchedule "planner" { cronAtNine with prompt := "theirs" } "resident" limits true
    return (full, room.toOption.map (·.createdAt), planners.toOption.isSome)
  let (r, _) ← runFake x { epoch := now, zones := [berlin] }
  let some (full, room, planners) := r | return
  TestM.assert (match full with | .error e => mentions e "already has 3 schedules" | _ => false)
  TestM.assertEqual room (some (Time.secsToIso8601 now))
    (msg := "a fired one-shot leaves room; the new one is stamped with the clock's time")
  TestM.assert planners (msg := "another resident's schedules do not count")

/-! ## Watches -/

private def key (stream : String) (topic : Option String := none) : WatchKey := { stream, topic }

@[test]
def watch_aLapsedWatchIsIgnoredAndRemovedWhenListed : Test := do
  let now := iso "2030-01-07T10:00:00Z"
  let x : Fake.M _ := do
    let new1 ← addWatch "secretary" "zulip" (key "ops") (some "outages") (some (Time.secsToIso8601 (now + 3600)))
    let new2 ← addWatch "secretary" "zulip" (key "dev" (some "release")) none none
    let _ ← addWatch "secretary" "other" (key "ops") none none
    -- Watching the same key again replaces its note.
    let again ← addWatch "secretary" "zulip" (key "ops") (some "outages and incidents")
      (some (Time.secsToIso8601 (now + 3600)))
    let before ← activeWatchKeys "secretary" "zulip"
    Fake.advance 7200
    let after ← activeWatchKeys "secretary" "zulip"
    let rowsBeforeListing := (← get).watches.size
    let listed ← listWatches "secretary" (some "zulip")
    let removed ← removeWatch "secretary" "zulip" (key "dev" (some "release"))
    let removedAgain ← removeWatch "secretary" "zulip" (key "dev" (some "release"))
    return ([new1, new2, again, removed, removedAgain], before.map (·.stream),
      after.map (·.stream), rowsBeforeListing, listed.map (·.key.stream))
  let (r, w) ← runFake x { epoch := now }
  let some (flags, before, after, rowsBeforeListing, listed) := r | return
  TestM.assertEqual flags [true, true, false, true, false]
  TestM.assertEqual before ["ops", "dev"]
  TestM.assertEqual after ["dev"] (msg := "a lapsed watch is ignored")
  TestM.assertEqual rowsBeforeListing 3 (msg := "reading the keys removes nothing")
  TestM.assertEqual listed.toList ["dev"]
  TestM.assertEqual (w.watches.map (·.feed)).toList ["other"]
    (msg := "listing removed the lapsed one; the other feed's stays")

end OrchestraTest.ResidentEffects
