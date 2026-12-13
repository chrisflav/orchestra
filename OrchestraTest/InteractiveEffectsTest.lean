import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Lean (Json)
open Orchestra
open Orchestra.Interactive

/-!
# A session's record and transcript, in a fake world

`Orchestra.Interactive.Store` and the two start-up passes over it — `reconcile`, which puts the
sessions a dead daemon left live to sleep, and `revokeLeftoverSessionTokens`, which revokes the
kleis tokens they held — run here in `Fake.M` against the fake interactive store, kleis and
clock. `InteractiveStoreTest` and `InteractiveSessionTest` run the store against PostgreSQL; the
revocation needed a kleis and had no test.
-/

namespace OrchestraTest.InteractiveEffects

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

/-- 2026-08-21T10:00:00Z. -/
private def t0 : Int := 1787306400

private def runFake (x : Fake.M α) (w : Fake.World) : TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

private def name (s : SessionStatus) : String := Store.enumColumn s

private def record (id : String) (status : SessionStatus) : SessionRecord :=
  { id, status, createdAt := "2026-08-21T09:00:00Z", lastActivityAt := "2026-08-21T09:30:00Z"
    lastEventSeq := 4, error := some "stale" }

@[test]
def reconcile_putsLiveSessionsToSleepWithANoticeAndLeavesTheRest : Test := do
  let live : List SessionStatus := [.starting, .idle, .running, .warm]
  let resting : List SessionStatus := [.dormant, .paused, .ended, .failed]
  let all := (live ++ resting).zip (List.range 8)
  let x : Fake.M Unit := do
    for (st, i) in all do saveSession (record s!"i-{i}" st)
    -- A record a newer orchestra wrote, with a status this build does not know.
    saveSessionRow { (record "i-new" .idle).toRow with status := "hibernating" }
    reconcile
  let (_, w) ← runFake x { epoch := t0 }
  let byId (id : String) := (w.sessions.find? (·.id == id)).bind (SessionRecord.ofRow? · |>.toOption)
  for (st, i) in all do
    let r := byId s!"i-{i}"
    if live.contains st then
      TestM.assertEqual (r.map fun r => (name r.status, r.lastEventSeq, r.lastActivityAt, r.error))
        (some ("dormant", 5, Time.secsToIso8601 t0, none)) (msg := s!"i-{i}")
    else
      TestM.assertEqual (r.map (name ·.status)) (some (name st)) (msg := s!"i-{i} is left alone")
  let notices := w.sessionEvents.toList.map fun e => (e.session_id, e.seq, e.occurred_at)
  TestM.assertEqual notices
    ((List.range 4).reverse.map fun i => (s!"i-{i}", (5 : Int), Time.secsToIso8601 t0))
    (msg := "one notice each, newest session first, after the transcript's last line, at the \
clock's time")
  TestM.assert (w.sessionEvents.all fun e => mentions e.doc "the daemon restarted")
  TestM.assertEqual ((w.sessions.find? (·.id == "i-new")).map (·.status)) (some "hibernating")
    (msg := "a record this build cannot read is not touched")
  TestM.assert (w.log.any fun l => mentions l "skipping session 'i-new'") (msg := s!"{w.log}")

@[test]
def revokeLeftoverSessionTokens_revokesWhatADeadDaemonLeftAndKeepsWhatKleisRefused : Test := do
  let x : Fake.M Unit := do
    recordSessionToken "resident-secretary" "rev-1"
    recordSessionToken "i-7" "rev-2"
    recordSessionToken "i-8" "rev-3"
    revokeLeftoverSessionTokensWith fun l => logLine s!"said:{l}"
  let w : Fake.World := { epoch := t0, kleisAnswers := [
    .respond 200, .respond 500 (body := "{\"error\":\"down\"}"), .fail "connection refused"] }
  let (_, w) ← runFake x w
  TestM.assertEqual (w.sessionTokens.map (·.revocation_id)).toList ["rev-2", "rev-3"]
    (msg := "what kleis did not revoke stays recorded, for the next start")
  TestM.assertEqual w.kleisCalls.size 3
  TestM.assert (w.kleisCalls.all fun
    | .post path _ => path == "/.kleis/v1/revoke"
    | _ => false)
  TestM.assert (w.log.any (· == "said:  Session resident-secretary: revoked a kleis token the \
previous daemon left")) (msg := s!"{w.log}")
  TestM.assertEqual (w.log.filter fun l => mentions l "could not revoke a leftover kleis token").size 2

@[test]
def sessions_anIdThatIsNotANameIsRefusedBeforeTheStore : Test := do
  let (r, w) := Fake.run (saveSession (record "../../etc/passwd" .idle)) {}
  TestM.assert (r matches .error _) (msg := "refused")
  TestM.assertEqual w.sessions.size 0
  let (r, w) := Fake.run (appendEvent "a/b" 1 "2026-08-21T10:00:00Z" (.user "hi")) {}
  TestM.assert (r matches .error _) (msg := "refused")
  TestM.assertEqual w.sessionEvents.size 0

@[test]
def transcript_aWindowAfterTheCursorSkipsALineThatDoesNotParse : Test := do
  let x : Fake.M _ := do
    for i in [1, 2, 3, 4, 5] do
      appendEvent "i-1" i "2026-08-21T10:00:00Z" (.user s!"turn {i}")
    appendEvent "i-2" 1 "2026-08-21T10:00:00Z" (.user "another session")
    -- A torn line.
    saveEventRow { session_id := "i-1", seq := 6, occurred_at := "2026-08-21T10:00:01Z", doc := "{\"seq\": 6" }
    -- A seq handed out twice replaces its line.
    appendEvent "i-1" 2 "2026-08-21T10:00:02Z" (.user "turn 2, again")
    return (← readEvents "i-1" (after := 1) (atMost := 2), ← readEvents "i-1" (after := 4))
  let (r, _) ← runFake x {}
  let some ((win, winTotal), (rest, restTotal)) := r | return
  let seqs (docs : Array Json) := docs.toList.filterMap fun d => (d.getObjValAs? Nat "seq").toOption
  TestM.assertEqual (seqs win, winTotal) ([2, 3], 5)
  TestM.assertEqual ((win[0]?.bind fun d => (d.getObjValAs? String "text").toOption))
    (some "turn 2, again")
  TestM.assertEqual (seqs rest, restTotal) ([5], 2) (msg := "the torn line counts but is skipped")

@[test]
def sessions_aResidentsSessionAndThePageAreReadWithoutADatabase : Test := do
  let x : Fake.M (Option String × List String × List String × Nat × List String) := do
    saveSession { record "i-1" .idle with createdAt := "2026-08-21T08:00:00Z" }
    saveSession { record "i-2" .dormant with createdAt := "2026-08-21T10:00:00Z"
                                             resident := some "secretary" }
    saveSession { record "i-3" .idle with createdAt := "2026-08-21T11:00:00Z"
                                          resident := some "planner" }
    let (page, total) ← sessionsPage (some (t0 - 1800)) 0 1
    return ((← loadResidentSession "secretary").map (·.id),
      ((← loadResidentSessions).map (·.id)).toList, (page.map (·.id)).toList, total,
      ((← loadAllSessions).map (·.id)).toList)
  let (r, _) ← runFake x {}
  let some (resident, residents, page, total, all) := r | return
  TestM.assertEqual resident (some "i-2")
  TestM.assertEqual residents ["i-3", "i-2"] (msg := "by resident name")
  TestM.assertEqual (page, total) (["i-3"], 2)
  TestM.assertEqual all ["i-3", "i-2", "i-1"] (msg := "newest first")

end OrchestraTest.InteractiveEffects
