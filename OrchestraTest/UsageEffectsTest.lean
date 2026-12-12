import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra
open Orchestra.Usage

/-!
# Usage-limit monitoring, end to end, in a fake world

`UsageLimitTest` covers the pure core of `Orchestra.Usage` and, against PostgreSQL, its row
conversions. What neither can reach is the code between them: `refresh`, `ensureFresh`,
`refreshAll`, `markLimited`, `markOk`, `markUsed` and `resolveLabel`, which read the clock, spend a
probe request and write the store. Before those were generic in their monad, a test of one needed
a real token, a real endpoint and real minutes of waiting for a backoff to pass, which is to say
there was none. Here they run in `Fake.M` (`OrchestraTest.Fake`), where the clock is a number,
the probe answers from a script and counts what it was asked, and the store is two arrays.
-/

namespace OrchestraTest.UsageEffects

/-- 2026-07-24T00:00:00Z. -/
private def t0 : Int := 1784851200

/-- A world at `t0` whose probe will give `answers`, in order. -/
private def worldAt (answers : List Fake.ProbeAnswer := []) : Fake.World :=
  { epoch := t0, probeAnswers := answers }

/-- One backend, `claude`, with an OAuth source per label (token `tok-<label>`). -/
private def cfgWith (labels : List String) (mode : AuthMode := .ordered) (pollUsage : Bool := true)
    (apiKeyLabels : List String := []) : AppConfig :=
  { appId := 1, privateKeyPath := ""
    agentAuthConfigs := #[{
      name := "claude"
      defaultAuthSources := labels ++ apiKeyLabels
      defaultAuthMode := mode
      pollUsage
      authSources :=
        labels.toArray.map (fun l => { label := l, kind := .oauthToken s!"tok-{l}" }) ++
        apiKeyLabels.toArray.map (fun l => { label := l, kind := .apiKey s!"key-{l}" }) }] }

/-- The probe's answer when both windows are open: 20% of the session, 30% of the week. -/
private def quietPoll : Fake.ProbeAnswer :=
  .respond 200 #[
    ("anthropic-ratelimit-unified-5h-status", "allowed"),
    ("anthropic-ratelimit-unified-5h-utilization", "0.2"),
    ("anthropic-ratelimit-unified-5h-reset", toString (t0 + 4 * 3600)),
    ("anthropic-ratelimit-unified-7d-status", "allowed"),
    ("anthropic-ratelimit-unified-7d-utilization", "0.3"),
    ("anthropic-ratelimit-unified-7d-reset", toString (t0 + 5 * 86400))]

/-- The probe's answer when the week is spent: rejected, resetting at `t0 + 2d`. -/
private def weekSpent : Fake.ProbeAnswer :=
  .respond 429 #[
    ("anthropic-ratelimit-unified-5h-status", "allowed"),
    ("anthropic-ratelimit-unified-5h-utilization", "0.1"),
    ("anthropic-ratelimit-unified-5h-reset", toString (t0 + 4 * 3600)),
    ("anthropic-ratelimit-unified-7d-status", "rejected"),
    ("anthropic-ratelimit-unified-7d-utilization", "1"),
    ("anthropic-ratelimit-unified-7d-reset", toString (t0 + 2 * 86400))]

/-- Run `x` in `w`, failing the test if it threw. -/
private def runFake (x : Fake.M α) (w : Fake.World) : TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

/-- The stored state of `claude/<label>`, as `loadState` reads it back. -/
private def stateIn (w : Fake.World) (label : String) : SourceState :=
  match Fake.run (loadState "claude" label) w with
  | (.ok s, _)    => s
  | (.error _, _) => { backend := "claude", label }

/-! ## Polling -/

@[test]
def refresh_sendsTheProbeAndStoresWhatItRead : Test := do
  let (r, w) ← runFake (refresh (cfgWith ["a"]) "claude" "a") (worldAt [quietPoll])
  TestM.assertEqual (r.bind (·.toOption)) (some true) (msg := "a successful poll")
  TestM.assertEqual w.probeCalls.size 1 (msg := "one probe request is spent")
  if let some call := w.probeCalls[0]? then
    TestM.assertEqual call.url "https://api.anthropic.com/v1/messages"
    TestM.assertEqual call.token "tok-a" (msg := "the source's own token, and no other")
    TestM.assert (call.extraHeaders.contains "anthropic-beta: oauth-2025-04-20")
      (msg := "the OAuth beta header, without which a bearer token is refused")
  let st := stateIn w "a"
  TestM.assertEqual st.limits.size 2 (msg := "session and weekly windows are stored")
  TestM.assertEqual st.fetchedEpoch (some t0) (msg := "stamped with the fake clock")
  TestM.assertEqual (w.usageWindows.size) 2 (msg := "and one history window each")

@[test]
def refresh_aQuietPollRetiresTheAccountWideBlockButNotAScopedOne : Test := do
  -- The poll sees only the session and weekly-all windows. It is evidence that an account-wide
  -- block has lifted, and no evidence at all about a model-scoped one.
  let seed : Fake.M Unit := saveState {
    backend := "claude", label := "a"
    blocks := #[{ untilEpoch := some (t0 + 3600), reason := "session limit" },
                { untilEpoch := some (t0 + 6 * 86400), model := some "Opus",
                  reason := "Opus week" }] }
  let (_, w) ← runFake (seed *> refresh (cfgWith ["a"]) "claude" "a") (worldAt [quietPoll])
  let blocks := (stateIn w "a").blocks
  TestM.assertEqual blocks.size 1 (msg := "one block survives")
  TestM.assertEqual (blocks[0]?.bind (·.model)) (some "Opus") (msg := "the scoped one")

@[test]
def ensureFresh_a429HoldsOffForRetryAfterAndThenPollsAgain : Test := do
  let cfg := cfgWith ["a"]
  let x : Fake.M (Nat × Nat × Nat) := do
    ensureFresh cfg "claude" "a"
    let first := (← get).probeCalls.size
    Fake.advance 599
    ensureFresh cfg "claude" "a"
    let during := (← get).probeCalls.size
    Fake.advance 2
    ensureFresh cfg "claude" "a"
    return (first, during, (← get).probeCalls.size)
  let rateLimited : Fake.ProbeAnswer := .respond 429 #[("retry-after", "600")]
  let (r, w) ← runFake x (worldAt [rateLimited, quietPoll])
  TestM.assertEqual r (some (1, 1, 2))
    (msg := "no request inside the server's retry-after, one as soon as it has passed")
  let st := stateIn w "a"
  TestM.assertEqual st.lastError none (msg := "the poll that worked clears the error")
  TestM.assertEqual st.pollAfter none (msg := "and the backoff")
  TestM.assertEqual st.fetchedEpoch (some (t0 + 601))

@[test]
def refresh_a429RecordsTheBackoffItWasAskedFor : Test := do
  let (r, w) ← runFake (refresh (cfgWith ["a"]) "claude" "a")
    (worldAt [.respond 429 #[("retry-after", "900")]])
  TestM.assert (match r with | some (.error _) => true | _ => false) (msg := "a failed poll")
  let st := stateIn w "a"
  TestM.assertEqual st.pollAfter (some (t0 + 900)) (msg := "held off for the retry-after")
  TestM.assertEqual st.lastError (some (FetchError.rateLimited none).message)

@[test]
def refresh_aTransportFailureIsReportedAndBacksOffTheShortWay : Test := do
  let (r, w) ← runFake (refresh (cfgWith ["a"]) "claude" "a")
    (worldAt [.fail "curl: (7) Failed to connect"])
  match r with
  | some (.error msg) =>
    TestM.assert ((msg.splitOn "Failed to connect").length > 1)
      (msg := s!"the transport's own message is kept, got: {msg}")
  | _ => TestM.fail "a probe that threw is a failed poll, not an exception"
  TestM.assertEqual (stateIn w "a").pollAfter (some (t0 + errorBackoffSecs))

@[test]
def refresh_aHistoryWriteThatFailsLeavesThePollStoredAndSaysSo : Test := do
  let w0 := { worldAt [quietPoll] with failWindowWrites := some "disk full" }
  let (r, w) ← runFake (refresh (cfgWith ["a"]) "claude" "a") w0
  TestM.assertEqual (r.bind (·.toOption)) (some true)
    (msg := "history is a nicety; the poll still succeeded")
  TestM.assertEqual (stateIn w "a").limits.size 2 (msg := "and its numbers are stored")
  TestM.assertEqual w.usageWindows.size 0 (msg := "the failed write wrote nothing")
  TestM.assert (w.log.any fun l => (l.splitOn "could not record history").length > 1)
    (msg := s!"the failure is reported, log: {w.log}")

@[test]
def refreshAll_onePollFailingDoesNotStopTheNext : Test := do
  let (r, w) ← runFake (refreshAll (cfgWith ["a", "b"]) "claude")
    (worldAt [.fail "connection reset", quietPoll])
  TestM.assert r.isSome (msg := "nothing propagates out of the poller")
  TestM.assertEqual w.probeCalls.size 2 (msg := "both sources were polled")
  TestM.assert (stateIn w "a").lastError.isSome (msg := "a's failure is recorded on a")
  TestM.assertEqual (stateIn w "b").fetchedEpoch (some t0) (msg := "b's poll went through")
  TestM.assert (w.log.any (·.startsWith "[usage] claude/a:")) (msg := s!"and logged: {w.log}")

@[test]
def refreshAll_spendsNothingWhenPollingIsOffOrThereIsNoSubscription : Test := do
  let (_, off) ← runFake (refreshAll (cfgWith ["a"] (pollUsage := false)) "claude")
    (worldAt [quietPoll])
  TestM.assertEqual off.probeCalls.size 0 (msg := "poll_usage: false spends no request")
  let (_, keyed) ← runFake (refreshAll (cfgWith [] (apiKeyLabels := ["k"])) "claude")
    (worldAt [quietPoll])
  TestM.assertEqual keyed.probeCalls.size 0 (msg := "an API-key source has no window to poll")

/-! ## Recording outcomes -/

@[test]
def markLimited_borrowsTheResetOfTheLimitThePollSawBinding : Test := do
  let x : Fake.M Unit := do
    let _ ← refresh (cfgWith ["a"]) "claude" "a"
    Fake.advance 60
    markLimited "claude" "a" none "the agent reported a usage limit"
  let (_, w) ← runFake x (worldAt [weekSpent])
  TestM.assertEqual ((stateIn w "a").blocks.map (·.untilEpoch)) #[some (t0 + 2 * 86400)]
    (msg := "the block lifts when the polled week resets, not after the default hour")

@[test]
def markLimited_withNothingToGoOnFallsBackToTheDefault : Test := do
  let (_, w) ← runFake (markLimited "claude" "a" (some "claude-opus-5") "hit") (worldAt)
  TestM.assertEqual ((stateIn w "a").blocks.map (·.untilEpoch))
    #[some (t0 + defaultBackoffSecs)]
  let hint := secsToIso8601 (t0 + 7200)
  let (_, w) ← runFake (markLimited "claude" "a" none "hit" (resetHint := some hint)) (worldAt)
  TestM.assertEqual ((stateIn w "a").blocks.map (·.untilEpoch)) #[some (t0 + 7200)]
    (msg := "a reset the agent reported wins")

@[test]
def markOk_throughTheStoreRetiresOnlyWhatTheRunDisproves : Test := do
  let x : Fake.M Unit := do
    markLimited "claude" "a" (some "Fable") "Fable week" (resetHint := some (secsToIso8601 (t0 + 86400)))
    markLimited "claude" "a" none "session"
    markOk "claude" "a" (some "claude-sonnet-5")
  let (_, w) ← runFake x (worldAt)
  TestM.assertEqual ((stateIn w "a").blocks.map (·.model)) #[some "Fable"]
    (msg := "a Sonnet run proves the session has room and nothing about Fable")

@[test]
def loadState_anUnreadableRowIsReportedAndReadAsBlank : Test := do
  let bad : Store.UsageSourceRow :=
    { backend := "claude", label := "a", fetched_epoch := some t0, limits := "{not json"
      blocks := "[]", last_used_tick := none, last_error := none, poll_after := none
      estimate := none }
  let (r, w) ← runFake (loadState "claude" "a") { worldAt with usageSources := #[bad] }
  TestM.assertEqual (r.map (·.fetchedEpoch)) (some none) (msg := "a blank state")
  TestM.assert (w.log.any fun l => (l.splitOn "state row unreadable").length > 1)
    (msg := s!"and a line saying why, log: {w.log}")

/-! ## Resolution -/

@[test]
def resolveLabel_failsOverAndThenReportsWhenEverySourceIsLimited : Test := do
  let cfg := cfgWith ["a", "b"]
  let resolve : Fake.M (Except String (Option String)) :=
    resolveLabel cfg "claude" [] none none none (refresh := false)
  let x : Fake.M (List (Except String (Option String))) := do
    markLimited "claude" "a" none "hit"
    let afterA ← resolve
    markLimited "claude" "b" none "hit"
    let afterB ← resolve
    Fake.advance (defaultBackoffSecs + 1)
    let later ← resolve
    return [afterA, afterB, later]
  let (r, w) ← runFake x (worldAt)
  match r with
  | some [afterA, afterB, later] =>
    TestM.assertEqual afterA.toOption (some (some "b")) (msg := "a is limited, so b")
    TestM.assert (match afterB with | .error _ => true | .ok _ => false)
      (msg := "with both limited there is nothing to run on")
    TestM.assertEqual later.toOption (some (some "a")) (msg := "and once the blocks lift, a again")
  | _ => TestM.fail "expected three resolutions"
  TestM.assertEqual w.probeCalls.size 0 (msg := "refresh := false spends no probe")

@[test]
def resolveLabel_aStaleSourceIsPolledFirst : Test := do
  let cfg := cfgWith ["a"]
  let (r, w) ← runFake (resolveLabel cfg "claude" [] none none none) (worldAt [weekSpent])
  TestM.assertEqual w.probeCalls.size 1 (msg := "never polled, so polled now")
  TestM.assert (match r with | some (.error _) => true | _ => false)
    (msg := "and the poll that says the week is spent is what refuses the task")

@[test]
def markUsed_distributeRoundRobinsWithinOneSecond : Test := do
  -- Every claim here lands in the same wall-clock second. The dispatch tick is in nanoseconds so
  -- that those claims still order (`nowDispatchTick`); this runs the real `markUsed` and
  -- `resolveLabel` against each other rather than simulating the tick.
  let cfg := cfgWith ["a", "b", "c"] (mode := .distribute)
  let claim : Fake.M String := do
    match ← resolveLabel cfg "claude" [] none none none (refresh := false) with
    | .ok (some l) => markUsed "claude" l; return l
    | _            => return "?"
  let (r, _) ← runFake (List.range 6 |>.mapM fun _ => claim) (worldAt)
  TestM.assertEqual r (some ["a", "b", "c", "a", "b", "c"])

/-! ## A resident's own accounts -/

/-- What a resident's session process resolves to, by the request its settings make
    (`Identity.sessionAuthRequest`), in a backend whose default pool is every account. -/
private def residentResolves (resident : Option Identity.ResidentSettings) :
    Fake.M (Except String (Option String)) :=
  let (sources, mode) := Identity.sessionAuthRequest resident
  resolveLabel (cfgWith ["personal", "lana", "kitsune"]) "claude" sources none mode none
    (refresh := false)

private def lanasResident : Identity.ResidentSettings :=
  { ((({} : Identity.ResidentSpec).settings {})) with authSources := ["lana", "kitsune"] }

@[test]
def resolveLabel_aResidentRunsOnlyOnItsOwnAccounts : Test := do
  let x : Fake.M (List (Except String (Option String))) := do
    let first ← residentResolves (some lanasResident)
    markLimited "claude" "lana" none "hit"
    let afterLana ← residentResolves (some lanasResident)
    markLimited "claude" "kitsune" none "hit"
    let afterBoth ← residentResolves (some lanasResident)
    -- The default pool still has `personal` free, and a resident naming nothing gets it.
    let plain ← residentResolves (some ((({} : Identity.ResidentSpec).settings {})))
    let session ← residentResolves none
    return [first, afterLana, afterBoth, plain, session]
  let (r, _) ← runFake x (worldAt)
  match r with
  | some [first, afterLana, afterBoth, plain, session] =>
    TestM.assertEqual first.toOption (some (some "lana")) (msg := "its first account, in order")
    TestM.assertEqual afterLana.toOption (some (some "kitsune")) (msg := "then its second")
    TestM.assert (match afterBoth with | .error _ => true | .ok _ => false)
      (msg := "with both spent it waits, rather than taking the free default account")
    TestM.assertEqual plain.toOption (some (some "personal"))
      (msg := "a resident without the field runs on the default pool, as before")
    TestM.assertEqual session.toOption (some (some "personal")) (msg := "and so does a chat")
  | _ => TestM.fail "expected five resolutions"

@[test]
def resolveLabel_aResidentsModeIsHonoured : Test := do
  let distributing := { lanasResident with authMode := some .distribute }
  let claim : Fake.M String := do
    match ← residentResolves (some distributing) with
    | .ok (some l) => markUsed "claude" l; return l
    | _            => return "?"
  let (r, _) ← runFake (List.range 4 |>.mapM fun _ => claim) (worldAt)
  TestM.assertEqual r (some ["lana", "kitsune", "lana", "kitsune"])
    (msg := "distribute spreads its turns over its accounts, and never onto another")

end OrchestraTest.UsageEffects
