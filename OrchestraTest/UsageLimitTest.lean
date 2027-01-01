import OrchestraTest.TestM
import Orchestra

open Lean (Json)
open Orchestra
open Orchestra.Usage

/-!
# Usage-limit monitoring

Everything here is the part of the subsystem that runs without a clock, a config, or a network:
timestamp parsing, the availability verdict for a given `(source, model)`, and source selection.
The paths that do need those — polling, persistence — are thin wrappers over these.
-/

deriving instance DecidableEq for LimitKind
deriving instance DecidableEq for AuthMode

/-! ## Timestamps

The endpoint and orchestra itself write reset times in different formats; comparing them as
strings gives the wrong answer, which is what `parseIso8601` exists to prevent. -/

@[test]
def parseIso8601_utcEpoch : Test := do
  TestM.assertEqual (parseIso8601 "1970-01-01T00:00:00Z") (some 0) (msg := "the epoch itself")
  TestM.assertEqual (parseIso8601 "2026-07-22T00:00:00Z") (some 1784678400)
    (msg := "a plain UTC timestamp")

@[test]
def parseIso8601_acceptsTheShapeTheEndpointActuallySends : Test := do
  -- Fractional seconds and a numeric offset, exactly as `/api/oauth/usage` writes them.
  let withFraction := parseIso8601 "2026-07-22T18:59:59.573616+00:00"
  let plain        := parseIso8601 "2026-07-22T18:59:59Z"
  TestM.assertEqual withFraction plain
    (msg := "fractional seconds and +00:00 agree with the plain UTC spelling")

@[test]
def parseIso8601_appliesTheOffset : Test := do
  -- 12:00 at +02:00 is 10:00 UTC; an offset read as UTC would be two hours wrong, which is
  -- exactly long enough to dispatch into a limit that has not actually reset.
  TestM.assertEqual (parseIso8601 "2026-07-22T12:00:00+02:00")
    (parseIso8601 "2026-07-22T10:00:00Z") (msg := "+02:00 shifts back two hours")
  TestM.assertEqual (parseIso8601 "2026-07-22T12:00:00-0530")
    (parseIso8601 "2026-07-22T17:30:00Z") (msg := "-0530, no colon, shifts forward")

@[test]
def parseIso8601_rejectsRatherThanGuesses : Test := do
  -- A timestamp we cannot read must not come back as `some 0`: that is in the past, and a limit
  -- with a past reset time reads as "already expired".
  TestM.assertEqual (parseIso8601 "not a timestamp") none (msg := "garbage")
  TestM.assertEqual (parseIso8601 "") none (msg := "empty")
  TestM.assertEqual (parseIso8601 "2026-13-01T00:00:00Z") none (msg := "month 13")
  TestM.assertEqual (parseIso8601 "2026-07-22") none (msg := "date with no time")

@[test]
def secsToIso8601_roundTripsThroughParse : Test := do
  -- The headers report resets as epoch seconds; `Limit.resetsAt` is a string every consumer
  -- re-parses with `parseIso8601`. Formatting then parsing must return the original instant, or a
  -- reset time silently shifts.
  for e in [0, 1784867400, 1785351600, 1000000000, 1609459199] do
    TestM.assertEqual (parseIso8601 (secsToIso8601 e)) (some e)
      (msg := s!"round-trips {e}")

@[test]
def secsToIso8601_knownInstant : Test := do
  -- 2026-07-24T00:00:00Z is a fixed anchor: if the civil-date arithmetic drifts, this catches it.
  TestM.assertEqual (secsToIso8601 1784851200) "2026-07-24T00:00:00Z"
    (msg := "epoch 1784851200 is midnight UTC on 2026-07-24")

/-! ## Reading limits from rate-limit headers

The headers carry the same numbers the endpoint body would, but as a fraction plus an epoch reset.
This is the live source now that a `setup-token` cannot reach `/api/oauth/usage`. -/

private def sampleHeaders : Array (String × String) := #[
  ("anthropic-ratelimit-unified-5h-status", "allowed"),
  ("anthropic-ratelimit-unified-5h-utilization", "0.02"),
  ("anthropic-ratelimit-unified-5h-reset", "1784867400"),
  ("anthropic-ratelimit-unified-7d-status", "rejected"),
  ("anthropic-ratelimit-unified-7d-utilization", "1"),
  ("anthropic-ratelimit-unified-7d-reset", "1785351600"),
  ("content-type", "application/json")
]

@[test]
def parseUnifiedHeaders_readsBothWindows : Test := do
  let ls := parseUnifiedHeaders sampleHeaders
  TestM.assertEqual ls.size 2 (msg := "session and weekly-all")
  match ls.find? (·.kind == .session) with
  | none   => TestM.fail "expected a session limit"
  | some l =>
    TestM.assertEqual l.percent 2 (msg := "0.02 fraction becomes 2 percent")
    TestM.assert (!l.isActive) (msg := "an allowed window is not binding")
    TestM.assertEqual (l.resetsAt.bind parseIso8601) (some 1784867400)
      (msg := "reset epoch survives the format/parse round-trip")
  match ls.find? (·.kind == .weeklyAll) with
  | none   => TestM.fail "expected a weekly_all limit"
  | some l =>
    TestM.assertEqual l.percent 100 (msg := "1.0 fraction is 100 percent")
    TestM.assert l.isActive (msg := "a rejected window binds")
    TestM.assertEqual l.severity "critical" (msg := "100% is critical")

@[test]
def parseUnifiedHeaders_bindsARejectedWindowThatIsStillInTheFuture : Test := do
  -- The end-to-end point: a rejected window with a future reset must read as binding, so the
  -- availability check blocks the source until it lifts.
  let now := 1785000000
  let ls := parseUnifiedHeaders sampleHeaders
  let st : SourceState := { backend := "b", label := "l", limits := ls }
  match availabilityOf st none now with
  | .blocked u _ => TestM.assertEqual u (some 1785351600) (msg := "blocked until the 7d reset")
  | .available   => TestM.fail "a rejected weekly window should block the source"

/-- The same account a few days earlier: the weekly window is deep enough into its budget that the
    server flags it, but every request is still being served. -/
private def warningHeaders : Array (String × String) := #[
  ("anthropic-ratelimit-unified-5h-status", "allowed"),
  ("anthropic-ratelimit-unified-5h-utilization", "0.02"),
  ("anthropic-ratelimit-unified-5h-reset", "1784867400"),
  ("anthropic-ratelimit-unified-7d-status", "allowed_warning"),
  ("anthropic-ratelimit-unified-7d-utilization", "0.78"),
  ("anthropic-ratelimit-unified-7d-reset", "1785351600")
]

/-- `warningHeaders` with the 7d window's status replaced. -/
private def withWeeklyStatus (status : String) : Array (String × String) :=
  warningHeaders.map fun (k, value) =>
    if k == "anthropic-ratelimit-unified-7d-status" then (k, status) else (k, value)

@[test]
def parseUnifiedHeaders_aWarnedWindowIsNotBinding : Test := do
  -- A window the server is warning about is still a window the server is serving. Reading the
  -- warning as a rejection idled the account at 78% for the rest of the week.
  let now := 1785000000
  let ls := parseUnifiedHeaders warningHeaders
  match ls.find? (·.kind == .weeklyAll) with
  | none   => TestM.fail "expected a weekly_all limit"
  | some l =>
    TestM.assertEqual l.percent 78 (msg := "0.78 fraction becomes 78 percent")
    TestM.assertEqual l.severity "warning" (msg := "78% is a warning")
    TestM.assert (!l.isActive) (msg := "a warned window is not binding")
  let st : SourceState := { backend := "b", label := "l", limits := ls }
  TestM.assert (availabilityOf st none now).isAvailable
    (msg := "a source under its weekly cap stays available")

@[test]
def parseUnifiedHeaders_anUnrecognisedStatusIsNotBinding : Test := do
  -- The endpoint already ships states this code has never heard of. One of them appearing must
  -- not idle the account: an actual refusal is caught by `markLimited` when a run hits it.
  match (parseUnifiedHeaders (withWeeklyStatus "queueing")).find? (·.kind == .weeklyAll) with
  | none   => TestM.fail "expected a weekly_all limit"
  | some l => TestM.assert (!l.isActive) (msg := "an unknown status is usable, not exhausted")

@[test]
def parseUnifiedHeaders_aRejectionBindsBelowTheLine : Test := do
  -- The status is the only fail-closed signal the poll has that is not the percentage, so it has
  -- to be pinned on its own: every other rejected fixture here is also at 100%, and would pass
  -- with the status ignored entirely. Casing and a `rejected_…` spelling are rejections too.
  for reported in ["rejected", "REJECTED", "rejected_weekly"] do
    match (parseUnifiedHeaders (withWeeklyStatus reported)).find? (·.kind == .weeklyAll) with
    | none   => TestM.fail "expected a weekly_all limit"
    | some l => TestM.assert l.isActive (msg := s!"{reported} at 78% still binds")

@[test]
def parseUnifiedHeaders_anAbsentStatusIsAllowed : Test := do
  -- A window that reports a utilisation but no status at all is served, not withheld.
  let hs := warningHeaders.filter (·.1 != "anthropic-ratelimit-unified-7d-status")
  match (parseUnifiedHeaders hs).find? (·.kind == .weeklyAll) with
  | none   => TestM.fail "expected a weekly_all limit"
  | some l => TestM.assert (!l.isActive) (msg := "no status header means allowed")

@[test]
def parseUnifiedHeaders_hundredPercentBindsWhateverTheStatusSays : Test := do
  -- The percentage is the backstop: a window reported as full binds even when the status field
  -- says something reassuring.
  let hs := warningHeaders.map fun (k, value) =>
    if k == "anthropic-ratelimit-unified-7d-utilization" then (k, "1") else (k, value)
  match (parseUnifiedHeaders hs).find? (·.kind == .weeklyAll) with
  | none   => TestM.fail "expected a weekly_all limit"
  | some l => TestM.assert l.isActive (msg := "100% binds regardless of status")

@[test]
def parseUnifiedHeaders_emptyWhenNoUnifiedHeaders : Test := do
  -- A response with no unified headers (a transport error page) yields nothing, and the caller
  -- reads the status instead of inventing limits.
  TestM.assert (parseUnifiedHeaders #[("content-type", "text/html")]).isEmpty
    (msg := "no unified headers, no limits")

/-! ## Parsing the endpoint payload -/

/-- The response shape observed from `GET /api/oauth/usage`, trimmed to the fields read here:
    a session limit well under the line, a weekly total in warning, and a weekly limit scoped to
    one model family that is exhausted. -/
private def sampleBody : String := r#"{
  "five_hour": {"utilization": 3, "resets_at": "2026-07-22T04:29:59.573594+00:00"},
  "seven_day": {"utilization": 75, "resets_at": "2026-07-22T18:59:59.573616+00:00"},
  "seven_day_opus": null,
  "tangelo": null,
  "limits": [
    {"kind": "session", "group": "session", "percent": 3, "severity": "normal",
     "resets_at": "2026-07-22T04:29:59.573594+00:00", "scope": null, "is_active": false},
    {"kind": "weekly_all", "group": "weekly", "percent": 75, "severity": "warning",
     "resets_at": "2026-07-22T18:59:59.573616+00:00", "scope": null, "is_active": false},
    {"kind": "weekly_scoped", "group": "weekly", "percent": 100, "severity": "critical",
     "resets_at": "2026-07-22T18:59:59.573865+00:00",
     "scope": {"model": {"id": null, "display_name": "Fable"}, "surface": null},
     "is_active": true}
  ]
}"#

@[test]
def parseUtilization_readsEveryLimitAndItsScope : Test := do
  match parseUtilization sampleBody with
  | .error e => TestM.fail s!"expected the sample payload to parse: {e}"
  | .ok ls =>
    TestM.assertEqual ls.size 3 (msg := "all three limits")
    match ls.find? (·.kind == .weeklyScoped) with
    | none => TestM.fail "expected a weekly_scoped limit"
    | some l =>
      TestM.assertEqual l.scopeModel (some "Fable") (msg := "scope.model.display_name is lifted")
      TestM.assertEqual l.percent 100 (msg := "percent")
      TestM.assert l.isActive (msg := "is_active")

@[test]
def parseUtilization_survivesUnknownKinds : Test := do
  -- The endpoint already ships kinds this code has never heard of. One of them must not cost us
  -- the limits we *do* understand.
  let body := r#"{"limits":[
    {"kind":"nimbus_quill","percent":10,"is_active":false},
    {"kind":"session","percent":50,"is_active":false}]}"#
  match parseUtilization body with
  | .error e => TestM.fail s!"unknown kinds should not fail the document: {e}"
  | .ok ls =>
    TestM.assertEqual ls.size 2 (msg := "both kept")
    TestM.assertEqual (ls[0]!.kind) (LimitKind.other "nimbus_quill") (msg := "kept verbatim")

@[test]
def parseUtilization_fallsBackToTheLegacyShape : Test := do
  -- A response with no `limits` array still has to yield something usable.
  let body := r#"{"five_hour":{"utilization":100,"resets_at":"2026-07-22T04:00:00Z"},
                  "seven_day":{"utilization":20,"resets_at":"2026-07-29T04:00:00Z"}}"#
  match parseUtilization body with
  | .error e => TestM.fail s!"legacy shape should parse: {e}"
  | .ok ls =>
    TestM.assertEqual ls.size 2 (msg := "both legacy windows")
    match ls.find? (·.kind == .session) with
    | none   => TestM.fail "expected a session limit"
    | some l => TestM.assert l.isActive (msg := "100% is treated as binding")

@[test]
def parseUtilization_acceptsTheOnDiskCacheShape : Test := do
  -- Claude Code stores the same payload nested under "utilization"; accepting both means a
  -- hand-pasted cache file can be used to reason about a state that is hard to reproduce live.
  let body := "{\"fetchedAtMs\":1,\"utilization\":" ++ sampleBody ++ "}"
  match parseUtilization body with
  | .error e => TestM.fail s!"nested shape should parse: {e}"
  | .ok ls   => TestM.assertEqual ls.size 3 (msg := "unwrapped and read")

/-! ## Poll failures

What the poller tells its operator when the endpoint says no. -/

@[test]
def statusError_separates401From403 : Test := do
  -- The endpoint answers a token it does not accept with 401, so only 401 may be reported as an
  -- expiry. A 403 is a token that authenticated and was then declined for this endpoint — it
  -- still runs agents, and calling it expired sends its owner to rotate the wrong thing.
  let body := r#"{"type":"error","error":{"type":"permission_error","message":"Not authorized"}}"#
  match statusError 403 body with
  | none   => TestM.fail "403 is a failure"
  | some e =>
    let m := e.message
    TestM.assert (m.contains "Not authorized") (msg := "the server's own explanation survives")
    TestM.assert (!(m.contains "expire")) (msg := "a 403 is not reported as an expiry")
  match statusError 401 "{\"error\":{\"message\":\"Invalid bearer token\"}}" with
  | none   => TestM.fail "401 is a failure"
  | some e =>
    TestM.assert (e.message.contains "expired") (msg := "401 is the expired-or-revoked case")

@[test]
def statusError_passesThroughTheOtherOutcomes : Test := do
  TestM.assert (statusError 200 sampleBody).isNone (msg := "200 is not an error")
  -- 429 is not classified here: `fetchUtilization` intercepts it to read `retry-after`, so
  -- `statusError` only reaches it as a generic non-2xx if the caller ever fell through.
  match statusError 429 "" with
  | some (.other m) => TestM.assert (m.contains "429") (msg := "reported as a plain HTTP failure")
  | _ => TestM.fail "429 should still be some failure"
  match statusError 500 "" with
  | some (.other m) =>
    TestM.assert (m.contains "no response body")
      (msg := "an empty body says so rather than trailing off")
  | _ => TestM.fail "expected a plain reported failure"

/-! ## Backing off

`/api/oauth/usage` allows on the order of five requests before answering `429` with a
`retry-after`, and every polling site in orchestra shares that one budget. What is testable
without a network is the reading of the response that says so, and the backoff derived from it. -/

/-- A `429` exactly as curl's `-D -` writes it: CRLF throughout, headers, a blank line, body. -/
private def rateLimitedDump : String :=
  "HTTP/2 429\r\nretry-after: 300\r\nContent-Type: application/json\r\ncf-ray: a1f9\r\n\r\n" ++
  "{\n  \"error\": {\"type\": \"rate_limit_error\"}\n}"

@[test]
def splitHeaders_separatesTheDumpFromTheBody : Test := do
  let (headers, body) := Utils.Http.splitHeaders rateLimitedDump
  TestM.assertEqual (Utils.Http.header? headers "Retry-After") (some "300")
    (msg := "found however the caller spells it")
  TestM.assertEqual (Utils.Http.header? headers "content-type") (some "application/json")
    (msg := "a value containing no colon")
  TestM.assertEqual (Utils.Http.header? headers "x-absent") none (msg := "absent stays absent")
  TestM.assert (body.startsWith "{") (msg := "the body survives intact")
  TestM.assert ((body.splitOn "rate_limit_error").length > 1) (msg := "…all of it")

@[test]
def splitHeaders_keepsTheLastBlockAndABlankLineInTheBody : Test := do
  -- A proxy answers CONNECT before the real response, so two header blocks arrive. Reading the
  -- first would report the proxy's status headers as the endpoint's.
  let dump := "HTTP/1.1 200 Connection established\r\n\r\n" ++ rateLimitedDump
  let (headers, _) := Utils.Http.splitHeaders dump
  TestM.assertEqual (Utils.Http.header? headers "retry-after") (some "300")
    (msg := "the real block wins")
  -- A body with a blank line in it must not be mistaken for a header boundary; only a block
  -- that starts with a status line is one.
  let withGap := "HTTP/2 200\r\ncontent-type: text/plain\r\n\r\nfirst\n\nsecond"
  TestM.assertEqual (Utils.Http.splitHeaders withGap).2 "first\n\nsecond"
    (msg := "the body is not re-split at its own blank line")
  -- …and a body that opens with something that reads like a status line is still a body: only
  -- an informational block or a proxy's CONNECT answer precedes the real response.
  let echoed := "HTTP/2 200\r\ncontent-type: text/plain\r\n\r\nHTTP/1.1 500\r\n\r\nnot a header"
  TestM.assertEqual (Utils.Http.header? (Utils.Http.splitHeaders echoed).1 "content-type")
    (some "text/plain") (msg := "the real block is not skipped for one quoted in the body")

@[test]
def splitHeaders_toleratesOutputThatIsAllBody : Test := do
  -- Nothing forces a caller to have asked for headers; the body must come back untouched.
  TestM.assertEqual (Utils.Http.splitHeaders "{\"ok\":true}").2 "{\"ok\":true}"
    (msg := "no dump, no change")

@[test]
def retryAfter_isReadOnlyWhenItIsACountOfSeconds : Test := do
  TestM.assertEqual (retryAfterSecs #[("retry-after", "300")]) (some 300) (msg := "a delta")
  TestM.assertEqual (retryAfterSecs #[("retry-after", "Wed, 22 Jul 2026 18:59:59 GMT")]) none
    (msg := "the date form is not mistaken for a number")
  TestM.assertEqual (retryAfterSecs #[("cf-ray", "a1f9")]) none (msg := "no header at all")

@[test]
def backoff_honoursTheServerAndFloorsIt : Test := do
  TestM.assertEqual (FetchError.rateLimited (some 300)).backoffSecs 300
    (msg := "what the server asked for")
  TestM.assertEqual (FetchError.rateLimited none).backoffSecs pollBackoffSecs
    (msg := "no retry-after ⇒ the observed default")
  -- A `retry-after: 0` would otherwise mean "retry now", and the next request would earn the
  -- same 429: the point of the backoff is that asking again immediately cannot work.
  TestM.assertEqual (FetchError.rateLimited (some 0)).backoffSecs errorBackoffSecs
    (msg := "floored")

@[test]
def backoff_appliesToOrdinaryFailuresToo : Test := do
  -- The one that used to be missing. A failed poll leaves `fetchedEpoch` untouched, so the
  -- source reads as stale forever after; with no backoff the claim path re-polls it on every
  -- tick and spends the endpoint's whole budget answering a blip.
  TestM.assertEqual (FetchError.other "curl failed (exit 6)").backoffSecs errorBackoffSecs
    (msg := "a network failure is throttled as well")
  TestM.assert (errorBackoffSecs > 0) (msg := "…by something, at least")

@[test]
def pollInterval_leavesRoomUnderTheEndpointBudget : Test := do
  -- The claim path's freshness TTL is this same constant, which is what makes it a fallback
  -- rather than a second poller: while the daemon is up nothing else ever reaches the network.
  -- Five requests per five minutes is the observed ceiling; one per source per interval, plus
  -- the occasional manual `orchestra usage`, has to fit under it.
  TestM.assert (pollIntervalSecs ≥ 60) (msg := "at most one request per source per minute")

/-! ## Availability

The point of the whole subsystem: a limit scoped to one model family must not idle the account
for every other model. -/

private def now : Int := 1784678400            -- 2026-07-22T00:00:00Z
private def later : String := "2026-07-23T00:00:00Z"
private def earlier : String := "2026-07-21T00:00:00Z"

private def scopedExhausted : SourceState :=
  { backend := "claude", label := "main"
    limits := #[
      { kind := .session, percent := 10, resetsAt := some later },
      { kind := .weeklyScoped, percent := 100, severity := "critical"
        resetsAt := some later, scopeModel := some "Fable", isActive := true }] }

@[test]
def availability_scopedLimitBlocksOnlyItsOwnModel : Test := do
  TestM.assert (availabilityOf scopedExhausted (some "claude-fable-5") now
      |>.isAvailable |> not)
    (msg := "a Fable task is blocked by the exhausted Fable limit")
  TestM.assert ((availabilityOf scopedExhausted (some "claude-sonnet-5") now).isAvailable)
    (msg := "a Sonnet task on the same account still runs")

@[test]
def availability_unknownModelIsNotBlockedByAScopedLimit : Test := do
  -- Deliberate: a task that names no model would otherwise be blocked by every scoped limit,
  -- idling the account for a week. A task that really does hit the limit is recorded by
  -- `markLimited`, which is the accurate signal.
  TestM.assert ((availabilityOf scopedExhausted none now).isAvailable)
    (msg := "no model named ⇒ scoped limits do not apply")

@[test]
def availability_unscopedLimitBlocksEverything : Test := do
  let st : SourceState :=
    { backend := "claude", label := "main"
      limits := #[{ kind := .weeklyAll, percent := 100, resetsAt := some later, isActive := true }] }
  TestM.assert (!(availabilityOf st (some "claude-sonnet-5") now).isAvailable)
    (msg := "an account-wide limit blocks a named model")
  TestM.assert (!(availabilityOf st none now).isAvailable)
    (msg := "and blocks an unnamed one too")

@[test]
def availability_expiredLimitIsNotBinding : Test := do
  let st : SourceState :=
    { backend := "claude", label := "main"
      limits := #[{ kind := .weeklyAll, percent := 100, resetsAt := some earlier, isActive := true }] }
  TestM.assert ((availabilityOf st (some "claude-sonnet-5") now).isAvailable)
    (msg := "a limit whose reset time has passed no longer blocks")

@[test]
def availability_observedBlockOutranksAQuietPoll : Test := do
  -- A run that actually came back rate-limited is authoritative even when the last poll showed
  -- nothing wrong — the poll may simply predate the run.
  let st : SourceState :=
    { backend := "claude", label := "main"
      limits := #[{ kind := .session, percent := 5 }]
      blocks := #[{ untilEpoch := some (now + 3600), reason := "agent reported a usage limit" }] }
  TestM.assert (!(availabilityOf st (some "claude-opus-4-8") now).isAvailable)
    (msg := "the recorded hit blocks")
  let expired : SourceState := { st with blocks := #[{ st.blocks[0]! with untilEpoch := some (now - 1) }] }
  TestM.assert ((availabilityOf expired (some "claude-opus-4-8") now).isAvailable)
    (msg := "and stops blocking once its window passes")

@[test]
def availability_observedBlockCanItselfBeScoped : Test := do
  let st : SourceState :=
    { backend := "claude", label := "main"
      blocks := #[{ untilEpoch := some (now + 3600), model := some "claude-opus-4-8"
                    reason := "agent reported a usage limit" }] }
  TestM.assert (!(availabilityOf st (some "claude-opus-4-8") now).isAvailable)
    (msg := "blocks the model that hit it")
  TestM.assert ((availabilityOf st (some "claude-sonnet-5") now).isAvailable)
    (msg := "but not a different one")

@[test]
def availability_twoScopesAreTwoBlocks : Test := do
  -- The case a single block slot could not hold: an account that is out of Fable for the week
  -- and out of its session window for the hour. Both are true, and the one that expires first
  -- must not take the other with it.
  let st : SourceState :=
    { backend := "claude", label := "main"
      blocks := #[
        { untilEpoch := some (now + 604800), model := some "Fable", reason := "Fable limit" },
        { untilEpoch := some (now + 3600), reason := "session limit" }] }
  TestM.assert (!(availabilityOf st (some "claude-sonnet-5") now).isAvailable)
    (msg := "the account-wide block covers a model the scoped one does not")
  let later := now + 7200
  TestM.assert ((availabilityOf st (some "claude-sonnet-5") later).isAvailable)
    (msg := "once the session window passes, Sonnet is runnable again")
  TestM.assert (!(availabilityOf st (some "claude-fable-5") later).isAvailable)
    (msg := "but Fable is still blocked, and was not forgotten with the session block")

@[test]
def availability_reportsTheBlockThatLiftsLast : Test := do
  -- Two blocks can cover one model now. Naming the earlier reset would send the caller back at
  -- a time the source is still shut, to be turned away and made to wait again.
  let st : SourceState :=
    { backend := "claude", label := "main"
      blocks := #[
        { untilEpoch := some (now + 3600), reason := "session limit" },
        { untilEpoch := some (now + 604800), model := some "Fable", reason := "Fable limit" }] }
  let reportedReset (s : SourceState) : Option (Option Int) :=
    match availabilityOf s (some "claude-fable-5") now with
    | .available   => none
    | .blocked u _ => some u
  TestM.assertEqual (reportedReset st) (some (some (now + 604800)))
    (msg := "the later of the two applicable resets is the one reported")
  -- Order in the array must not decide it.
  TestM.assertEqual (reportedReset { st with blocks := st.blocks.reverse })
    (some (some (now + 604800)))
    (msg := "and the answer does not depend on insertion order")

@[test]
def availability_aBlockWithNoExpiryOutlastsOneWithAnExpiry : Test := do
  let st : SourceState :=
    { backend := "claude", label := "main"
      blocks := #[
        { untilEpoch := some (now + 3600), reason := "session limit" },
        { untilEpoch := none, reason := "an observed hit with no reported reset" }] }
  match availabilityOf st (some "claude-fable-5") now with
  | .available   => TestM.fail "an open-ended block still blocks"
  | .blocked u r => do
    TestM.assertEqual u none (msg := "no reset time is reported, because there is none to report")
    TestM.assertEqual r "an observed hit with no reported reset"
      (msg := "the reason is the open-ended one, not the window that will pass")

@[test]
def markOk_retiresOnlyWhatTheRunDisproves : Test := do
  -- `markOk`'s filter, exercised directly so the interesting case needs no disk. A completed
  -- Sonnet run proves the account-wide window has passed and proves nothing about Fable; the
  -- Fable block has to survive, or the next Fable task rediscovers the limit by hitting it.
  let blocks : Array Block := #[
    { untilEpoch := some (now + 604800), model := some "Fable", reason := "Fable limit" },
    { untilEpoch := some (now + 3600), reason := "session limit" }]
  let afterSonnet := blocks.filter fun b => blockIsLive b now && !blockApplies b (some "claude-sonnet-5")
  TestM.assertEqual afterSonnet.size 1 (msg := "one block survives a Sonnet success")
  TestM.assertEqual (afterSonnet[0]!.model) (some "Fable")
    (msg := "and it is the Fable one")
  let afterFable := blocks.filter fun b => blockIsLive b now && !blockApplies b (some "claude-fable-5")
  TestM.assertEqual afterFable.size 0
    (msg := "a Fable success retires both the Fable block and the account-wide one")

@[test]
def markLimited_foldsASecondReadingInsteadOfReplacingIt : Test := do
  -- Workers run concurrently, so two tasks dispatched to one source before any block existed
  -- both report the same limit, and one may carry a reset time the other does not. The merge is
  -- what stops the later, less informed reading shortening a block the earlier one knew ran
  -- longer. Exercised as the pure fold `markLimited` performs, so no disk or clock is needed.
  let prior : Block :=
    { untilEpoch := some (now + 21600), model := some "Opus"
      reason := "weekly limit, reset reported by the agent" }
  -- The second reading: a bare rate-limit event with no reset, falling back to the hourly default.
  let fresh : Block :=
    { untilEpoch := some (now + 3600), model := some "claude-opus-4-8", reason := "usage limit" }
  let merged := mergeBlock fresh prior
  TestM.assertEqual merged.untilEpoch (some (now + 21600))
    (msg := "the guessed hour cannot shorten the reported six")
  TestM.assertEqual merged.model (some "Opus")
    (msg := "the broader spelling survives, or the block stops covering tasks asking for 'opus'")
  -- And the fold does not depend on which reading arrived first.
  TestM.assertEqual (mergeBlock prior fresh).model (some "Opus")
    (msg := "which way round the two readings arrive does not change the scope")
  TestM.assertEqual (mergeBlock prior fresh).untilEpoch (some (now + 21600))
    (msg := "nor the expiry")

@[test]
def mergeBlock_aScopeNarrowedByOrderWouldLoseCoverage : Test := do
  -- Why the broader spelling matters, stated as the thing that actually breaks.
  let broad : Block := { untilEpoch := some (now + 3600), model := some "Opus" }
  let narrow : Block := { untilEpoch := some (now + 3600), model := some "claude-opus-4-8" }
  TestM.assert (blockApplies broad (some "opus"))
    (msg := "a block scoped to the display name catches a task asking for the alias")
  TestM.assert (!(blockApplies narrow (some "opus")))
    (msg := "one scoped to the dated id does not")
  TestM.assert (blockApplies (mergeBlock narrow broad) (some "opus"))
    (msg := "so the merge must keep the broader of the two")

@[test]
def sameScope_reconcilesDisplayNameAndModelId : Test := do
  -- `markLimited` upserts by scope. The provider writes "Fable" and a task asks for
  -- "claude-fable-5"; read as different scopes they would accumulate as two blocks on one
  -- window, each expiring on its own schedule.
  TestM.assert (sameScope (some "Fable") (some "claude-fable-5"))
    (msg := "display name and model id are one scope")
  TestM.assert (sameScope (some "claude-fable-5") (some "Fable"))
    (msg := "and in the other order too")
  TestM.assert (sameScope none none) (msg := "account-wide matches account-wide")
  TestM.assert (!(sameScope none (some "Fable")))
    (msg := "account-wide is not the same window as a scoped one")
  TestM.assert (!(sameScope (some "Opus") (some "claude-fable-5")))
    (msg := "different families are different scopes")

@[test]
def sourceState_liftsALegacySingleBlock : Test := do
  -- State files written before blocks were a set carry one `"block"` object. Dropping it on
  -- upgrade would forget a live limit and send the next task into it.
  let legacy := "{\"backend\":\"claude\",\"label\":\"main\",\"limits\":[],\
    \"block\":{\"until_epoch\":1785351600,\"model\":\"Fable\",\"reason\":\"observed\"}}"
  match Json.parse legacy >>= fun j => (Lean.FromJson.fromJson? j : Except String SourceState) with
  | .error e => TestM.fail s!"a legacy state file should still parse: {e}"
  | .ok st   =>
    TestM.assertEqual st.blocks.size 1 (msg := "the single block is lifted into the set")
    TestM.assertEqual (st.blocks[0]!.model) (some "Fable") (msg := "with its scope intact")

@[test]
def sourceState_oneBadBlockDoesNotDropTheRest : Test := do
  -- Decoding the array as a whole would fail on the bad element, fall through to a `"block"`
  -- key that is not there, and forget every block the source had — leaving it looking runnable,
  -- which is the failure the migration exists to prevent, reached by another route.
  let mixed := "{\"backend\":\"claude\",\"label\":\"main\",\"limits\":[],\"blocks\":[\
    {\"until_epoch\":1785351600,\"model\":\"Fable\",\"reason\":\"observed\"},\
    \"not an object\",\
    {\"until_epoch\":1785351600,\"reason\":\"session\"}]}"
  match Json.parse mixed >>= fun j => (Lean.FromJson.fromJson? j : Except String SourceState) with
  | .error e => TestM.fail s!"a partly unreadable block list should still parse: {e}"
  | .ok st   =>
    TestM.assertEqual st.blocks.size 2 (msg := "the readable blocks survive the unreadable one")
    TestM.assertEqual (st.blocks[0]!.model) (some "Fable") (msg := "and keep their scopes")

@[test]
def sourceState_absentBlocksStayAbsent : Test := do
  -- The reason `Block`'s decoder rejects non-objects: `getObjValAs?` reads a missing key as
  -- `Json.null`, and a block with no expiry reads as "blocked forever".
  let bare := "{\"backend\":\"claude\",\"label\":\"main\",\"limits\":[]}"
  match Json.parse bare >>= fun j => (Lean.FromJson.fromJson? j : Except String SourceState) with
  | .error e => TestM.fail s!"a state file with no block should parse: {e}"
  | .ok st   => TestM.assertEqual st.blocks.size 0 (msg := "no block means no block")

@[test]
def modelMatchesScope_matchesAliasAndFullId : Test := do
  TestM.assert (modelMatchesScope "Opus" (some "claude-opus-4-8")) (msg := "dated id")
  TestM.assert (modelMatchesScope "Opus" (some "opus")) (msg := "bare alias")
  TestM.assert (!(modelMatchesScope "Opus" (some "claude-sonnet-5"))) (msg := "different family")
  TestM.assert (!(modelMatchesScope "Opus" none)) (msg := "no model named")

/-! ## Selection -/

private def candidate (label : String) (i : Nat) (avail : Availability)
    (session : Nat := 0) (lastUsed : Int := 0) (weekly : Nat := 0) (running : Nat := 0)
    (sessionResetIn weeklyResetIn : Option Int := none) : Candidate :=
  { label, availability := avail, lastUsed, index := i
    load := { sessionPct := session, weeklyPct := weekly, running, sessionResetIn, weeklyResetIn } }

@[test]
def chooseFrom_orderedTakesTheFirstUsableSource : Test := do
  let cs := #[
    candidate "primary" 0 (.blocked (some (now + 60)) "weekly_all at 100%"),
    candidate "secondary" 1 .available,
    candidate "tertiary" 2 .available]
  TestM.assertEqual (chooseFrom .ordered cs) (.ok "secondary")
    (msg := "falls through the limited one, stops at the first free one")

@[test]
def chooseFrom_distributePrefersTheLeastConsumed : Test := do
  let cs := #[
    candidate "heavy" 0 .available (session := 80),
    candidate "light" 1 .available (session := 10)]
  TestM.assertEqual (chooseFrom .distribute cs) (.ok "light")
    (msg := "a session window with no headroom loses regardless of order")

@[test]
def chooseFrom_distributeBreaksTiesByLeastRecentlyUsed : Test := do
  let cs := #[
    candidate "recent" 0 .available (session := 10) (lastUsed := now),
    candidate "stale"  1 .available (session := 10) (lastUsed := now - 600)]
  TestM.assertEqual (chooseFrom .distribute cs) (.ok "stale")
    (msg := "equal load ⇒ the one used longest ago")

@[test]
def chooseFrom_distributeSpendsTheWeekThatExpiresFirst : Test := do
  -- 30% used with the reset twelve hours out leaves 70% that is gone in twelve hours; 5% used
  -- with six days to go has all week to be spent. The first is the one to use now.
  let cs := #[
    candidate "fresh"    0 .available (weekly := 5)  (weeklyResetIn := some (6 * 86400)),
    candidate "expiring" 1 .available (weekly := 30) (weeklyResetIn := some (12 * 3600))]
  TestM.assertEqual (chooseFrom .distribute cs) (.ok "expiring")

@[test]
def chooseFrom_distributeWeighsTheWeekOnlyWhileTheSessionHasRoom : Test := do
  -- The same expiring week, on an account whose session window is nearly spent: another agent
  -- there would run into the session limit mid-run, so the week waits.
  let cs := #[
    candidate "fresh"    0 .available (weekly := 5)  (weeklyResetIn := some (6 * 86400)),
    candidate "expiring" 1 .available (weekly := 30) (weeklyResetIn := some (12 * 3600))
      (session := 75) (sessionResetIn := some (3 * 3600))]
  TestM.assertEqual (chooseFrom .distribute cs) (.ok "fresh")

@[test]
def chooseFrom_distributeCountsTheAgentsAlreadyRunning : Test := do
  -- Two accounts the last poll reports identically. One already has agents on it that the poll
  -- has not caught up with; it is the busier account, whatever the numbers say.
  let cs := #[
    candidate "busy" 0 .available (session := 10) (running := 2),
    candidate "idle" 1 .available (session := 10) (lastUsed := now)]
  TestM.assertEqual (chooseFrom .distribute cs) (.ok "idle")

@[test]
def headroom_aSessionAboutToResetTakesMoreAgents : Test := do
  -- Half a window used and ten minutes left: the agents run mostly into the next window, so four
  -- fit where, five hours from the reset, two would already be too many.
  let soon : Load := { sessionPct := 50, sessionResetIn := some 600, running := 3 }
  TestM.assert soon.hasHeadroom (msg := s!"projected {soon.sessionProjected}")
  let far : Load := { sessionPct := 50, sessionResetIn := some (5 * 3600), running := 3 }
  TestM.assert (!far.hasHeadroom) (msg := s!"projected {far.sessionProjected}")

/-- Choose repeatedly between fresh accounts, starting each winner's agent and never finishing
    one: the burst of claims between two polls, which see the same numbers every time. -/
private def simulateBurst (sources : List (String × Nat × Int)) (n : Nat) : List String :=
  Id.run do
    let mut running : List (String × Nat) := sources.map (·.1, 0)
    let mut picked : List String := []
    for round in List.range n do
      let cs := sources.zipIdx.toArray.map fun ((l, weekly, weeklyReset), i) =>
        ({ label := l, availability := .available, lastUsed := round, index := i
           load := { weeklyPct := weekly, weeklyResetIn := some weeklyReset
                     running := (running.find? (·.1 == l)).map (·.2) |>.getD 0 } } : Candidate)
      match chooseFrom .distribute cs 0 with
      | .error _ => pure ()
      | .ok winner =>
        picked := picked ++ [winner]
        running := running.map fun (l, k) => if l == winner then (l, k + 1) else (l, k)
    return picked

@[test]
def distribute_aBurstFillsAccountsInWeeklyOrderWithoutPilingOnOne : Test := do
  -- Urgency b > c > a. Each takes as many agents as its session window has projected room for —
  -- two, at the prior rate over a fresh five-hour window — and then the next one is used.
  TestM.assertEqual
    (simulateBurst [("a", 0, 7 * 86400), ("b", 10, 86400), ("c", 50, 3 * 86400)] 6)
    ["b", "b", "c", "c", "a", "a"]

/-! ## Learning the consumption rate -/

private def sessionReading (pct : Nat) (reset : Int) : Array Limit :=
  #[{ kind := .session, percent := pct, resetsAt := some (secsToIso8601 reset) }]

@[test]
def estimate_learnsTheSessionRateWhenAWindowCloses : Test := do
  let r1 := now + 5 * 3600
  -- Two agents, polled every five minutes for two hours: four agent-hours, over which the
  -- window rises by 40 points. That is 10 per agent-hour against a prior of 6.6.
  let mut e : Estimate := {}
  for k in List.range 25 do
    e := e.observe (sessionReading (k * 40 / 24) r1) 2 (now + k * 300)
  TestM.assert e.sessionRate.isNone (msg := "nothing is learned while the window is open")
  e := e.observe (sessionReading 0 (r1 + 5 * 3600)) 2 (now + 25 * 300)
  match e.sessionRate with
  | none   => TestM.fail "the closed window taught nothing"
  | some r =>
    let expected := (1 - rateLearningWeight) * defaultSessionRate + rateLearningWeight * 10
    TestM.assert ((r - expected).abs < 1e-6) (msg := s!"rate {r}, expected {expected}")

@[test]
def estimate_aGapInPollingIsNotChargedToTheAgentsSeen : Test := do
  -- Half an hour of two agents, then the daemon is down for two hours while the window rises to
  -- 60. The agents it could not see consumed that, so counting starts over at 60.
  let r1 := now + 5 * 3600
  let mut e : Estimate := {}
  for k in List.range 7 do
    e := e.observe (sessionReading k r1) 2 (now + k * 300)
  e := e.observe (sessionReading 60 r1) 2 (now + 6 * 300 + 7200)
  TestM.assertEqual e.session.startPct 60
  TestM.assert (e.session.agentSecs == 0) (msg := s!"agent time {e.session.agentSecs}")

@[test]
def estimate_aWindowWithTooLittleAgentTimeTeachesNothing : Test := do
  -- Usage from outside orchestra fills the window while no agent runs on it; there is no agent
  -- time to divide by, and the prior stays.
  let r1 := now + 5 * 3600
  let mut e : Estimate := {}
  for k in List.range 13 do
    e := e.observe (sessionReading (k * 8) r1) 0 (now + k * 300)
  e := e.observe (sessionReading 0 (r1 + 5 * 3600)) 0 (now + 13 * 300)
  TestM.assert e.sessionRate.isNone

@[test]
def estimate_oneWindowOfOutsideUsageMovesTheRateOnlySoFar : Test := do
  -- One agent for an hour while a person pushes the window to 50%: 50 per agent-hour, which is
  -- what one agent would never do. The sample is held to three times the prior.
  let r1 := now + 5 * 3600
  let mut e : Estimate := {}
  for k in List.range 13 do
    e := e.observe (sessionReading (k * 50 / 12) r1) 1 (now + k * 300)
  e := e.observe (sessionReading 0 (r1 + 5 * 3600)) 1 (now + 13 * 300)
  let expected := (1 - rateLearningWeight) * defaultSessionRate
    + rateLearningWeight * (defaultSessionRate * rateClampFactor)
  match e.sessionRate with
  | none   => TestM.fail "the window taught nothing"
  | some r => TestM.assert ((r - expected).abs < 1e-6) (msg := s!"rate {r}, expected {expected}")

@[test]
def estimate_aRateEasesBackWhenWindowsCloseWithoutAgents : Test := do
  -- A source whose learned rate keeps agents off it never gets the agent time to unlearn it;
  -- idle windows pull it back toward the prior instead.
  let r1 := now + 5 * 3600
  let mut e : Estimate := { sessionRate := some 19.8 }
  e := e.observe (sessionReading 10 r1) 0 now
  e := e.observe (sessionReading 0 (r1 + 5 * 3600)) 0 (now + 300)
  let expected := (1 - rateLearningWeight) * 19.8 + rateLearningWeight * defaultSessionRate
  match e.sessionRate with
  | none   => TestM.fail "the rate was forgotten"
  | some r => TestM.assert ((r - expected).abs < 1e-6) (msg := s!"rate {r}, expected {expected}")

@[test]
def estimate_aStoredEstimateMissingFieldsStillDecodes : Test := do
  -- What a row written by a build with fewer fields looks like to one with more.
  match Json.parse "{\"sessionRate\":8.5,\"session\":{\"reset\":1784696400}}" with
  | .error e => TestM.fail e
  | .ok j =>
    match (Lean.FromJson.fromJson? j : Except String Estimate) with
    | .error e => TestM.fail s!"did not decode: {e}"
    | .ok e =>
      TestM.assert (e.sessionRate == some 8.5) (msg := "the learned rate survives")
      TestM.assertEqual e.session.reset (some 1784696400)
      TestM.assertEqual e.session.startPct 0

/-- Choose repeatedly, stamping each winner the way `markUsed` does, and report the order.

    `tick` stands in for the dispatch clock. It is strictly increasing per selection because the
    real one is nanoseconds: the first two attempts at this used seconds and then milliseconds,
    and both let a burst of claims share a stamp — every source then ties, the index tiebreak
    fires every time, and `distribute` quietly collapses onto one account. -/
private def simulateDispatches (mode : AuthMode) (labels : List String) (n : Nat) : List String :=
  Id.run do
    let mut lastUsed : List (String × Int) := labels.map (·, 0)
    let mut picked : List String := []
    for round in List.range n do
      let cs := (labels.zipIdx).toArray.map fun (l, i) =>
        ({ label := l, availability := .available
           lastUsed := (lastUsed.find? (·.1 == l)).map (·.2) |>.getD 0
           index := i } : Candidate)
      match chooseFrom mode cs 0 with
      | .error _ => pure ()
      | .ok winner =>
        picked := picked ++ [winner]
        lastUsed := lastUsed.map fun (l, t) => if l == winner then (l, (round : Int) + 1) else (l, t)
    return picked

@[test]
def distribute_roundRobinsAcrossEquallyLoadedSources : Test := do
  TestM.assertEqual (simulateDispatches .distribute ["a", "b"] 6)
    ["a", "b", "a", "b", "a", "b"] (msg := "two sources alternate")
  TestM.assertEqual (simulateDispatches .distribute ["a", "b", "c"] 6)
    ["a", "b", "c", "a", "b", "c"] (msg := "three sources cycle")

@[test]
def ordered_staysOnTheFirstSource : Test := do
  -- The contrast that gives the test above its meaning: `ordered` must *not* rotate, however
  -- recently the first source was used.
  TestM.assertEqual (simulateDispatches .ordered ["a", "b"] 4)
    ["a", "a", "a", "a"] (msg := "ordered keeps using the first usable source")

@[test]
def chooseFrom_distributeSkipsLimitedSourcesEvenWhenIdle : Test := do
  -- An untouched but exhausted account has no load and has never been used, so it would win
  -- every tiebreak if availability were not checked first.
  let cs := #[
    candidate "exhausted" 0 (.blocked (some (now + 60)) "weekly_all at 100%"),
    candidate "usable"    1 .available (session := 90) (lastUsed := now)]
  TestM.assertEqual (chooseFrom .distribute cs) (.ok "usable")
    (msg := "availability is a gate, not a preference")

@[test]
def chooseFrom_reportsWhichSourceFreesUpFirst : Test := do
  -- With everything limited the caller is going to wait; the useful part of the message is how
  -- long, so the soonest reset is the one named.
  let cs := #[
    candidate "a" 0 (.blocked (some (now + 7200)) "weekly_all at 100%"),
    candidate "b" 1 (.blocked (some (now + 60)) "session at 100%")]
  match chooseFrom .ordered cs now with
  | .ok l    => TestM.fail s!"expected no source to be usable, got {l}"
  | .error e =>
    TestM.assert ((e.splitOn "b frees up in 1m").length > 1)
      (msg := s!"names the soonest source and when, got: {e}")
    TestM.assert ((e.splitOn "session at 100%").length > 1)
      (msg := s!"and says which limit is binding, got: {e}")

@[test]
def chooseFrom_noSourcesConfiguredIsItsOwnMessage : Test := do
  match chooseFrom .ordered #[] with
  | .ok l    => TestM.fail s!"expected an error, got {l}"
  | .error e =>
    TestM.assert ((e.splitOn "no authentication sources").length > 1)
      (msg := s!"distinguishes 'none configured' from 'all limited', got: {e}")

/-! ## Candidate resolution

Which labels a task is allowed to run on, given the three ways config can express it. -/

/-- The candidates `resolutionFor` yields, dropping the mode. Most of these tests are about
    which labels are offered, and the production callers all want both halves. -/
private def candidatesFor (cfg : AppConfig) (backend : String) (authSources : List String)
    (authSource : Option String) : List String :=
  (resolutionFor cfg backend authSources authSource none).1

private def cfgWithSources (labels : List String) (dflt : List String := [])
    (dfltMode : AuthMode := .ordered) (pollUsage : Bool := true) : AppConfig :=
  { appId := 1, privateKeyPath := ""
    agentAuthConfigs := #[{
      name := "claude"
      defaultAuthSources := dflt
      defaultAuthMode := dfltMode
      pollUsage
      authSources := labels.toArray.map fun l => { label := l, kind := .oauthToken "t" } }] }

@[test]
def candidatesFor_explicitListWins : Test := do
  let cfg := cfgWithSources ["a", "b", "c"] (dflt := ["a"])
  TestM.assertEqual (candidatesFor cfg "claude" ["b", "c"] (some "a")) ["b", "c"]
    (msg := "auth_sources beats both auth_source and the configured default")

@[test]
def candidatesFor_singleForcedLabelIsStillChecked : Test := do
  -- A pinned source gets one candidate rather than none, so a task pinned to an exhausted
  -- account waits like everything else instead of being dispatched into the wall.
  let cfg := cfgWithSources ["a", "b"]
  TestM.assertEqual (candidatesFor cfg "claude" [] (some "b")) ["b"]
    (msg := "auth_source yields exactly itself")

@[test]
def candidatesFor_fallsBackToConfiguredDefaults : Test := do
  TestM.assertEqual (candidatesFor (cfgWithSources ["a", "b"] (dflt := ["b"])) "claude" [] none)
    ["b"] (msg := "default_auth_source")
  TestM.assertEqual (candidatesFor (cfgWithSources ["only"]) "claude" [] none) ["only"]
    (msg := "a sole source needs no naming")

/-! ### The configured pool

A task that names nothing takes both the candidates and the mode from config. This is the only
way a concert step can reach more than one account: its YAML has no field to write the
candidates in. -/

@[test]
def resolutionFor_poolIsWalkedInTheConfiguredMode : Test := do
  let cfg := cfgWithSources ["a", "b"] (dflt := ["a", "b"]) (dfltMode := .distribute)
  let (candidates, mode) := resolutionFor cfg "claude" [] none none
  TestM.assertEqual candidates ["a", "b"] (msg := "a pooled default offers every member")
  -- A task that names no mode must not be read as asking for `ordered`: that is what every
  -- path with no auth field to fill carries, and under it `chooseFrom` takes the head every
  -- time — one account.
  TestM.assertEqual (mode == .distribute) true
    (msg := "the mode comes from the config the pool came from, not from the task")

@[test]
def resolutionFor_aTaskThatNamesItsOwnListKeepsItsOwnMode : Test := do
  let cfg := cfgWithSources ["a", "b"] (dflt := ["a", "b"]) (dfltMode := .distribute)
  let (candidates, mode) := resolutionFor cfg "claude" ["b", "a"] none (some .ordered)
  TestM.assertEqual candidates ["b", "a"] (msg := "an explicit list still wins over the pool")
  TestM.assertEqual (mode == .ordered) true
    (msg := "a task that brings its own list brings its own mode")

@[test]
def resolutionFor_anExplicitModeSurvivesTheConfiguredPool : Test := do
  -- `auth_mode` without `auth_sources` is a real combination: a listener action can set one and
  -- not the other, and `orchestra interactive --auth_mode` sets only the mode. The pool supplies
  -- the candidates there, but the mode the operator asked for is still the mode.
  let cfg := cfgWithSources ["a", "b"] (dflt := ["a", "b"]) (dfltMode := .ordered)
  let (candidates, mode) := resolutionFor cfg "claude" [] none (some .distribute)
  TestM.assertEqual candidates ["a", "b"] (msg := "still the pool's candidates")
  TestM.assertEqual (mode == .distribute) true
    (msg := "an explicitly named mode is not discarded by the pool")

@[test]
def resolutionFor_poolDropsLabelsTheBackendDoesNotConfigure : Test := do
  -- A typo'd pool member would otherwise *win* under distribute: nothing has been recorded
  -- against it, so it reads as the least-consumed source, and the task then dies in
  -- `resolveAuthEnv` against a source that does not exist instead of using the healthy one.
  let cfg := cfgWithSources ["work"] (dflt := ["work", "personl"]) (dfltMode := .distribute)
  TestM.assertEqual (candidatesFor cfg "claude" [] none) ["work"]
    (msg := "an unconfigured label is dropped from the pool")
  -- All of them unknown is not a pool at all; resolution declines and the existing error path
  -- reports it, rather than dispatching onto a label with no credentials behind it.
  let allBad := cfgWithSources ["work", "play"] (dflt := ["nope", "nada"])
  TestM.assertEqual (candidatesFor allBad "claude" [] none) []
    (msg := "a wholly unconfigured pool resolves to nothing")

@[test]
def resolutionFor_pinningStillPins : Test := do
  -- `"default_auth_source": "houyi"` parses to a one-element pool, so the pre-pool config keeps
  -- resolving to exactly that source whatever mode sits beside it.
  let cfg := cfgWithSources ["a", "b"] (dflt := ["b"]) (dfltMode := .distribute)
  TestM.assertEqual (candidatesFor cfg "claude" [] none) ["b"]
    (msg := "a single configured default is still a pin, not a pool")
  -- And an explicitly pinned task is never widened to the pool.
  let pooled := cfgWithSources ["a", "b"] (dflt := ["a", "b"]) (dfltMode := .distribute)
  TestM.assertEqual (candidatesFor pooled "claude" [] (some "a")) ["a"]
    (msg := "auth_source beats the pool")

@[test]
def candidatesFor_legacyConfigHasNothingToChooseBetween : Test := do
  -- No `agents` block at all: the flat-token config that predates named sources. Reporting
  -- "no candidates" rather than an error is what keeps those installs working.
  let cfg : AppConfig := { appId := 1, privateKeyPath := "" }
  TestM.assertEqual (candidatesFor cfg "claude" [] none) []
    (msg := "nothing named, nothing to select")
  -- Likewise when several sources exist but none was chosen: resolution declines rather than
  -- guessing, and `resolveAuthEnv` produces its "specify one" error.
  TestM.assertEqual (candidatesFor (cfgWithSources ["a", "b"]) "claude" [] none) []
    (msg := "ambiguous config is left to the existing error path")

/-! ## Spelling the default

One key carries both forms, so there is no second field to disagree with the first about what a
task that names nothing gets. -/

private def parseAuthConfig (json : String) : Except String AgentAuthConfig := do
  Lean.FromJson.fromJson? (← Lean.Json.parse json)

@[test]
def defaultAuthSource_stringStillParsesAsAPin : Test := do
  match parseAuthConfig "{\"name\":\"claude\",\"default_auth_source\":\"houyi\",\
                          \"auth_sources\":[]}" with
  | .error e => TestM.fail s!"fromJson: {e}"
  | .ok a =>
    TestM.assertEqual a.defaultAuthSources ["houyi"] (msg := "a bare string is a one-source pool")
    TestM.assertEqual (a.defaultAuthMode == .ordered) true (msg := "and the mode is irrelevant")

@[test]
def defaultAuthSource_listParsesAsAPool : Test := do
  match parseAuthConfig "{\"name\":\"claude\",\"default_auth_source\":[\"contact\",\"houyi\"],\
                          \"default_auth_mode\":\"distribute\",\"auth_sources\":[]}" with
  | .error e => TestM.fail s!"fromJson: {e}"
  | .ok a =>
    TestM.assertEqual a.defaultAuthSources ["contact", "houyi"] (msg := "both sources pooled")
    TestM.assertEqual (a.defaultAuthMode == .distribute) true (msg := "default_auth_mode read")

@[test]
def defaultAuthSource_malformedIsRejected : Test := do
  -- Swallowing this would leave the pool walking in `ordered` — pinned to its first member,
  -- which is the failure the pool exists to prevent — with nothing in the logs to say so.
  match parseAuthConfig "{\"name\":\"claude\",\"default_auth_source\":[\"a\",\"b\"],\
                          \"default_auth_mode\":\"distributed\",\"auth_sources\":[]}" with
  | .ok _    => TestM.fail "a misspelled default_auth_mode should not parse as ordered"
  | .error _ => TestM.assert true (msg := "typo in default_auth_mode is reported")

@[test]
def defaultAuthSource_malformedSourceIsRejected : Test := do
  match parseAuthConfig "{\"name\":\"claude\",\"default_auth_source\":7,\"auth_sources\":[]}" with
  | .ok _    => TestM.fail "a non-label default_auth_source should not parse as absent"
  | .error _ => TestM.assert true (msg := "malformed default_auth_source is reported")

@[test]
def defaultAuthSource_absentIsEmpty : Test := do
  match parseAuthConfig "{\"name\":\"claude\",\"auth_sources\":[]}" with
  | .error e => TestM.fail s!"fromJson: {e}"
  | .ok a =>
    -- Nothing configured, so the sole-source rule decides and an ambiguous config still errors.
    TestM.assert a.defaultAuthSources.isEmpty (msg := "no default configured")

/-! ## Opt-out of polling

Polling costs a probe request now, so a backend can turn it off and rely on observed hits. -/

@[test]
def pollUsage_defaultsToTrue : Test := do
  -- Absent from the config, polling stays on — no silent behaviour change for existing installs.
  match Lean.Json.parse "{\"name\":\"claude\",\"auth_sources\":[]}" with
  | .error e => TestM.fail s!"parse: {e}"
  | .ok j => match (Lean.FromJson.fromJson? j : Except String AgentAuthConfig) with
    | .error e => TestM.fail s!"fromJson: {e}"
    | .ok a    => TestM.assert a.pollUsage (msg := "omitted poll_usage defaults to true")

@[test]
def pollUsage_falseParses : Test := do
  match Lean.Json.parse "{\"name\":\"claude\",\"poll_usage\":false,\"auth_sources\":[]}" with
  | .error e => TestM.fail s!"parse: {e}"
  | .ok j => match (Lean.FromJson.fromJson? j : Except String AgentAuthConfig) with
    | .error e => TestM.fail s!"fromJson: {e}"
    | .ok a    => TestM.assert (!a.pollUsage) (msg := "poll_usage:false disables it")

@[test]
def pollingEnabled_readsTheBackendFlag : Test := do
  let on  := cfgWithSources ["a"]
  let off := cfgWithSources ["a"] (pollUsage := false)
  TestM.assert (pollingEnabled on "claude") (msg := "default on")
  TestM.assert (!pollingEnabled off "claude") (msg := "honours poll_usage:false")
  TestM.assert (pollingEnabled off "unknown")
    (msg := "an unconfigured backend is moot, not disabled")

/-! ## Detection

The classifier that decides a run was cut short by a limit rather than broken. -/

@[test]
def usageLimitError_matchesWhatTheCliActuallySays : Test := do
  -- Observed verbatim in a Claude Code transcript for a subscription limit. It contains none of
  -- the phrases the original pattern list looked for.
  TestM.assert (AgentDef.stdUsageLimitError 1
      "You've reached your Fable 5 limit. Run /usage-credits to continue or switch models.")
    (msg := "the subscription-limit wording is recognised")
  TestM.assert (AgentDef.stdUsageLimitError 1
      "{\"type\":\"rate_limit_error\",\"message\":\"This request would exceed your account's rate limit.\"}")
    (msg := "the API-key 429 body is recognised")


@[test]
def usageLimitError_doesNotFireOnOrdinaryOutput : Test := do
  TestM.assert (!(AgentDef.stdUsageLimitError 1 "error: could not resolve host api.github.com"))
    (msg := "a network failure is not a usage limit")
  TestM.assert (!(AgentDef.stdUsageLimitError 1 "added a rate limiter to the upload path"))
    (msg := "an agent discussing rate limiting is not a usage limit")
  TestM.assert (!(AgentDef.stdUsageLimitError 0 "You've reached your Fable 5 limit."))
    (msg := "a clean exit is not a usage limit whatever the text says")

@[test]
def rateLimitEvent_yieldsItsResetTime : Test := do
  -- Suppressed from the console, but the reset time it carries is what lets an observed hit be
  -- recorded with a real expiry instead of a default backoff.
  let line := r#"{"type":"rate_limit_event","rate_limit":{"status":"rejected","resets_at":"2026-07-22T18:59:59Z"}}"#
  match StreamFormat.parseEvent line with
  | some (.rateLimit st (some r)) =>
    TestM.assertEqual r "2026-07-22T18:59:59Z" (msg := "reset time found wherever it is nested")
    TestM.assertEqual st (some "rejected")
  | some (.rateLimit _ none) => TestM.fail "parsed the event but found no reset time"
  | _ => TestM.fail "expected a rateLimit event"

@[test]
def rateLimitEvent_withoutAResetTimeIsStillAnEvent : Test := do
  match StreamFormat.parseEvent r#"{"type":"rate_limit_event"}"# with
  | some (.rateLimit none none) => TestM.assert true
  | _ => TestM.fail "expected a rateLimit event with no status and no reset time"

/-- The shape Claude Code 2.1.302 sends: the payload under `rate_limit_info`, the reset as epoch
    seconds. -/
private def cliRateLimitLine (status : String) : String :=
  "{\"type\":\"rate_limit_event\",\"rate_limit_info\":{\"status\":\"" ++ status ++
  "\",\"resetsAt\":1784746799,\"rateLimitType\":\"five_hour\",\"overageStatus\":\"rejected\"," ++
  "\"isUsingOverage\":false},\"uuid\":\"u\",\"session_id\":\"s\"}"

@[test]
def rateLimitEvent_carriesEachStatus : Test := do
  for st in ["allowed", "allowed_warning", "rejected"] do
    match StreamFormat.parseEvent (cliRateLimitLine st) with
    | some (.rateLimit status reset) =>
      TestM.assertEqual status (some st) (msg := s!"status {st}, not overageStatus")
      TestM.assertEqual reset (some "2026-07-22T18:59:59Z")
        (msg := "epoch seconds restated as RFC 3339")
    | _ => TestM.fail s!"expected a rateLimit event for {st}"

@[test]
def rateLimitEvent_statusSurvivesTheLog : Test := do
  let ev := StreamFormat.Event.rateLimit (some "rejected") (some "2026-07-22T18:59:59Z")
  match (Lean.FromJson.fromJson? (Lean.ToJson.toJson ev) : Except String StreamFormat.Event) with
  | .ok (.rateLimit st r) =>
    TestM.assertEqual st (some "rejected")
    TestM.assertEqual r (some "2026-07-22T18:59:59Z")
  | _ => TestM.fail "expected the rateLimit event back"

@[test]
def rateLimitReached_onlyWhenRejected : Test := do
  -- #306: every event marked the source limited, and the CLI sends `allowed` ones after any turn.
  let now : Int := 1784740000
  let later := some "2026-07-22T18:59:59Z"
  TestM.assert (StreamFormat.rateLimitReached (some "rejected") later now) (msg := "rejected is a hit")
  TestM.assert (StreamFormat.rateLimitReached (some "rejected") none now)
    (msg := "with or without a reset time")
  TestM.assert (!StreamFormat.rateLimitReached (some "allowed") later now) (msg := "allowed is not")
  TestM.assert (!StreamFormat.rateLimitReached (some "allowed_warning") later now)
    (msg := "nor is a warning")
  TestM.assert (!StreamFormat.rateLimitReached (some "something_new") later now)
    (msg := "nor a status this does not know")

@[test]
def rateLimitReached_withoutAStatusNeedsAFutureReset : Test := do
  let now : Int := 1784740000
  TestM.assert (StreamFormat.rateLimitReached none (some "2026-07-22T18:59:59Z") now)
    (msg := "an older CLI's event naming a reset still ahead is a hit")
  TestM.assert (!StreamFormat.rateLimitReached none (some "2026-07-22T18:59:59Z") 1784746799)
    (msg := "one whose reset has passed is not")
  TestM.assert (!StreamFormat.rateLimitReached none none now) (msg := "nor one with no reset")
  TestM.assert (!StreamFormat.rateLimitReached none (some "soon") now)
    (msg := "nor one whose reset cannot be read")

/-! ## History

The graphs on the dashboard are drawn from windows rolled up out of polls, so the rules that
decide where one window ends and the next begins are what decides whether a graph is true.
`recordWindows` is pure, which is what makes every one of those rules reachable here: a window
rolling over, a poll landing after a gap in polling, a source that reports no reset time at all.
-/

private def sessionAt (percent : Nat) (resetsAt : Option String := none) : Limit :=
  { kind := .session, group := "session", percent, resetsAt }

private def weeklyAt (percent : Nat) (resetsAt : Option String := none) : Limit :=
  { kind := .weeklyAll, group := "weekly", percent, resetsAt }

/-- Two instants an hour apart, and the reset time of the window they are both inside. -/
private def t0 : Int := 1784851200                 -- 2026-07-24T00:00:00Z
private def t1 : Int := t0 + 3600
private def reset1 : String := "2026-07-24T04:00:00Z"
private def reset2 : String := "2026-07-24T09:00:00Z"

@[test]
def recordWindows_foldsASecondPollIntoTheWindowItIsIn : Test := do
  let first := recordWindows #[] #[sessionAt 12 (some reset1)] t0
  let both  := recordWindows first #[sessionAt 31 (some reset1)] t1
  TestM.assertEqual both.size 1 (msg := "the same reset time is the same window, not a new one")
  let w := both[0]!
  TestM.assertEqual w.startEpoch t0 (msg := "the window still starts at the first poll")
  TestM.assertEqual w.lastEpoch t1
  TestM.assertEqual w.peakPercent 31 (msg := "the peak is what the window has consumed")
  TestM.assertEqual w.lastPercent 31
  TestM.assertEqual w.samples 2

@[test]
def recordWindows_aNewResetTimeIsANewWindow : Test := do
  -- The whole point of the graph: the window that just closed keeps the peak it reached, and
  -- the reading that comes back low belongs to the next one rather than erasing it.
  let history := recordWindows #[] #[sessionAt 88 (some reset1)] t0
  let rolled  := recordWindows history #[sessionAt 3 (some reset2)] t1
  TestM.assertEqual rolled.size 2 (msg := "a different reset time starts a window")
  TestM.assertEqual rolled[0]!.peakPercent 88 (msg := "the closed window keeps its peak")
  TestM.assertEqual rolled[1]!.peakPercent 3
  TestM.assertEqual rolled[1]!.startEpoch t1

@[test]
def recordWindows_keepsTheSeriesApart : Test := do
  -- Session and weekly limits arrive in the same poll and are separate counters; a weekly
  -- reading must never land in the session window's record.
  let one := recordWindows #[] #[sessionAt 12 (some reset1), weeklyAt 40] t0
  TestM.assertEqual one.size 2 (msg := "one window per series")
  let two := recordWindows one #[sessionAt 20 (some reset1), weeklyAt 41] t1
  TestM.assertEqual two.size 2 (msg := "both continue rather than duplicating")
  TestM.assertEqual two[0]!.kind LimitKind.session
  TestM.assertEqual two[0]!.lastPercent 20
  TestM.assertEqual two[1]!.kind LimitKind.weeklyAll
  TestM.assertEqual two[1]!.lastPercent 41

@[test]
def recordWindows_scopeIsPartOfTheSeries : Test := do
  -- A weekly limit scoped to one model family is a different counter from the account-wide
  -- one, and the two would otherwise be folded together by kind.
  let opusWeek : Limit := { kind := .weeklyScoped, percent := 100, scopeModel := some "Opus" }
  let out := recordWindows #[] #[weeklyAt 40, opusWeek] t0
  TestM.assertEqual out.size 2 (msg := "scoped and unscoped are separate windows")
  TestM.assertEqual out[1]!.scope (some "Opus")

@[test]
def recordWindows_withoutAResetTimeReadsTheCounter : Test := do
  -- Nothing reported a reset time, so the shape of the counter is all there is to go on:
  -- utilisation that dropped has reset, and that is where the next window starts.
  let history := recordWindows #[] #[sessionAt 61] t0
  let same    := recordWindows history #[sessionAt 74] t1
  TestM.assertEqual same.size 1 (msg := "a reading that climbed is the same window")
  let rolled  := recordWindows same #[sessionAt 2] (t1 + 3600)
  TestM.assertEqual rolled.size 2 (msg := "a reading that dropped is the next window")
  TestM.assertEqual rolled[0]!.peakPercent 74

@[test]
def recordWindows_withoutAResetTimeDoesNotBridgeAGap : Test := do
  -- The daemon was down for two days. A session window is five hours wide, so the poll that
  -- comes back cannot be another reading of the one it left, however plausible its number.
  let history := recordWindows #[] #[sessionAt 20] t0
  let later   := recordWindows history #[sessionAt 22] (t0 + 2 * 86400)
  TestM.assertEqual later.size 2 (msg := "a gap longer than the window starts a new one")

@[test]
def recordWindows_learnsAResetTimeLate : Test := do
  -- The first poll of a window came back without one; the second brought it. The window keeps
  -- it, so everything after is matched on the reset time rather than on the counter's shape.
  let history := recordWindows #[] #[sessionAt 20] t0
  let known   := recordWindows history #[sessionAt 24 (some reset1)] t1
  TestM.assertEqual known.size 1
  TestM.assertEqual known[0]!.resetEpoch (parseIso8601 reset1)

@[test]
def recordWindows_toleratesAReanchoredResetTime : Test := do
  -- A rollover moves the reset by a whole window; a second or two of movement is the same
  -- window re-anchored. Read strictly, the second reading would start a new record — and a
  -- source that drifted on every poll would leave a history of one-sample windows, which is
  -- not a history of anything.
  let history := recordWindows #[] #[sessionAt 40 (some "2026-07-24T04:00:00Z")] t0
  let same    := recordWindows history #[sessionAt 44 (some "2026-07-24T04:00:30Z")] t1
  TestM.assertEqual same.size 1 (msg := "thirty seconds of drift is the same window")
  TestM.assertEqual same[0]!.peakPercent 44
  -- And the tolerance is nowhere near wide enough to swallow a real one.
  let rolled := recordWindows same #[sessionAt 5 (some "2026-07-24T09:00:00Z")] (t1 + 3600)
  TestM.assertEqual rolled.size 2 (msg := "five hours later is the next window")

@[test]
def pruneWindows_doesNotBelieveAClockThatWouldDropEverything : Test := do
  -- A container that polls once before NTP has stepped it reports a `now` months ahead. Taken
  -- at face value that empties the file in one write, and the correction afterwards does not
  -- bring it back.
  let windows := #[
    ({ kind := .session, startEpoch := t0, lastEpoch := t0, peakPercent := 61 } : Window),
    ({ kind := .weeklyAll, startEpoch := t0, lastEpoch := t1, peakPercent := 80 } : Window)]
  let kept := pruneWindows windows (t0 + 10 * historyRetentionSecs)
  TestM.assertEqual kept.size 2 (msg := "an age filter that drops everything is not believed")

@[test]
def pruneWindows_dropsWhatIsTooOld : Test := do
  let old : Window := { kind := .session, startEpoch := t0, lastEpoch := t0, peakPercent := 50 }
  let recent : Window := { old with startEpoch := t0 + 1, lastEpoch := t0 + 1 }
  let kept := pruneWindows #[old, recent] (t0 + historyRetentionSecs + 1)
  TestM.assertEqual kept.size 1 (msg := "the window that fell out of retention is dropped")
  TestM.assertEqual kept[0]!.lastEpoch (t0 + 1)

@[test]
def pruneWindows_capsEachSeriesSeparately : Test := do
  -- A session window every five hours must not be able to evict the weekly history: the two
  -- feed different graphs, and the busier one would otherwise starve the other.
  let sessions := (Array.range (maxWindowsPerSeries + 20)).map fun (i : Nat) =>
    ({ kind := .session, startEpoch := t0 + (↑i : Int), lastEpoch := t0 + (↑i : Int) } : Window)
  let week : Window := { kind := .weeklyAll, startEpoch := t0, lastEpoch := t0, peakPercent := 77 }
  let kept := pruneWindows (#[week] ++ sessions) t0
  TestM.assertEqual (kept.filter (·.kind == .session)).size maxWindowsPerSeries
    (msg := "the busy series is capped")
  TestM.assertEqual (kept.filter (·.kind == .weeklyAll)).size 1
    (msg := "the quiet series survives it")
  -- Newest kept, oldest dropped, and still in order.
  TestM.assertEqual kept[kept.size - 1]!.lastEpoch (t0 + (maxWindowsPerSeries : Int) + 19)
    (msg := "the most recent window is the last one")

/-! ## Writing history back

A poll touches one window per series, and the history is up to 240 windows per series. The
write-back is planned from what the fold changed, so that a poll costs a row or two rather than
the whole history. -/

@[test]
def planHistoryWrite_aPollInsideTheWindowChangesOnlyThatWindow : Test := do
  let old := recordWindows #[] #[sessionAt 10 (some reset1), weeklyAt 3] t0
  let folded := recordWindows old #[sessionAt 20 (some reset1), weeklyAt 3] t1
  let plan := planHistoryWrite old folded (pruneKept folded t1)
  TestM.assertEqual plan.drop.size 0 (msg := "nothing dropped")
  TestM.assertEqual plan.add.size 0 (msg := "nothing new")
  -- The weekly reading repeats, but its `lastEpoch` and `samples` still move.
  TestM.assertEqual (plan.change.map (·.1)).toList [0, 1] (msg := "both series were touched")
  TestM.assertEqual plan.change[0]!.2.peakPercent 20

@[test]
def planHistoryWrite_aRolloverAddsAWindowAndChangesNothingElse : Test := do
  let old := recordWindows #[] #[sessionAt 60 (some reset1)] t0
  let folded := recordWindows old #[sessionAt 5 (some reset2)] (t0 + 5 * 3600)
  let plan := planHistoryWrite old folded (pruneKept folded (t0 + 5 * 3600))
  TestM.assertEqual plan.change.size 0 (msg := "the closed window is left as it was")
  TestM.assertEqual (plan.add.map (·.peakPercent)).toList [5] (msg := "the new window is added")

@[test]
def planHistoryWrite_theCapDropsTheOldestStoredWindow : Test := do
  let old := (Array.range maxWindowsPerSeries).map fun (i : Nat) =>
    ({ kind := .session, startEpoch := t0 + (↑i : Int), lastEpoch := t0 + (↑i : Int)
       resetEpoch := some (t0 + (↑i : Int) * 20000) } : Window)
  let now := t0 + (maxWindowsPerSeries : Int) + 1
  let folded := recordWindows old #[sessionAt 1 (some "2027-01-01T00:00:00Z")] now
  let plan := planHistoryWrite old folded (pruneKept folded now)
  TestM.assertEqual plan.drop.toList [0] (msg := "the oldest stored window goes")
  TestM.assertEqual plan.add.size 1
  TestM.assertEqual plan.change.size 0

@[test]
def pruneWindows_isPruneKeptReadBack : Test := do
  let windows := #[
    ({ kind := .session, startEpoch := t0, lastEpoch := t0 } : Window),
    ({ kind := .weeklyAll, startEpoch := t0, lastEpoch := t1 } : Window),
    ({ kind := .session, startEpoch := t1, lastEpoch := t1 } : Window)]
  TestM.assertEqual (pruneKept windows t1).toList [0, 1, 2]
  TestM.assert (pruneWindows windows t1 == windows) "nothing to prune keeps everything"

open Db.Query.DSL in
@[test]
def recordPoll_writesWhatTheWholesaleRewriteWouldHaveAndKeepsRowIds : Test := do
  let rowIds : IO (Array Int) := do
    let rows ← Store.run <| HasModel.fetch <| query% do
      let w ← from Store.UsageWindowRow
      guard w.backend = "claude"
      guard w.label = "a"
      select w
      order_by w.id
    return rows.map (·.id)
  let (history, idsBefore, idsAfter, expected) ← Orchestra.withTempData "usage-history" do
    recordPoll "claude" "a" #[sessionAt 10 (some reset1), weeklyAt 3] t0
    let idsBefore ← rowIds
    recordPoll "claude" "a" #[sessionAt 20 (some reset1), weeklyAt 4] t1
    recordPoll "claude" "a" #[sessionAt 5 (some reset2), weeklyAt 4] (t0 + 5 * 3600)
    let expected :=
      let h := recordWindows #[] #[sessionAt 10 (some reset1), weeklyAt 3] t0
      let h := recordWindows h #[sessionAt 20 (some reset1), weeklyAt 4] t1
      recordWindows h #[sessionAt 5 (some reset2), weeklyAt 4] (t0 + 5 * 3600)
    return (← loadHistory "claude" "a", idsBefore, ← rowIds, expected)
  TestM.assert (history == expected)
    s!"the stored history is the fold: got {repr history}, expected {repr expected}"
  TestM.assertEqual idsAfter.size 3 (msg := "two series and one rollover")
  TestM.assertEqual (idsAfter.extract 0 2).toList idsBefore.toList
    (msg := "windows a poll only folded into keep their rows")

@[test]
def window_roundTripsThroughJson : Test := do
  let w : Window := {
    kind := .weeklyScoped, scope := some "Opus", resetEpoch := some 1784867400
    startEpoch := t0, lastEpoch := t1, peakPercent := 100, lastPercent := 100, samples := 9 }
  match Lean.FromJson.fromJson? (α := Window) (Lean.ToJson.toJson w) with
  | .error e => TestM.fail s!"a stored window did not read back: {e}"
  | .ok back =>
    TestM.assertEqual back.kind w.kind
    TestM.assertEqual back.scope w.scope
    TestM.assertEqual back.resetEpoch w.resetEpoch
    TestM.assertEqual back.startEpoch w.startEpoch
    TestM.assertEqual back.lastEpoch w.lastEpoch
    TestM.assertEqual back.peakPercent w.peakPercent
    TestM.assertEqual back.lastPercent w.lastPercent
    TestM.assertEqual back.samples w.samples

/-! ## The store underneath

Everything above is the arithmetic, which needs no clock and no disk. This is the other half: the
state and the history are rows of `usage_source` and `usage_window` now, and what has to hold of
them is that a source comes back as it went in, that the windows come back in the order they were
written, and that the poll path folds into what is stored rather than beside it.

Every one of these redirects `Dirs.dataBase`, so the database is a file in a temporary directory
and the suite never touches the developer's own. -/

private def withUsageData (act : IO α) : IO α := Orchestra.withTempData "usage" act

/-- A state with nothing left at its default: both arrays non-empty, every option set. A field
    that lost its column on the way through has nowhere to hide in the comparison. -/
private def fullState : SourceState := {
  backend      := "claude"
  label        := "main"
  fetchedEpoch := some t0
  limits       := #[{ kind := .session, group := "session", percent := 42, severity := "warning"
                      resetsAt := some reset1, scopeModel := none, isActive := false },
                    { kind := .weeklyScoped, group := "weekly", percent := 100
                      severity := "critical", resetsAt := some reset2, scopeModel := some "Opus"
                      isActive := true }]
  blocks       := #[{ untilEpoch := some (t0 + 3600), model := some "Opus"
                      reason := "observed 429" },
                    { untilEpoch := none, model := none, reason := "polled" }]
  lastUsedTick := some 1784851200000000000
  lastError    := some "the endpoint said 500"
  pollAfter    := some (t0 + 600)
}

@[test]
def usageState_roundTripsThroughTheStore : Test := do
  let (loaded, absent) ← withUsageData do
    saveState fullState
    pure (← loadState "claude" "main", ← loadState "claude" "never-polled")
  let same := (Lean.ToJson.toJson loaded).compress == (Lean.ToJson.toJson fullState).compress
  TestM.assert same (msg := s!"every field survives: {(Lean.ToJson.toJson loaded).compress}")
  TestM.assertEqual loaded.limits.size 2 (msg := "both limits came back")
  TestM.assertEqual loaded.blocks.size 2 (msg := "both blocks came back")
  TestM.assertEqual loaded.lastError (some "the endpoint said 500") (msg := "the last error")
  -- A source nothing has ever polled is a blank state rather than an absence every caller has
  -- to handle: that is what the missing file used to be.
  TestM.assertEqual absent.backend "claude" (msg := "an unpolled source names itself")
  TestM.assertEqual absent.label "never-polled" (msg := "and its label")
  TestM.assert absent.limits.isEmpty (msg := "with nothing known about it yet")

@[test]
def usageState_isKeyedByBothBackendAndLabel : Test := do
  -- One label, two backends: separate rows, or one account's limits would answer for another's.
  let (a, b) ← withUsageData do
    saveState { fullState with backend := "claude", lastError := some "claude" }
    saveState { fullState with backend := "vibe",   lastError := some "vibe" }
    pure (← loadState "claude" "main", ← loadState "vibe" "main")
  TestM.assertEqual a.lastError (some "claude") (msg := "the claude row")
  TestM.assertEqual b.lastError (some "vibe") (msg := "and the vibe row beside it")

@[test]
def usageState_savingTwiceLeavesOneSource : Test := do
  let loaded ← withUsageData do
    saveState fullState
    saveState { fullState with lastError := none, limits := #[] }
    loadState "claude" "main"
  TestM.assertEqual loaded.lastError none (msg := "the second write stands")
  TestM.assert loaded.limits.isEmpty (msg := "including the array it emptied")

private def windowAt (kind : LimitKind) (stamp : Int) (percent : Nat) : Window :=
  { kind, scope := none, resetEpoch := some (stamp + 3600), startEpoch := stamp
    lastEpoch := stamp, peakPercent := percent, lastPercent := percent, samples := 1 }

@[test]
def usageHistory_comesBackInTheOrderItWasWritten : Test := do
  -- Order is not decoration: every fold over the history takes the *last* window of a series as
  -- the open one, so a history that came back shuffled would roll the wrong window over.
  let (windows, other) ← withUsageData do
    saveHistory "claude" "main"
      #[windowAt .session t0 10, windowAt .session (t0 + 18000) 40,
        windowAt .weeklyAll (t0 + 36000) 75]
    -- A second source, to pin that a source's history is its own.
    saveHistory "claude" "spare" #[windowAt .session t0 99]
    pure (← loadHistory "claude" "main", ← loadHistory "claude" "spare")
  TestM.assertEqual (windows.map (·.lastEpoch)).toList [t0, t0 + 18000, t0 + 36000]
    (msg := "oldest first, exactly as written")
  TestM.assertEqual (windows.map (·.peakPercent)).toList [10, 40, 75] (msg := "with their peaks")
  TestM.assertEqual windows[2]!.kind LimitKind.weeklyAll (msg := "and their kinds")
  TestM.assertEqual other.size 1 (msg := "the source beside it kept its own single window")

@[test]
def usageHistory_aSaveReplacesWhatWasThere : Test := do
  -- `recordWindows` hands back the whole sequence every time, so a save that appended would
  -- double the history on every poll.
  let windows ← withUsageData do
    saveHistory "claude" "main" #[windowAt .session t0 10, windowAt .session (t0 + 18000) 40]
    saveHistory "claude" "main" #[windowAt .session (t0 + 18000) 55]
    loadHistory "claude" "main"
  TestM.assertEqual windows.size 1 (msg := "one window, not three")
  TestM.assertEqual windows[0]!.peakPercent 55 (msg := "and it is the one last written")

@[test]
def usageHistory_survivesAScopedWindowWhole : Test := do
  let windows ← withUsageData do
    saveHistory "claude" "main"
      #[{ kind := .weeklyScoped, scope := some "Opus", resetEpoch := some (t0 + 86400)
          startEpoch := t0, lastEpoch := t1, peakPercent := 100, lastPercent := 90, samples := 9 }]
    loadHistory "claude" "main"
  match windows[0]? with
  | none   => TestM.fail "the window did not come back"
  | some w =>
    TestM.assertEqual w.scope (some "Opus") (msg := "the model scope")
    TestM.assertEqual w.resetEpoch (some (t0 + 86400)) (msg := "the reset time")
    TestM.assertEqual w.peakPercent 100 (msg := "the peak")
    TestM.assertEqual w.lastPercent 90 (msg := "and the last reading, which is not the peak")
    TestM.assertEqual w.samples 9 (msg := "and how many polls it was built from")

@[test]
def recordPoll_foldsIntoTheStoredWindows : Test := do
  -- Two polls of the same window, then one after it has rolled over. What `recordWindows`
  -- computes out of that is pinned above without a database; this is that the poll path reads
  -- and writes the rows it computes over.
  let windows ← withUsageData do
    recordPoll "claude" "main" #[sessionAt 10 (some reset1)] t0
    recordPoll "claude" "main" #[sessionAt 40 (some reset1)] (t0 + 1800)
    recordPoll "claude" "main" #[sessionAt 5 (some reset2)] (t0 + 18000)
    loadHistory "claude" "main"
  TestM.assertEqual windows.size 2 (msg := "one window rolled over into a second")
  TestM.assertEqual windows[0]!.samples 2 (msg := "the first window kept both of its polls")
  TestM.assertEqual windows[0]!.peakPercent 40 (msg := "at the higher of the two readings")
  TestM.assertEqual windows[1]!.samples 1 (msg := "and the new window has the third")
  TestM.assertEqual windows[1]!.peakPercent 5 (msg := "starting from a fresh low")

/-! ### The legacy import

The state files were `<data>/usage/<backend>/<label>.json`, with the history in a
`<label>.history.json` beside them. -/

private def writeLegacyUsage : IO Unit := do
  let dir ← Usage.legacyUsageDir
  IO.FS.createDirAll (dir / "claude")
  -- The file name is the label flattened to what a filename may hold; the document carries the
  -- one config actually uses, and that is the one the import has to key on.
  IO.FS.writeFile (dir / "claude" / "main_spare.json")
    (Lean.Json.compress (Lean.ToJson.toJson { fullState with label := "main spare" }))
  IO.FS.writeFile (dir / "claude" / "main_spare.history.json")
    (Lean.Json.compress (Lean.Json.mkObj [("windows",
      Lean.ToJson.toJson #[windowAt .session t0 10, windowAt .session (t0 + 18000) 40])]))
  -- A history with no state file beside it: imported under its stem, since that is all there is
  -- left to call it by.
  IO.FS.writeFile (dir / "claude" / "orphan.history.json")
    (Lean.Json.compress (Lean.Json.mkObj [("windows",
      Lean.ToJson.toJson #[windowAt .weeklyAll t0 75])]))
  -- Not a record, and not a directory to descend into either.
  IO.FS.writeFile (dir / "notes.txt") "left behind by a person"

private def usageMarkers : IO (Array (String × Int)) := do
  let rows ← Orchestra.Store.run <|
    HasModel.fetch (QuerySet.all (α := Orchestra.Store.LegacyImportRow))
  return (rows.filter (·.store == "usage sources")).map fun r => (r.store, r.records)

@[test]
def usageImport_carriesStateAndHistoryOver : Test := do
  let (state, history, orphan, marks) ← withUsageData do
    writeLegacyUsage
    Orchestra.Store.Import.run
    pure (← loadState "claude" "main spare", ← loadHistory "claude" "main spare",
          ← loadHistory "claude" "orphan", ← usageMarkers)
  TestM.assertEqual state.lastError (some "the endpoint said 500")
    (msg := "the state came over under the label the document carries, not the file name")
  TestM.assertEqual state.blocks.size 2 (msg := "with its blocks")
  TestM.assertEqual (history.map (·.peakPercent)).toList [10, 40]
    (msg := "and its history, in order")
  TestM.assertEqual (orphan.map (·.peakPercent)).toList [75]
    (msg := "a history with no state file is imported under its stem")
  TestM.assertEqual marks.toList [("usage sources", 1)]
    (msg := "one source imported, and counted as one")

@[test]
def usageImport_runsOnlyOnce : Test := do
  -- The marker is what says the directory has been carried over. A second run that imported
  -- again would put the file's history back on top of whatever has been polled since.
  let (state, history, marks) ← withUsageData do
    writeLegacyUsage
    Orchestra.Store.Import.run
    saveState { fullState with label := "main spare", lastError := none }
    saveHistory "claude" "main spare" #[windowAt .session (t0 + 36000) 88]
    Orchestra.Store.Import.run
    pure (← loadState "claude" "main spare", ← loadHistory "claude" "main spare",
          ← usageMarkers)
  TestM.assertEqual state.lastError none (msg := "what was saved in between is not clobbered")
  TestM.assertEqual (history.map (·.peakPercent)).toList [88]
    (msg := "and the history written since is not doubled by a second import")
  TestM.assertEqual marks.size 1 (msg := "still one marker")
