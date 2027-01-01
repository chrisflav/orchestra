import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Lean (Json)
open Orchestra
open Orchestra.Dashboard

/-!
# The dashboard's writes, in a fake world

`Dashboard.renderStoreWrite` answers every write but the listener and skill files: queueing,
cancelling and withdrawing an entry, a session's start, turns, interrupt and end, and a resident's
message, pause, resume, reset, watches and schedules. `Dashboard.clientAdmits` is the gate an API
client's request passes first. Both run here in `Fake.M`, against the fake stores, clock and
configuration file, with the daemon's socket (`MonadDaemonClient`) answering what the test
scripted and recording what it was sent. Before phase 7 the writes could only be reached through
a running server and a daemon, so who may write what had no test below the route matchers
(`OrchestraTest.ApiClient`).
-/

namespace OrchestraTest.DashboardWrites

/-- 2026-07-24T00:00:00Z. -/
private def t0 : Int := 1784851200

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def runFake (x : Fake.M α) (w : Fake.World) : TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

private def host : HostReads Fake.M where
  taskLogTail _ _ _ := return (#[], 0)
  taskLogSummary _ _ := return {}
  listenerCount := return 0
  residentDay _ := return "2026-07-24"
  residentHasClient name := return name == "librarian"
  residentFeeds _ := return [("feed-a", { name := "zulip", site := "zulip.example" })]
  feedStatus _ := return none
  secrets := return []
  completions := { taskLog := fun _ _ _ => return #[], cached? := fun _ => return none
                   keep := fun _ _ => return () }

/-- `kind` written by `who` with `body`, as the server answers it: an API client's request through
    the gate first (`clientAdmits`), then the write. The lock is the identity: the fake is single
    threaded. -/
private def write (who : Principal) (method : Std.Http.Method) (kind : String)
    (body : String := "") : Fake.M (Option WriteResult) := do
  if let .client c := who then
    match ← clientAdmits c method s!"/api/v1/{kind}" with
    | .allow => pure ()
    | .notFound | .ownEntry _ => return some .notFound
    | .forbidden => return some (.forbidden "the gate")
  renderStoreWrite host id none who method kind body

/-- A write's answer as a status and what it carries. -/
private def answer : Option WriteResult → String
  | some (.created j) => s!"201 {j.compress}"
  | some (.ok j) => s!"200 {j.compress}"
  | some .noContent => "204"
  | some .notFound => "404"
  | some (.badRequest e) => s!"400 {e}"
  | some (.conflict e) => s!"409 {e}"
  | some (.forbidden e) => s!"403 {e}"
  | some (.tooManyRequests e) => s!"429 {e}"
  | none => "405"

/-- The status alone. -/
private def status (r : Option WriteResult) : String := ((answer r).splitOn " ").head!

/-- The `type` of every request the daemon was sent. -/
private def sentTypes (w : Fake.World) : List String :=
  w.daemonRequests.toList.map fun j => (j.getObjValAs? String "type").toOption.getD "?"

private def ok : Except String String := .ok "{\"ok\": true}"

private def entry (id : String) (createdAt : String) (apiClient spawnedBy : Option String := none)
    (status : Queue.QueueStatus := .pending) (externalId taskId : Option String := none) :
    Queue.QueueEntry :=
  { id, createdAt, repo := none, prompt := s!"work {id}", status, apiClient, spawnedBy
    externalId, taskId }

private def pm : ApiClient.ApiClient :=
  { name := "pm", token := "", defaults := {}, policy := {}, maxActive := 2 }

/-- `pm`, as the API credential of resident `secretary`. -/
private def secretaryClient : ApiClient.ApiClient :=
  { pm with name := "sec", resident := "secretary" }

/-- A world at `t0` holding `entries`, written as the queue writes them. -/
private def worldWith (entries : List Queue.QueueEntry) (w : Fake.World := { epoch := t0 }) :
    Fake.World :=
  (Fake.run (entries.forM (Queue.saveEntry ·)) w).2

/-- An operator's entry, `pm`'s pending one, and `ci`'s running one. -/
private def queueWorld : Fake.World := worldWith [
  entry "q-op" "2026-07-23T10:00:00Z",
  entry "q-pm" "2026-07-23T11:00:00Z" (apiClient := "pm") (externalId := "ext-1"),
  entry "q-ci" "2026-07-23T12:00:00Z" (apiClient := "ci") (status := .running)]

/-! ## Queueing -/

@[test]
def queue_aClientQueuesUnderItsOwnNameOnly : Test := do
  let (r, w) ← runFake (do
    return (← write (.client pm) .post "queue" "{\"prompt\": \"tidy up\"}",
      ← write (.client pm) .post "queue" "{\"prompt\": \"x\", \"api_client\": \"ci\"}"))
    { queueWorld with daemonAnswers := [ok] }
  let some (queued, forOther) := r | return
  TestM.assertEqual (status queued) "201" (msg := answer queued)
  TestM.assertEqual (sentTypes w) ["add_task"]
    (msg := "one entry handed to the daemon; the refused body reached nothing")
  let sent := (w.daemonRequests[0]!.getObjVal? "entry").toOption.getD .null
  TestM.assertEqual ((sent.getObjValAs? String "api_client").toOption) (some "pm")
    (msg := "the entry is stamped with the client's own name")
  TestM.assertEqual ((sent.getObjValAs? String "id").toOption) (some "id-100001")
    (msg := "and named by a fresh id")
  TestM.assertEqual ((sent.getObjValAs? String "created_at").toOption) (some "2026-07-24T00:00:00Z")
    (msg := "and stamped with the clock")
  TestM.assertEqual (status forOther) "400" (msg := answer forOther)
  TestM.assert (mentions (answer forOther) "api_client")
    (msg := "a body naming another client is refused as an unknown field")

@[test]
def queue_maxActiveCountsTheClientsOwnEntries : Test := do
  -- `pm` has one active entry and may have two: `ci`'s running entry and the operator's are not
  -- its own and do not count. With a second of its own, the third is refused before the daemon.
  let full := worldWith [entry "q-pm2" "2026-07-23T13:00:00Z" (apiClient := "pm")] queueWorld
  let (r, w) ← runFake (write (.client pm) .post "queue" "{\"prompt\": \"one more\"}")
    { queueWorld with daemonAnswers := [ok] }
  let (r2, w2) ← runFake (write (.client pm) .post "queue" "{\"prompt\": \"one more\"}") full
  TestM.assertEqual (status r.join) "201" (msg := answer r.join)
  TestM.assertEqual (sentTypes w) ["add_task"]
  TestM.assertEqual (status r2.join) "429" (msg := answer r2.join)
  TestM.assert (mentions (answer r2.join) "already has 2 task(s)") (msg := answer r2.join)
  TestM.assertEqual (sentTypes w2) [] (msg := "nothing was handed to the daemon")

@[test]
def queue_anExternalIdAlreadyUsedIsAnsweredWithItsEntry : Test := do
  let (r, w) ← runFake
    (write (.client pm) .post "queue" "{\"prompt\": \"again\", \"external_id\": \"ext-1\"}")
    queueWorld
  TestM.assertEqual (status r.join) "200" (msg := answer r.join)
  TestM.assert (mentions (answer r.join) "\"id\":\"q-pm\"") (msg := answer r.join)
  TestM.assertEqual (sentTypes w) [] (msg := "the retry queues nothing")
  -- Another client's `external_id` of the same value is not `pm`'s.
  let (r2, w2) ← runFake
    (write (.client { pm with name := "ci" }) .post "queue"
      "{\"prompt\": \"again\", \"external_id\": \"ext-1\"}")
    { queueWorld with daemonAnswers := [ok] }
  TestM.assertEqual (status r2.join) "201" (msg := answer r2.join)
  TestM.assertEqual (sentTypes w2) ["add_task"]

@[test]
def queue_theOperatorMayNotQueueOverTheApi : Test := do
  let (r, w) ← runFake (write .operator .post "queue" "{\"prompt\": \"x\"}") queueWorld
  TestM.assertEqual (status r.join) "403" (msg := answer r.join)
  TestM.assertEqual (sentTypes w) []

@[test]
def queue_whatTheDaemonSaysBecomesAConflict : Test := do
  let (r, _) ← runFake (write (.client pm) .post "queue" "{\"prompt\": \"x\"}") queueWorld
  TestM.assertEqual (answer r.join)
    "409 could not reach the queue daemon: fake daemon: connection refused"
  let (r2, _) ← runFake (write (.client pm) .post "queue" "{\"prompt\": \"x\"}")
    { queueWorld with daemonAnswers := [.ok "{\"error\": \"full\"}"] }
  TestM.assertEqual (answer r2.join) "409 the queue daemon refused the request: full"
  let (r3, _) ← runFake (write (.client pm) .post "queue" "{\"prompt\": \"x\"}")
    { queueWorld with daemonAnswers := [.ok "not json"] }
  TestM.assertEqual (answer r3.join)
    "409 the queue daemon answered with something that is not JSON"

/-- A repository a client names is checked against its `queue_policy.repos` once more, under the
    name the daemon says GitHub gives it now: a rename does not carry it past an exclusion, and
    one the daemon cannot name is refused. Read-only, so no fork is asked for. -/
@[test]
def queue_aNamedRepositoryIsCheckedUnderTheNameGitHubGives : Test := do
  let repos := ["acme/*", "!acme/secrets"].filterMap (RepoPattern.parse · |>.toOption)
  let c := { pm with policy := { repos, readOnly := some true } }
  let body := "{\"prompt\": \"x\", \"upstream\": \"acme/old-name\"}"
  let (r, w) ← runFake (write (.client c) .post "queue" body)
    { queueWorld with daemonAnswers := [.ok "{\"ok\": true, \"id\": \"acme/secrets\"}"] }
  TestM.assertEqual (status r.join) "400" (msg := answer r.join)
  TestM.assert (mentions (answer r.join) "is acme/secrets on GitHub") (msg := answer r.join)
  TestM.assertEqual (sentTypes w) ["canonical_repo"] (msg := "nothing was queued")
  let (r, w) ← runFake (write (.client c) .post "queue" body)
    { queueWorld with daemonAnswers := [.ok "{\"error\": \"no answer\"}"] }
  TestM.assertEqual (status r.join) "400" (msg := answer r.join)
  TestM.assertEqual (sentTypes w) ["canonical_repo"]
  let (r, w) ← runFake (write (.client c) .post "queue" body)
    { queueWorld with daemonAnswers := [.ok "{\"ok\": true, \"id\": \"acme/new-name\"}", ok] }
  TestM.assertEqual (status r.join) "201" (msg := answer r.join)
  TestM.assertEqual (sentTypes w) ["canonical_repo", "add_task"]
  TestM.assert (w.daemonRequests.toList.getLast?.any fun j => mentions j.compress "acme/new-name")
    (msg := "queued under the name GitHub gives it")
  -- The PAT cannot see it: the name as given is checked, and queued, and the fallback logged.
  let (r, w) ← runFake (write (.client c) .post "queue" body)
    { queueWorld with daemonAnswers := [.ok "{\"notVisible\": 404}", ok] }
  TestM.assertEqual (status r.join) "201" (msg := answer r.join)
  TestM.assertEqual (sentTypes w) ["canonical_repo", "add_task"]
  TestM.assert (w.daemonRequests.toList.getLast?.any fun j => mentions j.compress "acme/old-name")
    (msg := "queued under the name as given")
  TestM.assert (w.log.any fun l => mentions l "GitHub answers 404 for acme/old-name")
    (msg := s!"the fallback is logged: {w.log}")

/-! ## Cancelling -/

@[test]
def cancel_aClientCannotCancelAnothersEntry : Test := do
  let (r, w) ← runFake (do
    return (← write (.client pm) .post "queue/q-ci/cancel",
      ← write (.client pm) .post "queue/q-op/cancel",
      ← write (.client pm) .post "queue/nothing/cancel")) queueWorld
  let some (ci, op, nothing) := r | return
  TestM.assertEqual (status ci) "404" (msg := "another client's entry is not there for pm")
  TestM.assertEqual (status op) "404" (msg := "nor is the operator's")
  TestM.assertEqual (status nothing) "404"
  TestM.assertEqual (sentTypes w) [] (msg := "the daemon was asked nothing")

@[test]
def cancel_aClientWithdrawsItsPendingEntry : Test := do
  let (r, w) ← runFake (write (.client pm) .post "queue/q-pm/cancel" "{\"reason\": \"obsolete\"}")
    { queueWorld with daemonAnswers := [ok] }
  TestM.assertEqual (status r.join) "200" (msg := answer r.join)
  TestM.assertEqual (sentTypes w) ["withdraw"]
  let sent := w.daemonRequests[0]!
  TestM.assertEqual ((sent.getObjValAs? String "actor").toOption) (some "client:pm")
  TestM.assertEqual ((sent.getObjValAs? String "reason").toOption)
    (some "withdrawn by client pm: obsolete")
  -- A refusal that is not "no longer pending" is reported; it does not become a cancel.
  let (r2, w2) ← runFake (write (.client pm) .post "queue/q-pm/cancel")
    { queueWorld with daemonAnswers := [.ok "{\"error\": \"busy\"}"] }
  TestM.assertEqual (answer r2.join) "409 the queue daemon refused the request: busy"
  TestM.assertEqual (sentTypes w2) ["withdraw"]

@[test]
def cancel_aRunningEntryIsStoppedByTheDaemon : Test := do
  let mine := worldWith [entry "q-run" "2026-07-23T14:00:00Z" (apiClient := "pm")
    (status := .running) (taskId := "t-run")] queueWorld
  let (r, w) ← runFake (write (.client pm) .post "queue/q-run/cancel") { mine with daemonAnswers := [ok] }
  TestM.assertEqual (status r.join) "200" (msg := answer r.join)
  TestM.assertEqual (sentTypes w) ["cancel"]
  -- The operator may cancel anyone's, with its own actor.
  let (r2, w2) ← runFake (write .operator .post "queue/q-ci/cancel" "{\"reason\": \"stuck\"}")
    { queueWorld with daemonAnswers := [ok] }
  TestM.assertEqual (status r2.join) "200" (msg := answer r2.join)
  TestM.assertEqual (sentTypes w2) ["cancel"]
  TestM.assertEqual ((w2.daemonRequests[0]!.getObjValAs? String "actor").toOption) (some "operator")
  TestM.assertEqual ((w2.daemonRequests[0]!.getObjValAs? String "reason").toOption)
    (some "cancelled by the operator: stuck")
  -- An entry that is not running is not the daemon's to stop.
  let (r3, w3) ← runFake (write .operator .post "queue/q-op/cancel") queueWorld
  TestM.assertEqual (status r3.join) "409" (msg := answer r3.join)
  TestM.assert (mentions (answer r3.join) "is pending, not running") (msg := answer r3.join)
  TestM.assertEqual (sentTypes w3) []

/-- The daemon claims the entry before it handles the withdraw: the withdraw is refused as no
    longer pending, and the client's cancel stops the entry as a running one, under the client's
    own actor and reason. -/
@[test]
def cancel_aWithdrawThatLostToAClaimBecomesACancel : Test := do
  let (r, w) ← runFake (write (.client pm) .post "queue/q-pm/cancel" "{\"reason\": \"obsolete\"}")
    { queueWorld with daemonClaims := ["q-pm"]
                      daemonAnswers := [.ok "{\"error\": \"entry q-pm is no longer pending\"}", ok] }
  TestM.assertEqual (status r.join) "200" (msg := answer r.join)
  TestM.assertEqual (sentTypes w) ["withdraw", "cancel"]
  let cancel := w.daemonRequests[1]!
  TestM.assertEqual ((cancel.getObjValAs? String "id").toOption) (some "q-pm")
  TestM.assertEqual ((cancel.getObjValAs? String "actor").toOption) (some "client:pm")
  TestM.assertEqual ((cancel.getObjValAs? String "reason").toOption)
    (some "withdrawn by client pm: obsolete")

/-- `renderStoreWrite` holds a client to its own entries itself, not only through the gate: asked
    directly, past `clientAdmits`, to cancel another client's entry or the operator's, it answers
    as the gate does and asks the daemon nothing. -/
@[test]
def cancel_aClientsCancelIsHeldToItsOwnEntriesWithoutTheGate : Test := do
  let (r, w) ← runFake (do
    return (← renderStoreWrite host id none (.client pm) .post "queue/q-ci/cancel" "",
      ← renderStoreWrite host id none (.client pm) .post "queue/q-op/cancel" ""))
    { queueWorld with daemonAnswers := [ok, ok] }
  let some (ci, op) := r | return
  TestM.assertEqual (status ci) "404" (msg := answer ci)
  TestM.assertEqual (status op) "404" (msg := answer op)
  TestM.assertEqual (sentTypes w) [] (msg := "the daemon was asked nothing")

/-! ## Residents -/

private def residentWorld : Fake.World :=
  let w : Fake.World :=
    { epoch := t0
      identities := [("secretary", "{\"name\": \"secretary\", \"resident\": {}}", none),
                     ("librarian", "{\"name\": \"librarian\", \"resident\": {}}", none)]
      configFiles := [("config.json", { appId := 1, privateKeyPath := "" })] }
  let x : Fake.M Unit := do
    for name in ["secretary", "librarian"] do
      Interactive.saveSession
        { id := s!"resident-{name}", createdAt := "2026-07-23T10:00:00Z"
          lastActivityAt := "2026-07-23T10:05:00Z", status := .dormant, resident := name }
    let _ ← Resident.addSchedule "librarian" { kind := "cron", spec := "0 9 * * *", prompt := "p" }
      "operator" (Resident.scheduleLimits {} "UTC") true
  (Fake.run x w).2

private def watchBody : String :=
  "{\"key\": {\"stream\": \"general\", \"topic\": \"deploys\"}, \"note\": \"tell me\"}"

@[test]
def residents_aResidentsClientWritesToItsOwnResidentOnly : Test := do
  let (r, w) ← runFake (do
    return (← write (.client secretaryClient) .post "residents/secretary/watches" watchBody,
      ← write (.client secretaryClient) .post "residents/librarian/watches" watchBody,
      ← write (.client secretaryClient) .post "residents/librarian/schedules"
        "{\"cron\": \"0 9 * * *\", \"prompt\": \"x\"}",
      ← write (.client secretaryClient) .delete "residents/librarian/schedules/1",
      ← write (.client pm) .post "residents/secretary/watches" watchBody,
      ← write (.client secretaryClient) .post "residents/secretary/pause",
      ← write (.client secretaryClient) .post "residents/secretary/messages" "{\"text\": \"hi\"}"))
    { residentWorld with daemonAnswers := [.ok "{\"id\": \"Watching it.\"}"] }
  let some (own, other, otherSched, otherUnsched, notResident, pause, message) := r | return
  TestM.assertEqual (status own) "200" (msg := answer own)
  TestM.assert (mentions (answer own) "Watching it.") (msg := "the daemon's sentence is relayed")
  TestM.assertEqual (status other) "404" (msg := "another resident's watches are not there")
  TestM.assertEqual (status otherSched) "404" (msg := "nor its schedules")
  TestM.assertEqual (status otherUnsched) "404" (msg := "nor can one of them be removed")
  TestM.assertEqual (status notResident) "404" (msg := "a client of no resident reaches none")
  TestM.assertEqual (status pause) "403" (msg := "pausing is the operator's")
  TestM.assertEqual (status message) "403" (msg := "so is writing to it as a person")
  TestM.assertEqual (sentTypes w) ["resident_watch"] (msg := "only its own watch reached the daemon")
  TestM.assertEqual (w.schedules.size) 1 (msg := "the librarian's schedule is still there")

@[test]
def residents_aScheduleSaysWhoCreatedItAndIsRemovedOnlyByItsResident : Test := do
  let (r, w) ← runFake (do
    return (← write (.client secretaryClient) .post "residents/secretary/schedules"
        "{\"cron\": \"0 9 * * *\", \"prompt\": \"digest\"}",
      ← write .operator .post "residents/secretary/schedules"
        "{\"cron\": \"0 18 * * *\", \"prompt\": \"wrap up\"}",
      ← write .operator .delete "residents/secretary/schedules/1",
      ← write (.client secretaryClient) .delete "residents/secretary/schedules/2")) residentWorld
  let some (byClient, byOperator, othersId, own) := r | return
  TestM.assertEqual (status byClient) "201" (msg := answer byClient)
  TestM.assertEqual (status byOperator) "201" (msg := answer byOperator)
  TestM.assertEqual ((w.schedules.toList.map fun s => (s.resident, s.created_by)))
    [("librarian", "operator"), ("secretary", "operator")]
    (msg := "the client's own is gone and the operator's is the operator's")
  TestM.assertEqual (status othersId) "404"
    (msg := "schedule 1 is the librarian's, so it is not found among the secretary's")
  TestM.assertEqual (status own) "200" (msg := answer own)
  TestM.assertEqual (sentTypes w) [] (msg := "a schedule is the store's, not the daemon's")
  TestM.assert (mentions (answer byClient) "\"createdBy\":\"resident\"") (msg := answer byClient)

@[test]
def residents_onlyTheOperatorReMarksAScheduleTrust : Test := do
  let (r, w) ← runFake (do
    return (← write (.client secretaryClient) .post "residents/secretary/schedules"
        "{\"cron\": \"0 9 * * *\", \"prompt\": \"digest\"}",
      ← write (.client secretaryClient) .put "residents/secretary/schedules/2/trust"
        "{\"trusted\": true}",
      ← write .operator .put "residents/secretary/schedules/1/trust" "{\"trusted\": false}",
      ← write .operator .put "residents/secretary/schedules/2/trust" "{\"trusted\": \"yes\"}",
      ← write .operator .put "residents/secretary/schedules/2/trust" "{\"trusted\": true}",
      ← write .operator .post "residents/secretary/schedules/2/trust" "{\"trusted\": true}"))
    residentWorld
  let some (made, byClient, othersId, badBody, byOperator, wrongVerb) := r | return
  TestM.assertEqual (status made) "201" (msg := answer made)
  TestM.assert (mentions (answer made) "\"trusted\":false")
    (msg := "the resident's own client's schedule starts untrusted")
  TestM.assertEqual (status byClient) "403" (msg := "the resident cannot mark its own trusted")
  TestM.assertEqual (status othersId) "404"
    (msg := "schedule 1 is the librarian's, so it is not found among the secretary's")
  TestM.assertEqual (status badBody) "400" (msg := answer badBody)
  TestM.assertEqual (status byOperator) "200" (msg := answer byOperator)
  TestM.assertEqual (status wrongVerb) "405"
  TestM.assertEqual (w.schedules.toList.map fun s => (s.resident, s.trusted))
    [("librarian", some true), ("secretary", some true)]
    (msg := "the operator's mark is stored, and the librarian's schedule is untouched")

@[test]
def residents_onlyTheOperatorSetsABudgetAndWithinBounds : Test := do
  let put (who : Principal) (body : String) (name := "secretary") :=
    write who .put s!"residents/{name}/budget" body
  let (r, w) ← runFake (do
    return (← [put (.client secretaryClient) "{\"budgetPerDay\": 50}",
        write (.client secretaryClient) .delete "residents/secretary/budget",
        renderStoreWrite host id none (.client secretaryClient) .put "residents/secretary/budget"
          "{\"budgetPerDay\": 50}",
        put .operator "{\"budgetPerDay\": \"5\"}", put .operator "{\"budgetPerDay\": null}",
        put .operator "{\"budgetPerDay\": 0}", put .operator "{\"budgetPerDay\": 1000.5}",
        put .operator "{\"budgetPerDay\": -5}", put .operator "{\"budgetPerDay\": 1e400}",
        put .operator "{}", put .operator "5", put .operator "{\"budgetPerDay\": 5}" "nobody",
        write .operator .post "residents/secretary/budget" "{\"budgetPerDay\": 5}"].mapM id,
      ← put .operator "{\"budgetPerDay\": 7.5}")) residentWorld
  let some (refused, set) := r | return
  TestM.assertEqual (refused.map status)
    ["403", "403", "403", "400", "400", "400", "400", "400", "400", "400", "400", "404", "405"]
  TestM.assertEqual (status set) "200" (msg := answer set)
  TestM.assert (mentions (answer set) "\"budgetPerDay\":7.5" &&
    mentions (answer set) "\"configuredBudgetPerDay\":100") (msg := answer set)
  TestM.assert ((w.residentBudgets.toList.map fun b => (b.resident, b.usd_per_day)) ==
    [("secretary", 7.5)]) (msg := "only the operator's is stored")
  TestM.assertEqual (sentTypes w) [] (msg := "nothing is asked of the daemon: it is not paused")

/-- The state shows the budget in force, the configured one and when the operator's was set; and
    removing it, twice, goes back to the configured one. -/
@[test]
def residents_aBudgetIsShownAndRemoved : Test := do
  let state : Fake.M String := do
    match ← renderStoreApi host none "residents/secretary" .empty none with
    | some (.ok j) => return ",".intercalate <|
        ["budgetPerDay", "configuredBudgetPerDay", "budgetSetAt"].map fun k =>
          ((j.getObjVal? k).toOption.map (·.compress)).getD "absent"
    | _ => return "no answer"
  let (r, _) ← runFake (do
    let _ ← write .operator .put "residents/secretary/budget" "{\"budgetPerDay\": 7.5}"
    let set ← state
    let removed ← write .operator .delete "residents/secretary/budget"
    return (set, removed, ← state, ← write .operator .delete "residents/secretary/budget"))
    residentWorld
  let some (set, removed, after, again) := r | return
  TestM.assertEqual set "7.5,100,\"2026-07-24T00:00:00Z\""
  TestM.assert (mentions (answer removed) "configured one again, $100.") (msg := answer removed)
  TestM.assertEqual after "100,100,null"
  TestM.assert (mentions (answer again) "already was") (msg := answer again)

/-- A resident paused for a spent budget: the daemon decides whether the new one lifts that, and a
    daemon that does not answer leaves the budget set and says the pause stands. -/
@[test]
def residents_aBudgetPauseIsTheDaemonsToLift : Test := do
  let paused (reason : String) (answers) : Fake.World :=
    let x : Fake.M Unit := Interactive.saveSession
      { id := "resident-secretary", createdAt := "2026-07-23T10:00:00Z"
        lastActivityAt := "2026-07-23T10:05:00Z", status := .paused, resident := "secretary"
        pausedReason := some reason }
    { (Fake.run x residentWorld).2 with daemonAnswers := answers }
  let set := write .operator .put "residents/secretary/budget" "{\"budgetPerDay\": 200}"
  let ask (w : Fake.World) := runFake set w
  let (lifted, w1) ← ask (paused "budget:2026-07-24" [.ok "{\"id\": \"resumed\"}"])
  let (kept, _) ← ask (paused "budget:2026-07-24" [.ok "{\"id\": \"unchanged\"}"])
  let (failed, w3) ← ask (paused "budget:2026-07-24" [.ok "{\"error\": \"try again\"}"])
  let (operators, w4) ← ask (paused "operator" [])
  TestM.assertEqual (sentTypes w1) ["resident_budget_changed"]
  TestM.assert (mentions (answer lifted.join) "\"resumed\":true") (msg := answer lifted.join)
  TestM.assert (mentions (answer kept.join) "stays paused") (msg := answer kept.join)
  TestM.assert (mentions (answer failed.join) "still paused" &&
    mentions (answer failed.join) "try again") (msg := answer failed.join)
  TestM.assertEqual w3.residentBudgets.size 1 (msg := "set all the same")
  TestM.assertEqual (status operators.join, sentTypes w4) ("200", [])
    (msg := "an operator's pause is not the budget's")

/-- `residentWorld` where both residents have a spawn policy; an API client names the librarian. -/
private def spawningWorld : Fake.World :=
  let idn (name : String) := (name, s!"\{\"name\": \"{name}\", \"resident\": \
\{\"spawn_policy\": \{\"max_tasks\": 3, \"max_budget\": 2}}}", (none : Option String))
  { residentWorld with identities := [idn "secretary", idn "librarian"] }

@[test]
def residents_onlyTheOperatorSetsATaskLimitAndWithinBounds : Test := do
  let put (who : Principal) (body : String) (name := "secretary") :=
    write who .put s!"residents/{name}/max-tasks" body
  let (r, w) ← runFake (do
    return (← [put (.client secretaryClient) "{\"maxTasksPerDay\": 9}",
        write (.client secretaryClient) .delete "residents/secretary/max-tasks",
        renderStoreWrite host id none (.client secretaryClient) .put "residents/secretary/max-tasks"
          "{\"maxTasksPerDay\": 9}",
        put .operator "{\"maxTasksPerDay\": \"5\"}", put .operator "{\"maxTasksPerDay\": null}",
        put .operator "{\"maxTasksPerDay\": -1}", put .operator "{\"maxTasksPerDay\": 1.5}",
        put .operator "{\"maxTasksPerDay\": 101}", put .operator "{\"maxTasksPerDay\": 1e400}",
        put .operator "{}", put .operator "{\"maxTasksPerDay\": 5}" "nobody",
        put .operator "{\"maxTasksPerDay\": 5}" "librarian",
        write .operator .post "residents/secretary/max-tasks" "{\"maxTasksPerDay\": 5}"].mapM id,
      ← put .operator "{\"maxTasksPerDay\": 0}", ← put .operator "{\"maxTasksPerDay\": 5}"))
    spawningWorld
  let some (refused, zero, set) := r | return
  TestM.assertEqual (refused.map status)
    ["403", "403", "403", "400", "400", "400", "400", "400", "400", "400", "404", "409", "405"]
  TestM.assertEqual (status zero, status set) ("200", "200") (msg := answer set)
  TestM.assert (mentions (answer set) "\"maxTasksPerDay\":5" &&
    mentions (answer set) "\"configuredMaxTasksPerDay\":3") (msg := answer set)
  TestM.assertEqual (w.residentTaskLimits.toList.map fun l => (l.resident, l.max_tasks))
    [("secretary", 5)] (msg := "only the operator's is stored, in place of the one before")
  TestM.assertEqual (sentTypes w) [] (msg := "nothing is asked of the daemon")
  let (r, _) ← runFake (put .operator "{\"maxTasksPerDay\": 5}") residentWorld
  TestM.assertEqual (status r.join) "409" (msg := "without a spawn policy there is nothing to limit")

/-- The page shows the limit in force, the configured one and when the operator's was set, and the
    day's ceiling follows; a resident that queues through an API client has none of them. -/
@[test]
def residents_aTaskLimitIsShownAndRemoved : Test := do
  let state (name : String) : Fake.M String := do
    match ← renderStoreApi host none s!"residents/{name}" .empty none with
    | some (.ok j) => return ",".intercalate <|
        (["maxTasksPerDay", "configuredMaxTasksPerDay", "maxTasksSetAt"].map fun k =>
          ((j.getObjVal? k).toOption.map (·.compress)).getD "absent") ++
        [((j.getObjVal? "tasksToday" >>= (·.getObjVal? "ceiling")).toOption.map (·.compress)).getD
          "absent"]
    | _ => return "no answer"
  let (r, _) ← runFake (do
    let _ ← write .operator .put "residents/secretary/max-tasks" "{\"maxTasksPerDay\": 5}"
    let set ← state "secretary"
    let removed ← write .operator .delete "residents/secretary/max-tasks"
    return (set, removed, ← state "secretary", ← state "librarian",
      ← write .operator .delete "residents/secretary/max-tasks")) spawningWorld
  let some (set, removed, after, viaClient, again) := r | return
  TestM.assertEqual set "5,3,\"2026-07-24T00:00:00Z\",10"
  TestM.assert (mentions (answer removed) "configured one again, 3 tasks.") (msg := answer removed)
  TestM.assertEqual after "3,3,null,6"
  TestM.assertEqual viaClient "null,null,null,null"
  TestM.assert (mentions (answer again) "already was") (msg := answer again)

@[test]
def residents_aWatchOnAFeedItDoesNotHaveIsRefusedBeforeTheDaemon : Test := do
  let (r, w) ← runFake (write .operator .post "residents/secretary/watches"
    "{\"feed\": \"irc\", \"key\": {\"stream\": \"general\", \"topic\": \"deploys\"}}") residentWorld
  TestM.assertEqual (status r.join) "400" (msg := answer r.join)
  TestM.assertEqual (sentTypes w) []
  let (r2, w2) ← runFake (write .operator .post "residents/nobody/pause") residentWorld
  TestM.assertEqual (status r2.join) "404"
  TestM.assertEqual (sentTypes w2) []

/-- A person's message to a resident, handed over or queued behind a busy turn, and the operator's
    resume and reset: each forwarded to the daemon, and its answer relayed. -/
@[test]
def residents_aMessageIsHandedOverOrQueuedAndAResidentIsResumedAndReset : Test := do
  let (r, w) ← runFake (do
    return (← write .operator .post "residents/secretary/messages" "{\"text\": \"hi\"}",
      ← write .operator .post "residents/secretary/messages" "{\"text\": \"and this\"}",
      ← write .operator .post "residents/secretary/resume",
      ← write .operator .post "residents/secretary/reset"))
    { residentWorld with
      daemonAnswers := [.ok "{\"id\": \"7\"}", .ok "{\"queued\": 3, \"why\": \"it is busy\"}", ok, ok] }
  let some (handed, queued, resume, reset) := r | return
  TestM.assertEqual (answer handed)
    "200 {\"name\":\"secretary\",\"queued\":false,\"seq\":7,\"sessionId\":\"resident-secretary\"}"
  TestM.assertEqual (answer queued)
    "200 {\"inboxItem\":3,\"name\":\"secretary\",\"queued\":true,\"sessionId\":\"resident-secretary\",\"why\":\"it is busy\"}"
  TestM.assertEqual (answer resume) "200 {\"action\":\"resume\",\"name\":\"secretary\"}"
  TestM.assertEqual (answer reset) "200 {\"action\":\"reset\",\"name\":\"secretary\"}"
  TestM.assertEqual (sentTypes w)
    ["resident_message", "resident_message", "resident_control", "resident_control"]
  TestM.assertEqual ((w.daemonRequests[0]!.getObjValAs? String "text").toOption) (some "hi")
  TestM.assertEqual ((w.daemonRequests.toList.drop 2).map fun j =>
      ((j.getObjValAs? String "name").toOption, (j.getObjValAs? String "action").toOption))
    [(some "secretary", some "resume"), (some "secretary", some "reset")]

/-! ## Sessions -/

/-- A turn posted to a live session, and an interrupt: forwarded to the daemon, which answers the
    seq the turn was written at. -/
@[test]
def interactive_aTurnIsPostedAndATurnInterrupted : Test := do
  let w0 := (Fake.run (Interactive.saveSession
      { id := "s-2", createdAt := "2026-07-23T10:00:00Z", lastActivityAt := "2026-07-23T10:05:00Z"
        status := .idle }) { epoch := t0 }).2
  let (r, w) ← runFake (do
    return (← write .operator .post "interactive/s-2/messages" "{\"text\": \"go on\"}",
      ← write .operator .post "interactive/s-2/interrupt"))
    { w0 with daemonAnswers := [.ok "{\"id\": \"12\"}", ok] }
  let some (turn, interrupt) := r | return
  TestM.assertEqual (answer turn) "200 {\"id\":\"s-2\",\"seq\":12}"
  TestM.assertEqual (answer interrupt) "200 {\"id\":\"s-2\"}"
  TestM.assertEqual (sentTypes w) ["interactive_message", "interactive_interrupt"]
  TestM.assertEqual (w.daemonRequests.toList.map fun j =>
      ((j.getObjValAs? String "id").toOption, (j.getObjValAs? String "text").toOption))
    [(some "s-2", some "go on"), (some "s-2", none)]

@[test]
def interactive_refusalsBeforeTheDaemonAndAnEndedSession : Test := do
  let w0 := (Fake.run (Interactive.saveSession
      { id := "s-1", createdAt := "2026-07-23T10:00:00Z", lastActivityAt := "2026-07-23T10:05:00Z"
        status := .ended }) { epoch := t0 }).2
  let start (budget : String) :=
    write .operator .post "interactive"
      s!"\{\"upstream\": \"o/r\", \"fork\": \"f/r\", \"budget\": {budget}}"
  let (r, w) ← runFake (do
    return (← start "1000", ← start "\"5\"", ← write .operator .delete "interactive/s-1",
      ← write .operator .post "interactive/s-1/messages" "{\"text\": \"  \"}",
      ← write .operator .post "interactive/none/interrupt")) w0
  let some (tooMuch, notNumber, ended, empty, none_) := r | return
  TestM.assertEqual (status tooMuch) "400" (msg := answer tooMuch)
  TestM.assertEqual (status notNumber) "400" (msg := answer notNumber)
  TestM.assertEqual (status ended) "204" (msg := "an ended session is ended without the daemon")
  TestM.assertEqual (status empty) "400"
  TestM.assertEqual (status none_) "404"
  TestM.assertEqual (sentTypes w) []
  -- A backend the daemon cannot host a session on is the caller's mistake, not a conflict.
  let (r2, w2) ← runFake (start "2")
    { w0 with daemonAnswers := [.ok "{\"error\": \"backend x cannot host an interactive session\"}"] }
  TestM.assertEqual (status r2.join) "400" (msg := answer r2.join)
  TestM.assertEqual (sentTypes w2) ["interactive_start"]

end OrchestraTest.DashboardWrites
