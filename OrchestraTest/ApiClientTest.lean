import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra
open Orchestra.ApiClient

namespace OrchestraTest.ApiClient

/-! What an API client may queue over HTTP (`Orchestra.ApiClient`): reading its file, reading a
    request, checking one against the other, and the entry that comes out. All of that is pure;
    the store's half — finding an entry by its `external_id`, and refusing a second one — runs
    against the test database. -/

private def token : String := "0123456789abcdef0123456789abcdef"

private def secrets : List (String × String) := [("review_token", token)]

private def parseJson (s : String) : Json :=
  (Json.parse s).toOption.getD Json.null

private def reviewerFile : String :=
  "{\"token\": \"{{review_token}}\", \"backend\": \"claude\", \"model\": \"sonnet\",
    \"read_only\": true, \"kleis_spec\": \"reviewer\", \"kleis_narrow\": [\"github: only read\"],
    \"queue_policy\": {\"repos\": [\"acme/widgets\"], \"models\": [\"opus\"],
                       \"max_budget\": 3.0, \"priority\": 20},
    \"max_active\": 2}"

private def clientOf (body : String) : Except String ApiClient :=
  parse "reviews" (parseJson body) secrets

private def reviewer : ApiClient :=
  match clientOf reviewerFile with
  | .ok c    => c
  | .error _ => { name := "?", token := "", defaults := {}, policy := {} }

private def requestOf (body : String) : Except String QueueRequest :=
  parseRequest (parseJson body)

/-- `msg` mentions `needle`. -/
private def mentions (msg needle : String) : Bool :=
  (msg.splitOn needle).length > 1

/-! ## The client file -/

@[test]
def aClientFileIsReadWithItsTokenResolved : Test := do
  match clientOf reviewerFile with
  | .error e => TestM.fail s!"the reviewer client should parse: {e}"
  | .ok c =>
    TestM.assertEqual c.token token (msg := "the token comes from secrets.json")
    TestM.assertEqual c.defaults.model (some "sonnet")
    TestM.assertEqual c.defaults.kleisSpec (some "reviewer")
    TestM.assert c.defaults.readOnly "read_only is the client's"
    TestM.assertEqual c.policy.priority 20
    TestM.assertEqual c.maxActive 2

@[test]
def aLiteralTokenIsRefused : Test := do
  match clientOf ("{\"token\": \"" ++ token ++ "\"}") with
  | .ok _ => TestM.fail "a token written into the client file should be refused"
  | .error e => TestM.assert (mentions e "reference to a secret") e

@[test]
def aTokenNamingAMissingSecretIsRefused : Test := do
  match clientOf "{\"token\": \"{{nope}}\"}" with
  | .ok _ => TestM.fail "a reference to a secret that is not defined should be refused"
  | .error e => TestM.assert (mentions e "'nope'") e

@[test]
def aShortTokenIsRefused : Test := do
  match parse "reviews" (parseJson "{\"token\": \"{{t}}\"}") [("t", "short")] with
  | .ok _ => TestM.fail "a token of five characters should be refused"
  | .error e => TestM.assert (mentions e "32 characters") e

@[test]
def anUnknownFieldInAClientFileIsRefused : Test := do
  match clientOf "{\"token\": \"{{review_token}}\", \"queuePolicy\": {}}" with
  | .ok _ => TestM.fail "a misspelt 'queue_policy' should be refused, not read as absent"
  | .error e => TestM.assert (mentions e "queuePolicy") e

@[test]
def maxTasksIsRefusedInAClientPolicy : Test := do
  match clientOf "{\"token\": \"{{review_token}}\", \"queue_policy\": {\"max_tasks\": 5}}" with
  | .ok _ => TestM.fail "max_tasks means nothing for a client and should be refused"
  | .error e => TestM.assert (mentions e "max_active") e

@[test]
def allowPreClaimIsRefusedInAClientPolicy : Test := do
  match clientOf
      "{\"token\": \"{{review_token}}\", \"queue_policy\": {\"allow_pre_claim\": true}}" with
  | .ok _ => TestM.fail "a client cannot bind an issue, so allow_pre_claim should be refused"
  | .error e => TestM.assert (mentions e "allow_pre_claim") e

@[test]
def anUnknownToolIsRefused : Test := do
  match clientOf "{\"token\": \"{{review_token}}\", \"tools\": [\"rm_rf\"]}" with
  | .ok _ => TestM.fail "a tool no task could hold should be refused"
  | .error e => TestM.assert (mentions e "rm_rf") e

/-! ## The request -/

@[test]
def aRequestNeedsAPrompt : Test := do
  match requestOf "{\"upstream\": \"acme/widgets\"}" with
  | .ok _ => TestM.fail "a request with no prompt should be refused"
  | .error e => TestM.assert (mentions e "prompt") e

@[test]
def anUnknownRequestFieldIsRefused : Test := do
  match requestOf "{\"prompt\": \"review\", \"priority\": 100}" with
  | .ok _ => TestM.fail "a priority the client cannot set should be refused, not ignored"
  | .error e => TestM.assert (mentions e "priority") e

@[test]
def aSeriesIsRefused : Test := do
  match requestOf "{\"prompt\": \"review\", \"series\": \"parser\"}" with
  | .ok _ => TestM.fail "a client naming a series could move the operator's series pointer"
  | .error e => TestM.assert (mentions e "series") e

@[test]
def aBudgetUnderACentIsRefused : Test := do
  match requestOf "{\"prompt\": \"review\", \"budget\": -1}" with
  | .ok _ => TestM.fail "a negative budget should be refused"
  | .error e => TestM.assert (mentions e "0.01") e

@[test]
def anIssueNumberNeedsAnUpstream : Test := do
  match requestOf "{\"prompt\": \"review\", \"issue_number\": 7}" with
  | .ok _ => TestM.fail "an issue number without a repository names nothing"
  | .error e => TestM.assert (mentions e "upstream") e

@[test]
def anUpstreamThatIsAPathIsRefused : Test := do
  match requestOf "{\"prompt\": \"review\", \"upstream\": \"../widgets\"}" with
  | .ok _ => TestM.fail "'..' becomes a clone path component and should be refused"
  | .error _ => TestM.assert true

/-! ## The policy -/

@[test]
def aRequestInheritsTheClientsDefaults : Test := do
  match requestOf "{\"prompt\": \"review #7\", \"upstream\": \"acme/widgets\",
                    \"issue_number\": 7, \"external_id\": \"job-1\"}" with
  | .error e => TestM.fail s!"the request should parse: {e}"
  | .ok r =>
    match reviewer.resolve r with
    | .error e => TestM.fail s!"the request should be allowed: {e}"
    | .ok res =>
      TestM.assertEqual res.model (some "sonnet") (msg := "model inherited")
      TestM.assert (res.budget == some 3.0) "max_budget is the default"
      TestM.assertEqual res.priority 20 (msg := "priority is the policy's")
      TestM.assert res.readOnly "read_only inherited"
      TestM.assertEqual res.kleisSpec (some "reviewer") (msg := "the client's kleis source")

@[test]
def aRepositoryOutsideThePolicyIsRefused : Test := do
  match requestOf "{\"prompt\": \"review\", \"upstream\": \"evil/repo\"}" with
  | .error e => TestM.fail s!"the request should parse: {e}"
  | .ok r =>
    match reviewer.resolve r with
    | .ok _ => TestM.fail "evil/repo is not in the client's policy"
    | .error e => TestM.assert (mentions e "client 'reviews'") e

@[test]
def aClientsQueuePolicyHonoursExclusions : Test := do
  let file := "{\"token\": \"{{review_token}}\", \"queue_policy\": {\"repos\":
    [\"chrisflav/*\", \"!chrisflav/nixos-config\", \"!chrisflav/orchestra-config\"]}}"
  match clientOf file with
  | .error e => TestM.fail s!"the client should parse: {e}"
  | .ok c =>
    match requestOf "{\"prompt\": \"review\", \"upstream\": \"chrisflav/orchestra\"}" with
    | .error e => TestM.fail s!"the request should parse: {e}"
    | .ok r => if let .error e := c.resolve r then TestM.fail s!"should be allowed: {e}"
    match requestOf "{\"prompt\": \"review\", \"upstream\": \"ChrisFlav/NixOS-Config\"}" with
    | .error e => TestM.fail s!"the request should parse: {e}"
    | .ok r => match c.resolve r with
      | .ok _ => TestM.fail "an excluded repository should be refused"
      | .error e =>
        TestM.assert (mentions e "its queue_policy allows chrisflav/* except \
chrisflav/nixos-config, chrisflav/orchestra-config") e
    match requestOf "{\"prompt\": \"review\", \"upstream\": \"chrisflav/nixos-config.git\"}" with
    | .error e => TestM.fail s!"the request should parse: {e}"
    | .ok r => if let .ok _ := c.resolve r then
      TestM.fail "an excluded repository should be refused with a trailing .git too"
  match clientOf "{\"token\": \"{{review_token}}\", \"queue_policy\": {\"repos\": [\"!x\"]}}" with
  | .ok _ => TestM.fail "a malformed exclusion should be refused when the file is read"
  | .error e => TestM.assert (mentions e "'!x'") e

@[test]
def aBudgetOverTheCeilingIsRefused : Test := do
  match requestOf "{\"prompt\": \"review\", \"upstream\": \"acme/widgets\", \"budget\": 50}" with
  | .error e => TestM.fail s!"the request should parse: {e}"
  | .ok r =>
    match reviewer.resolve r with
    | .ok _ => TestM.fail "50 USD is over the client's 3 USD ceiling"
    | .error e => TestM.assert (mentions e "3") e

@[test]
def aRequestMayNarrowButNotRenameItsKleisSource : Test := do
  match requestOf "{\"prompt\": \"review\", \"kleis_narrow\": [\"github: none\"]}" with
  | .error e => TestM.fail s!"the request should parse: {e}"
  | .ok r =>
    match reviewer.resolve r with
    | .error e => TestM.fail s!"narrowing should be allowed: {e}"
    | .ok res =>
      TestM.assertEqual res.kleisNarrow ["github: only read", "github: none"]
        (msg := "the client's narrowings, then the request's")
  match requestOf "{\"prompt\": \"review\", \"kleis_spec\": \"worker\"}" with
  | .ok _ => TestM.fail "a request naming a kleis spec should be refused"
  | .error e => TestM.assert (mentions e "kleis_spec") e

/-! ## The entry -/

private def resolvedEntry : Except String Queue.QueueEntry := do
  let r ← requestOf "{\"prompt\": \"review #7\", \"upstream\": \"acme/widgets\",
                      \"issue_number\": 7, \"external_id\": \"job-1\"}"
  let res ← reviewer.resolve r
  return reviewer.entry r res none "e1" "2026-10-24T00:00:00Z"

@[test]
def aReadOnlyEntryWorksInTheUpstream : Test := do
  match resolvedEntry with
  | .error e => TestM.fail e
  | .ok e =>
    TestM.assertEqual (e.repo.map (·.fork.toString)) (some "acme/widgets")
      (msg := "no fork for a read-only task")
    TestM.assertEqual e.apiClient (some "reviews")
    TestM.assertEqual e.externalId (some "job-1")
    TestM.assertEqual e.issueNumber (some 7)
    TestM.assertEqual e.tools (some []) (msg := "an explicit empty list, never a fallback")
    TestM.assert e.spawnPolicy.isNone "what a client queues cannot queue more"

@[test]
def anEntryRoundTripsItsClientFields : Test := do
  match resolvedEntry with
  | .error e => TestM.fail e
  | .ok e =>
    match (FromJson.fromJson? (ToJson.toJson e) : Except String Queue.QueueEntry) with
    | .error err => TestM.fail s!"the entry should read back: {err}"
    | .ok back =>
      TestM.assertEqual back.apiClient e.apiClient
      TestM.assertEqual back.externalId e.externalId

/-! ## The image a client's tasks run in -/

private def imagedClientFile : String :=
  "{\"token\": \"{{review_token}}\", \"read_only\": true,
    \"execution_image\": \"ghcr.io/acme/reviewer:1.4\",
    \"queue_policy\": {\"repos\": [\"acme/widgets\"],
                       \"images\": [\"ghcr.io/acme/reviewer:2.0\"]}}"

private def imagedClient : ApiClient :=
  match clientOf imagedClientFile with
  | .ok c    => c
  | .error _ => { name := "?", token := "", defaults := {}, policy := {} }

@[test]
def aClientFileCarriesAnImage : Test := do
  match clientOf imagedClientFile with
  | .error e => TestM.fail s!"a client with an image should parse: {e}"
  | .ok c =>
    TestM.assertEqual c.defaults.executionImage (some "ghcr.io/acme/reviewer:1.4")
      (msg := "what a request inherits")
    TestM.assertEqual c.policy.images ["ghcr.io/acme/reviewer:2.0"]
  match clientOf "{\"token\": \"{{review_token}}\", \"execution_image\": \"a b\"}" with
  | .ok _ => TestM.fail "a client naming a malformed image should be refused"
  | .error e => TestM.assert (mentions e "execution_image") e
  match clientOf "{\"token\": \"{{review_token}}\", \"execution_image\": \"\"}" with
  | .ok _ => TestM.fail "an empty image should be refused"
  | .error e => TestM.assert (mentions e "execution_image") e
  match clientOf "{\"token\": \"{{review_token}}\",
                   \"queue_policy\": {\"images\": [\"no good\"]}}" with
  | .ok _ => TestM.fail "a policy listing a malformed image should be refused"
  | .error e => TestM.assert (mentions e "images") e

@[test]
def aRequestInheritsTheClientsImage : Test := do
  match requestOf "{\"prompt\": \"review\", \"upstream\": \"acme/widgets\"}" with
  | .error e => TestM.fail s!"the request should parse: {e}"
  | .ok r =>
    match imagedClient.resolve r with
    | .error e => TestM.fail s!"inheriting the client's image needs no listing: {e}"
    | .ok res =>
      let e := imagedClient.entry r res none "e1" "2026-10-25T00:00:00Z"
      TestM.assertEqual e.executionImage (some "ghcr.io/acme/reviewer:1.4")
        (msg := "the entry carries the client's image")

@[test]
def aRequestMayNameOnlyAnImageThePolicyLists : Test := do
  match requestOf "{\"prompt\": \"review\", \"execution_image\": \"ghcr.io/acme/reviewer:2.0\"}" with
  | .error e => TestM.fail s!"a request naming an image should parse: {e}"
  | .ok r =>
    match imagedClient.resolve r with
    | .error e => TestM.fail s!"a listed image should be allowed: {e}"
    | .ok res => TestM.assertEqual res.executionImage (some "ghcr.io/acme/reviewer:2.0")
  match requestOf "{\"prompt\": \"review\", \"execution_image\": \"docker.io/evil:1\"}" with
  | .error e => TestM.fail s!"the request should parse: {e}"
  | .ok r =>
    match imagedClient.resolve r with
    | .ok _ => TestM.fail "an image the client's policy does not list should be refused"
    | .error e =>
      TestM.assert (mentions e "client 'reviews'") e
      TestM.assert (mentions e "queue_policy") e
  -- The reviewer client lists no images at all: it may name none, however well-formed.
  match requestOf "{\"prompt\": \"review\", \"execution_image\": \"ghcr.io/acme/reviewer:2.0\"}" with
  | .error e => TestM.fail s!"the request should parse: {e}"
  | .ok r =>
    match reviewer.resolve r with
    | .ok _ => TestM.fail "a client whose policy lists no images may name none"
    | .error e => TestM.assert (mentions e "image") e
  match requestOf "{\"prompt\": \"review\", \"execution_image\": \"a b\"}" with
  | .ok _ => TestM.fail "a malformed image in a request should be refused where it is read"
  | .error e => TestM.assert (mentions e "execution_image") e

@[test]
def aRequestCannotSetTheClientsOwnFieldsByAnotherName : Test := do
  -- `execution_image` is accepted, and bounded; a misspelling is refused rather than ignored,
  -- since an image the client believes it set and the server dropped is a task without its tools.
  match requestOf "{\"prompt\": \"review\", \"executionImage\": \"ghcr.io/acme/reviewer:2.0\"}" with
  | .ok _ => TestM.fail "a misspelt execution_image should be refused, not ignored"
  | .error e => TestM.assert (mentions e "executionImage") e
  match requestOf "{\"prompt\": \"review\", \"image\": \"ghcr.io/acme/reviewer:2.0\"}" with
  | .ok _ => TestM.fail "'image' is not a request field"
  | .error e => TestM.assert (mentions e "image") e

/-! ## The routes a client reaches -/

@[test]
def aClientReachesItsRoutesAndNothingElse : Test := do
  TestM.assertEqual (Dashboard.clientRoute? Std.Http.Method.post "/api/v1/queue") (some none)
  TestM.assertEqual (Dashboard.clientRoute? Std.Http.Method.get "/api/v1/queue/e1") (some (some "e1"))
  TestM.assertEqual (Dashboard.clientRoute? Std.Http.Method.get "/sse/v1/queue/e1") (some (some "e1"))
  TestM.assertEqual (Dashboard.clientRoute? Std.Http.Method.post "/api/v1/queue/e1/cancel") (some (some "e1"))
  TestM.assertEqual (Dashboard.clientRoute? Std.Http.Method.get "/api/v1/queue") (some none)
    (msg := "its own entries: the listing is filtered to the client (clientQueueApi)")
  TestM.assertEqual (Dashboard.clientRoute? Std.Http.Method.get "/sse/v1/queue") none
    (msg := "never streamed: the stream would send the whole queue, other clients' prompts too")
  TestM.assertEqual (Dashboard.clientRoute? Std.Http.Method.get "/api/v1/tasks/e1") none
  TestM.assertEqual (Dashboard.clientRoute? Std.Http.Method.put "/api/v1/listeners/x") none
  TestM.assertEqual (Dashboard.clientRoute? Std.Http.Method.post "/api/v1/interactive") none
  TestM.assertEqual (Dashboard.clientRoute? Std.Http.Method.post "/sse/v1/queue") none
  TestM.assertEqual (Dashboard.clientRoute? Std.Http.Method.get "/api/v1/queue/../tasks") none

@[test]
def aResidentsClientReachesItsWatchesAndNothingElse : Test := do
  TestM.assertEqual (Dashboard.clientResidentRoute? Std.Http.Method.get "/api/v1/residents/pm/watches")
    (some "pm")
  TestM.assertEqual (Dashboard.clientResidentRoute? Std.Http.Method.post "/api/v1/residents/pm/watches")
    (some "pm")
  TestM.assertEqual (Dashboard.clientResidentRoute? Std.Http.Method.post "/api/v1/residents/pm/unwatch")
    (some "pm")
  TestM.assertEqual (Dashboard.clientResidentRoute? Std.Http.Method.get "/sse/v1/residents/pm/watches")
    none (msg := "a client polls; it is not streamed")
  TestM.assertEqual (Dashboard.clientResidentRoute? Std.Http.Method.post "/api/v1/residents/pm/messages")
    none (msg := "talking to the resident is the operator's")
  TestM.assertEqual (Dashboard.clientResidentRoute? Std.Http.Method.post "/api/v1/residents/pm/reset")
    none
  TestM.assertEqual (Dashboard.clientResidentRoute? Std.Http.Method.get "/api/v1/residents/pm")
    (some "pm") (msg := "its own state: awake or asleep, turns, spend (not the inbox)")
  TestM.assertEqual (Dashboard.clientResidentRoute? Std.Http.Method.get "/api/v1/residents") none
    (msg := "not the list of every resident")
  TestM.assertEqual (Dashboard.clientResidentRoute? Std.Http.Method.get "/api/v1/residents/../watches")
    none

@[test]
def aClientFileMayNameItsResident : Test := do
  match clientOf "{\"token\": \"{{review_token}}\", \"resident\": \"planner\"}" with
  | .error e => TestM.fail s!"a client naming a resident should parse: {e}"
  | .ok c => TestM.assertEqual c.resident (some "planner")
  match clientOf reviewerFile with
  | .ok c => TestM.assertEqual c.resident none (msg := "no resident unless the file names one")
  | .error e => TestM.fail e
  match clientOf "{\"token\": \"{{review_token}}\", \"resident\": \"../x\"}" with
  | .ok _ => TestM.fail "a resident name that is not an identity name is refused"
  | .error e => TestM.assert (mentions e "resident") e

/-! ## The store -/

@[test]
def anExternalIdIsUniquePerClient : Test := do
  let outcome ← Orchestra.withTempData "api-client" do
    let base : Queue.QueueEntry :=
      { id := "a", createdAt := "2026-10-24T00:00:00Z", repo := none, prompt := "p"
      , apiClient := some "reviews", externalId := some "job-1" }
    Queue.saveEntry base
    -- Another client may use the same id for its own work.
    Queue.saveEntry { base with id := "b", apiClient := some "other" }
    -- And entries with none never collide.
    Queue.saveEntry { base with id := "c", apiClient := none, externalId := none }
    Queue.saveEntry { base with id := "d", apiClient := none, externalId := none }
    let second ← try Queue.saveEntry { base with id := "e" }; pure true
      catch _ => pure false
    let found ← Queue.findByExternalId "reviews" "job-1"
    let active ← Queue.countActiveOfClient "reviews"
    return (second, found.map (·.id), active)
  let (second, found, active) := outcome
  TestM.assert (!second) "a second entry under the same client and external_id must be refused"
  TestM.assertEqual found (some "a")
  TestM.assertEqual active 1

@[test]
def aContinuationIsFoundAndAPendingEntryWithdrawn : Test := do
  let outcome ← Orchestra.withTempData "api-client-continue" do
    let first : Queue.QueueEntry :=
      { id := "a", createdAt := "2026-10-24T00:00:00Z", repo := none, prompt := "p"
      , status := .unfinished, taskId := some "t1", apiClient := some "reviews" }
    Queue.saveEntry first
    Queue.saveEntry { first with
      id := "b", createdAt := "2026-10-24T01:00:00Z", status := .pending, taskId := none,
      continuesFrom := some "t1" }
    let next ← Queue.continuationOf "t1" (some "reviews")
    let notOthers ← Queue.continuationOf "t1" (some "other")
    let withdrawn ← Queue.cancelIfStillPending "b" { actor := "client:reviews" }
    let again ← Queue.cancelIfStillPending "b" { actor := "client:reviews" }
    let status := (← Queue.loadEntry "b").map (·.status)
    return (next.map (·.id), notOthers.isNone, withdrawn, again, status)
  let (next, notOthers, withdrawn, again, status) := outcome
  TestM.assertEqual next (some "b") (msg := "the resume carries the run on")
  TestM.assert notOthers "another client's view does not see it"
  TestM.assert withdrawn "a pending entry is withdrawn"
  TestM.assert (!again) "and only once"
  TestM.assert (status == some .cancelled) "it lands as cancelled"

/-- A client file naming `resident`, or none. -/
private def residentClient (resident : Option String) : ApiClient :=
  { name := "c", token := token, defaults := {}, policy := {}, resident }

@[test]
def theGateLetsAClientReachOnlyItsOwnResidentsWatches : Test := do
  let mine := residentClient (some "planner")
  let other := residentClient (some "secretary")
  let none_ := residentClient none
  let watches := "/api/v1/residents/planner/watches"
  for m in [Std.Http.Method.get, .post] do
    TestM.assertEqual (Dashboard.clientGate mine m watches) .allow
      (msg := "its own resident's watches")
    TestM.assertEqual (Dashboard.clientGate other m watches) .notFound
      (msg := "another resident's watches are not there")
    TestM.assertEqual (Dashboard.clientGate none_ m watches) .notFound
      (msg := "a client naming no resident reaches no resident's")
  TestM.assertEqual (Dashboard.clientGate mine .post "/api/v1/residents/planner/unwatch") .allow
  TestM.assertEqual (Dashboard.clientGate other .post "/api/v1/residents/planner/unwatch") .notFound
  TestM.assertEqual (Dashboard.clientGate mine .post "/api/v1/residents/planner/messages") .forbidden
    (msg := "its own resident's other routes stay the operator's")
  TestM.assertEqual (Dashboard.clientGate mine .post "/api/v1/residents/planner/reset") .forbidden
  TestM.assertEqual (Dashboard.clientGate mine .put "/api/v1/residents/planner/budget") .forbidden
    (msg := "a resident does not set its own budget")
  TestM.assertEqual (Dashboard.clientGate mine .delete "/api/v1/residents/planner/budget") .forbidden
  TestM.assertEqual (Dashboard.clientGate mine .get "/sse/v1/residents/planner/watches") .forbidden
  TestM.assertEqual (Dashboard.clientGate mine .delete watches) .forbidden
  TestM.assertEqual (Dashboard.clientGate none_ .post "/api/v1/queue") .allow
  TestM.assertEqual (Dashboard.clientGate none_ .get "/api/v1/queue/e1") (.ownEntry "e1")
  TestM.assertEqual (Dashboard.clientGate mine .get "/api/v1/tasks") .forbidden
  -- Its own resident's state, and nobody else's; and its own queue, never as a stream.
  TestM.assertEqual (Dashboard.clientGate mine .get "/api/v1/residents/planner") .allow
  TestM.assertEqual (Dashboard.clientGate other .get "/api/v1/residents/planner") .notFound
  TestM.assertEqual (Dashboard.clientGate none_ .get "/api/v1/residents/planner") .notFound
  TestM.assertEqual (Dashboard.clientGate mine .get "/api/v1/residents") .forbidden
  TestM.assertEqual (Dashboard.clientGate none_ .get "/api/v1/queue") .allow
  TestM.assertEqual (Dashboard.clientGate none_ .get "/sse/v1/queue") .forbidden

@[test]
def aResidentsClientReadsItsStateWithoutTheInbox : Test := do
  let j := Json.mkObj [("name", "planner"), ("status", "idle"), ("turnCount", 3),
    ("inbox", Json.mkObj [("items", Json.arr #[Json.mkObj [("text", "someone's message")]])]),
    ("feeds", Json.arr #[Json.mkObj [("checkpoint", "42")]]),
    ("lastEvent", Json.mkObj [("text", "hi")]), ("watches", Json.arr #[])]
  let c := Dashboard.residentForClient j
  for k in ["inbox", "feeds", "lastEvent"] do
    TestM.assert (c.getObjVal? k).toOption.isNone (msg := s!"{k} is the operator's")
  for k in ["name", "status", "turnCount", "watches"] do
    TestM.assert (c.getObjVal? k).toOption.isSome (msg := s!"{k} is its own state")

@[test]
def aResidentsClientOwnsWhatTheResidentQueuedWithItsTool : Test := do
  let e (client spawned : Option String) : Queue.QueueEntry :=
    { id := "e", createdAt := "2026-12-05T00:00:00Z", repo := none, prompt := "x",
      apiClient := client, spawnedBy := spawned }
  TestM.assert (Queue.isClientEntry "c" none (e (some "c") none)) "queued through the client"
  TestM.assert (!Queue.isClientEntry "c" none (e (some "d") none)) "another client's"
  TestM.assert (Queue.isClientEntry "c" (some "planner") (e none (some "resident-planner@2026-12-04")))
    "the resident's queue_task entries are its client's"
  TestM.assert (!Queue.isClientEntry "c" (some "planner") (e none (some "resident-plannerx@2026-12-04")))
    "not a resident whose name merely starts the same"
  TestM.assert (!Queue.isClientEntry "c" (some "planner") (e none (some "resident-secretary@2026-12-04")))
    "not another resident's"
  TestM.assert (!Queue.isClientEntry "c" none (e none (some "resident-planner@2026-12-04")))
    "a client naming no resident owns no resident's"
  TestM.assert (!Queue.isClientEntry "c" (some "planner") (e none (some "38999993885930690004")))
    "nor what a task queued"
  TestM.assert (!Queue.isClientEntry "c" (some "pm") (e none (some "resident-pm@ops@2026-12-04")))
    "nor a resident named pm@ops, whose stamp starts like pm's"
  for stamp in ["resident-pm", "resident-@2026-12-04", "pm@2026-12-04", "xresident-pm@2026-12-04"] do
    TestM.assert (!Queue.isClientEntry "c" (some "pm") (e none (some stamp))) s!"{stamp} is not pm's"
    TestM.assert (!Queue.isClientEntry "c" none (e none (some stamp))) s!"{stamp}, and no resident"
  TestM.assert (Queue.isClientEntry "c" (some "pm@ops") (e none (some "resident-pm@ops@2026-12-04")))
    "which is pm@ops's own"

@[test]
def theDaemonReadsAResidentWatch : Test := do
  let j := parseJson "{\"type\": \"resident_watch\", \"name\": \"planner\", \"action\": \"watch\",
    \"args\": {\"key\": {\"stream\": \"releases\"}}}"
  match (FromJson.fromJson? j : Except String DaemonRequest.DaemonRequest) with
  | .ok (.residentWatch name action args) =>
    TestM.assertEqual name "planner"
    TestM.assertEqual action "watch"
    TestM.assert (args.getObjVal? "key").toOption.isSome "the arguments are carried"
  | .ok _ => TestM.fail "a resident_watch message read as something else"
  | .error e => TestM.fail s!"a resident_watch message should parse: {e}"
  let noArgs := parseJson "{\"type\": \"resident_watch\", \"name\": \"planner\", \"action\": \"unwatch\"}"
  match (FromJson.fromJson? noArgs : Except String DaemonRequest.DaemonRequest) with
  | .ok (.residentWatch _ _ args) => TestM.assertEqual args.compress "{}"
  | _ => TestM.fail "missing args read as {}"
  for bad in ["{\"type\": \"resident_watch\", \"name\": \"planner\", \"action\": \"list_watches\"}",
              "{\"type\": \"resident_watch\", \"action\": \"watch\"}"] do
    TestM.assert (FromJson.fromJson? (parseJson bad) : Except String DaemonRequest.DaemonRequest).toOption.isNone
      (msg := s!"{bad} is refused")

@[test]
def watchArgumentsAreCheckedBeforeTheDaemon : Test := do
  let ok (s : String) (action := "watch") := (Resident.checkWatchArgs action (parseJson s) ["zulip"] 0).toOption.isSome
  TestM.assert (ok "{\"key\": {\"stream\": \"releases\"}}") "a key is enough when there is one feed"
  TestM.assert (ok "{\"key\": {\"stream\": \"releases\", \"topic\": \"v2\"}, \"until\": \"3d\"}")
    "a span reads"
  TestM.assert (!ok "{}") "no key is the caller's mistake"
  TestM.assert (!ok "{\"key\": {\"stream\": \"x\"}, \"until\": \"tomorrow\"}") "an until that does not read"
  TestM.assert (!ok "{\"key\": {\"stream\": \"x\"}, \"feed\": \"irc\"}") "an unknown feed"
  TestM.assert (ok "{\"key\": {\"stream\": \"x\"}, \"until\": \"tomorrow\"}" (action := "unwatch"))
    "unwatch does not read until"

@[test]
def theDaemonResolvesAForkForTheDashboard : Test := do
  -- The dashboard has no GitHub App key; a client's writable task gets its fork from the daemon.
  match (FromJson.fromJson? (parseJson "{\"type\": \"resolve_fork\", \"upstream\": \"acme/widgets\"}")
      : Except String DaemonRequest.DaemonRequest) with
  | .ok (.resolveFork r) => TestM.assertEqual r.toString "acme/widgets"
  | .ok _ => TestM.fail "a resolve_fork message read as something else"
  | .error e => TestM.fail s!"a resolve_fork message should parse: {e}"
  TestM.assert (FromJson.fromJson? (parseJson "{\"type\": \"resolve_fork\", \"upstream\": \"nope\"}")
      : Except String DaemonRequest.DaemonRequest).toOption.isNone "an upstream that is no owner/repo"

@[test]
def theDaemonReadsAWithdraw : Test := do
  let j := parseJson "{\"type\": \"withdraw\", \"id\": \"e1\"}"
  match (FromJson.fromJson? j : Except String DaemonRequest.DaemonRequest) with
  | .ok (.withdraw id _) => TestM.assertEqual id "e1"
  | .ok _ => TestM.fail "a withdraw message read as something else"
  | .error e => TestM.fail s!"a withdraw message should parse: {e}"

end OrchestraTest.ApiClient