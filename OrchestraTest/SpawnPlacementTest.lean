import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra
open Orchestra.Project.Tools

/-!
# Where a queued task runs, and on whose accounts

A spawn policy — a task's `spawn_policy`, an API client's `queue_policy` — may let what it governs
pin the task it queues to a node (`nodes`, the request's `node`) and name the accounts it runs on
(`auth_sources`, the request's `auth_sources`). Named means listed, and an empty list means
nothing may be named; neither is inherited from the queueing task. `require_node` and
`require_auth_sources` make naming one mandatory, which is what confines a client to one node and
its owner's accounts. Accounts named without a mode are chosen between in the backend's
`default_auth_mode`.
-/

namespace OrchestraTest.SpawnPlacement

private def mentions (msg needle : String) : Bool := (msg.splitOn needle).length > 1

private def onLana : Json := Json.mkObj [("kubernetes.io/hostname", "lana")]

private def policy : SpawnPolicy :=
  { nodes := ["lana"], authSources := ["lana-max", "lana-pro"] }

/-! ## The policy -/

@[test]
def aPolicyReadsNodesAndAuthSources : Test := do
  let j := Json.mkObj [("nodes", Json.arr #["lana", "castor"]),
                       ("auth_sources", Json.arr #["lana-max"])]
  match (FromJson.fromJson? j : Except String SpawnPolicy) with
  | .error e => TestM.fail s!"the policy should parse: {e}"
  | .ok p =>
    TestM.assertEqual p.nodes ["lana", "castor"]
    TestM.assertEqual p.authSources ["lana-max"]
    match (FromJson.fromJson? (ToJson.toJson p) : Except String SpawnPolicy) with
    | .error e => TestM.fail s!"the policy should read back: {e}"
    | .ok back =>
      TestM.assertEqual back.nodes p.nodes (msg := "nodes round-trip")
      TestM.assertEqual back.authSources p.authSources (msg := "auth_sources round-trip")
  -- Strict, as every list in a policy is: a bare string is not read as the empty list.
  for key in ["nodes", "auth_sources"] do
    match (FromJson.fromJson? (Json.mkObj [(key, "lana")]) : Except String SpawnPolicy) with
    | .ok _ => TestM.fail s!"{key} as a bare string should be refused"
    | .error _ => pure ()

/-! ## Resolving a request -/

@[test]
def aListedNodeAndListedAccountsAreAccepted : Test := do
  match policy.resolve {} { prompt := "ship it", node := some "lana",
                            authSources := ["lana-max", "lana-pro"] } with
  | .error e => TestM.fail s!"a listed node and listed accounts should be allowed: {e}"
  | .ok r =>
    TestM.assert (r.nodeSelector == some onLana) "pinned by the hostname label"
    TestM.assertEqual r.authSources ["lana-max", "lana-pro"]

@[test]
def neitherIsInheritedNorRequired : Test := do
  match policy.resolve { executionImage := some "x" } { prompt := "ship it" } with
  | .error e => TestM.fail s!"naming neither should be allowed: {e}"
  | .ok r =>
    TestM.assert r.nodeSelector.isNone "no pin: the configured node selector"
    TestM.assert r.authSources.isEmpty "no accounts: the backend's default"

@[test]
def aNodeOutsideThePolicyIsRefused : Test := do
  match policy.resolve {} { prompt := "ship it", node := some "castor" } with
  | .ok _ => TestM.fail "a node the policy does not list should be refused"
  | .error e =>
    TestM.assert (mentions e "castor") e
    TestM.assert (mentions e "lana") s!"names the allowed ones: {e}"
  match ({} : SpawnPolicy).resolve {} { prompt := "ship it", node := some "lana" } with
  | .ok _ => TestM.fail "a policy listing no nodes lets none be named"
  | .error e => TestM.assert (mentions e "nodes") e

@[test]
def anAuthSourceOutsideThePolicyIsRefused : Test := do
  match policy.resolve {} { prompt := "ship it", authSources := ["lana-max", "castor-max"] } with
  | .ok _ => TestM.fail "an auth source the policy does not list should be refused"
  | .error e =>
    TestM.assert (mentions e "castor-max") e
    TestM.assert (mentions e "lana-max, lana-pro") s!"names the allowed ones: {e}"
  match ({} : SpawnPolicy).resolve {} { prompt := "ship it", authSources := ["lana-max"] } with
  | .ok _ => TestM.fail "a policy listing no auth sources lets none be named"
  | .error e => TestM.assert (mentions e "auth_sources") e

/-! ## Requiring a node and accounts -/

private def confining : SpawnPolicy :=
  { policy with requireNode := true, requireAuthSources := true }

@[test]
def aPolicyReadsTheRequirementsStrictly : Test := do
  let j := Json.mkObj [("nodes", Json.arr #["lana"]), ("require_node", true),
                       ("auth_sources", Json.arr #["lana-max"]), ("require_auth_sources", true)]
  match (FromJson.fromJson? j : Except String SpawnPolicy) with
  | .error e => TestM.fail s!"the policy should parse: {e}"
  | .ok p =>
    TestM.assert (p.requireNode && p.requireAuthSources) "both read"
    match (FromJson.fromJson? (ToJson.toJson p) : Except String SpawnPolicy) with
    | .error e => TestM.fail s!"the policy should read back: {e}"
    | .ok back => TestM.assert (back.requireNode && back.requireAuthSources) "both round-trip"
  match (FromJson.fromJson? (Json.mkObj []) : Except String SpawnPolicy) with
  | .error e => TestM.fail s!"an empty policy should parse: {e}"
  | .ok p => TestM.assert (!p.requireNode && !p.requireAuthSources) "off by default"
  TestM.assert (((ToJson.toJson ({} : SpawnPolicy)).getObjVal? "require_node").toOption.isNone)
    "not written when off"
  -- Strict: a requirement misread as off would let the client run anywhere.
  for key in ["require_node", "require_auth_sources"] do
    match (FromJson.fromJson? (Json.mkObj [(key, "yes")]) : Except String SpawnPolicy) with
    | .ok _ => TestM.fail s!"{key} as a string should be refused"
    | .error e => TestM.assert (mentions e key) e
  -- And one over an empty list would refuse every request.
  let overNothing : List (SpawnPolicy × String) :=
    [({ requireNode := true }, "require_node"),
     ({ requireAuthSources := true }, "require_auth_sources")]
  for (p, key) in overNothing do
    match p.validate [] with
    | .ok _ => TestM.fail s!"{key} with nothing listed should be refused"
    | .error e => TestM.assert (mentions e key) e

@[test]
def aRequiredNodeOrAccountMustBeNamed : Test := do
  match confining.resolve {} { prompt := "ship it", authSources := ["lana-max"] } with
  | .ok _ => TestM.fail "a request naming no node should be refused under require_node"
  | .error e =>
    TestM.assert (mentions e "require_node") e
    TestM.assert (mentions e "lana") s!"names the allowed ones: {e}"
  match confining.resolve {} { prompt := "ship it", node := some "lana" } with
  | .ok _ => TestM.fail "a request naming no account should be refused under require_auth_sources"
  | .error e =>
    TestM.assert (mentions e "require_auth_sources") e
    TestM.assert (mentions e "lana-max, lana-pro") s!"names the allowed ones: {e}"
  match confining.resolve {} { prompt := "ship it", node := some "lana",
                               authSources := ["lana-pro"] } with
  | .error e => TestM.fail s!"a request naming both should be allowed: {e}"
  | .ok r =>
    TestM.assert (r.nodeSelector == some onLana) "pinned"
    TestM.assertEqual r.authSources ["lana-pro"]
  -- Requiring does not widen: what is named still has to be listed.
  match confining.resolve {} { prompt := "ship it", node := some "castor",
                               authSources := ["lana-pro"] } with
  | .ok _ => TestM.fail "an unlisted node is still refused"
  | .error e => TestM.assert (mentions e "castor") e

@[test]
def aClientsPolicyMayRequireBoth : Test := do
  let file := "{\"token\": \"{{pm_token}}\", \"queue_policy\": {\"nodes\": [\"lana\"], \
\"require_node\": true, \"auth_sources\": [\"lana-max\"], \"require_auth_sources\": true}}"
  match (Json.parse file) >>= fun j =>
      ApiClient.parse "product-manager" j [("pm_token", "0123456789abcdef0123456789abcdef")] with
  | .error e => TestM.fail s!"the client file should parse: {e}"
  | .ok c =>
    match (Json.parse "{\"prompt\": \"ship it\"}") >>= ApiClient.parseRequest with
    | .error e => TestM.fail s!"the request should parse: {e}"
    | .ok r =>
      match c.resolve r with
      | .ok _ => TestM.fail "a request naming no node should be refused"
      | .error e =>
        TestM.assert (mentions e "client 'product-manager'") e
        TestM.assert (mentions e "its queue_policy") e
        TestM.assert (mentions e "lana") e

/-! ## The agent's `queue_task` -/

@[test]
def queueTaskReadsNodeAndAuthSources : Test := do
  let args := Json.mkObj [("prompt", "ship it"), ("node", "lana"),
                          ("auth_sources", Json.arr #["lana-max"])]
  match tryParseToolCall "queue_task" args with
  | some (.ok (.queueTask r)) =>
    TestM.assertEqual r.node (some "lana")
    TestM.assertEqual r.authSources ["lana-max"]
  | other => TestM.fail s!"unexpected parse: {repr other}"
  for (key, bad) in [("node", Json.num 4), ("auth_sources", Json.str "lana-max")] do
    match tryParseToolCall "queue_task" (Json.mkObj [("prompt", "ship it"), (key, bad)]) with
    | some (.error _) => pure ()
    | other => TestM.fail s!"a mistyped {key} should be refused: {repr other}"

/-! ## An API client's request -/

private def token : String := "0123456789abcdef0123456789abcdef"

private def pmClient : Except String ApiClient.ApiClient :=
  ApiClient.parse "product-manager"
    ((Json.parse "{\"token\": \"{{pm_token}}\",
       \"queue_policy\": {\"nodes\": [\"lana\"], \"auth_sources\": [\"lana-max\"]}}").toOption
      |>.getD .null)
    [("pm_token", token)]

@[test]
def aClientMayQueueOntoItsListedNodeAndAccounts : Test := do
  let some c := pmClient.toOption | TestM.fail "the client file should parse"
  let body := "{\"prompt\": \"ship it\", \"node\": \"lana\", \"auth_sources\": [\"lana-max\"]}"
  match (Json.parse body) >>= ApiClient.parseRequest with
  | .error e => TestM.fail s!"the request should parse: {e}"
  | .ok r =>
    match c.resolve r with
    | .error e => TestM.fail s!"a listed node and account should be allowed: {e}"
    | .ok res =>
      let e := c.entry r res none "e1" "2026-12-06T00:00:00Z"
      TestM.assert (e.nodeSelector == some onLana) "the entry is pinned to lana"
      TestM.assertEqual e.authSources ["lana-max"] (msg := "and runs on lana's account")
  let refused := "{\"prompt\": \"ship it\", \"node\": \"castor\", \"auth_sources\": [\"lana-max\"]}"
  match (Json.parse refused) >>= ApiClient.parseRequest with
  | .error e => TestM.fail s!"the request should parse: {e}"
  | .ok r =>
    match c.resolve r with
    | .ok _ => TestM.fail "a node outside the client's policy should be refused"
    | .error e =>
      TestM.assert (mentions e "client 'product-manager'") e
      TestM.assert (mentions e "queue_policy") e
  match (Json.parse "{\"prompt\": \"x\", \"auth_sources\": \"lana-max\"}") >>=
      ApiClient.parseRequest with
  | .ok _ => TestM.fail "auth_sources as a bare string should be refused where it is read"
  | .error e => TestM.assert (mentions e "auth_sources") e

/-! ## The mode the accounts are chosen in -/

private def distributing : AppConfig :=
  { appId := 1, privateKeyPath := ""
    agentAuthConfigs := #[{
      name := "claude", defaultAuthMode := .distribute
      authSources := #["lana-max", "lana-pro"].map fun l =>
        { label := l, kind := .oauthToken "t" } }] }

@[test]
def accountsAQueuedTaskNamesAreWalkedInTheBackendsMode : Test := do
  -- `queue_task` and an API client have no field for a mode: the entry gets the backend's.
  match policy.resolve {} { prompt := "ship it", authSources := ["lana-max", "lana-pro"] } with
  | .error e => TestM.fail s!"listed accounts should be allowed: {e}"
  | .ok r =>
    let r := r.withDefaultAuthMode distributing
    TestM.assert (r.authMode == some .distribute) "the backend's default_auth_mode"
    let (candidates, mode) :=
      Usage.resolutionFor distributing "claude" r.authSources none r.authMode
    TestM.assertEqual candidates ["lana-max", "lana-pro"]
    TestM.assert (mode == .distribute) "and that is how they are walked"
  match policy.resolve {} { prompt := "ship it" } with
  | .error e => TestM.fail s!"naming none should be allowed: {e}"
  | .ok r =>
    TestM.assert ((r.withDefaultAuthMode distributing).authMode.isNone)
      "no accounts named: nothing written, the pool keeps its own mode"
  -- The API client's entry carries it.
  let some c := pmClient.toOption | TestM.fail "the client file should parse"
  match (Json.parse "{\"prompt\": \"x\", \"auth_sources\": [\"lana-max\"]}") >>=
      ApiClient.parseRequest with
  | .error e => TestM.fail s!"the request should parse: {e}"
  | .ok q =>
    match c.resolve q with
    | .error e => TestM.fail s!"a listed account should be allowed: {e}"
    | .ok res =>
      let e := c.entry q (res.withDefaultAuthMode distributing) none "e1" "2026-12-06T00:00:00Z"
      TestM.assert (e.authMode == some .distribute) "the client's entry names the mode"

@[test]
def accountsATaskNamesItselfStayOrdered : Test := do
  -- A task file, a listener, `orchestra run`: whoever wrote the list could have written the mode,
  -- and the order is theirs.
  let (candidates, mode) :=
    Usage.resolutionFor distributing "claude" ["lana-pro", "lana-max"] none none
  TestM.assertEqual candidates ["lana-pro", "lana-max"]
  TestM.assert (mode == .ordered) "its own list, in its own order, despite distribute"
  TestM.assert ((Usage.resolutionFor distributing "claude" ["lana-pro", "lana-max"] none
    (some .distribute)).2 == .distribute) "unless it names a mode"

/-! ## A whole owner -/

@[test]
def anOwnerWildcardAdmitsEveryRepositoryOfThatOwner : Test := do
  let p : SpawnPolicy := { repos := [{ owner := "lana-agents", name := "*" }] }
  for name in ["formal-schemes", "a-repository-added-later"] do
    match p.resolve {} { prompt := "ship it", repo := some { owner := "lana-agents", name } } with
    | .error e => TestM.fail s!"lana-agents/{name} should be admitted by lana-agents/*: {e}"
    | .ok r => TestM.assert (r.repo == some { owner := "lana-agents", name }) "the one asked for"
  match p.resolve {} { prompt := "ship it", repo := some { owner := "chrisflav", name := "x" } } with
  | .ok _ => TestM.fail "another owner's repository should be refused"
  | .error e => TestM.assert (mentions e "lana-agents/*") s!"names the allowed ones: {e}"
  -- Read from a policy file as written there.
  match (FromJson.fromJson? (Json.mkObj [("repos", Json.arr #["lana-agents/*"])])
      : Except String SpawnPolicy) with
  | .error e => TestM.fail s!"lana-agents/* should parse: {e}"
  | .ok q => TestM.assert (q.repos.any (·.covers { owner := "lana-agents", name := "oka" })) "covers"

end OrchestraTest.SpawnPlacement
