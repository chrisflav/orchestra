import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra
open Orchestra.Kleis
open Lean (Json)

/-!
# A task's kleis token, in a fake world

Minting, deriving, fetching a token's setup and card, and revoking: what orchestra asks kleis for
a task, and what it does with the answers, refusals included. These used to `curl` kleis
directly, so short of a running kleis (`KleisLiveTest`) only the request bodies and the parsers
could be tested. Here kleis is `Fake.M`'s (`OrchestraTest.Fake`): it answers from a script and
records every request.
-/

namespace OrchestraTest.KleisEffects

private def cfg : KleisConfig :=
  { url := "https://kleis.test", issuerToken := "issuer", ttl := "2h", grants := ["orchestra-github"] }

private def facts : TaskFacts := { taskId := "t1" }

private def ok (body : String) : Fake.ProbeAnswer := .respond 200 #[] body

private def derived (token rid : String) (card : Option String := none) : Fake.ProbeAnswer :=
  let cardField := match card with
    | some c => s!", \"card\": {(Json.str c).compress}"
    | none => ""
  ok s!"\{\"token\": \"{token}\", \"revocation_id\": \"{rid}\", \"expires\": 99{cardField}}"

private def setupWith (card : Option String := none) : Fake.ProbeAnswer :=
  match card with
  | some c => ok (Json.mkObj [("env", Json.mkObj [("GH_TOKEN", "kleis")]), ("card", .str c)]).compress
  | none => ok (Json.mkObj [("env", Json.mkObj [("GH_TOKEN", "kleis")])]).compress

private def runFake (x : Fake.M α) (w : Fake.World := {}) : TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

/-- The error `x` ends on, or `"no error"`. -/
private def errorOf (x : Fake.M α) (w : Fake.World) : String × Fake.World :=
  match Fake.run x w with
  | (.ok _, w') => ("no error", w')
  | (.error e, w') => (toString e, w')

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

/-- The paths of every request kleis was sent, oldest first. -/
private def paths (w : Fake.World) : List String :=
  w.kleisCalls.toList.map fun
    | .post p _ => s!"POST {p}"
    | .get p _  => s!"GET {p}"

/-- The revocation ids kleis was asked to revoke, oldest first. -/
private def revoked (w : Fake.World) : List String :=
  w.kleisCalls.toList.filterMap fun
    | .post "/.kleis/v1/revoke" body => (body.getObjValAs? String "revocation_id").toOption
    | _ => none

/-! ## Minting and revoking -/

@[test]
def mint_asksForTheGrantsAndReadsTheToken : Test := do
  let (m, w) ← runFake (mintWith facts)
    { kleisTerms := cfg.terms
      kleisAnswers := [ok "{\"token\": \"tk\", \"revocation_ids\": [\"r1\", \"r2\"], \"expires\": 7}"] }
  TestM.assertEqual (m.map (·.token)) (some "tk")
  TestM.assertEqual (m.map (·.revocationId)) (some "r1") (msg := "the first revocation id")
  TestM.assertEqual (m.map (·.expires)) (some 7)
  match w.kleisCalls.toList with
  | [.post "/.kleis/v1/tokens" body] =>
    TestM.assertEqual (body.getObjValAs? (List String) "grants" |>.toOption) (some ["orchestra-github"])
    TestM.assertEqual (body.getObjValAs? String "bearer" |>.toOption) (some "orchestra:t1")
    TestM.assertEqual (body.getObjValAs? String "ttl" |>.toOption) (some "2h")
  | _ => TestM.fail s!"one POST to /tokens, got {paths w}"

@[test]
def mint_refusesATokenItCouldNotRevoke : Test := do
  let (e, _) := errorOf (mintWith facts) { kleisAnswers := [ok "{\"token\": \"tk\"}"] }
  TestM.assert (mentions e "without a revocation id") s!"refused: {e}"
  let (e, _) := errorOf (mintWith facts)
    { kleisAnswers := [.respond 403 #[] "{\"error\": \"no such grant\"}"] }
  TestM.assert (mentions e "(403): no such grant") s!"kleis's own error is reported: {e}"

@[test]
def revoke_aTokenKleisForgotIsRevoked : Test := do
  let m : Minted := { token := "tk", revocationId := "r1", expires := 0 }
  let (_, w) ← runFake (revokeWith m) { kleisAnswers := [.respond 404 #[] ""] }
  TestM.assertEqual (revoked w) ["r1"]
  let (e, _) := errorOf (revokeWith m) { kleisAnswers := [.respond 500 #[] "down"] }
  TestM.assert (mentions e "refused to revoke a task's token (500): down") s!"refused: {e}"
  -- No revocation id, no request.
  let (_, w) ← runFake (revokeWith { m with revocationId := "" })
  TestM.assertEqual w.kleisCalls.size 0
  let (_, w) ← runFake (revokeIdWith "")
  TestM.assertEqual w.kleisCalls.size 0

/-! ## Deriving and preparing -/

@[test]
def prepare_takesTheSetupsCardFirst : Test := do
  let (p, w) ← runFake (prepareWith (.spec "worker" "task") (.spec "worker") facts ["x: y"])
    { kleisAnswers := [derived "tk" "r1" (card := some "derive's"), setupWith (card := some "setup's")] }
  TestM.assertEqual (p.map (·.card)) (some "setup's")
  TestM.assertEqual (p.map (·.setup.env)) (some #[("GH_TOKEN", "kleis")])
  TestM.assertEqual (paths w) ["POST /.kleis/v1/derive", "GET /.kleis/v1/setup"]
  match w.kleisCalls[0]?, w.kleisCalls[1]? with
  | some (Fake.KleisCall.post _ body), some (Fake.KleisCall.get _ token) =>
    TestM.assertEqual (body.getObjValAs? String "spec" |>.toOption) (some "worker")
    TestM.assertEqual (body.getObjValAs? (List String) "narrow" |>.toOption) (some ["x: y"])
    TestM.assertEqual token "tk" (msg := "the setup is asked for as the new token")
  | _, _ => TestM.fail "a derive, then a setup"

@[test]
def prepare_fetchesTheCardOnlyWhenNothingCarriedOne : Test := do
  let (p, w) ← runFake (prepareWith (.spec "worker" "task") (.spec "worker") facts [])
    { kleisAnswers := [derived "tk" "r1" (card := some "derive's"), setupWith] }
  TestM.assertEqual (p.map (·.card)) (some "derive's")
  TestM.assertEqual w.kleisCalls.size 2
  let (p, w) ← runFake (prepareWith (.spec "worker" "task") (.spec "worker") facts [])
    { kleisAnswers := [derived "tk" "r1", setupWith, ok "plain card"] }
  TestM.assertEqual (p.map (·.card)) (some "plain card") (msg := "a card as text is taken as is")
  TestM.assertEqual (paths w).getLast? (some "GET /.kleis/v1/card")

@[test]
def prepare_revokesWhatItDerivedBeforeThrowing : Test := do
  -- The setup names a variable that is orchestra's to set, so it is refused.
  let badSetup := ok (Json.mkObj [("env", Json.mkObj [("HTTPS_PROXY", "elsewhere")])]).compress
  let (e, w) := errorOf (prepareWith (.spec "worker" "task") (.spec "worker") facts [])
    { kleisAnswers := [derived "tk" "r1", badSetup, ok "{}"] }
  TestM.assert (mentions e "HTTPS_PROXY") s!"the setup's refusal is what is thrown: {e}"
  TestM.assertEqual (revoked w) ["r1"] (msg := "and the token is not left live")
  -- A revocation that fails too does not hide why the preparation failed.
  let (e, w) := errorOf (prepareWith (.spec "worker" "task") (.spec "worker") facts [])
    { kleisAnswers := [derived "tk" "r1", .respond 502 #[] "bad gateway", .fail "unreachable"] }
  TestM.assert (mentions e "refused the setup for a task token (502)") s!"thrown: {e}"
  TestM.assertEqual (paths w) ["POST /.kleis/v1/derive", "GET /.kleis/v1/setup", "POST /.kleis/v1/revoke"]
  -- A derive kleis refuses leaves nothing to revoke.
  let (e, w) := errorOf (prepareWith (.spec "worker" "task") (.spec "worker") facts [])
    { kleisAnswers := [.respond 403 #[] "{\"error\": \"unknown spec\"}"] }
  TestM.assert (mentions e "from spec 'worker' for task t1 (403): unknown spec") s!"thrown: {e}"
  TestM.assertEqual w.kleisCalls.size 1

@[test]
def derive_refusesAnAmbiguousRevocation : Test := do
  let (e, _) := errorOf (deriveWith (.spec "w") facts [])
    { kleisAnswers := [ok "{\"token\": \"tk\", \"revocation_ids\": [\"a\", \"b\"]}"] }
  TestM.assert (mentions e "without a single revocation id") s!"refused: {e}"
  let (m, w) ← runFake (deriveWith (.token "parent") facts [] (ttl := some "5m"))
    { kleisAnswers := [ok "{\"token\": \"tk\", \"revocation_ids\": [\"a\"]}"] }
  TestM.assertEqual (m.map (·.revocationId)) (some "a")
  match w.kleisCalls.toList with
  | [.post _ body] =>
    TestM.assertEqual (body.getObjValAs? String "token" |>.toOption) (some "parent")
    TestM.assertEqual (body.getObjValAs? String "ttl" |>.toOption) (some "5m")
    TestM.assert (body.getObjVal? "facts" |>.toOption).isNone "a token's derive carries no facts"
  | _ => TestM.fail "one derive"

@[test]
def derive_takesTheTtlFromTheKleisItAsks : Test := do
  -- The TTL is not an argument the caller could take from another configuration: it is what the
  -- kleis being talked to is configured with, unless the caller names one for this token.
  let (_, w) ← runFake (deriveWith (.spec "w") facts [])
    { kleisTerms := { grants := [], ttl := "3h" }, kleisAnswers := [derived "tk" "r1"] }
  match w.kleisCalls.toList with
  | [.post _ body] => TestM.assertEqual (body.getObjValAs? String "ttl" |>.toOption) (some "3h")
  | _ => TestM.fail "one derive"

/-! ## Which source, resolved -/

@[test]
def prepareChosen_resolvesATaskTokenFromTheSecretsAtLaunch : Test := do
  let w : Fake.World := { secrets := [("t", " parent-token ")], kleisAnswers := [derived "tk" "r1", setupWith (card := some "c")] }
  let (p, w) ← runFake (prepareChosen (.taskToken "{{t}}") none facts []) w
  TestM.assertEqual (p.bind (·.map (·.minted.token))) (some "tk")
  match w.kleisCalls[0]? with
  | some (Fake.KleisCall.post "/.kleis/v1/derive" body) =>
    TestM.assertEqual (body.getObjValAs? String "token" |>.toOption) (some "parent-token")
      (msg := "the secret's value, trimmed")
  | _ => TestM.fail "a derive first"
  -- A secret that is not there is refused before kleis is asked anything.
  let (e, w) := errorOf (prepareChosen (.taskToken "{{gone}}") none facts []) {}
  TestM.assert (mentions e "secrets.json does not define") s!"refused: {e}"
  TestM.assertEqual w.kleisCalls.size 0
  -- As is an identity whose token went missing between the choice and the launch.
  let (e, w) := errorOf (prepareChosen .identityToken none facts []) {}
  TestM.assert (mentions e "kleis_token is gone") s!"refused: {e}"
  TestM.assertEqual w.kleisCalls.size 0

@[test]
def planSource_choosesTheKleisAndTheSource : Test := do
  let withSpec := { cfg with defaultSpec := some "worker" }
  TestM.assertEqual ((planSource (some withSpec) {} []).toOption.map (·.map (·.2)))
    (some (some (.spec "worker" "default_spec")))
  TestM.assertEqual ((planSource (some cfg) {} []).toOption.map (·.map (·.2))) (some none)
    (msg := "the legacy mint")
  TestM.assert (planSource none { taskSpec := some "s" } [] |>.toOption).isNone
    "a named source without kleis is refused"
  TestM.assert (planSource (some cfg) {} ["x"] |>.toOption).isNone
    "a narrowing the legacy mint cannot honour is refused"

end OrchestraTest.KleisEffects
