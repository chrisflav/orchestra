import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra
open Orchestra.TaskRunner

/-!
# Who a task runs as, in a fake world

The identity a task names, the API client that queued it, and the App installation its GitHub
token comes from. These used to read `<config>/identities` and `<config>/clients` and ask GitHub
directly, so the tests needed a directory per case (`IdentityTest`) or could only check the pure
decision (`InstallationFallbackTest`). Here the records are `Fake.World` fields, and the App is the
fake's, which records which installation was looked up for the task.
-/

namespace OrchestraTest.IdentityEffects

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

private def record (name : String) (extra : String := "") : String :=
  s!"\{\"name\": \"{name}\"{extra}}"

/-! ## Identities -/

@[test]
def loadIdentity_fillsInTheSecretsAndReadsTheInstructions : Test := do
  let w : Fake.World :=
    { identities := [("ada", record "ada" ", \"kleis_token\": \"{{ada_token}}\"", some "Be brief.")]
      secrets := [("ada_token", "tok-ada")] }
  let (i, _) ← runFake (Identity.loadIdentity "ada") w
  TestM.assertEqual (i.bind (·.map (·.kleisToken))) (some (some "tok-ada"))
    (msg := "the record's reference is replaced by the secret")
  TestM.assertEqual (i.bind (·.map (·.agents))) (some (some "Be brief."))
  let (i, _) ← runFake (Identity.loadIdentity "bob") w
  TestM.assertEqual (i.map (·.isNone)) (some true) (msg := "no record, no identity")

@[test]
def loadIdentity_refusesARecordStoredUnderAnotherNameAndAnUnusableName : Test := do
  let (e, _) := errorOf (Identity.loadIdentity "ada") { identities := [("ada", record "eve", none)] }
  TestM.assert (mentions e "identities/ada/identity.json: this record names the identity 'eve', \
but it is stored as 'ada'") s!"refused: {e}"
  let (e, _) := errorOf (Identity.loadIdentity "../ada") { identities := [("../ada", record "../ada", none)] }
  TestM.assert (mentions e "is not a usable identity name") s!"refused before the store: {e}"

@[test]
def loadAllIdentities_sortsByNameAndSkipsABrokenRecordSayingSo : Test := do
  let w : Fake.World :=
    { identities := [("zed", record "zed", none), ("broken", "{not json", none),
                     ("ada", record "ada", none)] }
  let (is, w) ← runFake Identity.loadAllIdentities w
  TestM.assertEqual (is.map (·.toList.map (·.name))) (some ["ada", "zed"])
  TestM.assertEqual w.log.size 1
  TestM.assert (w.log.any (mentions · "[identity] broken: not a usable identity record"))
    s!"the broken one is reported: {w.log}"

@[test]
def requireIdentity_namesTheIdentitiesThereAre : Test := do
  let (e, _) := errorOf (Identity.requireIdentity "bob")
    { identities := [("zed", record "zed", none), ("ada", record "ada", none)] }
  TestM.assertEqual e "no identity named 'bob' is configured in identities (ada, zed)"
  let (e, _) := errorOf (Identity.requireIdentity "bob") {}
  TestM.assertEqual e "no identity named 'bob' is configured in identities (none are configured)"

/-! ## API clients -/

private def clientFile (secret : String) (extra : String := "") : String :=
  s!"\{\"token\": \"\{\{{secret}}}\"{extra}}"

private def longToken (c : Char) : String := String.ofList (List.replicate 40 c)

@[test]
def loadAllClients_resolvesTokensAndLeavesOutABrokenFile : Test := do
  let w : Fake.World :=
    { clients := [("ci", clientFile "ci_token"), ("bad", "{\"token\": 3}"),
                  ("gone", clientFile "missing")]
      secrets := [("ci_token", longToken 'a')] }
  let (cs, w) ← runFake ApiClient.loadAllClients w
  TestM.assertEqual (cs.map (·.toList.map (·.name))) (some ["ci"])
  TestM.assertEqual (cs.bind (·[0]?) |>.map (·.token)) (some (longToken 'a'))
  TestM.assertEqual w.log.size 2 (msg := s!"each broken file reported once: {w.log}")
  TestM.assert (w.log.any (mentions · "'missing', which secrets.json does not define"))
    s!"a token naming no secret: {w.log}"

@[test]
def loadClient_refusesAnUnusableNameAndSoDoesTheRealStore : Test := do
  let (e, _) := errorOf (ApiClient.loadClient "../ci")
    { clients := [("../ci", clientFile "ci_token")], secrets := [("ci_token", longToken 'a')] }
  TestM.assert (mentions e "is not a usable client name") s!"refused before the store: {e}"
  -- The real store refuses as well, rather than read a file next to the clients directory.
  let dir ← IO.FS.createTempDir
  IO.FS.createDirAll (dir / "clients")
  IO.FS.writeFile (dir / "ci.json") (clientFile "ci_token")
  let e ← try
      match ← (withClientsDir { path? := some (dir / "clients") } (clientRecord "../ci") :
          IO (Option (System.FilePath × String))) with
      | some (p, _) => pure s!"read {p}"
      | none => pure "no error"
    catch e => pure (toString e)
    finally
      IO.FS.removeDirAll dir
  TestM.assert (mentions e "is not a usable client name") s!"the IO store refused: {e}"

@[test]
def authenticate_aTokenTwoClientsShareNamesNeither : Test := do
  let w : Fake.World :=
    { clients := [("one", clientFile "shared"), ("two", clientFile "shared"),
                  ("three", clientFile "own")]
      secrets := [("shared", longToken 's'), ("own", longToken 'o')] }
  let (c, w) ← runFake (ApiClient.authenticate (longToken 's')) w
  TestM.assertEqual (c.map (·.isNone)) (some true)
  TestM.assert (w.log.any (mentions · "one, two share a token")) s!"said so: {w.log}"
  let (c, _) ← runFake (ApiClient.authenticate (longToken 'o')) w
  TestM.assertEqual (c.bind (·.map (·.name))) (some "three")
  let (c, _) ← runFake (ApiClient.authenticate "") w
  TestM.assertEqual (c.map (·.isNone)) (some true) (msg := "no token, no client")

@[test]
def forResident_takesTheFirstByNameAndSaysThereAreTwo : Test := do
  let w : Fake.World :=
    { clients := [("zulip-b", clientFile "b" ", \"resident\": \"secretary\""),
                  ("zulip-a", clientFile "a" ", \"resident\": \"secretary\"")]
      secrets := [("a", longToken 'a'), ("b", longToken 'b')] }
  let (c, w) ← runFake (ApiClient.forResident "secretary") w
  TestM.assertEqual (c.bind (·.map (·.name))) (some "zulip-a")
  TestM.assert (w.log.any (mentions · "zulip-a, zulip-b all name resident 'secretary'"))
    s!"said so: {w.log}"

/-! ## The installation a task's token comes from -/

private def upstream : Repository := { owner := "chrisflav", name := "orchestra" }
private def fork : Repository := { owner := "chrisflav-agents", name := "orchestra" }
private def pat : String := "ghp_thepat"

private def cfg : AppConfig := { appId := 1, privateKeyPath := "", pat }

private def mint (c : AppConfig := cfg) (repo : Option RepoPair := some { upstream, fork })
    (readOnly : Bool := false) (client : Option String := none) : Fake.M TaskGitHubAuth :=
  TaskGitHubAuth.mint c repo readOnly none client

@[test]
def mint_looksUpTheForksOwnerUnlessAnInstallationIsConfigured : Test := do
  let (a, w) ← runFake mint { installations := [("chrisflav-agents", 7)] }
  TestM.assertEqual (a.bind (·.installationId)) (some 7)
  TestM.assertEqual (a.map (·.appToken)) (some "ghs-fake-7-1")
  TestM.assertEqual w.installationLookups #[.owner "chrisflav-agents"]
  let (a, w) ← runFake (mint { cfg with installationId := some 5 }) {}
  TestM.assertEqual (a.bind (·.installationId)) (some 5)
  TestM.assertEqual w.installationLookups #[.configured 5]

@[test]
def mint_aTaskWithoutARepositoryUsesTheOrganisationOrNothing : Test := do
  let withOrg := { cfg with defaultOrganization := some "chrisflav-agents" }
  let (a, w) ← runFake (mint withOrg none) { installations := [("chrisflav-agents", 9)] }
  TestM.assertEqual (a.bind (·.installationId)) (some 9)
  TestM.assertEqual w.installationLookups #[.organisation "chrisflav-agents"]
  -- No organisation configured: no token at all, and the task still runs.
  let (a, w) ← runFake (mint cfg none) {}
  TestM.assertEqual (a.map (·.appToken)) (some "")
  TestM.assertEqual w.installationLookups #[.noLookup]
  -- An organisation the App is not installed on is a configuration mistake, not a fallback.
  let (e, _) := errorOf (mint withOrg none) {}
  TestM.assert (mentions e "no installation found for owner 'chrisflav-agents'") s!"thrown: {e}"

@[test]
def mint_withoutAnInstallationOnlyAReadOnlyTaskRuns : Test := do
  let (e, w) := errorOf mint {}
  TestM.assert (mentions e "no installation found for owner 'chrisflav-agents'") s!"refused: {e}"
  TestM.assertEqual w.tokensMinted.size 0
  let (a, _) ← runFake (mint (readOnly := true)) {}
  TestM.assertEqual (a.map (·.appToken)) (some "") (msg := "the run gets no token")
  TestM.assertEqual (a.map (·.fetchToken)) (some "")
    (msg := "github.pat alone vouches for nothing, so the fetch is anonymous")

@[test]
def mint_theQueuingClientsFileVouchesForThePat : Test := do
  let vouching := clientFile "ci" ", \"queue_policy\": {\"repos\": [\"chrisflav/orchestra\"]}"
  let w : Fake.World := { clients := [("ci", vouching)], secrets := [("ci", longToken 'c')] }
  let (a, _) ← runFake (mint (readOnly := true) (client := some "ci")) w
  TestM.assertEqual (a.map (·.fetchToken)) (some pat) (msg := "the client names the repository")
  -- A client file that cannot be read vouches for nothing, and does not fail the task.
  let (a, _) ← runFake (mint (readOnly := true) (client := some "ci"))
    { w with clients := [("ci", "{")] }
  TestM.assertEqual (a.map (·.fetchToken)) (some "")

@[test]
def mint_anInstalledTaskFetchesAVouchedForUpstreamWithThePat : Test := do
  let installed : Fake.World := { installations := [("chrisflav-agents", 7)] }
  -- github.pat alone vouches for nothing: the upstream is fetched with the installation token.
  let (a, _) ← runFake mint installed
  TestM.assertEqual (a.map (·.fetchToken)) (some "ghs-fake-7-1")
  -- A github.pats entry covering the upstream does.
  let vouching := { cfg with patEntries := #[{ label := "mine", token := pat, repos := ["chrisflav/*"] }] }
  let (a, _) ← runFake (mint vouching) installed
  TestM.assertEqual (a.map (·.fetchToken)) (some pat) (msg := "the upstream is fetched with the PAT")
  TestM.assertEqual (a.map (·.forkToken)) (some "ghs-fake-7-1") (msg := "the fork with the App")
  TestM.assertEqual (a.map (·.appToken)) (some "ghs-fake-7-1") (msg := "and the run gets the App's")
  -- Unless the App is installed on the upstream's owner too: then the installation token, as before.
  let (a, w) ← runFake (mint vouching) { installations := [("chrisflav-agents", 7), ("chrisflav", 8)] }
  TestM.assertEqual (a.map (·.fetchToken)) (some "ghs-fake-7-1")
    (msg := "an upstream whose owner has an installation is fetched with the installation token")
  TestM.assertEqual w.installationLookups #[.owner "chrisflav-agents", .owner "chrisflav"]
  TestM.assertEqual w.tokensMinted #[7] (msg := "asked without minting a token of the other installation")
  -- And when the fork is the upstream, nothing more is asked and the PAT is not used.
  let (a, w) ← runFake (mint vouching (some { upstream, fork := upstream }))
    { installations := [("chrisflav", 8)] }
  TestM.assertEqual (a.map (·.fetchToken)) (some "ghs-fake-8-1")
  TestM.assertEqual w.installationLookups #[.owner "chrisflav"]

end OrchestraTest.IdentityEffects
