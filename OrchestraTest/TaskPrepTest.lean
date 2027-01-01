import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra
open Orchestra.TaskRunner
open Lean (Json)

/-!
# A task's preparation, in a fake world

What `TaskRunner.runIOTask` does before the sandbox launch that is not the workspace or the
session itself: the GitHub token and its retries, the memory directories, the kleis token, the CA
bundle and the session they are opened with, and what the sandbox reaches kleis with once it is
open. Also the two other places a token is made: a task an agent queues (`enqueueTaskWith`) and a
resident's Zulip feed renewing its own (`Resident.Zulip.renewTokenWith`).

Each step that stays `IO` (the workspace, the session, writing files into it) is a callback here
that writes a line into the fake's log, so a test sees when it ran and in what order with the
requests kleis and GitHub were sent. Before, none of this could run short of a real App, a real
kleis and a real execution backend.
-/

namespace OrchestraTest.TaskPrep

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

private def upstream : Repository := { owner := "chrisflav", name := "orchestra" }
private def fork : Repository := { owner := "chrisflav-agents", name := "orchestra" }

private def appConfig : AppConfig := { appId := 1, privateKeyPath := "", pat := "ghp_thepat" }

private def kleisConfig : KleisConfig :=
  { url := "https://kleis.test", issuerToken := "issuer", ttl := "2h", grants := ["orchestra-github"] }

private def facts : Kleis.TaskFacts := { taskId := "t1", repo := some { upstream, fork } }

private def ok (body : String) : Fake.ProbeAnswer := .respond 200 #[] body

private def derived (token rid : String) : Fake.ProbeAnswer :=
  ok s!"\{\"token\": \"{token}\", \"revocation_id\": \"{rid}\", \"expires\": 99}"

/-- A setup naming a CA of its own, one file for the home, and a card. -/
private def setup : Fake.ProbeAnswer :=
  ok (Json.mkObj [
    ("proxy", Json.mkObj [("ca_pem", "SETUP-CA")]),
    ("env", Json.mkObj [("MAIL_HOST", "mail.test")]),
    ("files", Json.arr #[Json.mkObj [("path", ".config/mail.toml"), ("content", "x")]]),
    ("card", "what the token reaches")]).compress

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

/-! ## The GitHub token and its retries -/

private def mint : Fake.M TaskGitHubAuth :=
  TaskGitHubAuth.mint appConfig (some { upstream, fork }) false none none

@[test]
def mintRetrying_triesAgainFiveThenTenSecondsLater : Test := do
  -- GitHub is down for the first fifteen seconds.
  let flaky : Fake.M TaskGitHubAuth := do
    if (← epochSecs) < 15 then throw (IO.userError "GitHub is down")
    mint
  let (a, w) ← runFake (TaskGitHubAuth.mintRetrying flaky)
    { installations := [("chrisflav-agents", 7)] }
  TestM.assertEqual (a.map (·.appToken)) (some "ghs-fake-7-1")
  TestM.assertEqual w.slept #[5000, 10000]
  TestM.assertEqual w.log.toList
    [ "  Could not mint the task's GitHub token (attempt 1/4): GitHub is down"
    , "  Could not mint the task's GitHub token (attempt 2/4): GitHub is down" ]
  TestM.assertEqual w.tokensMinted #[7] (msg := "one token, from the attempt that got through")

@[test]
def mintRetrying_givesUpAfterFourAttemptsWithTheLastError : Test := do
  let (e, w) := errorOf (TaskGitHubAuth.mintRetrying mint)
    { installations := [("chrisflav-agents", 7)], gitHubFailure := some "503 from GitHub" }
  TestM.assertEqual e "503 from GitHub"
  TestM.assertEqual w.slept #[5000, 10000, 15000] (msg := "no wait after the last attempt")
  TestM.assertEqual w.log.size 4
  TestM.assertEqual w.epoch 30
  -- A refusal is tried again too: whether a repository's owner has an installation is GitHub's
  -- answer, and the next one may differ.
  let (e, w) := errorOf (TaskGitHubAuth.mintRetrying mint) {}
  TestM.assert (mentions e "no installation found for owner") s!"refused: {e}"
  TestM.assertEqual w.installationLookups.size 4

/-- A read-only task runs with a token narrowed to reading its fork's contents, and the daemon's
    own git keeps the installation's token; a task that writes runs with the installation's. -/
@[test]
def mint_aReadOnlyTaskRunsWithATokenThatReadsItsForkOnly : Test := do
  let w : Fake.World := { installations := [("chrisflav-agents", 7)] }
  let (a, w') ← runFake (TaskGitHubAuth.mint appConfig (some { upstream, fork }) true none none) w
  TestM.assertEqual (a.map (·.appToken)) (some "ghs-scoped-7-2")
  TestM.assertEqual (a.map (·.forkToken)) (some "ghs-fake-7-1")
  TestM.assertEqual w'.scopedTokens #[(7, TokenScope.readContents fork)]
  TestM.assertEqual (TokenScope.readContents fork).repositories ["orchestra"]
  let (a, w') ← runFake mint w
  TestM.assertEqual (a.map (·.appToken)) (some "ghs-fake-7-1")
  TestM.assertEqual w'.scopedTokens.size 0
  -- Triage writes labels, however read-only its entry says it is.
  let (_, w') ← runFake
    (TaskGitHubAuth.mint appConfig (some { upstream, fork }) true (some "triage") none) w
  TestM.assertEqual w'.scopedTokens.size 0

/-! ## The memory directories -/

@[test]
def resolveMemoryDirs_givesWhatTheModeAsksForInOrder : Test := do
  let dirs (mode : MemoryMode) (up : Option Repository) : TestM (Option (Array String) × Nat) := do
    let (d, w) ← runFake (resolveMemoryDirs mode up)
    return (d, w.memoryDirs.size)
  TestM.assertEqual (← dirs .none (some upstream)) (some #[], 0) (msg := "none creates nothing")
  TestM.assertEqual (← dirs .global (some upstream)) (some #["memory/_global"], 1)
  TestM.assertEqual (← dirs .project (some upstream)) (some #["memory/chrisflav/orchestra"], 1)
  TestM.assertEqual (← dirs .both (some upstream)) (some #["memory/_global", "memory/chrisflav/orchestra"], 2)
  -- A repository-independent task has no project to name a directory after.
  TestM.assertEqual (← dirs .project none) (some #[], 0)
  TestM.assertEqual (← dirs .both none) (some #["memory/_global"], 1)

@[test]
def ensureMemoryDir_anIdentitysIsItsOwnAndAnUnusableNameIsRefused : Test := do
  let (d, _) ← runFake (ensureMemoryDir (.identity "ada"))
  TestM.assertEqual (d.map (·.toString)) (some "identities/ada/memory")
  let (e, w) := errorOf (ensureMemoryDir (.identity "../ada")) {}
  TestM.assert (mentions e "not a usable identity name") s!"refused: {e}"
  TestM.assertEqual w.memoryDirs.size 0

/-! ## The kleis token, the bundle and the session -/

/-- `openWithKleis` with the session and the checkout as lines in the log; the session opens
    unless `sessionFails`. -/
private def openSession (choice : Option Kleis.Choice) (sessionFails : Bool := false) :
    Fake.M (Option Kleis.Prepared × System.FilePath × String) :=
  openWithKleis choice none facts [] (σ := String)
    (fun bundle => do
      if sessionFails then throw (IO.userError "the pod did not start")
      logLine s!"session opened trusting {bundle}"
      return "session-1")
    (logLine "checkout removed")
    (fun line => logLine s!"said:{line}")

@[test]
def openWithKleis_derivesThenTrustsTheSetupsCaThenOpens : Test := do
  let (r, w) ← runFake (openSession (some (.spec "worker" "task")))
    { kleisAnswers := [derived "tk" "r1", setup] }
  TestM.assertEqual (r.map fun (p, b, s) => (p.map (·.minted.token), b.toString, s))
    (some (some "tk", "kleis/ca-bundle-setup.pem", "session-1"))
  TestM.assertEqual (paths w) ["POST /.kleis/v1/derive", "GET /.kleis/v1/setup"]
  TestM.assertEqual w.kleisBundles #[some "SETUP-CA"]
  TestM.assertEqual w.log.toList
    [ "said:  kleis token derived from spec 'worker' (from task) (revocation id r1)"
    , "session opened trusting kleis/ca-bundle-setup.pem" ]
  TestM.assertEqual (revoked w) []

@[test]
def openWithKleis_aBundleThatFailsRevokesTheDerivedTokenAndRemovesTheCheckout : Test := do
  let (e, w) := errorOf (openSession (some (.spec "worker" "task")))
    { kleisAnswers := [derived "tk" "r1", setup, ok "{}"], bundleFailure := some "disk full" }
  TestM.assertEqual e "disk full"
  TestM.assertEqual (revoked w) ["r1"]
  TestM.assertEqual (w.log.toList.drop 1) ["checkout removed"]
  TestM.assert (!w.log.any (mentions · "session opened")) "no session is opened"

@[test]
def openWithKleis_aSessionThatFailsRevokesTheDerivedTokenAndRemovesTheCheckout : Test := do
  let (e, w) := errorOf (openSession (some (.spec "worker" "task")) (sessionFails := true))
    { kleisAnswers := [derived "tk" "r1", setup, ok "{}"] }
  TestM.assertEqual e "the pod did not start"
  TestM.assertEqual (revoked w) ["r1"]
  TestM.assertEqual w.log.back? (some "checkout removed")
  -- A revoke that fails as well is logged, and the session's failure is still what is thrown.
  let (e, w) := errorOf (openSession (some (.spec "worker" "task")) (sessionFails := true))
    { kleisAnswers := [derived "tk" "r1", setup, .respond 500 #[] "down"] }
  TestM.assertEqual e "the pod did not start"
  TestM.assert (w.log.any (mentions · "Warning: could not revoke the task's kleis token"))
    s!"the failed revoke is logged: {w.log}"
  TestM.assertEqual w.log.back? (some "checkout removed")

@[test]
def openWithKleis_aDeriveThatFailsHasNothingToRevoke : Test := do
  let (e, w) := errorOf (openSession (some (.spec "worker" "task")))
    { kleisAnswers := [.respond 403 #[] "{\"error\": \"no such spec\"}"] }
  TestM.assert (mentions e "no such spec") s!"kleis's refusal is thrown: {e}"
  TestM.assertEqual (paths w) ["POST /.kleis/v1/derive"]
  TestM.assertEqual w.log.toList ["checkout removed"]
  TestM.assertEqual w.kleisBundles #[] (msg := "no bundle is written for a task that fails")

@[test]
def openWithKleis_theLegacyPathTrustsKleissCaAndAsksForNoToken : Test := do
  let (r, w) ← runFake (openSession none)
  TestM.assertEqual (r.map fun (p, b, _) => (p.isSome, b.toString))
    (some (false, "kleis/ca-bundle.pem"))
  TestM.assertEqual w.kleisCalls.size 0
  TestM.assertEqual w.kleisBundles #[none]
  -- With no token yet, a session that fails has nothing to revoke.
  let (e, w) := errorOf (openSession none (sessionFails := true)) {}
  TestM.assertEqual e "the pod did not start"
  TestM.assertEqual w.kleisCalls.size 0
  TestM.assertEqual w.log.toList ["checkout removed"]

/-! ## What the sandbox reaches kleis with -/

private def install (files : Array Kleis.SetupFile) : Fake.M (Array Exec.PathGrant) := do
  logLine s!"installed {files.toList.map (·.path)}"
  return files.map fun f => { path := f.path, access := .ro, scope := .home }

@[test]
def kleisAccess_aLegacyTokenIsMintedNowOrKeptByAPickedUpTask : Test := do
  let (a, w) ← runFake (kleisAccess none none facts install (fun l => logLine l))
    { kleisAnswers := [ok "{\"token\": \"legacy\", \"revocation_ids\": [\"r9\"], \"expires\": 7}"] }
  match a, w.kleisCalls.toList with
  | some (.minted m), [Fake.KleisCall.post "/.kleis/v1/tokens" body] =>
    TestM.assertEqual m.token "legacy"
    TestM.assertEqual (body.getObjValAs? String "bearer" |>.toOption) (some "orchestra:t1")
  | _, _ => TestM.fail s!"one mint, got {paths w}"
  TestM.assertEqual w.log.toList ["  kleis token minted (revocation id r9)"]
  let kept : Kleis.Minted := { token := "kept", revocationId := "r0", expires := 0 }
  let (a, w) ← runFake (kleisAccess none (some kept) facts install (fun l => logLine l))
  match a with
  | some (.minted m) => TestM.assertEqual m.token "kept"
  | _ => TestM.fail "the kept token"
  TestM.assertEqual w.kleisCalls.size 0 (msg := "kleis is asked nothing for a kept token")

private def envOf (l : Kleis.Launch) (name : String) : Option String :=
  (l.env.find? (·.1 == name)).map (·.2)

/-! ## Opening the session in `runIOTask` -/

/-- `openTaskSession` then `taskKleisLaunch` as `runIOTask` calls them, with nothing to enter for
    kleis (the fake answers kleis itself), the session and the checkout as lines in the log, and
    the task's kleis token, as `runIOTask`'s `kleisRef` holds it, logged on every change. -/
private def openAndLaunch (kleis : Option KleisConfig) (levels : Kleis.SourceLevels := {})
    (kept : Option Kleis.Minted := none) : Fake.M (Option Kleis.Launch) := do
  let setKleis (m : Option Kleis.Minted) : Fake.M Unit :=
    logLine s!"kleisRef := {(m.map (·.token)).getD "none"}"
  let (prepared, bundle, _) ← openTaskSession (n := Fake.M) (σ := String) (fun _ x => x) kleis
    kept levels [] none facts
    (fun bundle => do
      logLine s!"session opened trusting {(bundle.map (·.toString)).getD "nothing"}"
      return "session-1")
    (logLine "checkout removed") (fun line => logLine s!"said:{line}") setKleis
  taskKleisLaunch (n := Fake.M) (fun _ x => x) kleis bundle prepared kept facts install
    (fun l => logLine l) setKleis

private def workerSpec : Kleis.SourceLevels := { taskSpec := some "worker" }

@[test]
def openTaskSession_withoutKleisOpensTheSessionAsItIs : Test := do
  let (r, w) ← runFake (openAndLaunch none)
  TestM.assertEqual (r.map (·.isSome)) (some false)
  TestM.assertEqual w.log.toList ["session opened trusting nothing", "kleisRef := none"]
  TestM.assertEqual w.kleisCalls.size 0
  TestM.assertEqual w.kleisBundles #[]
  -- A source with no kleis to derive it from is refused before a session is opened.
  let (e, w) := errorOf (openAndLaunch none (levels := workerSpec)) {}
  TestM.assert (mentions e "names a kleis source") s!"refused: {e}"
  TestM.assertEqual w.log.toList ["checkout removed"]

@[test]
def openTaskSession_aPickedUpTaskKeepsTheTokenItsRunStateRecorded : Test := do
  let kept := keptToken (some { token := "kept", revocationId := "r0", expires := 5 })
  TestM.assertEqual (kept.map fun m => (m.token, m.revocationId, m.expires))
    (some ("kept", "r0", 5))
  let (r, w) ← runFake (openAndLaunch (some kleisConfig) (levels := workerSpec) (kept := kept))
  TestM.assertEqual w.kleisCalls.size 0 (msg := "nothing is derived or minted for a kept token")
  TestM.assertEqual w.log.toList
    ["session opened trusting kleis/ca-bundle.pem", "kleisRef := none", "kleisRef := kept"]
  let proxy := ((r.join).bind (envOf · "HTTPS_PROXY")).getD ""
  TestM.assert (proxy.startsWith "http://orchestra:kept@")
    "the sandbox goes on with the kept token"

@[test]
def openTaskSession_aDerivedTokenIsTheTasksFromTheMomentTheSessionIsOpen : Test := do
  let (_, w) ← runFake (openAndLaunch (some kleisConfig) (levels := workerSpec))
    { kleisAnswers := [derived "tk" "r1", setup] }
  TestM.assertEqual w.log.toList
    [ "said:  kleis token derived from spec 'worker' (from task) (revocation id r1)"
    , "session opened trusting kleis/ca-bundle-setup.pem"
    , "kleisRef := tk"
    , "installed [.config/mail.toml]" ]
  -- A legacy token becomes the task's once it is minted, after the session.
  let (_, w) ← runFake (openAndLaunch (some kleisConfig))
    { kleisAnswers := [ok "{\"token\": \"legacy\", \"revocation_ids\": [\"r9\"]}"] }
  TestM.assertEqual w.log.toList
    [ "session opened trusting kleis/ca-bundle.pem", "kleisRef := none"
    , "  kleis token minted (revocation id r9)", "kleisRef := legacy" ]

/-! ## A task's preparation end to end -/

/-- The generic steps of a task's preparation in the order `runIOTask` takes them, with the
    workspace, the session and its files as lines in the log. Answers what the sandbox is launched
    with: the GitHub token, the memory directories, and kleis's part of its environment. -/
private def prepareTask (choice : Option Kleis.Choice) (sessionFails : Bool := false) :
    Fake.M (String × Array String × Kleis.Launch) := do
  let auth ← TaskGitHubAuth.mintRetrying mint
  logLine "workspace prepared"
  let shared ← resolveMemoryDirs .project (some upstream)
  let own ← ensureMemoryDir (.identity "ada")
  let (prepared, bundle, _) ← openSession choice sessionFails
  let access ← kleisAccess prepared none facts install (fun l => logLine l)
  return (auth.appToken, shared.push own.toString, access.launch kleisConfig bundle)

@[test]
def prepare_aDerivedTokensTaskIsLaunchedWithItsSetup : Test := do
  let (r, w) ← runFake (prepareTask (some (.spec "worker" "task")))
    { installations := [("chrisflav-agents", 7)], kleisAnswers := [derived "tk" "r1", setup] }
  let some (token, memory, launch) := r | return
  TestM.assertEqual token "ghs-fake-7-1"
  TestM.assertEqual memory #["memory/chrisflav/orchestra", "identities/ada/memory"]
  TestM.assert (((envOf launch "HTTPS_PROXY").getD "").startsWith "http://orchestra:tk@")
    s!"the proxy carries the derived token: {envOf launch "HTTPS_PROXY"}"
  TestM.assertEqual (envOf launch "SSL_CERT_FILE") (some "kleis/ca-bundle-setup.pem")
  TestM.assertEqual (envOf launch "MAIL_HOST") (some "mail.test")
  TestM.assertEqual (launch.files.toList.map (·.path))
    ["kleis/ca-bundle-setup.pem", ".config/mail.toml"]
  TestM.assertEqual w.log.toList
    [ "workspace prepared"
    , "said:  kleis token derived from spec 'worker' (from task) (revocation id r1)"
    , "session opened trusting kleis/ca-bundle-setup.pem"
    , "installed [.config/mail.toml]" ]
  TestM.assertEqual (revoked w) []

@[test]
def prepare_aLegacyTaskGetsItsTokenOnceTheSessionIsUp : Test := do
  let (r, w) ← runFake (prepareTask none)
    { installations := [("chrisflav-agents", 7)]
      kleisAnswers := [ok "{\"token\": \"legacy\", \"revocation_ids\": [\"r9\"]}"] }
  let some (_, _, launch) := r | return
  TestM.assertEqual (envOf launch "GH_TOKEN") (some "kleis")
  TestM.assertEqual (envOf launch "SSL_CERT_FILE") (some "kleis/ca-bundle.pem")
  TestM.assertEqual (w.log.toList.drop 1)
    ["session opened trusting kleis/ca-bundle.pem", "  kleis token minted (revocation id r9)"]

@[test]
def prepare_aTaskWhoseSessionFailsLeavesNoTokenLive : Test := do
  let (e, w) := errorOf (prepareTask (some (.spec "worker" "task")) (sessionFails := true))
    { installations := [("chrisflav-agents", 7)]
      kleisAnswers := [derived "tk" "r1", setup, ok "{}"] }
  TestM.assertEqual e "the pod did not start"
  TestM.assertEqual (revoked w) ["r1"]
  TestM.assertEqual w.log.back? (some "checkout removed")
  TestM.assertEqual (paths w)
    ["POST /.kleis/v1/derive", "GET /.kleis/v1/setup", "POST /.kleis/v1/revoke"]

@[test]
def prepare_aTaskWithNoInstallationStopsBeforeKleis : Test := do
  let (e, w) := errorOf (prepareTask (some (.spec "worker" "task"))) {}
  TestM.assert (mentions e "no installation found for owner") s!"refused: {e}"
  TestM.assertEqual w.kleisCalls.size 0
  TestM.assertEqual w.memoryDirs.size 0
  TestM.assert (!w.log.any (· == "workspace prepared")) "no workspace is prepared"

/-! ## A task an agent queues -/

private def spawn (repo : Option Repository := some upstream) (maxTasks : Nat := 3) :
    ResolvedSpawn :=
  { prompt := "follow up", backend := none, model := none, tools := ["create_pr"], repo
    budget := none, priority := 0, readOnly := false, maxTasks }

@[test]
def enqueueTask_queuesAnEntryOnTheResolvedFork : Test := do
  let (r, w) ← runFake (enqueueTaskWith { appConfig with defaultOrganization := some "chrisflav-agents" }
      (spawn) "parent")
    { epoch := 1765500000 }
  TestM.assertEqual ((r.bind (·.toOption)).map (·.1)) (some "id-100001")
  TestM.assertEqual w.forksMade.toList.length 1 (msg := "the App cannot push upstream, so a fork")
  match w.queueEntries.toList with
  | [row] =>
    TestM.assertEqual row.id "id-100001"
    TestM.assertEqual row.spawned_by (some "parent")
    TestM.assertEqual row.fork (some "chrisflav-agents/orchestra")
    TestM.assertEqual row.created_at (Time.secsToIso8601 1765500000)
  | _ => TestM.fail s!"one entry, got {w.queueEntries.size}"

/-- A limit the operator sets for a resident holds at its next call, up or down, and its policy's is
    back once it is removed. -/
@[test]
def enqueueTask_holdsAResidentToTheOperatorsLimit : Test := do
  let queue : Fake.M Bool := do
    let resolved ← Interactive.residentSpawn "pm" (spawn none (maxTasks := 1))
    return (← enqueueTaskWith appConfig resolved "resident-pm@2026-07-24").toOption.isSome
  let (r, w) ← runFake (do
    let configured := [← queue, ← queue]
    Resident.setTaskLimit "pm" 2
    let raised := [← queue, ← queue]
    Resident.setTaskLimit "pm" 0
    let stopped ← queue
    Resident.setTaskLimit "other" 9
    let _ ← Resident.clearTaskLimit "pm"
    return (configured, raised, stopped, ← queue))
  TestM.assertEqual r (some ([true, false], [true, false], false, false))
  TestM.assertEqual w.queueEntries.size 2

@[test]
def enqueueTask_refusesOverTheCeilingAndWithoutAFork : Test := do
  -- Two entries this task spawned already, and a ceiling of two.
  let (_, w0) ← runFake (do
      discard <| enqueueTaskWith appConfig (spawn none) "parent"
      discard <| enqueueTaskWith appConfig (spawn none) "parent")
  let (r, w) ← runFake (enqueueTaskWith appConfig (spawn none (maxTasks := 2)) "parent") w0
  match r with
  | some (.error e) => TestM.assert (mentions e "already queued 2 task(s)") s!"refused: {e}"
  | _ => TestM.fail "refused over the ceiling"
  TestM.assertEqual w.queueEntries.size 2
  -- The App cannot push to the upstream and there is no organisation to fork into.
  let (r, w) ← runFake (enqueueTaskWith appConfig (spawn) "parent")
  match r with
  | some (.error e) => TestM.assert (mentions e "cannot push to chrisflav/orchestra") s!"refused: {e}"
  | _ => TestM.fail "refused without a fork"
  TestM.assertEqual w.queueEntries.size 0
  TestM.assertEqual w.idsMinted 0 (msg := "no id is minted for an entry that is not queued")

private def acme (name : String) : Repository := { owner := "acme", name }

/-- What `SpawnPolicy.resolve` makes of a request naming `repo`, under `repos`. -/
private def namedSpawn (repos : List String) (repo : Repository) : ResolvedSpawn :=
  let policy : SpawnPolicy :=
    { repos := repos.filterMap (RepoPattern.parse · |>.toOption), maxTasks := 3 }
  match policy.resolve {} { prompt := "follow up", repo := some repo } with
  | .ok r => r
  | .error e => { spawn with prompt := s!"refused: {e}" }

/-- A named repository is checked again under the name GitHub gives it now: a rename or a
    transfer does not carry it past an exclusion, or out of the owner an inclusion names. It is
    queued under that name; one GitHub cannot name is refused, and an inherited one is not asked
    about. -/
@[test]
def enqueueTask_checksThePolicyAgainstTheNameGitHubGives : Test := do
  let cfg := { appConfig with defaultOrganization := some "chrisflav-agents" }
  let policy := ["acme/*", "!acme/secrets"]
  let renamed : Fake.World := { epoch := 1765500000, canonicalNames := [
    (acme "old-name", acme "secrets"), (acme "moved", { owner := "elsewhere", name := "moved" }),
    (acme "Tools", acme "tools")] }
  let refusal (repo : Repository) : TestM String := do
    let (r, w) ← runFake (enqueueTaskWith cfg (namedSpawn policy repo) "parent") renamed
    TestM.assertEqual w.queueEntries.size 0 (msg := s!"nothing queued for {repo}")
    return match r with | some (.error e) => e | _ => "queued"
  let e ← refusal (acme "old-name")
  TestM.assert (mentions e "acme/old-name is acme/secrets on GitHub") s!"refused: {e}"
  let e ← refusal (acme "moved")
  TestM.assert (mentions e "is elsewhere/moved on GitHub") s!"refused: {e}"
  let (r, w) ← runFake (enqueueTaskWith cfg (namedSpawn policy (acme "Tools")) "parent") renamed
  TestM.assert ((r.bind (·.toOption)).isSome) "an admitted repository is queued"
  TestM.assertEqual (w.queueEntries.toList.map (·.upstream)) [some "acme/tools"]
    (msg := "under the name GitHub gives it")
  let (r, w) ← runFake (enqueueTaskWith cfg (namedSpawn policy (acme "tools")) "parent")
    { renamed with gitHubFailure := some "down" }
  TestM.assert (match r with | some (.error e) => mentions e "could not find out" | _ => false)
    "a name GitHub cannot confirm is refused"
  TestM.assertEqual w.queueEntries.size 0
  -- Inherited: no policy to check it against, and GitHub is not asked.
  let (r, _) ← runFake (enqueueTaskWith cfg (spawn (some (acme "old-name"))) "parent") renamed
  TestM.assert ((r.bind (·.toOption)).isSome) "an inherited repository is queued as it is"

/-- A repository the PAT cannot see — reached only through kleis grants, or private to another
    owner — answers the lookup with a `404` or a `403`. That says nothing about its name, so the
    name as given is checked against the policy, exclusions included, and the fallback is logged;
    a rename GitHub does show still keeps a repository out. -/
@[test]
def enqueueTask_checksTheNameAsGivenWhenThePatCannotSeeIt : Test := do
  let cfg := { appConfig with defaultOrganization := some "chrisflav-agents" }
  let world : Fake.World := {
    epoch := 1765500000
    invisibleRepos := [(acme "granted", 404), (acme "private", 403), (acme "secrets", 404)]
    canonicalNames := [(acme "old-name", acme "secrets")] }
  for (name, status) in [("granted", 404), ("private", 403)] do
    let (r, w) ← runFake (enqueueTaskWith cfg (namedSpawn ["acme/*", "!acme/secrets"] (acme name))
      "parent") world
    TestM.assert ((r.bind (·.toOption)).isSome) s!"acme/{name} is queued: {repr r}"
    TestM.assertEqual (w.queueEntries.toList.map (·.upstream)) [some s!"acme/{name}"]
      (msg := "under the name as given")
    TestM.assert (w.log.any fun l => mentions l s!"GitHub answers {status} for acme/{name}" &&
      mentions l "as given") (msg := s!"the fallback is logged: {w.log}")
  -- Excluded by the name as given, and not visible: still held to the exclusion. (`resolve`
  -- refuses such a name first; here it reaches the check with the policy it was resolved under.)
  let excluded := { namedSpawn ["acme/*", "!acme/secrets"] (acme "tools") with
    repo := some (acme "secrets") }
  let (r, w) ← runFake (enqueueTaskWith cfg excluded "parent") world
  TestM.assert (match r with | some (.error e) => mentions e "acme/secrets is not one" | _ => false)
    s!"an excluded name is refused: {repr r}"
  TestM.assertEqual w.queueEntries.size 0
  -- A rename the lookup shows onto an excluded name is still refused.
  let (r, w) ← runFake (enqueueTaskWith cfg (namedSpawn ["acme/*", "!acme/secrets"]
    (acme "old-name")) "parent") world
  TestM.assert (match r with | some (.error e) => mentions e "is acme/secrets on GitHub" | _ => false)
    s!"a rename onto an excluded name is refused: {repr r}"
  TestM.assertEqual w.queueEntries.size 0

/-- The decision alone: a name GitHub does not show is checked as given against the policy. -/
@[test]
def withCanonicalRepo_fallsBackToTheNameAsGivenOnlyWhenNotVisible : Test := do
  let r := namedSpawn ["acme/*", "!acme/secrets"] (acme "tools")
  TestM.assert ((r.withCanonicalRepo (.notVisible 404)).toOption.bind (·.repo) == some (acme "tools"))
    "the name as given is queued"
  TestM.assert ((r.withCanonicalRepo .unknown).toOption.isNone) "an unknown answer is refused"
  TestM.assert ((r.withCanonicalRepo (.named (acme "secrets"))).toOption.isNone)
    "a rename onto an excluded name is refused"
  -- A policy that would not admit the name as given (as a stale `ResolvedSpawn` might carry).
  let stale := { r with repoPolicy := some (["!acme/tools", "acme/*"].filterMap
    (RepoPattern.parse · |>.toOption)) }
  TestM.assert ((stale.withCanonicalRepo (.notVisible 403)).toOption.isNone)
    "the name as given is still held to the policy's exclusions"

/-! ## A Zulip feed's token -/

private def feedWorld (answers : List Fake.ProbeAnswer) : Fake.World :=
  { identities := [("ada", "{\"name\": \"ada\", \"kleis_spec\": \"ada-zulip\"}", none)]
    kleisAnswers := answers }

private def feedRevocations (w : Fake.World) : Option (Array String) :=
  match Fake.run (Listener.loadListenerState "zulip-ada") w with
  | (.ok s, _) => some s.revocations
  | _ => none

/-- A feed holding token `r-old`, renewed; `install` is a line in the log saying how many requests
    kleis had been sent by then. -/
private def renew : Fake.M Unit := do
  Resident.Zulip.updateState "zulip-ada" fun s => { s with revocations := #["r-old"] }
  let old : Kleis.Minted := { token := "old", revocationId := "r-old", expires := 0 }
  Resident.Zulip.renewTokenWith "zulip-ada" "ada" "chat" (some old) fun m => do
    logLine s!"installed {m.token} after {(← get).kleisCalls.size} request(s)"

@[test]
def renewToken_installsTheNewTokenBeforeRevokingTheOld : Test := do
  let (_, w) ← runFake renew (feedWorld [derived "new" "r-new", ok "{}"])
  TestM.assertEqual (paths w) ["POST /.kleis/v1/derive", "POST /.kleis/v1/revoke"]
  match w.kleisCalls[0]? with
  | some (Fake.KleisCall.post _ body) =>
    TestM.assertEqual (body.getObjValAs? String "spec" |>.toOption) (some "ada-zulip")
    TestM.assertEqual (body.getObjValAs? String "ttl" |>.toOption) (some "4h")
  | _ => TestM.fail "a derive first"
  TestM.assertEqual (revoked w) ["r-old"]
  TestM.assertEqual w.log.toList ["installed new after 1 request(s)"]
    (msg := "installed after the derive, before the revoke")
  TestM.assertEqual (feedRevocations w) (some #["r-new"])

@[test]
def renewToken_aDeriveThatFailsKeepsTheOldToken : Test := do
  let (e, w) := errorOf renew (feedWorld [.respond 503 #[] "down"])
  TestM.assert (mentions e "503") s!"the derive's failure is thrown: {e}"
  TestM.assertEqual (revoked w) []
  TestM.assertEqual w.log.size 0 (msg := "nothing is installed")
  TestM.assertEqual (feedRevocations w) (some #["r-old"])

@[test]
def renewToken_aRevokeThatFailsIsLoggedAndItsIdKept : Test := do
  let (_, w) ← runFake renew (feedWorld [derived "new" "r-new", .respond 500 #[] "down"])
  TestM.assertEqual (w.log.toList.take 1) ["installed new after 1 request(s)"]
  TestM.assert (w.log.any (mentions · "Feed 'zulip-ada': could not revoke its kleis token"))
    s!"logged: {w.log}"
  -- Kept for `revokeLeftovers` to try again on the next start.
  TestM.assertEqual (feedRevocations w) (some #["r-old", "r-new"])

@[test]
def renewToken_aResidentWithoutItsOwnSourceIsRefusedBeforeKleis : Test := do
  let (e, w) := errorOf renew
    { identities := [("ada", "{\"name\": \"ada\"}", none)] }
  TestM.assert (mentions e "no kleis source of its own") s!"refused: {e}"
  TestM.assertEqual w.kleisCalls.size 0

end OrchestraTest.TaskPrep
