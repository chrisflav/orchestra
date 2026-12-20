import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Lean (Json)
open Orchestra

/-!
# agy's Google sign-in, held by the daemon (`AgyVault`)

The vault's token file is agy's format (`docs/agy-auth.md`), with made-up tokens. agy itself is a
stand-in here (`Ops.runAgy`), and so is the clock; a run that outlives its token is the fake
sandbox's (`Fake`).
-/

private def vaultToken (access : String) (expiry : String) (refresh : String := "1//refresh-secret") :
    String :=
  s!"\{\"token\":\{\"access_token\":\"{access}\",\"token_type\":\"Bearer\",\
\"refresh_token\":\"{refresh}\",\"expiry\":\"{expiry}\",\"expires_in\":3599},\
\"auth_method\":\"consumer\",\"id_token_email\":\"op@example.com\"}"

/-- `act` with orchestra's data directory in a fresh temporary directory, removed after. -/
private def withData (act : TestM α) : TestM α := do
  let root ← IO.FS.createTempDir
  let prev ← Dirs.dataBaseOverride.get
  Dirs.setDataBaseOverride (some root)
  try act finally
    Dirs.setDataBaseOverride prev
    try IO.FS.removeDirAll root catch _ => pure ()

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

/-- 2026-12-20T12:00:00Z. -/
private def t0 : Int := 1797768000

private def newVault (content : Option String) : IO System.FilePath := do
  let dir ← IO.FS.createTempDir
  IO.FS.createDirAll (dir / ".gemini/antigravity-cli")
  if let some c := content then IO.FS.writeFile (dir / AgyVault.tokenRel) c
  return dir

/-- A stand-in for agy: records each call and what the vault's file said when it was made, then
    does `act` to the file. -/
private def fakeAgy (calls : IO.Ref (Array (String × Array String × String)))
    (act : System.FilePath → IO (UInt32 × String)) : System.FilePath → Array String →
    IO (UInt32 × String) := fun home args => do
  let seen ← IO.FS.readFile (home / AgyVault.tokenRel)
  calls.modify (·.push (home.toString, args, seen))
  act (home / AgyVault.tokenRel)

@[test]
def aRunsTokenHoldsNoRefreshToken : Test := do
  let .ok tok := AgyVault.parseToken (vaultToken "ya29.access" "2026-12-20T13:00:00.123456789Z")
    | TestM.fail "the vault's file parses"
  TestM.assert tok.hasRefreshToken "the vault holds the refresh token"
  TestM.assertEqual tok.expiry (t0 + 3600)
  let run := (AgyVault.runToken tok).compress
  TestM.assert (!mentions run "refresh") s!"no refresh token in a run's file: {run}"
  TestM.assert (!mentions run "1//refresh-secret") "nor its value"
  for part in ["ya29.access", "2026-12-20T13:00:00.123456789Z", "consumer", "op@example.com"] do
    TestM.assert (mentions run part) s!"{part} is in it: {run}"
  -- Nothing agy may add to its file later reaches a run unless it is named.
  let .ok extra := AgyVault.parseToken
      ((vaultToken "a" "2026-12-20T13:00:00Z").replace "\"auth_method\"" "\"second_secret\":\"s3\",\"auth_method\"")
    | TestM.fail "parses"
  TestM.assert (!mentions (AgyVault.runToken extra).compress "s3") "unknown fields stay in the vault"

@[test]
def malformedVaultFilesAreRefused : Test := do
  for bad in ["not json", "{}", "{\"token\":{\"access_token\":\"a\"},\"auth_method\":\"consumer\"}",
              (vaultToken "a" "2026-12-20T13:00:00Z").replace "\"auth_method\":\"consumer\"," ""] do
    TestM.assert (AgyVault.parseToken bad matches .error _) s!"refused: {bad}"

@[test]
def aFreshVaultIsNotRefreshed : Test := withData do
  let vault ← newVault (vaultToken "ya29.fresh" "2026-12-20T12:55:00Z")
  let calls ← IO.mkRef #[]
  let ops : AgyVault.Ops := { now := pure t0, runAgy := fakeAgy calls fun _ => pure (0, "") }
  let (cont, until', secrets) ← AgyVault.issue ops "me" vault.toString
  TestM.assertEqual (← calls.get).size 0 (msg := "agy is not run for a token with 55 minutes left")
  TestM.assertEqual until' (t0 + 55 * 60 - 7 * 60) (msg := "the run stops 7 minutes before expiry")
  TestM.assertEqual secrets ["ya29.fresh"]
  TestM.assert (!mentions cont "refresh") "the run's file has no refresh token"
  IO.FS.removeDirAll vault

@[test]
def anOldTokenIsRefreshedByAgyInTheVault : Test := withData do
  let vault ← newVault (vaultToken "ya29.old" "2026-12-20T12:20:00Z")
  let calls ← IO.mkRef #[]
  let ops : AgyVault.Ops := {
    now := pure t0
    runAgy := fakeAgy calls fun file => do
      IO.FS.writeFile file (vaultToken "ya29.new" "2026-12-20T12:59:59Z")
      pure (0, "usage") }
  let (cont, until', _) ← AgyVault.issue ops "me" vault.toString
  let cs ← calls.get
  TestM.assertEqual (cs.map fun (h, a, _) => (h, a)) #[(vault.toString, #["usage"])]
    (msg := "the official agy refreshes, with the vault as its home")
  match cs[0]? with
  | some (_, _, seen) =>
    TestM.assert (mentions seen "1970-01-01T00:00:00Z") s!"marked expired first: {seen}"
    TestM.assert (mentions seen "1//refresh-secret") "and nothing else changed"
  | none => pure ()
  TestM.assert (mentions cont "ya29.new" && !mentions cont "1//refresh-secret") cont
  TestM.assertEqual until' (t0 + 3599 - 7 * 60)
  let some st ← AgyVault.loadStatus "me" | TestM.fail "the check is recorded"
  TestM.assertEqual (st.ok, st.refreshedAt, st.validUntil) (true, some t0, some (t0 + 3599))
  IO.FS.removeDirAll vault

@[test]
def aMissingSignInSaysHowToSignIn : Test := withData do
  let vault ← newVault none
  let calls ← IO.mkRef #[]
  let ops : AgyVault.Ops := { now := pure t0, runAgy := fakeAgy calls fun _ => pure (0, "") }
  try
    discard <| AgyVault.issue ops "me" vault.toString
    TestM.fail "no sign-in, no run"
  catch e =>
    TestM.assert (mentions (toString e) "agy login --no-browser" &&
      mentions (toString e) s!"HOME={vault}") (toString e)
  let some st ← AgyVault.loadStatus "me" | TestM.fail "recorded"
  TestM.assert (!st.ok && st.error.isSome) "and shown as not usable"
  -- A file without a refresh token cannot be renewed.
  IO.FS.writeFile (vault / AgyVault.tokenRel) (vaultToken "a" "2026-12-20T12:20:00Z" (refresh := ""))
  try
    discard <| AgyVault.issue ops "me" vault.toString
    TestM.fail "nothing to refresh with"
  catch e => TestM.assert (mentions (toString e) "no refresh token") (toString e)
  TestM.assertEqual (← calls.get).size 0
  IO.FS.removeDirAll vault

@[test]
def aRevokedSignInIsReportedAndTheFileKept : Test := withData do
  let original := vaultToken "ya29.old" "2026-12-20T12:20:00Z"
  let vault ← newVault original
  let calls ← IO.mkRef #[]
  let ops : AgyVault.Ops := {
    now := pure t0
    runAgy := fakeAgy calls fun _ =>
      pure (1, "token refresh failed: oauth2: \"invalid_grant\" \"Token has been expired or revoked.\"") }
  try
    discard <| AgyVault.issue ops "me" vault.toString
    TestM.fail "a revoked sign-in starts no run"
  catch e =>
    TestM.assert (mentions (toString e) "revoked" && mentions (toString e) "agy login") (toString e)
  TestM.assertEqual (← IO.FS.readFile (vault / AgyVault.tokenRel)) original
    (msg := "the vault's file is put back as it was")
  -- agy that cannot be run at all, or that hangs and is killed, is a failure too.
  let ops := { ops with runAgy := fun _ _ => throw (IO.userError "agy: not found") }
  try
    discard <| AgyVault.issue ops "me" vault.toString
    TestM.fail "no agy, no refresh"
  catch e => TestM.assert (mentions (toString e) "could not refresh") (toString e)
  IO.FS.removeDirAll vault

@[test]
def aVaultHasToBeOutOfEverySandbox : Test := do
  let home := some "/home/op"
  for (v, ok) in [("/tmp/vault", false), ("/home/op", false), ("/home/op/.gemini/vault", false),
                  ("vault", false), ("/home/op/.local/share/orchestra/agy/vault", true),
                  ("/srv/agy-vault", true)] do
    TestM.assertEqual (AgentDef.agyVaultProblem? v home).isNone ok (msg := v)

private def userHome : IO System.FilePath := do
  let home ← IO.FS.createTempDir
  IO.FS.createDirAll (home / ".gemini/config")
  IO.FS.createDirAll (home / ".gemini/antigravity-cli/conversations")
  IO.FS.createDirAll (home / ".gemini/antigravity-cli/brain")
  IO.FS.writeFile (home / ".gemini/antigravity-cli/conversations/c1.db") "conversation"
  return home

private def modeOf (p : System.FilePath) : IO String := do
  return (← IO.Process.output { cmd := "stat", args := #["-c", "%a", p.toString] }).stdout.trimAscii.toString

private def cred : RunCredential := { content := "{\"token\":{}}", usableUntil := t0 }

@[test]
def aRunHomeIsPrivateAndHoldsItsOwnToken : Test := withData do
  let home ← userHome
  let (ctx, env, files) ← AgentDef.agySetupMcp home none { host := "127.0.0.1", port := 1111 }
  let runs ← AgentDef.agyRunsDir
  TestM.assert (ctx.startsWith runs.toString) s!"under the private runs directory: {ctx}"
  TestM.assertEqual (← modeOf runs) "700" (msg := "which only the daemon's user reads")
  TestM.assertEqual (← modeOf ctx) "700"
  let some runHome := env.findSome? fun (k, v) => if k == "HOME" then v else none
    | TestM.fail "HOME"
  let grants ← AgentDef.agy.installCredential ctx none cred
  TestM.assertEqual grants.size 0 (msg := "the token is in the run's home, granted already")
  let file := System.FilePath.mk runHome / AgyVault.tokenRel
  TestM.assertEqual (← IO.FS.readFile file) cred.content
  TestM.assertEqual (← modeOf file) "600"
  TestM.assert (!(← (home / AgyVault.tokenRel).pathExists)) "nothing is written to the shared home"
  TestM.assert ((← (System.FilePath.mk runHome / ".gemini/antigravity-cli/brain").symlinkMetadata).type
    == .symlink) "what a run writes goes to the shared state, where a resume finds it"
  -- What a run sees of the daemon's disk: its home, never the runs directory as a whole.
  let spec := Sandbox.specFor AgentDef.agy "/work" { host := "127.0.0.1", port := 1111 } ""
    #[] #[] #[] #[] false #[] {} none "/tmp" files
  let agyDir := (runs.parent.getD runs).toString
  TestM.assert (spec.grants.all fun g => !g.path.startsWith agyDir || g.path.startsWith runHome)
    "nothing of orchestra's agy directory is granted but the run's own home"
  AgentDef.agy.cleanup ctx
  IO.FS.removeDirAll home

@[test]
def aSignInInTheSharedHomeIsRefused : Test := withData do
  let home ← userHome
  IO.FS.writeFile (home / AgyVault.tokenRel) (vaultToken "a" "2026-12-20T13:00:00Z")
  let (ctx, _, _) ← AgentDef.agySetupMcp home none { host := "127.0.0.1", port := 1111 }
  try
    discard <| AgentDef.agy.installCredential ctx none cred
    TestM.fail "a sign-in every sandbox reads is not run beside"
  catch e => TestM.assert (mentions (toString e) "every agy sandbox can read") (toString e)
  AgentDef.agy.cleanup ctx
  IO.FS.removeDirAll home

@[test]
def aPodIsCarriedTheTokenNeverTheVault : Test := withData do
  let home ← userHome
  let vault ← newVault (vaultToken "a" "2026-12-20T13:00:00Z")
  let (ctx, _, files) ← AgentDef.agySetupMcp home (some "/work/home") { host := "o", port := 1 }
  let grants ← AgentDef.agy.installCredential ctx (some "/work/home") cred
  match grants with
  | #[g] =>
    TestM.assertEqual (g.path, g.scope, g.access) (AgyVault.tokenRel, Exec.Scope.home, Exec.Access.ro)
    TestM.assert ((g.hostPath.getD "").startsWith ctx) "from the run's own directory"
  | _ => TestM.fail s!"one file, got {grants.size}"
  for g in files ++ grants do
    TestM.assert (!mentions g.path vault.toString && !mentions (g.hostPath.getD "") vault.toString)
      s!"the vault is never carried: {repr g}"
  AgentDef.agy.cleanup ctx
  IO.FS.removeDirAll home
  IO.FS.removeDirAll vault

/-! ## A run longer than its token -/

private def convo : String := "c0ffee00-1b6e-4d26-b447-9333a8910189"
private def initLine : String :=
  s!"\{\"event\":\"init\",\"conversation_id\":\"{convo}\",\"init\":\{\"model\":\"m\"}}"
private def stepLine : String :=
  s!"\{\"event\":\"step_update\",\"step_update\":\{\"conversation_id\":\"{convo}\",\"step_index\":1,\"state\":\"DONE\",\"step_type\":\"agent_response\",\"text_delta\":\"working\"}}"
private def resultLine : String :=
  s!"\{\"event\":\"result\",\"result\":\{\"conversation_id\":\"{convo}\",\"status\":\"SUCCESS\",\"response\":\"done\",\"num_turns\":3}}"
private def lapsedLine : String :=
  s!"\{\"event\":\"result\",\"result\":\{\"conversation_id\":\"{convo}\",\"status\":\"ERROR\",\"error\":\"authentication failed or timed out\",\"finished_reason\":\"error\"}}"

/-- A host whose every line of output takes the clock on by ten minutes, and whose credential is
    good for half an hour from when it is minted. -/
private def host (withCredential : Bool := true) : Sandbox.AgentHost Fake.M where
  setupMcp _ _ _ _ := pure ("ctx", #[], #[])
  cleanup _ := pure ()
  extractSessionId _ := pure none
  say l := logLine s!"say:{l}"
  openLogs _ := do
    logLine "logs opened"
    return { raw := fun _ => Fake.advance 600, event := fun l => logLine s!"event:{l}" }
  credential := if withCredential then some {
    issue := do
      let now ← epochSecs
      logLine "issued"
      return { content := "{}", usableUntil := now + 1800, secrets := [s!"ya29.token-{now}"] }
    install := fun _ _ _ => do logLine "installed"; pure #[] } else none

private def launch (scripts : List (Array Fake.AgentStep)) (withCredential : Bool := true) :
    Except IO.Error Sandbox.LaunchResult × Fake.World :=
  Fake.run (do
    let s ← openSandbox { workdir := "w", label := "t1" }
    Sandbox.runAgent (host withCredential) s
      { agentDef := AgentDef.agy, repoPath := "w", prompt := "fix it", serverPort := 1, ghToken := ""
        systemPrompt := some "be careful", runId := some "agent-0" })
    { agentScripts := scripts, epoch := t0 }

private def count (w : Fake.World) (p : String → Bool) : Nat := (w.log.filter p).size

@[test]
def aRunIsContinuedBeforeItsTokenLapses : Test := do
  let (r, w) := launch [#[.say initLine, .say stepLine, .say stepLine, .say stepLine, .say stepLine,
      .hang], #[.say initLine, .say resultLine, .exit 0]]
  let .ok r := r | TestM.fail s!"the run threw: {repr w.log}"
  TestM.assert (r.exitCode == 0 && r.resultSubtype matches some .success && r.sessionId == some convo)
    "one launch, one result: the continuation's"
  TestM.assert (!r.credentialLapsed && !r.usageLimitHit) "and nothing lapsed in the end"
  TestM.assertEqual w.runsStarted.size 2
  TestM.assertEqual (w.processes.map (·.signal)) #[some 15, none]
    (msg := "the first part was asked to stop, not killed")
  match w.runsStarted[1]? with
  | some (_, _, args) =>
    TestM.assert (args.contains "--conversation" && args.contains convo) s!"resumed: {args}"
    TestM.assert (!args.any (mentions · "be careful")) "without the system prompt again"
    TestM.assert (args.any (mentions · "Carry on with the task")) "told to carry on"
  | none => pure ()
  TestM.assertEqual (count w (· == "issued")) 2 (msg := "a fresh token for each part")
  TestM.assertEqual (count w (· == "logs opened")) 1 (msg := "one log for the whole run")
  TestM.assertEqual (count w fun l => mentions l "event:" && mentions l "\"result\"") 1
    (msg := "only the last part's result is the run's")

@[test]
def aRunWhoseTokenLapsedIsContinuedToo : Test := do
  -- agy's own word that the token lapsed, from a run that said nothing for too long.
  let (r, w) := launch [#[.say initLine, .say lapsedLine, .exit 1],
    #[.say initLine, .say resultLine, .exit 0]]
  let .ok r := r | TestM.fail "the run threw"
  TestM.assert (r.exitCode == 0 && r.resultSubtype matches some .success) "continued to success"
  TestM.assertEqual w.runsStarted.size 2
  TestM.assertEqual (count w fun l => mentions l "event:" && mentions l "authentication failed") 0
    (msg := "the lapsed part's result is kept out of the log")

@[test]
def withoutACredentialNothingIsContinued : Test := do
  let (r, w) := launch [#[.say initLine, .say lapsedLine, .exit 1]] (withCredential := false)
  let .ok r := r | TestM.fail "the run threw"
  TestM.assertEqual (r.exitCode, r.credentialLapsed) (1, false)
  TestM.assertEqual w.runsStarted.size 1

@[test]
def aRunThatCannotGetATokenDoesNotStart : Test := do
  let failing : Sandbox.AgentHost Fake.M := { host with
    credential := some { issue := throw (IO.userError "no sign-in in the vault"),
                         install := fun _ _ _ => pure #[] } }
  let (r, w) := Fake.run (do
    let s ← openSandbox { workdir := "w", label := "t1" }
    Sandbox.runAgent failing s
      { agentDef := AgentDef.agy, repoPath := "w", prompt := "fix it", serverPort := 1, ghToken := "" })
    { agentScripts := [#[.say initLine, .exit 0]] }
  TestM.assert (r matches .error _) "the error is the task's"
  TestM.assertEqual w.runsStarted.size 0
