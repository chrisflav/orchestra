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

/-- Where the stand-in agy is said to be (`Ops.agy`): what a sign-in command names. -/
private def testAgy : String := "/opt/agy-test/bin/agy"

/-- 2026-12-20T12:00:00Z. -/
private def t0 : Int := 1797768000

/-- A vault where one has to be (`AgyVault.vaultsDir`), in the data directory `withData` made. -/
private def newVault (content : Option String) : IO System.FilePath := do
  let bytes ← IO.getRandomBytes 4
  let dir := (← AgyVault.vaultsDir) / s!"vault-{bytes.toList.map (·.toNat)}"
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
  let ops : AgyVault.Ops := { now := pure t0, agy := testAgy, runAgy := fakeAgy calls fun _ => pure (0, "") }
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
    agy := testAgy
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
  let ops : AgyVault.Ops := { now := pure t0, agy := testAgy, runAgy := fakeAgy calls fun _ => pure (0, "") }
  try
    discard <| AgyVault.issue ops "me" vault.toString
    TestM.fail "no sign-in, no run"
  catch e =>
    -- By the absolute path of the agy the daemon runs, never `agy` as PATH finds it.
    TestM.assert (mentions (toString e) s!"{testAgy} login --no-browser" &&
      mentions (toString e) s!"HOME={vault}" && !mentions (toString e) " agy login") (toString e)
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
    agy := testAgy
    runAgy := fakeAgy calls fun _ =>
      pure (1, "token refresh failed: oauth2: \"invalid_grant\" \"Token has been expired or revoked.\"") }
  try
    discard <| AgyVault.issue ops "me" vault.toString
    TestM.fail "a revoked sign-in starts no run"
  catch e =>
    TestM.assert (mentions (toString e) "revoked" && mentions (toString e) s!"{testAgy} login")
      (toString e)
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
def aVaultHasToBeInOrchestrasAgyDirectory : Test := withData do
  let agy ← AgyVault.vaultsDir
  IO.FS.createDirAll (agy / "vault")
  IO.FS.createDirAll (agy / "runs" / "run-1")
  let outside ← IO.FS.createTempDir
  -- A link from where a vault may be to a directory a sandbox may be granted is no vault.
  discard <| IO.Process.output { cmd := "ln", args := #["-s", outside.toString, (agy / "linked").toString] }
  for (v, ok) in [((agy / "vault").toString, true), (agy.toString, false),
                  ((agy / "runs" / "run-1").toString, false), ((agy / "linked").toString, false),
                  (outside.toString, false), ((agy / "missing").toString, false), ("vault", false)] do
    TestM.assertEqual (← AgyVault.vaultLocationProblem? v).isNone ok (msg := v)
  -- And `check` refuses it, saying so in the status, before agy is run.
  IO.FS.createDirAll (outside / ".gemini/antigravity-cli")
  IO.FS.writeFile (outside / AgyVault.tokenRel) (vaultToken "a" "2026-12-20T12:20:00Z")
  let calls ← IO.mkRef #[]
  let ops : AgyVault.Ops := { now := pure t0, agy := testAgy, runAgy := fakeAgy calls fun _ => pure (0, "") }
  try
    discard <| AgyVault.issue ops "me" outside.toString
    TestM.fail "a vault outside orchestra's agy directory is refused"
  catch e => TestM.assert (mentions (toString e) "inside") (toString e)
  TestM.assertEqual (← calls.get).size 0
  let some st ← AgyVault.loadStatus "me" | TestM.fail "recorded"
  TestM.assert (!st.ok && (st.error.getD "").length > 0) "and shown as not usable"
  -- Not even a lock file is made there, directly or through the link.
  TestM.assert (!(← (outside / AgyVault.lockRel).pathExists)) "no lock file outside"
  discard <| (AgyVault.check ops "me" (agy / "linked").toString).toBaseIO
  TestM.assert (!(← (outside / AgyVault.lockRel).pathExists)) "none through a link either"
  IO.FS.removeDirAll outside

/-! ## The `agy` that refreshes a vault -/

private def writeScript (path : System.FilePath) (body : String) : IO Unit := do
  IO.FS.writeFile path s!"#!/bin/sh\n{body}\n"
  IO.Prim.setAccessRights path 0o755

private def ln (target link : System.FilePath) : IO Unit :=
  discard <| IO.Process.output { cmd := "ln", args := #["-sf", target.toString, link.toString] }

@[test]
def onlyAnAgyNoSandboxCanWriteIsRun : Test := do
  let home ← IO.FS.createTempDir
  let writable ← IO.FS.createTempDir
  IO.FS.createDirAll (home / ".local/bin")
  let agy := home / ".local/bin/agy"
  writeScript agy "exit 0"
  let real ← IO.FS.realPath agy
  TestM.assertEqual (← AgyVault.resolveAgy none (some home.toString) [writable.toString])
    real.toString (msg := "~/.local/bin/agy by default")
  -- Never from PATH: with no HOME and nothing configured there is nothing to run.
  try
    discard <| AgyVault.resolveAgy none none [writable.toString]
    TestM.fail "no PATH lookup"
  catch e => TestM.assert (mentions (toString e) "agy_binary") (toString e)
  -- A link from ~/.local/bin into a directory a sandbox may write is followed, and refused.
  writeScript (writable / "agy") "exit 0"
  IO.FS.removeFile agy
  ln (writable / "agy") agy
  try
    discard <| AgyVault.resolveAgy none (some home.toString) [writable.toString]
    TestM.fail "an agy a sandbox could have replaced is not run"
  catch e => TestM.assert (mentions (toString e) "a sandbox may write") (toString e)
  -- And so is a configured one there, or one that is not there at all.
  for bad in [(writable / "agy").toString, (home / "nothing").toString, "agy"] do
    try
      discard <| AgyVault.resolveAgy (some bad) (some home.toString) [writable.toString]
      TestM.fail s!"refused: {bad}"
    catch _ => pure ()
  IO.FS.removeDirAll home
  IO.FS.removeDirAll writable

@[test]
def aTaskGrantingItsAgyIsRefused : Test := do
  let home ← IO.FS.createTempDir
  let tools ← IO.FS.createTempDir
  IO.FS.createDirAll (tools / "bin")
  IO.FS.createDirAll (tools / "other")
  writeScript (tools / "bin/agy") "exit 0"
  let cfg (agyBinary : Option String) : AppConfig :=
    { appId := 0, privateKeyPath := ""
      agentAuthConfigs := #[{ name := "agy", authSources :=
        #[{ label := "google", kind := .googleSignin "/vault" agyBinary }] }] }
  let configured := cfg (some (tools / "bin/agy").toString)
  -- A grant of the agy a source runs, of its directory or of one above it is refused; one beside
  -- it is not.
  for (w, refused) in [((tools / "bin/agy").toString, true), ((tools / "bin").toString, true),
                       (tools.toString, true), ("/", true), ((tools / "other").toString, false)] do
    let problem ← TaskRunner.agyGrantProblem? configured [w] (some home.toString)
    TestM.assertEqual problem.isSome refused (msg := w)
  -- `~/.local/bin/agy` when none is configured, with its links resolved.
  IO.FS.createDirAll (home / ".local/bin")
  ln (tools / "bin/agy") (home / ".local/bin/agy")
  let some e ← TaskRunner.agyGrantProblem? (cfg none) [(tools / "bin").toString] (some home.toString)
    | TestM.fail "the default agy, linked into a granted directory, is refused"
  TestM.assert (mentions e "a sandbox may write") e
  -- A configuration without a Google sign-in has no agy to keep safe.
  TestM.assert (← TaskRunner.agyGrantProblem? { appId := 0, privateKeyPath := "" }
    [tools.toString] (some home.toString)).isNone "nothing to refuse"
  IO.FS.removeDirAll home
  IO.FS.removeDirAll tools

@[test]
def aTasksGrantsKeepTheDaemonsAgyFromRunning : Test := withData do
  let tools ← IO.FS.createTempDir
  writeScript (tools / "agy") "exit 0"
  let before ← Exec.hardenedWritable
  -- Nothing to widen before `hardenPath`: no agy runs with a sign-in then anyway.
  Exec.hardenedWritableRef.set none
  Exec.widenHardenedWritable [tools.toString]
  TestM.assert (← Exec.hardenedWritable).isNone "still unknown"
  Exec.hardenedWritableRef.set (some ["/nonexistent-orchestra-test"])
  let fine ← (AgyVault.ioOps (some (tools / "agy").toString)).toBaseIO
  -- Granted by a task after the daemon started: refused from then on.
  Exec.widenHardenedWritable [tools.toString, tools.toString]
  let widened ← Exec.hardenedWritable
  let refused ← (AgyVault.ioOps (some (tools / "agy").toString)).toBaseIO
  Exec.hardenedWritableRef.set before
  TestM.assert (fine matches .ok _) "run before the grant"
  TestM.assertEqual widened (some ["/nonexistent-orchestra-test", tools.toString])
  match refused with
  | .ok _ => TestM.fail "an agy a task's grant reaches is not run"
  | .error e => TestM.assert (mentions (toString e) "a sandbox may write") (toString e)
  IO.FS.removeDirAll tools

@[test]
def aLinkASandboxCouldRepointIsRefused : Test := do
  let home ← IO.FS.createTempDir
  let writable ← IO.FS.createTempDir
  let safe ← IO.FS.createTempDir
  writeScript (safe / "agy") "exit 0"
  let real := (← IO.FS.realPath (safe / "agy")).toString
  -- The link itself in a granted directory, pointing at an agy no sandbox can write: an agent
  -- could point it at a shell instead.
  ln (safe / "agy") (writable / "agy")
  for (configured, place) in [((writable / "agy").toString, "it is"),
                              -- ~/.local/bin/agy -> <granted>/agy -> the real one.
                              ((home / ".local/bin/agy").toString, "the link")] do
    IO.FS.createDirAll (home / ".local/bin")
    ln (writable / "agy") (home / ".local/bin/agy")
    try
      discard <| AgyVault.resolveAgy (some configured) (some home.toString) [writable.toString]
      TestM.fail s!"a link a sandbox could repoint is not followed to run agy: {configured}"
    catch e =>
      TestM.assert (mentions (toString e) "a sandbox may write") (toString e)
      TestM.assert (mentions (toString e) place) (toString e)
  -- A directory on the way that is a link in a granted directory counts as well.
  IO.FS.removeFile (home / ".local/bin/agy")
  IO.FS.createDirAll (safe / "bin")
  writeScript (safe / "bin/agy") "exit 0"
  ln (safe / "bin") (writable / "bin")
  ln (writable / "bin") (home / "tools")
  try
    discard <| AgyVault.resolveAgy (some (home / "tools/agy").toString) none [writable.toString]
    TestM.fail "a linked directory a sandbox could repoint is not followed to run agy"
  catch e => TestM.assert (mentions (toString e) "a sandbox may write") (toString e)
  -- Links none of which a sandbox can change are fine, and the path as configured is what an
  -- operator is told to sign in with.
  IO.FS.removeFile (home / "tools")
  ln (safe / "agy") (home / ".local/bin/agy")
  TestM.assertEqual (← AgyVault.resolveAgy none (some home.toString) [writable.toString]) real
  let before ← Exec.hardenedWritable
  Exec.hardenedWritableRef.set (some [writable.toString])
  let ops ← withData do (AgyVault.ioOps (some (home / ".local/bin/agy").toString)).toBaseIO
  Exec.hardenedWritableRef.set before
  match ops with
  | .ok ops => TestM.assertEqual ops.agy (home / ".local/bin/agy").toString
  | .error e => TestM.fail s!"a safe chain of links is refused: {e}"
  for d in [home, writable, safe] do IO.FS.removeDirAll d

/-- Stand-in for a process that has just started, such as the daemon after a restart or
    `orchestra usage --refresh`: what `Exec.hardenPath` records for a configuration of its own that
    grants nothing near the test's agy (`agentWritableDirs` would say `/tmp`, where it is). -/
private def freshProcess : IO Unit :=
  Exec.hardenedWritableRef.set (some ["/nonexistent-orchestra-test"])

@[test]
def aGrantIsRememberedAcrossProcesses : Test := withData do
  let home ← IO.FS.createTempDir
  let tools ← IO.FS.createTempDir
  writeScript (tools / "agy") "exit 0"
  let agy := (tools / "agy").toString
  let daemonCfg : AppConfig := { appId := 0, privateKeyPath := "" }
  let granting : AppConfig := { daemonCfg with
    additionalSandboxPaths := { rw := [tools.toString] } }
  let withSource (cfg : AppConfig) : AppConfig := { cfg with
    agentAuthConfigs := #[{ name := "agy", authSources :=
      #[{ label := "google", kind := .googleSignin "/vault" (some agy) }] }] }
  let before ← Exec.hardenedWritable
  freshProcess
  let fine ← (AgyVault.ioOps (some agy)).toBaseIO
  -- A task whose own sources run the agy it grants is refused before anything is kept.
  let refusedTask ← (TaskRunner.admitGrants (withSource granting)).toBaseIO
  let keptAfterRefusal ← AgyVault.recordedWritable
  let stillFine ← (AgyVault.ioOps (some agy)).toBaseIO
  -- One whose sources do not is let through, and its grant kept.
  let admitted ← (TaskRunner.admitGrants granting).toBaseIO
  let inProcess ← (AgyVault.ioOps (some agy)).toBaseIO
  -- After a restart, and in `orchestra usage --refresh`, under the daemon's own configuration.
  freshProcess
  let afterRestart ← (AgyVault.ioOps (some agy)).toBaseIO
  -- Kept once, however often it is granted.
  AgyVault.recordWritable [tools.toString]
  let kept ← AgyVault.recordedWritable
  -- A record that cannot be read refuses rather than forgets.
  IO.FS.writeFile (← AgyVault.writableRecordPath) "{not json"
  let unreadable ← (AgyVault.ioOps (some agy)).toBaseIO
  Exec.hardenedWritableRef.set before
  TestM.assert (fine matches .ok _) "run before any grant"
  match refusedTask with
  | .ok _ => TestM.fail "a task granting the agy its own source runs is admitted"
  | .error e => TestM.assert (mentions (toString e) "a sandbox may write") (toString e)
  TestM.assert (!keptAfterRefusal.contains tools.toString) "a refused task's grant is not kept"
  TestM.assert (stillFine matches .ok _) "a refused task changes nothing"
  TestM.assert (admitted matches .ok _) "a task the daemon's agy is not its own is admitted"
  for (name, r) in [("in the process", inProcess), ("after a restart", afterRestart),
                    ("with an unreadable record", unreadable)] do
    match r with
    | .ok _ => TestM.fail s!"an agy a past task's grant reaches is run {name}"
    | .error e => TestM.assert (mentions (toString e) "sandbox") s!"{name}: {e}"
  for (name, r) in [("in the process", inProcess), ("after a restart", afterRestart)] do
    if let .error e := r then
      TestM.assert (mentions (toString e) s!"in {tools}") s!"{name}: {e}"
  TestM.assertEqual (kept.filter (· == tools.toString)).length 1
  IO.FS.removeDirAll home
  IO.FS.removeDirAll tools

@[test]
def aDirectoryLeftByDotDotIsChecked : Test := do
  let home ← IO.FS.createTempDir
  let writable ← IO.FS.createTempDir
  let safe ← IO.FS.createTempDir
  writeScript (safe / "agy") "exit 0"
  IO.FS.createDirAll (writable / "sub")
  IO.FS.createDirAll (safe / "bin")
  let safeName := safe.fileName.getD ""
  -- A link no sandbox can change, whose target passes through `sub` and leaves it again: `sub`
  -- could be replaced by a link, and `sub/..` would then be wherever an agent wanted. Neither the
  -- path, nor the link, nor the file it names is in the granted directory.
  ln (System.FilePath.mk s!"{writable}/sub/../../{safeName}") (home / "tools")
  try
    discard <| AgyVault.resolveAgy (some (home / "tools/agy").toString) none [writable.toString]
    TestM.fail "a directory a sandbox could replace is not checked when left by .."
  catch e =>
    TestM.assert (mentions (toString e) "a sandbox may write") (toString e)
    TestM.assert (mentions (toString e) "left by `..`") (toString e)
  -- Leaving a directory no sandbox can write is fine.
  let fine := s!"{safe}/bin/../agy"
  TestM.assertEqual (← AgyVault.resolveAgy (some fine) none [writable.toString])
    (← IO.FS.realPath (safe / "agy")).toString
  for d in [home, writable, safe] do IO.FS.removeDirAll d

@[test]
def aGrantIsRecordedWithItsLinksResolved : Test := withData do
  let real ← IO.FS.createTempDir
  let links ← IO.FS.createTempDir
  ln real (links / "granted")
  AgyVault.recordWritable [(links / "granted").toString]
  let kept ← AgyVault.recordedWritable
  TestM.assert (kept.contains (links / "granted").toString) s!"as given: {kept}"
  TestM.assert (kept.contains (← IO.FS.realPath real).toString) s!"resolved: {kept}"
  for d in [real, links] do IO.FS.removeDirAll d

@[test]
def aRecordThatCannotBeLookedAtIsNotTakenForNone : Test := withData do
  -- Where the record's directory should be is a file: looking for the record fails with something
  -- other than "no such file", which must not read as "nothing was ever granted".
  IO.FS.writeFile (← AgyVault.vaultsDir) ""
  match ← AgyVault.recordedWritable.toBaseIO with
  | .ok dirs => TestM.fail s!"an unreadable record is taken for {dirs}"
  | .error e => TestM.assert (mentions (toString e) "cannot tell") (toString e)

@[test]
def aRefreshThatLeavesItsOutputOpenIsStoppedInTime : Test := do
  let dir ← IO.FS.createTempDir
  -- agy that exits and leaves a child holding its output, and one that hangs with a child that
  -- left its process group: neither keeps the caller past the deadline for long.
  writeScript (dir / "leaves") "echo refreshed\n(sleep 30) &\nexit 0"
  writeScript (dir / "escapes") "echo started\nsetsid sleep 30 &\nsleep 30"
  for (name, said) in [("leaves", "refreshed"), ("escapes", "started")] do
    let start ← IO.monoMsNow
    let (code, out) ← AgyVault.runAgyIO (dir / name).toString 1000 dir #["usage"]
    let took := (← IO.monoMsNow) - start
    TestM.assert (took < 8000) s!"{name}: returned after {took} ms"
    TestM.assert (code != 0 && mentions out "did not finish") s!"{name}: {code} {out}"
    TestM.assert (mentions out said) s!"{name}: what it said before is kept: {out}"
  -- One that finishes is waited for, its output and exit code as they were.
  writeScript (dir / "ok") "echo fine; echo warn >&2; exit 3"
  let (code, out) ← AgyVault.runAgyIO (dir / "ok").toString 10000 dir #[]
  TestM.assertEqual code 3
  TestM.assert (mentions out "fine" && mentions out "warn") out
  IO.FS.removeDirAll dir

@[test]
def aVaultIsLockedAcrossProcesses : Test := withData do
  let vault ← newVault (vaultToken "ya29.fresh" "2026-12-20T12:55:00Z")
  let ops : AgyVault.Ops := { now := pure t0, agy := testAgy, runAgy := fun _ _ => pure (0, "") }
  let heldInside ← AgyVault.withLock vault.toString do
    -- Another open of the lock file, as another process would make it, cannot take the lock.
    let other ← IO.FS.Handle.mk (vault / AgyVault.lockRel) .append
    let got ← other.tryLock
    if got then other.unlock
    return !got
  TestM.assert heldInside "the lock file is locked while the vault is worked on"
  let other ← IO.FS.Handle.mk (vault / AgyVault.lockRel) .append
  TestM.assert (← other.tryLock) "and let go of after"
  other.unlock
  discard <| AgyVault.issue ops "me" vault.toString
  IO.FS.removeDirAll vault

@[test]
def aForcedIssueRefreshesAFreshToken : Test := withData do
  let vault ← newVault (vaultToken "ya29.fresh" "2026-12-20T12:55:00Z")
  let calls ← IO.mkRef #[]
  let ops : AgyVault.Ops := {
    now := pure t0
    agy := testAgy
    runAgy := fakeAgy calls fun _ =>
      pure (1, "token refresh failed: oauth2: \"invalid_grant\" \"Token has been expired or revoked.\"") }
  try
    discard <| AgyVault.issue ops "me" vault.toString (force := true)
    TestM.fail "a revoked sign-in is found out by the forced refresh"
  catch e => TestM.assert (mentions (toString e) "revoked") (toString e)
  TestM.assertEqual (← calls.get).size 1 (msg := "agy was asked, though the token had 55 minutes")
  let some st ← AgyVault.loadStatus "me" | TestM.fail "recorded"
  TestM.assert (!st.ok && mentions (st.error.getD "") "revoked") s!"{repr st}"
  IO.FS.removeDirAll vault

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
  let files' ← AgentDef.agy.installCredential ctx none cred
  TestM.assertEqual (files'.grants.size, files'.homeFiles.size) (0, 0)
    (msg := "the token is in the run's home, granted already")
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
  -- A link there that leads nowhere is refused too, and nothing is written through it.
  let target := home / "planted-token"
  IO.FS.removeFile (home / AgyVault.tokenRel)
  ln target (home / AgyVault.tokenRel)
  let (ctx, _, _) ← AgentDef.agySetupMcp home none { host := "127.0.0.1", port := 1111 }
  try
    discard <| AgentDef.agy.installCredential ctx none cred
    TestM.fail "a dangling link is not written through"
  catch e => TestM.assert (mentions (toString e) "every agy sandbox can read") (toString e)
  TestM.assert (!(← target.pathExists)) "the link's target was not created"
  AgentDef.agy.cleanup ctx
  IO.FS.removeDirAll home

@[test]
def aPodIsCarriedTheTokenNeverTheVault : Test := withData do
  let home ← userHome
  let vault ← newVault (vaultToken "a" "2026-12-20T13:00:00Z")
  let (ctx, _, files) ← AgentDef.agySetupMcp home (some "/work/home") { host := "o", port := 1 }
  let out ← AgentDef.agy.installCredential ctx (some "/work/home") cred
  TestM.assertEqual out.grants.size 0 (msg := "nothing staged through a file on this machine")
  TestM.assertEqual out.homeFiles #[(AgyVault.tokenRel, cred.content)]
    (msg := "written into the pod's home directly")
  TestM.assert (!(← (System.FilePath.mk ctx / "antigravity-oauth-token").pathExists))
    "and not into the run's directory here"
  for g in files do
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
    issue := fun force => do
      let now ← epochSecs
      logLine (if force then "issued forced" else "issued")
      return { content := "{}", usableUntil := now + 1800, secrets := [s!"ya29.token-{now}"] }
    install := fun _ _ c => do
      logLine "installed"
      pure { homeFiles := #[(AgyVault.tokenRel, c.content)] } } else none

private def launch (scripts : List (Array Fake.AgentStep)) (withCredential : Bool := true)
    (h : Sandbox.AgentHost Fake.M := host withCredential) :
    Except IO.Error Sandbox.LaunchResult × Fake.World :=
  Fake.run (do
    let s ← openSandbox { workdir := "w", label := "t1" }
    Sandbox.runAgent h s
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
  -- It lapsed long before its `usableUntil`: the next token is renewed first, whatever its expiry.
  TestM.assertEqual (w.log.filter (mentions · "issued")) #["issued", "issued forced"]

@[test]
def aSignInThatCannotBeRenewedEndsTheRun : Test := do
  let revoked : Sandbox.AgentHost Fake.M := { host with
    credential := some {
      issue := fun force => do
        if force then throw (IO.userError "agy's Google sign-in in /v was revoked or has expired")
        let now ← epochSecs
        return { content := "{}", usableUntil := now + 1800 }
      install := fun _ _ _ => pure {} } }
  let (r, w) := launch [#[.say initLine, .say lapsedLine, .exit 1],
    #[.say initLine, .say resultLine, .exit 0]] (h := revoked)
  match r with
  | .error e => TestM.assert (mentions (toString e) "revoked") (toString e)
  | .ok _ => TestM.fail "a revoked sign-in is the task's error"
  TestM.assertEqual w.runsStarted.size 1 (msg := "no second part is started")
  -- A renewed token that stops working early again ends the run as well, not 24 parts later.
  let (r, w) := launch (List.replicate 5 #[.say initLine, .say lapsedLine, .exit 1])
  match r with
  | .error e => TestM.assert (mentions (toString e) "again") (toString e)
  | .ok _ => TestM.fail "a sign-in that keeps failing is the task's error"
  TestM.assertEqual w.runsStarted.size 2

@[test]
def aContinuedRunCountsEveryPartsTurns : Test := do
  let (r, w) := launch [#[.say initLine, .say stepLine, .say stepLine, .say resultLine, .hang],
    #[.say initLine, .say resultLine, .exit 0]]
  let .ok _ := r | TestM.fail "the run threw"
  TestM.assertEqual w.runsStarted.size 2
  let results := w.log.filter fun l => mentions l "event:" && mentions l "\"result\""
  TestM.assertEqual results.size 1
  TestM.assert (results.all (mentions · "\"num_turns\":6")) s!"both parts' turns: {results}"
  -- Written into the run's home, not carried as a file.
  TestM.assertEqual (w.sandboxes.foldl (· + ·.homeFiles.size) 0) 2

@[test]
def withoutACredentialNothingIsContinued : Test := do
  let (r, w) := launch [#[.say initLine, .say lapsedLine, .exit 1]] (withCredential := false)
  let .ok r := r | TestM.fail "the run threw"
  TestM.assertEqual (r.exitCode, r.credentialLapsed) (1, false)
  TestM.assertEqual w.runsStarted.size 1

@[test]
def aRunThatCannotGetATokenDoesNotStart : Test := do
  let failing : Sandbox.AgentHost Fake.M := { host with
    credential := some { issue := fun _ => throw (IO.userError "no sign-in in the vault"),
                         install := fun _ _ _ => pure {} } }
  let (r, w) := Fake.run (do
    let s ← openSandbox { workdir := "w", label := "t1" }
    Sandbox.runAgent failing s
      { agentDef := AgentDef.agy, repoPath := "w", prompt := "fix it", serverPort := 1, ghToken := "" })
    { agentScripts := [#[.say initLine, .exit 0]] }
  TestM.assert (r matches .error _) "the error is the task's"
  TestM.assertEqual w.runsStarted.size 0
