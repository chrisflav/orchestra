import Orchestra.Dirs
import Orchestra.Utils.Time
import Orchestra.Effects.Clock
import Lean.Data.Json
import Std.Sync

open Lean (Json ToJson FromJson)

/-!
# agy's Google sign-in, held by the daemon

A Google sign-in is a refresh token, and a refresh token in a sandbox is one a prompt-injected agent
can send anywhere, valid until its owner revokes it in their Google account (`agy logout` revokes
nothing). So for a `google_signin` source (`AuthKind.googleSignin`) the sign-in stays in a *vault*: a
home directory of agy's own that only the daemon reads, where the operator signed in once, and that
no sandbox and no pod is ever given. Each run gets a file of its own holding only an access token
and its expiry (`runToken`), which agy accepts and uses until five minutes before that expiry.

orchestra never refreshes the token itself. Antigravity's terms (section 6) forbid using its OAuth
credentials in third-party software, and accounts have been suspended for calling Google's token
endpoint with them. The unmodified official `agy` does every refresh, in the vault, as it would on
the operator's own machine: `agy usage` refreshes an expired token and writes the new one back. To
get a full hour out of each refresh rather than the last five minutes, the vault file's `expiry` is
moved into the past first (`expiredCopy`), which is the one edit orchestra makes to agy's file.

See `docs/agy-auth.md` for what this rests on, and the README for the operator's side.
-/

namespace Orchestra.AgyVault

/-- Where agy keeps a file-backed sign-in, relative to its home (agy 1.5.28 to 1.6.1). -/
def tokenRel : String := ".gemini/antigravity-cli/antigravity-oauth-token"

/-- agy stops using an access token this long before its expiry and refreshes it instead, which an
    access-only file cannot: the run fails there. -/
def agyMarginSecs : Int := 5 * 60

/-- How long before agy's own margin a run is ended to be continued with a fresh token: time for
    the run to stop and for the step it was in to be written. -/
def safetySecs : Int := 2 * 60

/-- A run is never started on a token with less than this left before `usableUntil`. -/
def minRunSecs : Int := 10 * 60

/-- How much life the vault's token must have left for a run to be given it; less, and agy
    refreshes it first. Google's access tokens live an hour, so this asks for one less than ten
    minutes old, and a run gets at least `refreshBelowSecs - agyMarginSecs - safetySecs`. -/
def refreshBelowSecs : Int := 50 * 60

/-- How often the daemon checks each vault, refreshing it when its token is getting old
    (`Daemon`): often enough that the sign-in is used while no task runs, and that a revoked one
    shows in `orchestra usage` within the hour. -/
def scheduleSecs : Int := 30 * 60

/-- The parts of agy's token file that matter here. -/
structure VaultToken where
  /-- The whole file, as agy wrote it. -/
  json : Json
  accessToken : String
  /-- The `expiry` field as written (RFC 3339, nanoseconds and all). -/
  expiryText : String
  /-- `expiry` in epoch seconds. -/
  expiry : Int
  hasRefreshToken : Bool
  email : Option String
deriving Inhabited

/-- Read agy's token file: `{"token":{access_token, token_type, refresh_token, expiry, …},
    "auth_method": …, "id_token_email": …}`. -/
def parseToken (content : String) : Except String VaultToken := do
  let json ← Json.parse content |>.mapError (s!"not JSON: {·}")
  let token ← json.getObjVal? "token" |>.mapError fun _ => "no \"token\" object"
  let accessToken ← token.getObjValAs? String "access_token"
    |>.mapError fun _ => "no access token"
  if accessToken.isEmpty then throw "an empty access token"
  let expiryText ← token.getObjValAs? String "expiry" |>.mapError fun _ => "no expiry"
  let some expiry := Time.parseIso8601 expiryText | throw s!"an expiry that does not parse: {expiryText}"
  if (json.getObjValAs? String "auth_method" |>.toOption |>.getD "").isEmpty then
    throw "no auth_method"
  let refresh := token.getObjValAs? String "refresh_token" |>.toOption |>.getD ""
  return { json, accessToken, expiryText, expiry, hasRefreshToken := !refresh.isEmpty
           email := json.getObjValAs? String "id_token_email" |>.toOption }

/-- The file a run is given: the access token, its type and expiry, and the sign-in's
    `auth_method` and e-mail, which agy requires and shows. Built from those fields alone, never
    by removing from the vault's file, so nothing agy adds to its file in a later version — a
    second token, say — reaches a run unless it is named here. -/
def runToken (t : VaultToken) : Json :=
  let token := t.json.getObjValD "token"
  let tokenType := token.getObjValAs? String "token_type" |>.toOption |>.getD "Bearer"
  let fields : List (String × Json) :=
    [("token", Json.mkObj [("access_token", t.accessToken), ("token_type", tokenType),
                           ("expiry", t.expiryText)]),
     ("auth_method", t.json.getObjValD "auth_method")]
  Json.mkObj (fields ++ (t.email.map fun e => [("id_token_email", Json.str e)]).getD [])

/-- The vault's file with its access token marked expired, so that agy refreshes it on its next
    start instead of in the last five minutes of its life. Nothing else changes. -/
def expiredCopy (j : Json) : Json :=
  let token := j.getObjValD "token"
  j.setObjVal! "token" (token.setObjVal! "expiry" (Json.str "1970-01-01T00:00:00Z"))

/-- What the last check of a vault found: shown by `orchestra usage`. -/
structure Status where
  label : String
  vault : String
  /-- When it was checked, in epoch seconds. -/
  checkedAt : Int
  /-- Whether the sign-in was usable then. -/
  ok : Bool
  /-- Until when its access token is good, when it was read. -/
  validUntil : Option Int := none
  /-- When agy last refreshed it successfully, as far as this daemon saw. -/
  refreshedAt : Option Int := none
  email : Option String := none
  error : Option String := none
deriving Repr, Inhabited, ToJson, FromJson

/-- Where a source's `Status` is kept. -/
def statusPath (label : String) : IO System.FilePath := do
  let safe := label.map fun c => if c.isAlphanum || c == '-' || c == '_' then c else '_'
  return (← Dirs.dataBase) / "agy" / s!"signin-{safe}.json"

def loadStatus (label : String) : IO (Option Status) := do
  let p ← statusPath label
  unless ← p.pathExists do return none
  let raw ← IO.FS.readFile p
  return (Json.parse raw >>= FromJson.fromJson?).toOption

private def saveStatus (s : Status) : IO Unit := do
  let p ← statusPath s.label
  if let some d := p.parent then IO.FS.createDirAll d
  IO.FS.writeFile p (ToJson.toJson s).pretty

/-- What the daemon does to a vault, as functions, so a test can stand in a fake `agy` and a fake
    clock. -/
structure Ops where
  /-- Now, in epoch seconds. -/
  now : IO Int := epochSecs
  /-- Run the official agy with `home` as its home and these arguments: its exit code and what it
      wrote. -/
  runAgy : (home : System.FilePath) → Array String → IO (UInt32 × String)

/-- `content` written to `path` as a whole or not at all, readable by its owner only. -/
def writePrivateAtomic (path : System.FilePath) (content : String) : IO Unit := do
  let tmp := path.withFileName (path.fileName.getD "file" ++ ".orchestra-tmp")
  IO.FS.writeFile tmp ""
  IO.Prim.setAccessRights tmp 0o600
  IO.FS.writeFile tmp content
  IO.FS.rename tmp path

/-- The command an operator runs to sign in to `vault`, as the daemon's user. -/
def signInCommand (vault : String) : String :=
  s!"HOME={vault} AGY_CLI_FORCE_FILE_TOKEN_STORAGE=true agy login --no-browser"

/-- Why a refresh failed, in the operator's terms, from what agy said. -/
def refreshFailure (vault : String) (exitCode : UInt32) (output : String) : String :=
  let lower := output.toLower
  let has (s : String) := (lower.splitOn s).length > 1
  let tail := (output.trimAscii.toString.takeEnd 400).toString
  if has "invalid_grant" || has "expired or revoked" || has "not signed in" ||
      has "authentication failed" || has "log back in" || has "sign-in update needed" then
    s!"agy's Google sign-in in {vault} was revoked or has expired; sign in again as the daemon's \
user: {signInCommand vault} (agy said: {tail})"
  else
    s!"agy could not refresh the Google sign-in in {vault} (exit {exitCode}): {tail}"

/-- The vault's token, refreshed by agy first if it has less than `refreshBelow` left: the token,
    and whether a refresh happened. Throws, saying what the operator has to do, when the vault
    holds no usable sign-in or agy could not refresh it. Not thread-safe: `withLock`. -/
def ensureFresh (ops : Ops) (vault : String) (refreshBelow : Int := refreshBelowSecs) :
    IO (VaultToken × Bool) := do
  let path := System.FilePath.mk vault / tokenRel
  unless ← path.pathExists do
    throw (IO.userError s!"agy has no Google sign-in in its vault {vault} ({path} is missing); \
sign in once as the daemon's user: {signInCommand vault}")
  let original ← IO.FS.readFile path
  let tok ← match parseToken original with
    | .ok t => pure t
    | .error e => throw (IO.userError s!"agy's token file {path} cannot be read ({e}); sign in \
again as the daemon's user: {signInCommand vault}")
  unless tok.hasRefreshToken do
    throw (IO.userError s!"agy's token file {path} holds no refresh token, so nothing can renew \
it; sign in again as the daemon's user: {signInCommand vault}")
  let now ← ops.now
  if tok.expiry - now ≥ refreshBelow then return (tok, false)
  let expired := (expiredCopy tok.json).compress
  writePrivateAtomic path expired
  let (code, out) ← try ops.runAgy vault #["usage"]
    catch e => pure (255, s!"could not run agy: {e}")
  let after ← try IO.FS.readFile path catch _ => pure ""
  match parseToken after with
  | .ok t =>
    if t.expiry - (← ops.now) > agyMarginSecs + safetySecs + minRunSecs && t.hasRefreshToken then
      return (t, true)
  | .error _ => pure ()
  -- Put back what was there when agy left the file as it was: its access token may still be good
  -- for a few minutes, and the next check tries the refresh again. A file agy changed — signed
  -- out, or rewrote — is agy's word, and stays.
  if after == expired then writePrivateAtomic path original
  throw (IO.userError (refreshFailure vault code out))

/-- One vault is refreshed by one agy at a time: two would race on its file. -/
initialize vaultLock : Std.Mutex Unit ← Std.Mutex.new ()

def withLock (x : IO α) : IO α := vaultLock.atomically (liftM x)

/-- `ensureFresh` under the lock, with the outcome kept as the source's `Status`. -/
def check (ops : Ops) (label vault : String) (refreshBelow : Int := refreshBelowSecs) :
    IO VaultToken := withLock do
  let prev ← try loadStatus label catch _ => pure none
  let now ← ops.now
  let base : Status := { label, vault, checkedAt := now, ok := false
                         refreshedAt := prev.bind (·.refreshedAt) }
  try
    let (tok, refreshed) ← ensureFresh ops vault refreshBelow
    let st := { base with ok := true, validUntil := some tok.expiry, email := tok.email
                          refreshedAt := if refreshed then some now else base.refreshedAt }
    try saveStatus st catch _ => pure ()
    return tok
  catch e =>
    try saveStatus { base with error := some (toString e) } catch _ => pure ()
    throw e

/-- A run's credential from `vault`: refreshed by agy as needed, and only the access token. -/
def issue (ops : Ops) (label vault : String) : IO (String × Int × List String) := do
  let tok ← check ops label vault
  let usableUntil := tok.expiry - agyMarginSecs - safetySecs
  if usableUntil - (← ops.now) < minRunSecs then
    throw (IO.userError s!"agy's Google sign-in in {vault} gave a token that expires too soon \
to start a run on ({Time.secsToIso8601 tok.expiry})")
  return ((runToken tok).compress, usableUntil, [tok.accessToken])

/-- Run `agy` from `PATH`, or from `~/.local/bin` where the installer puts it, with `home` as its
    home, for at most `timeoutMs`: a refresh that fails can fall through to agy's browser
    sign-in, which waits a minute for nobody. Never in a sandbox, and never with a prompt: this
    is agy looking after its own sign-in. -/
def runAgyIO (realHome : Option String) (timeoutMs : Nat := 120000) (home : System.FilePath)
    (args : Array String) : IO (UInt32 × String) := do
  let installed := realHome.map fun h => System.FilePath.mk h / ".local" / "bin" / "agy"
  let cmd ← match installed with
    | some p => if ← p.pathExists then pure p.toString else pure "agy"
    | none => pure "agy"
  let child ← IO.Process.spawn {
    cmd, args, stdin := .null, stdout := .piped, stderr := .piped
    env := #[("HOME", some home.toString), ("AGY_CLI_DISABLE_AUTO_UPDATE", some "true"),
             ("AGY_CLI_FORCE_FILE_TOKEN_STORAGE", some "true"),
             ("DBUS_SESSION_BUS_ADDRESS", none), ("GEMINI_API_KEY", none)] }
  let done ← IO.mkRef false
  let _ ← IO.asTask (prio := .dedicated) do
    let step := 500
    for _ in [0:timeoutMs / step] do
      if ← done.get then return
      IO.sleep step.toUInt32
    unless ← done.get do child.kill
  let errTask ← IO.asTask child.stderr.readToEnd
  let out ← child.stdout.readToEnd
  let err ← IO.ofExcept errTask.get
  let code ← child.wait
  done.set true
  return (code, out ++ err)

/-- `Ops` on this machine. -/
def ioOps : IO Ops := do
  return { runAgy := runAgyIO (← IO.getEnv "HOME") }

end Orchestra.AgyVault
