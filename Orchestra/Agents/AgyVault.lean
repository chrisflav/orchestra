import Orchestra.Dirs
import Orchestra.Utils.Time
import Orchestra.Effects.Clock
import Orchestra.Exec.Backend
import Orchestra.Exec.Landrun
import Orchestra.Utils.FileRange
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

/-- What `refreshBelow` is to force a refresh: more life than any token has left. -/
def forceRefreshSecs : Int := 1000000000000

/-- The directory in which a vault has to be: `agy` in orchestra's data directory, which landrun
    refuses to grant any sandbox (`Landrun.guardedDirs`), and which no other grant reaches. -/
def vaultsDir : IO System.FilePath := return (← Dirs.dataBase) / "agy"

/-- Whether `path` is `dir` or inside it, both canonical. -/
def pathWithin (path dir : String) : Bool :=
  let dir := if dir.endsWith "/" && dir.length > 1 then (dir.dropEnd 1).toString else dir
  path == dir || path.startsWith (if dir == "/" then dir else dir ++ "/")

/-- `p` with every link resolved, or as written when it does not exist. -/
private def canonical (p : String) : IO String := do
  try return (← IO.FS.realPath p).toString catch _ => return p

/-- Why `vault` cannot hold agy's Google sign-in, if it cannot: it has to be a directory inside
    `vaultsDir` but not the run homes there (`runs`), compared with every link resolved, so a
    link from there to a directory a sandbox is granted is refused as well. The status files beside
    it are the daemon's own. -/
def vaultLocationProblem? (vault : String) : IO (Option String) := do
  if !(System.FilePath.mk vault).isAbsolute then
    return some s!"the agy vault {vault} is not an absolute path"
  let dir ← vaultsDir
  let real ← try pure (some (← IO.FS.realPath vault).toString) catch _ => pure none
  let some real := real
    | return some s!"the agy vault {vault} does not exist; create it inside {dir} and sign in there"
  let root ← canonical dir.toString
  let runs ← canonical (dir / "runs").toString
  if real == root || !pathWithin real root || pathWithin real runs then
    return some s!"the agy vault {vault} has to be a directory of its own inside {dir} (not \
{dir}/runs), where no sandbox is granted anything; it is {real}"
  return none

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
  /-- The absolute path of the agy `runAgy` runs, as configured (`locateAgy`), checked to name the
      same file whoever runs it (`writableAgyProblem?`): the one an operator is told to sign in with
      (`signInCommand`). -/
  agy : String

/-- `content` written to `path` as a whole or not at all, readable by its owner only, and on disk
    before this returns: after a crash, `path` holds what it held before or `content`, never an
    empty or partly written file the rename got to disk ahead of. -/
def writePrivateAtomic (path : System.FilePath) (content : String) : IO Unit := do
  let tmp := path.withFileName (path.fileName.getD "file" ++ ".orchestra-tmp")
  IO.FS.writeFile tmp ""
  IO.Prim.setAccessRights tmp 0o600
  IO.FS.writeFile tmp content
  Utils.FileRange.fsync tmp
  IO.FS.rename tmp path
  -- The rename is done: a directory that cannot be synced (some network filesystems answer
  -- EINVAL) must not turn a completed write into a failure.
  try Utils.FileRange.fsync (path.parent.getD ".") catch _ => pure ()

/-- The command an operator runs to sign in to `vault`, as the daemon's user, with the `agy` at
    `agy` (`resolveAgy`): by its absolute path, never `agy` as `PATH` finds it, since the first
    `agy` there may be one a sandbox wrote (`~/.elan/bin` comes first in the container image), and
    it would be run with the vault as its home. -/
def signInCommand (agy vault : String) : String :=
  s!"HOME={vault} AGY_CLI_FORCE_FILE_TOKEN_STORAGE=true {agy} login --no-browser"

/-- Why a refresh failed, in the operator's terms, from what agy said. -/
def refreshFailure (agy vault : String) (exitCode : UInt32) (output : String) : String :=
  let lower := output.toLower
  let has (s : String) := (lower.splitOn s).length > 1
  let tail := (output.trimAscii.toString.takeEnd 400).toString
  if has "invalid_grant" || has "expired or revoked" || has "not signed in" ||
      has "authentication failed" || has "log back in" || has "sign-in update needed" then
    s!"agy's Google sign-in in {vault} was revoked or has expired; sign in again as the daemon's \
user: {signInCommand agy vault} (agy said: {tail})"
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
sign in once as the daemon's user: {signInCommand ops.agy vault}")
  let original ← IO.FS.readFile path
  let tok ← match parseToken original with
    | .ok t => pure t
    | .error e => throw (IO.userError s!"agy's token file {path} cannot be read ({e}); sign in \
again as the daemon's user: {signInCommand ops.agy vault}")
  unless tok.hasRefreshToken do
    throw (IO.userError s!"agy's token file {path} holds no refresh token, so nothing can renew \
it; sign in again as the daemon's user: {signInCommand ops.agy vault}")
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
  throw (IO.userError (refreshFailure ops.agy vault code out))

/-- One vault is refreshed by one agy at a time: two would race on its file. -/
initialize vaultLock : Std.Mutex Unit ← Std.Mutex.new ()

/-- The file in a vault whose lock (`flock`) is held while its token is read, marked expired,
    refreshed and put back, so that the daemon and `orchestra usage --refresh` never do it at
    once. -/
def lockRel : String := ".orchestra-vault.lock"

/-- `x` holding `vault`'s file lock (`lockRel`), as well as this process's `vaultLock`. A vault
    that is not where one may be (`vaultLocationProblem?`) — missing, or a link to a directory a
    sandbox is granted — gets no lock file opened or created in it: `x` runs without one, and
    `check` refuses the vault. -/
def withLock (vault : String) (x : IO α) : IO α :=
  let locked : IO α := do
    let dir := System.FilePath.mk vault
    if (← vaultLocationProblem? vault).isSome then return ← x
    unless ← dir.isDir do return ← x
    let h ← IO.FS.Handle.mk (dir / lockRel) .append
    h.lock
    try x finally h.unlock
  vaultLock.atomically (liftM locked)

/-- `ensureFresh` under the lock, with the outcome kept as the source's `Status`. -/
def check (ops : Ops) (label vault : String) (refreshBelow : Int := refreshBelowSecs) :
    IO VaultToken := withLock vault do
  let prev ← try loadStatus label catch _ => pure none
  let now ← ops.now
  let base : Status := { label, vault, checkedAt := now, ok := false
                         refreshedAt := prev.bind (·.refreshedAt) }
  try
    if let some e ← vaultLocationProblem? vault then throw (IO.userError e)
    let (tok, refreshed) ← ensureFresh ops vault refreshBelow
    let st := { base with ok := true, validUntil := some tok.expiry, email := tok.email
                          refreshedAt := if refreshed then some now else base.refreshedAt }
    try saveStatus st catch _ => pure ()
    return tok
  catch e =>
    try saveStatus { base with error := some (toString e) } catch _ => pure ()
    throw e

/-- A run's credential from `vault`: refreshed by agy as needed, and only the access token. With
    `force`, refreshed by agy whatever its expiry says: the last token stopped working before it
    should have, which is what a revoked sign-in looks like, and only a refresh tells. -/
def issue (ops : Ops) (label vault : String) (force : Bool := false) :
    IO (String × Int × List String) := do
  let tok ← check ops label vault (if force then forceRefreshSecs else refreshBelowSecs)
  let usableUntil := tok.expiry - agyMarginSecs - safetySecs
  if usableUntil - (← ops.now) < minRunSecs then
    throw (IO.userError s!"agy's Google sign-in in {vault} gave a token that expires too soon \
to start a run on ({Time.secsToIso8601 tok.expiry})")
  return ((runToken tok).compress, usableUntil, [tok.accessToken])

/-- The `agy` the daemon runs in a vault: `configured` (`agy_binary` of the source), or
    `~/.local/bin/agy` in the daemon's own home (`realHome`), where the installer puts it. Never
    looked up on `PATH`. As written, and with every link resolved; not checked (`resolveAgy`). -/
def locateAgy (configured : Option String) (realHome : Option String) : IO (String × String) := do
  let some path := configured <|> realHome.map fun h =>
      (System.FilePath.mk h / ".local" / "bin" / "agy").toString
    | throw (IO.userError "agy: no HOME to find ~/.local/bin/agy in; set agy_binary on the \
google_signin source")
  unless (System.FilePath.mk path).isAbsolute do
    throw (IO.userError s!"agy: agy_binary must be an absolute path, got {path}")
  let real ← try IO.FS.realPath path
    catch _ => throw (IO.userError s!"agy: {path} does not exist; install agy there or set \
agy_binary on the google_signin source to where it is")
  return (path, real.toString)

/-- What is met on the way from the absolute `path` to the file it names, one hop at a time.
    First, every link in a directory above it and every link a link points to, each as where it sits
    with the links above it resolved. Whoever can write where one of them sits can point it, and so
    `path`, at another file. Second, each directory passed through and left again by a `..`, such
    as `/a/b` in `/a/b/../agy`: whoever can write where it is can put a link in its place. -/
def linksAlong (path : String) : IO (Array String × Array String) := do
  let parts (p : String) : List String := (p.splitOn "/").filter (· != "")
  let join (dir c : String) : String := if dir == "/" then "/" ++ c else dir ++ "/" ++ c
  let up (dir : String) : String :=
    match (System.FilePath.mk dir).parent with
    | some d => d.toString
    | none => "/"
  let mut pending := parts path
  let mut dir := "/"
  let mut links : Array String := #[]
  let mut left : Array String := #[]
  while true do
    let c :: rest := pending | break
    pending := rest
    if c == "." then continue
    if c == ".." then
      unless dir == "/" || left.contains dir do left := left.push dir
      dir := up dir
      continue
    let next := join dir c
    -- Something that cannot be looked at may be a link: refused, not taken for a directory.
    let isLink ← match ← (System.FilePath.mk next).symlinkMetadata.toBaseIO with
      | .ok md => pure (md.type == .symlink)
      | .error (.noFileOrDirectory ..) => pure false
      | .error e => throw (IO.userError s!"agy: cannot look at {next} on the way to {path}: {e}")
    unless isLink do
      dir := next
      continue
    links := links.push next
    if links.size > 40 then throw (IO.userError s!"agy: too many links on the way to {path}")
    let target := (← Utils.FileRange.readLink next).toString
    if target.startsWith "/" then dir := "/"
    pending := parts target ++ pending
  return (links, left)

/-- Why the `agy` at `path` (`real`, every link resolved) must not be run with a sign-in, if it
    must not: it, `path` as written, or a link or a directory left by `..` on the way from one to
    the other (`linksAlong`) lies in a directory of `writable`, compared with links resolved and as
    written. That covers a grant of a directory above it too, from where it could be renamed away
    and replaced, and a link a sandbox could point at another program, such as a shell. -/
def writableAgyProblem? (path real : String) (writable : List String) : IO (Option String) := do
  let (links, left) ← linksAlong path
  let places := [real, path] ++ links.toList ++ left.toList
  for w in writable do
    let w' ← canonical w
    for place in places do
      if pathWithin place w' || pathWithin place w then
        let which :=
          if place == real || place == path then "it is"
          else if links.contains place then s!"the link {place} on the way to it is"
          else s!"the directory {place} left by `..` on the way to it is"
        return some s!"agy: refusing to run {path} ({real}) with a Google sign-in: {which} in \
{w}, which a sandbox may write. Install agy where no agent can write, such as ~/.local/bin, or \
set agy_binary to such a place"
  return none

/-- Whether something is at `p`: no only when there is nothing there (`ENOENT`), and an error for
    anything else that keeps it from being looked at, such as a directory above it that cannot be
    searched. `pathExists` says no to those as well, which for what must not be forgotten would be
    forgetting it. -/
def existsFailClosed (p : System.FilePath) : IO Bool := do
  match ← p.symlinkMetadata.toBaseIO with
  | .ok _ => return true
  | .error (.noFileOrDirectory ..) => return false
  | .error e => throw (IO.userError s!"agy: cannot tell whether {p} exists: {e}")

/-- Where every directory a run was granted to write is kept (`recordWritable`), beside the
    vaults: a run may be granted more than the daemon's configuration says, and an `agy` it could
    have replaced stays unsafe after it ends, after the daemon restarts, and in every other process
    that runs agy with a sign-in, such as `orchestra usage --refresh` (`ioOps`). -/
def writableRecordPath : IO System.FilePath := return (← vaultsDir) / "sandbox-writable.json"

/-- The directories `recordWritable` kept; none when nothing was. One that cannot be read is an
    error, never nothing: what it held must not be forgotten. -/
def recordedWritable : IO (List String) := do
  let p ← writableRecordPath
  unless ← existsFailClosed p do return []
  let raw ← IO.FS.readFile p
  match Json.parse raw >>= FromJson.fromJson? (α := List String) with
  | .ok dirs => return dirs
  | .error e => throw (IO.userError s!"agy: {p}, the directories runs were granted to write, \
cannot be read ({e}), so no agy is run with a Google sign-in")

/-- Add `dirs` to what `recordedWritable` says, written as a whole or not at all, under a file
    lock beside it so that two runs starting at once both keep theirs. Never taken away again.
    Each as given and with its links resolved as they are now (`Landrun.canonicalize`): a link that
    is pointed elsewhere later does not take the directory it granted out of the record. -/
def recordWritable (dirs : List String) : IO Unit := do
  let dirs ← dirs.flatMapM fun d => return [d, ← Exec.Landrun.canonicalize d]
  let p ← writableRecordPath
  if let some d := p.parent then IO.FS.createDirAll d
  let h ← IO.FS.Handle.mk (p.withFileName ".sandbox-writable.lock") .append
  h.lock
  try
    let known ← recordedWritable
    let all := dirs.foldl (fun acc d => if acc.contains d then acc else acc ++ [d]) known
    unless all == known do writePrivateAtomic p (Json.compress (ToJson.toJson all))
  finally h.unlock

/-- The `agy` the daemon runs in a vault (`locateAgy`), with every link resolved, and refused when
    that lies in a directory a sandbox may write (`writable`, `TaskRunner.agentWritableDirs`): an
    `agy` an agent planted or replaced there would be run with the vault as its home, where the
    refresh token is. -/
def resolveAgy (configured : Option String) (realHome : Option String)
    (writable : List String) : IO String := do
  let (path, real) ← locateAgy configured realHome
  if let some e ← writableAgyProblem? path real writable then throw (IO.userError e)
  return real

/-- Run the `agy` at `cmd` (`resolveAgy`) with `home` as its home, for at most `timeoutMs`: a
    refresh that fails can fall through to agy's browser sign-in, which waits a minute for nobody.
    In a process group of its own, which is killed at the deadline; and what is still holding its
    output then — a descendant that left the group — is not waited for, so the vault's lock is let
    go of in time whatever agy left behind. Never in a sandbox, and never with a prompt: this is
    agy looking after its own sign-in. -/
def runAgyIO (cmd : String) (timeoutMs : Nat := 120000) (home : System.FilePath)
    (args : Array String) : IO (UInt32 × String) := do
  let child ← IO.Process.spawn {
    cmd, args, stdin := .null, stdout := .piped, stderr := .piped, setsid := true
    env := #[("HOME", some home.toString), ("AGY_CLI_DISABLE_AUTO_UPDATE", some "true"),
             ("AGY_CLI_FORCE_FILE_TOKEN_STORAGE", some "true"),
             ("DBUS_SESSION_BUS_ADDRESS", none), ("GEMINI_API_KEY", none)] }
  -- Read a line at a time into `buf`, so that what agy said is there even when the reader is
  -- left behind on a pipe something else still holds open.
  let reader (h : IO.FS.Handle) (buf : IO.Ref String) : IO Unit := do
    repeat
      let line ← h.getLine
      if line.isEmpty then break
      buf.modify (· ++ line)
  let outBuf ← IO.mkRef ""
  let errBuf ← IO.mkRef ""
  let outTask ← IO.asTask (prio := .dedicated) (reader child.stdout outBuf)
  let errTask ← IO.asTask (prio := .dedicated) (reader child.stderr errBuf)
  let exited ← IO.mkRef (none : Option UInt32)
  -- Done when agy has exited and both its pipes are closed.
  let finished : IO Bool := do
    if (← exited.get).isNone then
      if let some c ← child.tryWait then exited.set (some c)
    return (← exited.get).isSome && (← IO.hasFinished outTask) && (← IO.hasFinished errTask)
  let step := 50
  let mut waited := 0
  while !(← finished) && waited < timeoutMs do
    IO.sleep step.toUInt32
    waited := waited + step
  let timedOut := !(← finished)
  if timedOut then
    Exec.Handle.killGroup child.pid
    Exec.Handle.killPid child.pid
    -- The group's processes are gone and their ends of the pipes with them; a moment for the
    -- readers to see that, and no more.
    let mut grace := 0
    while !(← finished) && grace < 2000 do
      IO.sleep step.toUInt32
      grace := grace + step
  let out := (← outBuf.get) ++ (← errBuf.get)
  let code := (← exited.get).getD 137
  if timedOut then
    return (if code == 0 then 124 else code,
      out ++ s!"\nagy did not finish within {timeoutMs / 1000} s and was stopped")
  return (code, out)

/-- `Ops` on this machine, running the `agy` `locateAgy` finds for `configured`, unless a sandbox
    may write to it or to a link on the way (`writableAgyProblem?`): any directory the daemon's
    configuration grants (`Exec.hardenedWritable`) or a run was ever granted (`recordedWritable`).
    Refuses before `Exec.hardenPath` has said which directories a sandbox may write, which every
    command that can reach a vault calls first. -/
def ioOps (configured : Option String := none) : IO Ops := do
  let some writable ← Exec.hardenedWritable
    | throw (IO.userError "agy: the directories a sandbox may write are not known yet \
(Exec.hardenPath), so no agy is run with a Google sign-in")
  let (path, real) ← locateAgy configured (← IO.getEnv "HOME")
  if let some e ← writableAgyProblem? path real (writable ++ (← recordedWritable)) then
    throw (IO.userError e)
  -- The path as written, which outlasts an update that moves the file it links to; it names the
  -- same file as long as no sandbox can change a link on the way, which was just checked.
  return { runAgy := runAgyIO real, agy := path }

end Orchestra.AgyVault
