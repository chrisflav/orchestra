import Lean.Data.Json
import Orchestra.Config
import Orchestra.Utils.Labels
import Orchestra.Utils.Http
import Orchestra.Spawn

open Lean (Json FromJson ToJson)

namespace Orchestra.GitHub

/-- An inline review comment to include in a PR review. -/
structure InlineComment where
  path : String
  line : Nat
  body : String
  side : String

/-- Failure text for a command that exited non-zero.

    Falls back to stdout when stderr is empty, and says so explicitly when both are: `curl -s`
    writes nothing to stderr, so a message built from stderr alone came out as a bare exit code
    with a blank line under it and no way to tell a rejected credential from an unreachable
    host. Command arguments are deliberately never included — they carry the JWT and the
    installation token. -/
private def commandFailure (cmd : String) (code : UInt32) (stdout stderr : String) : String :=
  let err := stderr.trimAscii.toString
  let out := stdout.trimAscii.toString
  let detail :=
    if !err.isEmpty then (if out.isEmpty then err else s!"{err}\n{out}")
    else if !out.isEmpty then out
    else "(the command produced no output on stdout or stderr)"
  s!"{cmd} failed (exit {code}):\n{detail}"

private def runCmd (cmd : String) (args : Array String)
    (input : Option String := none)
    (env : Array (String × Option String) := #[]) : IO String := do
  if let some s := input then
    let child ← IO.Process.spawn {
      cmd, args, env
      stdin := .piped
      stdout := .piped
      stderr := .piped
    }
    -- takeStdin extracts stdin so it can be dropped (closed/EOF) while child is still alive
    let (stdinHandle, child') ← child.takeStdin
    stdinHandle.putStr s
    stdinHandle.flush
    -- stdinHandle drops here, signaling EOF to the child process
    let stdout ← child'.stdout.readToEnd
    let stderr ← child'.stderr.readToEnd
    let code ← child'.wait
    if code != 0 then
      throw (.userError (commandFailure cmd code stdout stderr))
    return stdout.trimAscii.toString
  let child ← IO.Process.spawn {
    cmd, args, env
    stdin := .null
    stdout := .piped
    stderr := .piped
  }
  let stdout ← child.stdout.readToEnd
  let stderr ← child.stderr.readToEnd
  let code ← child.wait
  if code != 0 then
    throw (.userError (commandFailure cmd code stdout stderr))
  return stdout.trimAscii.toString

private def runCmd' (cmd : String) (args : Array String)
    (input : Option String := none) : IO Unit := do
  let _ ← runCmd cmd args input

/-! ## GitHub App REST calls

These run against `api.github.com` with a JWT rather than through `gh`, because `gh` cannot
authenticate as an App. They are the first thing every task does, so their failures are the
ones most worth reading. -/

/-- Separates the response body from the status code `-w` appends. Long and unlikely enough that
    a body containing it would have to be trying. -/
private def httpStatusMarker : String := "\n<<<orchestra-http-status:"

/-- Split curl's `-w`-augmented output into `(status, body)`, or `none` when the status line is
    absent — which means curl died before writing it and the whole output is a diagnostic.

    Splits on the *last* marker, so a response body that happens to contain the marker is
    returned intact rather than truncated at it. Not private: this is the one part of the error
    path with logic worth testing, and it needs no network to test. -/
def splitHttpStatus (out : String) : Option (Nat × String) :=
  let parts := out.splitOn httpStatusMarker
  if parts.length < 2 then none
  else
    let status := (parts.getLastD "").trimAscii.toString
    match status.toNat? with
    | none   => none
    | some s => some (s, httpStatusMarker.intercalate parts.dropLast)

/-- Move an `-H "Authorization: …"` pair out of curl's arguments into a config read from stdin
    (`-K -`). Arguments are readable by every process on the host through `/proc/<pid>/cmdline`,
    sandboxed agents included, and the header carries an App JWT or an installation token. A call
    that already feeds curl something on stdin is left alone: it has put its secret there. -/
def authHeaderToConfig (args : Array String) (input : Option String) :
    Array String × Option String := Id.run do
  if input.isSome then return (args, input)
  let mut rest := #[]
  let mut config := none
  let mut i := 0
  while i < args.size do
    if args[i]! == "-H" && i + 1 < args.size && args[i+1]!.startsWith "Authorization:" then
      config := some s!"header = \"{Utils.Http.configEscape args[i+1]!}\"\n"
      i := i + 2
    else
      rest := rest.push args[i]!
      i := i + 1
  match config with
  | some c => return (#["-K", "-"] ++ rest, some c)
  | none => return (args, input)

/-- Run curl and return `(status, body)`.

    Deliberately **not** `curl -f`. With `-f` curl exits 22 on any 4xx/5xx *and discards the
    response body*, and with `-s` it prints nothing to stderr either — so every authentication
    failure arrived as `curl failed (exit 22)` with nothing after the colon, when GitHub had in
    fact replied with a sentence saying exactly what was wrong. The status is requested
    explicitly via `-w` and the body kept, so the caller can report both. `-S` restores curl's
    own message for transport failures (DNS, refused connection) that produce no body at all.

    Bounded in time on purpose. Without `--max-time` a connection that is accepted and then never
    answered hangs forever, and callers that retry — `probeWriteAccessRetrying`, which runs inside
    the listener's dispatch path — would hang rather than reach the "inconclusive" branch they were
    written around. A timeout makes curl exit non-zero, which surfaces as a thrown error, which is
    exactly the inconclusive signal. -/
private def curlWithStatus (args : Array String) (input : Option String := none) :
    IO (Nat × String) := do
  let (args, input) := authHeaderToConfig args input
  let out ← runCmd "curl" (#["-sS", "--connect-timeout", "10", "--max-time", "60",
    "-w", httpStatusMarker ++ "%{http_code}"] ++ args) input
  match splitHttpStatus out with
  | some r => return r
  | none   => throw (.userError s!"curl wrote no status line; its output was:\n{out}")

/-- GitHub's own explanation of a failure, for putting in a log line.

    Error responses are `{"message": ..., "documentation_url": ...}`, so the `message` field is
    the useful sentence; anything else (an HTML error page from a proxy, say) is passed through
    truncated rather than dropped, since the point of this is to stop discarding evidence.

    A validation failure (422) puts *nothing* specific in `message` — it says "Repository creation
    failed." or "Validation Failed" and files the actual reason under `errors`, one object per
    thing wrong. Those are appended, because the top-level sentence alone cannot tell a name
    collision from a name the organisation's policy forbids, and a caller told only the former
    renames and retries forever.

    Not private: exercised directly by `OrchestraTest.GitHubError`. -/
def githubErrorDetail (body : String) : String :=
  let trimmed := body.trimAscii.toString
  if trimmed.isEmpty then "(empty response body)"
  else match Json.parse trimmed with
    | .ok j =>
      match j.getObjValAs? String "message" with
      | .ok m =>
        -- Each entry is `{"resource":…, "field":…, "code":…, "message":…}`, but only `code` is
        -- always there; `message` is the readable one when GitHub supplies it, and `code` names
        -- the failure otherwise ("already_exists", "invalid", "custom").
        let details := match j.getObjVal? "errors" |>.toOption |>.bind (·.getArr? |>.toOption) with
          | none      => []
          | some errs => errs.toList.filterMap fun e =>
              match e.getObjValAs? String "message" |>.toOption with
              | some msg => some msg
              | none     => e.getObjValAs? String "code" |>.toOption
        if details.isEmpty then m else m ++ " (" ++ String.intercalate "; " details ++ ")"
      | .error _ => (trimmed.take 2000).toString
    | .error _ => (trimmed.take 2000).toString

/-- What usually causes a given status on the App endpoints, when it is worth saying. -/
private def appAuthHint (status : Nat) : String :=
  if status == 401 then
    "\n  A 401 here means GitHub rejected the signed JWT. Check github_app.app_id and \
github_app.private_key_path in config.json, that the key is the App's current private key, \
and that this machine's clock is right — a JWT whose 'iat' is in the future is rejected."
  else if status == 404 then
    -- Observed: app_id 12345 against a well-formed key answers 404 \"Integration not found\",
    -- so a wrong app_id lands here rather than on the 401 path one might expect.
    "\n  A 404 here means GitHub found no App or installation to match. Check that \
github_app.app_id is the App's own id (not the installation id), and that the App is installed \
on the account owning the repository."
  else ""

/-- Call a GitHub App REST endpoint, returning the response body.

    `what` names the operation for the error message. Request headers are never included in it:
    they carry the JWT. Neither is the body of a *successful* response, since for the token
    endpoint that is the credential itself — only error bodies are quoted, and those carry no
    secret. -/
private def githubAppApi (what : String) (jwt : String) (method : String) (url : String)
    (reqBody : Option String := none) : IO String := do
  let (status, body) ← curlWithStatus (#[
    "-X", method,
    "-H", s!"Authorization: Bearer {jwt}",
    "-H", "Accept: application/vnd.github+json" ]
    ++ (match reqBody with | none => #[] | some b => #["-d", b])
    ++ #[url])
  if status < 200 || status >= 300 then
    throw (.userError
      s!"{what} failed: GitHub answered HTTP {status} to {method} {url}\n  \
{githubErrorDetail body}{appAuthHint status}")
  return body

/-- Create a JWT for GitHub App authentication using `openssl`. -/
def createJWT (appId : Nat) (privateKeyPath : String) : IO String := do
  let now ← runCmd "date" #["+%s"]
  let iat := now.toNat!
  let exp := iat + 600
  let header := "{\"alg\":\"RS256\",\"typ\":\"JWT\"}"
  let payload := s!"\{\"iss\":{appId},\"iat\":{iat},\"exp\":{exp}}"
  -- Base64url encode header and payload
  let b64Header ← runCmd "sh" #["-c",
    s!"echo -n '{header}' | openssl base64 -e -A | tr '+/' '-_' | tr -d '='"]
  let b64Payload ← runCmd "sh" #["-c",
    s!"echo -n '{payload}' | openssl base64 -e -A | tr '+/' '-_' | tr -d '='"]
  let unsigned := s!"{b64Header}.{b64Payload}"
  -- Sign with RS256
  let signature ← runCmd "sh" #["-c",
    s!"echo -n '{unsigned}' | openssl dgst -sha256 -sign {privateKeyPath} | openssl base64 -e -A | tr '+/' '-_' | tr -d '='"]
  return s!"{unsigned}.{signature}"

/-- GET a GitHub App REST endpoint under the App JWT, returning `(status, body)` without treating
    a non-2xx as fatal — for the endpoints where a 404 is an answer rather than a failure. -/
private def githubAppGet (jwt : String) (url : String) : IO (Nat × String) :=
  curlWithStatus #[
    "-X", "GET",
    "-H", s!"Authorization: Bearer {jwt}",
    "-H", "Accept: application/vnd.github+json",
    url ]

/-- Read the `id` out of one of the `.../installation` endpoints' responses: `none` on a 404 (the
    App is not installed *there*, a definitive answer), the id on a 2xx, and a thrown error on
    anything else — a status or a body that leaves the question unanswered.

    `what` names the lookup for the error message. The body is safe to quote: these endpoints
    return installation metadata, not a credential. -/
private def installationIdFrom (what : String) (status : Nat) (body : String) :
    IO (Option Nat) := do
  if status == 404 then return none
  if status < 200 || status >= 300 then
    throw (.userError s!"{what} failed: GitHub answered HTTP {status}\n  \
      {githubErrorDetail body}{appAuthHint status}")
  match Json.parse body with
  | .error e =>
    throw (.userError s!"{what}: could not parse the response: {e}\n  response was:\n\
      {body.take 2000}")
  | .ok j =>
    match j.getObjValAs? Nat "id" with
    | .ok id    => return some id
    | .error _  => throw (.userError s!"{what}: the installation object carries no 'id'")

/-- Get the installation ID for a GitHub App on a given owner/org, or `none` when the App has no
    installation on that account.

    The `none` case is a *definitive* answer — the App is not installed there — as opposed to the
    thrown errors, which are transport or parse failures (an unreachable GitHub, a malformed
    response) that leave the question unanswered. Callers deciding whether the App can write to a
    repo rely on that distinction: "not installed" means it cannot, where a transport failure
    means "unknown".

    Asks GitHub for *this account's* installation directly rather than scanning
    `GET /app/installations` for it. That listing is paginated at 30, so an App installed on more
    accounts than that answered "not installed" for everything past the first page, which
    `forkRepo` would report as "the App is not installed on that org" for an org it is installed
    on. An account is either an org or a user and GitHub has a separate endpoint for each, so a 404
    from the org one is not yet an answer; only a 404 from both is. -/
def getInstallationId? (jwt : String) (owner : String) : IO (Option Nat) := do
  let (orgStatus, orgBody) ← githubAppGet jwt s!"https://api.github.com/orgs/{owner}/installation"
  match ← installationIdFrom s!"looking up the App's installation on org '{owner}'"
      orgStatus orgBody with
  | some id => return some id
  | none =>
    let (userStatus, userBody) ←
      githubAppGet jwt s!"https://api.github.com/users/{owner}/installation"
    installationIdFrom s!"looking up the App's installation on user '{owner}'" userStatus userBody

/-- Get the installation ID for a GitHub App on a given owner/org. Throws when the App has no
    installation on that account; use `getInstallationId?` when "not installed" is a case to
    handle rather than an error. -/
def getInstallationId (jwt : String) (owner : String) : IO Nat := do
  match ← getInstallationId? jwt owner with
  | some id => return id
  | none    => throw (.userError s!"no installation found for owner '{owner}'")

/-- Create an installation access token.

    `repositories` narrows the token to the repositories it names, by name and within the
    installation's own account. Empty — the default — asks for the installation's full scope,
    which is every repository the App holds there. Narrow it whenever the token is going to leave
    this process: `create_repository` hands one to the agent, and a token good for the whole fork
    organisation would reach every other task's fork sitting in it. -/
def createInstallationToken (jwt : String) (installationId : Nat)
    (repositories : List String := []) (permissions : List (String × String) := []) :
    IO String := do
  let fields :=
    (if repositories.isEmpty then [] else
      [("repositories", Json.arr (repositories.toArray.map Json.str))]) ++
    (if permissions.isEmpty then [] else
      [("permissions", Json.mkObj (permissions.map fun (k, v) => (k, Json.str v)))])
  let reqBody := if fields.isEmpty then none else some (Json.mkObj fields).compress
  let result ← githubAppApi s!"minting an installation token for installation {installationId}"
    jwt "POST" s!"https://api.github.com/app/installations/{installationId}/access_tokens"
    reqBody
  match Json.parse result with
  -- Deliberately without the response body: a 2xx here *is* the token, so quoting what could
  -- not be parsed would put a live credential in the daemon log.
  | .error e => throw (.userError
      s!"failed to parse token response: {e} (body withheld — it may contain the token)")
  | .ok j =>
    let .ok token := j.getObjValAs? String "token"
      | throw (.userError "token response missing 'token' field")
    return token

/-! ## Write-access probing and forking

Tasks dispatched at a *target* repository (a merge, a fork-based workflow) name one their pull requests must land in. The agent
does its work on a `fork` it can push to; when the App can already push to the target, the fork
*is* the target. These functions decide which case applies and, when a fork is needed, create it.
They authenticate as the App, not with the PAT: the question is specifically what the *App* may
do. -/

/-- Decide repo write access from a `GET /repos/{owner}/{repo}/installation` response, as a
    three-way answer: `some true`/`some false` are definitive (the App can / cannot push), `none`
    means the response did not settle it and the caller should retry or treat it as unknown.

    The signal is the installation's own `permissions.contents`, which is what a git push under an
    installation token is checked against: `write` can push, `read` cannot, and a `permissions`
    object carrying no `contents` key at all is GitHub omitting a permission that was never
    granted — also a no. A 404 means no installation of this App reaches the repository (not
    installed on the owner, or installed with a repository selection that excludes it), a
    definitive "cannot push". Anything else (403, 5xx, an unparseable body, a 2xx with no
    `permissions` object) is inconclusive. Pure, so the mapping is tested without a network.

    Deliberately *not* taken from `GET /repos/{owner}/{repo}`'s `permissions` block, which is what
    this used to read. That block reports a *user's* role on the repository — `admin`/`push`/`pull`
    — and under an installation token GitHub returns every field of it `false`, including for
    repositories the installation holds `contents: write` on. Reading `push` out of it therefore
    made every target look unwritable, so every such task was forked away from its
    target, or skipped outright where no `default_organization` was configured.

    403 is deliberately *not* a definitive no. A repository the App cannot see answers 404, not
    403; a 403 is overwhelmingly a primary or secondary rate limit or an org blocking the App —
    transient or needing a human, and neither a reason to go create a repository. Treating it as
    "cannot push" would turn a rate limit into a real fork and a pull request opened from the wrong
    head. A suspended installation is inconclusive for the same reason: it still reports its
    permissions, but cannot exercise them until a human unsuspends it, and forking is not the
    answer to that either. -/
def installationWriteDecision (status : Nat) (body : String) : Option Bool :=
  if status == 404 then some false
  else if status < 200 || status >= 300 then none
  else match Json.parse body with
    | .error _ => none
    | .ok j =>
      match j.getObjVal? "suspended_at" with
      | .ok (.str _) => none
      | _ =>
        match j.getObjVal? "permissions" with
        | .error _ => none
        | .ok perms =>
          match perms.getObjValAs? String "contents" with
          | .ok "write" => some true
          | _           => some false

/-- Whether the GitHub App can push to `target`. `some true`/`some false` are definitive; `none`
    means the question could not be answered (an unreachable GitHub, say).

    The installation is looked up from `target` itself rather than using `installationId` from the
    config: that field names one installation, but the target may live under a different account,
    and the point here is whether the installation reaching *this repository* grants write. One
    request under the App JWT settles it — no installation token is minted, because the token's
    permissions are exactly what the installation object already reports. -/
def probeWriteAccess (appId : Nat) (privateKeyPath : String) (target : Repository) :
    IO (Option Bool) := do
  try
    let jwt ← createJWT appId privateKeyPath
    let (status, body) ← githubAppGet jwt
      s!"https://api.github.com/repos/{target.owner}/{target.name}/installation"
    return installationWriteDecision status body
  catch e =>
    IO.eprintln s!"[fork] could not determine App write access to {target}: {e}"
    return none

/-- `probeWriteAccess`, retried while the answer is inconclusive (`none`), up to `attempts` times.
    A definitive answer returns immediately; a persistently unreachable GitHub returns `none` after
    the last attempt. The pause doubles between tries, so the common case of one blip costs a
    second while a rate limit — which `installationWriteDecision` reports as inconclusive — gets a
    little longer to clear. -/
def probeWriteAccessRetrying (appId : Nat) (privateKeyPath : String) (target : Repository)
    (attempts : Nat := 3) : IO (Option Bool) := do
  let mut result : Option Bool := none
  let mut pause : UInt32 := 1000
  for i in [0:attempts] do
    result ← probeWriteAccess appId privateKeyPath target
    if result.isSome then return result
    if i + 1 < attempts then
      IO.sleep pause
      pause := pause * 2
  return result

/-- The GitHub App's installation on `org`, as `(jwt, installationId)`.

    The token an ordinary task carries is the *repository's* installation token, which is scoped
    to repositories that already exist. Creating one in an organisation is an org-level act, so it
    needs the org's own installation. An App that is not installed there cannot create anything,
    and saying so is more use than the 404 GitHub would answer with.

    The JWT comes back alongside the id because minting a second token — a narrower one, once the
    repository exists — should not cost four more subprocesses to sign a fresh one. -/
def orgInstallation (appId : Nat) (privateKeyPath : String) (org : String)
    (what : String) : IO (String × Nat) := do
  let jwt ← createJWT appId privateKeyPath
  let some instId ← getInstallationId? jwt org
    | throw (.userError s!"{what}: the GitHub App is not installed on '{org}', so it cannot \
        create repositories there")
  return (jwt, instId)

/-- Mint an installation token for the GitHub App on `org`, at the installation's full scope. -/
def orgInstallationToken (appId : Nat) (privateKeyPath : String) (org : String)
    (what : String) : IO String := do
  let (jwt, instId) ← orgInstallation appId privateKeyPath org what
  createInstallationToken jwt instId

/-- Whether a refusal is GitHub's rate limit rather than an answer about the repository: a `429`,
    or a `403` that says so — `x-ratelimit-remaining: 0`, a `retry-after`, or a message about a
    rate limit (the secondary limits answer with only that). -/
def rateLimited (status : Nat) (headers : Array (String × String)) (body : String) : Bool :=
  status == 429 || (status == 403 &&
    (Utils.Http.header? headers "x-ratelimit-remaining" == some "0"
      || (Utils.Http.header? headers "retry-after").isSome
      || ((body.toLower.splitOn "rate limit").length > 1)))

/-- The name GitHub gives a repository now, read out of a `GET /repos/{owner}/{name}` response
    whose redirects were followed: its `full_name` for a 2xx carrying one, `notVisible` for a
    `404` or a `403` — the token cannot see it — and `unknown` for anything else, a rate limit
    included (`rateLimited`): that says nothing about the repository, and asking later may. A
    renamed or transferred repository answers its old name with a redirect to its new one, so the
    name asked for and the name answered may differ in more than case. -/
def canonicalRepoDecision (status : Nat) (body : String)
    (headers : Array (String × String) := #[]) : CanonicalName :=
  if rateLimited status headers body then .unknown
  else if status == 404 || status == 403 then .notVisible status
  else if status < 200 || status >= 300 then .unknown
  else match Json.parse body with
    | .error _ => .unknown
    | .ok j =>
      match (j.getObjValAs? String "full_name").toOption.bind (Repository.parse · |>.toOption) with
      | some r => .named r
      | none => .unknown

/-- What GitHub calls `target` now (`canonicalRepoDecision`), asked with `token` — the PAT
    configured for it, which can read the private repositories a task may name, or an
    installation token — or without credentials when it is empty. `unknown` when GitHub could not
    be asked. -/
def canonicalRepository (token : String) (target : Repository) : IO CanonicalName := do
  let args := #["-L", "--max-redirs", "3", "-X", "GET",
    "-H", "Accept: application/vnd.github+json",
    s!"https://api.github.com/repos/{target.owner}/{target.name}"]
  try
    let (status, headers, body) ←
      Utils.Http.curlFull args (bearer := if token.isEmpty then none else some token)
    return canonicalRepoDecision status body headers
  catch e =>
    IO.eprintln s!"[spawn] could not read what GitHub calls {target}: {e}"
    return .unknown

/-- The combined answer of the two lookups `canonicalRepositoryFor` makes: `pat` with the PAT,
    and `installation` with the App's installation on the owner, asked only when the first is
    `notVisible` (`none` when it was not asked, or the App is not installed there). A name the
    installation sees is the answer; one it cannot see either stays `notVisible` with the PAT's
    status; a failed second lookup is `unknown`, since it might have shown a rename. -/
def canonicalAfterInstallation (pat : CanonicalName) (installation : Option CanonicalName) :
    CanonicalName :=
  match pat, installation with
  | .notVisible status, some (.notVisible _) => .notVisible status
  | .notVisible _, some other => other
  | other, _ => other

/-- What GitHub calls `target` now, asked first with `pat` and then — when the PAT cannot see it
    — with a token of the App's installation on `target`'s owner, the token a task on it is
    cloned with (`canonicalAfterInstallation`). A repository private to an owner the App is
    installed on is then named as GitHub names it, renames included, rather than taken as given.

    What remains: a repository neither token can see — reached only through kleis grants, or
    private to an owner the App is not installed on — is checked by the name as given
    (`ResolvedSpawn.withCanonicalRepo`). If that is an old name GitHub redirects, the redirect is
    not seen, and a policy written against the new name does not catch it. -/
def canonicalRepositoryFor (pat : String) (appId : Nat) (privateKeyPath : String)
    (target : Repository) : IO CanonicalName := do
  let first ← canonicalRepository pat target
  let .notVisible _ := first | return first
  let second ← try
      let jwt ← createJWT appId privateKeyPath
      match ← getInstallationId? jwt target.owner with
      | none => pure none
      | some id =>
        -- Metadata read is all the lookup needs. Not narrowed to `target` as well: the token
        -- endpoint takes a repository by its current name and refuses any other, so an old name
        -- of a renamed repository — the case the lookup is there to follow — or one outside the
        -- installation would fail the minting instead of being answered.
        let token ← createInstallationToken jwt id (permissions := [("metadata", "read")])
        some <$> canonicalRepository token target
    catch e =>
      IO.eprintln s!"[spawn] could not ask the App's installation on {target.owner} about \
{target}: {e}"
      pure (some .unknown)
  return canonicalAfterInstallation first second

/-- The fork `org` already holds for `target`, read out of a `GET /repos/{org}/{name}` response,
    or `none` when that response does not identify one.

    Separate from `forkRepo` and pure, so the rule that decides whether a repository sitting at the
    fork's path *is* the fork can be exercised without a network — the same split
    `installationWriteDecision` is under.

    Two things have to hold, and neither is enough alone. The `parent` must be `target`: a
    repository named `org/{target.name}` that is not a fork of `target` is somebody else's
    repository that happens to share a name, and dispatching an agent at it would push a branch and
    open a pull request somewhere nobody asked for. And the repository named by `full_name` must be
    the one that was asked for — `org/{target.name}` — because a 2xx here describes the path the
    caller requested, so a body naming anything else is GitHub answering about a different
    repository and is not something to act on. (A repository that has since been renamed answers
    `301`, which is not 2xx and so is already no answer; requiring the name closes the same hole
    without depending on that, or on `curlWithStatus` never gaining `-L`.) Names are compared
    case-insensitively because GitHub's are, and the target here comes from configuration that a
    person typed; the repository returned is the one GitHub named, so its canonical
    spelling is what a task is dispatched at.

    `none` sends the caller to the fork endpoint, which decides the question properly.

    Only the `parent` is consulted, not `source`: `source` is the root of a chain of forks, so a
    fork of a fork of `target` would match it while being a repository whose pull requests do not
    land where the task means them to. -/
def existingForkDecision (status : Nat) (body : String) (org : String) (target : Repository) :
    Option Repository :=
  if status < 200 || status >= 300 then none
  else match Json.parse body with
    | .error _ => none
    | .ok j => do
      let parent ← (j.getObjVal? "parent").toOption
      let parentName ← (parent.getObjValAs? String "full_name").toOption
      let fullName ← (j.getObjValAs? String "full_name").toOption
      let fork ← (Repository.parse fullName).toOption
      if parentName.toLower == target.toString.toLower
          && fullName.toLower == s!"{org}/{target.name}".toLower then
        some fork
      else
        none

/-- Fork `target` into organisation `org`, returning the fork GitHub says it created.

    Authenticates as `org`'s own installation — the one with permission to create repositories
    there — so the App must be installed on `org`. Forking is asynchronous, so this polls until the
    fork is queryable before returning, so a task cloning it next does not race the copy.

    **A fork that is already there is reused, without asking GitHub to create one.** The fork
    endpoint hangs off the *source* repository, so an installation token may only call it when the
    App is installed on the source account too — GitHub answers `403 Resource not accessible by
    integration` otherwise, and a public source does not change that, since an installation token is
    scoped to its installation's repositories rather than being a user who may fork anything it can
    read. Requiring that installation defeats the point of forking: the reason to fork is to keep
    the App off the repository the pull requests land in. So the steady state — a fork that exists
    in `org` — is settled with a `GET` on `org`'s own side, and only creating one that does not
    exist yet still needs the source-side installation — or `pat`, a user who may read
    `target` and create repositories in `org`: after the App's 403 (or 404, for a private
    `target` it cannot see) the same request is sent with it, the token on curl's stdin rather
    than its command line. Creating one stays idempotent either way:
    the fork endpoint answers 200 with the existing fork rather than failing, which is what makes
    two dispatches racing each other harmless.

    What a reused fork is proven to be is *readable*: a 2xx needs only `metadata`, while pushing
    needs `contents: write`. An `org` installation without it now fails when the agent pushes
    rather than when the task is dispatched. That is a misconfiguration of the installation the
    README already states the requirement for, not a supported arrangement — but it is the one
    thing this path finds out later than the fork endpoint did.

    The fork's name is *read back* from the response rather than assumed to be `org/{target.name}`.
    It normally is, and the request asks for it explicitly, but the returned repository is what a
    task will be dispatched at: were GitHub ever to answer with a different name, guessing would
    point the poll — and then the agent — at whatever unrelated repository happens to sit at the
    guessed path. A response that does not identify the fork is an error, which `resolveFork` turns
    into a skip; that is the safe direction to fail in. -/
def forkRepo (appId : Nat) (privateKeyPath : String) (target : Repository) (org : String)
    (pat : String := "") : IO Repository := do
  let token ← orgInstallationToken appId privateKeyPath org
    s!"cannot fork {target} into '{org}'"
  -- The fork's own side first: this is the request that works with the App installed on `org`
  -- alone, and in the steady state it is the only one needed. A repository that is not a fork of
  -- `target` — or no repository at all — falls through to the POST below, which is where the
  -- source-side installation is required and where its absence is reported.
  let (lookupStatus, lookupBody) ← curlWithStatus #[
    "-X", "GET",
    "-H", s!"Authorization: Bearer {token}",
    "-H", "Accept: application/vnd.github+json",
    s!"https://api.github.com/repos/{org}/{target.name}" ]
  if let some fork := existingForkDecision lookupStatus lookupBody org target then
    IO.eprintln s!"[fork] reusing {fork}, already a fork of {target}"
    return fork
  let reqBody := Json.mkObj
    [("organization", Json.str org), ("name", Json.str target.name)] |>.compress
  let forkArgs := #[
    "-X", "POST",
    "-H", "Accept: application/vnd.github+json",
    "-d", reqBody,
    s!"https://api.github.com/repos/{target.owner}/{target.name}/forks" ]
  let (status, respBody) ← curlWithStatus (#["-H", s!"Authorization: Bearer {token}"] ++ forkArgs)
  -- Without the App on `target`'s owner GitHub answers 403 "Resource not accessible by
  -- integration" (404 for a private `target` the installation cannot see). A PAT is a user, who
  -- may fork whatever it can read into an organisation it may create repositories in: the fork
  -- then exists in `org`, where the App is installed, and every later dispatch reuses it through
  -- the lookup above. The PAT goes in a curl config on stdin, not on the command line, where any
  -- process could read it; it outlives an installation token by far.
  let (status, respBody) ←
    if (status == 403 || status == 404) && !pat.isEmpty then do
      IO.eprintln s!"[fork] the GitHub App may not fork {target} (HTTP {status}); forking with \
        the personal access token configured for it"
      curlWithStatus (#["-K", "-"] ++ forkArgs) (input := some (Utils.Http.bearerConfig pat))
    else pure (status, respBody)
  -- 202 Accepted is the normal answer (the fork is created asynchronously); 200 comes back when
  -- the fork already exists. Both are fine; anything else is a failure worth quoting.
  if status < 200 || status >= 300 then
    throw (.userError s!"forking {target} into '{org}' failed: GitHub answered HTTP {status}\n  \
      {githubErrorDetail respBody}")
  let .ok respJson := Json.parse respBody
    | throw (.userError s!"forking {target} into '{org}': GitHub answered HTTP {status} with a \
        body that is not JSON, so the fork cannot be identified")
  let .ok fullName := respJson.getObjValAs? String "full_name"
    | throw (.userError s!"forking {target} into '{org}': the response carries no 'full_name', so \
        the fork cannot be identified\n  {githubErrorDetail respBody}")
  let .ok fork := Repository.parse fullName
    | throw (.userError s!"forking {target} into '{org}': GitHub named the fork {repr fullName}, \
        which is not an 'owner/repo'")
  for _ in [0:10] do
    let (s, _) ← curlWithStatus #[
      "-X", "GET",
      "-H", s!"Authorization: Bearer {token}",
      "-H", "Accept: application/vnd.github+json",
      s!"https://api.github.com/repos/{fork.owner}/{fork.name}" ]
    if s >= 200 && s < 300 then return fork
    IO.sleep 1000
  -- The POST succeeded, so the fork will appear; return it rather than failing on a slow copy.
  return fork

/-- Why GitHub will not accept `name` as a repository name, or `none` when it will.

    GitHub itself normalises a name it half-accepts — spaces become hyphens, and the repository
    that comes back is then not the one that was asked for — so a name that is not already in the
    accepted alphabet is refused here rather than silently renamed there. The alphabet is ASCII
    letters, digits, `-`, `_` and `.`; the length limit and the two reserved names (`.` and `..`,
    which are path segments, not repositories) are GitHub's own.

    Pure, and public, because it is the half of `create_repository` worth testing without a
    network. -/
def repoNameError? (name : String) : Option String :=
  if name.isEmpty then
    some "'name' must not be empty"
  else if name.length > 100 then
    some "'name' must be at most 100 characters"
  else if name == "." || name == ".." then
    some s!"{repr name} is not a repository name"
  else if name.any (fun c => !(c.isAlphanum || c == '-' || c == '_' || c == '.')) then
    some s!"{repr name} is not a valid repository name: GitHub accepts only letters, digits, \
      '-', '_' and '.'"
  else
    none

/-- Create repository `name` in organisation `org`, returning it together with a token that can
    push to it — or, when the repository was made but the token could not be minted, the reason.

    The push token is the reason this mints two. Creating a repository is an org-level act, so the
    request needs the organisation installation's full scope; what comes back is scoped to the one
    new repository, because it is handed to the agent and a token good for the whole fork
    organisation would reach every other task's fork sitting in it. It is also the only token the
    caller is sure to have: a task's own installation token is minted for whichever installation
    the task was launched under — `github_app.installation_id` when the config pins one, the fork
    owner's otherwise — and that reaches this repository only when it happens to cover `org`.

    Unlike forking, this is **not** idempotent: a name the organisation already uses is a 422,
    reported as GitHub explained it rather than resolved to the existing repository. Which
    repository an agent's next push goes to is not a question to answer by guessing.

    The name is read back out of the response for the same reason `forkRepo` reads its fork back:
    the created repository is what a caller will push to, and GitHub — which normalises names — is
    the authority on what it just made. A response that does not identify the repository is an
    error. -/
def createRepoInOrg (appId : Nat) (privateKeyPath : String) (org name : String)
    (description : String) (isPrivate autoInit : Bool) :
    IO (Repository × Except String String) := do
  let (jwt, instId) ← orgInstallation appId privateKeyPath org
    s!"cannot create '{name}' in '{org}'"
  let token ← createInstallationToken jwt instId
  let reqBody := Json.mkObj
    [ ("name", Json.str name)
    , ("description", Json.str description)
    , ("private", Json.bool isPrivate)
    , ("auto_init", Json.bool autoInit) ] |>.compress
  let (status, respBody) ← curlWithStatus #[
    "-X", "POST",
    "-H", s!"Authorization: Bearer {token}",
    "-H", "Accept: application/vnd.github+json",
    "-d", reqBody,
    s!"https://api.github.com/orgs/{org}/repos" ]
  if status < 200 || status >= 300 then
    -- A 422 is a validation failure, and which one is in the message above rather than here:
    -- `already exists` calls for another name, but a name the organisation's policy forbids does
    -- not, and an agent told the wrong one of those renames and retries forever. 403 is the App
    -- holding no `administration: write`, which GitHub does not explain at all.
    let hint :=
      if status == 422 then
        s!"\n  A 422 is GitHub refusing the request as it stands — read the reason above. If \
'{org}' already has a repository by that name, pick another or work on the one that is there."
      else if status == 403 then
        s!"\n  A 403 here means the GitHub App's installation on '{org}' lacks the \
'Administration: read and write' repository permission, which creating a repository needs."
      else ""
    throw (.userError s!"creating '{org}/{name}' failed: GitHub answered HTTP {status}\n  \
      {githubErrorDetail respBody}{hint}")
  -- Each of these follows a 2xx, so the repository was made and only its name is in doubt. Every
  -- message says so: a caller told a flat "creating failed" retries under the same name, meets the
  -- 422, and reads its own repository as somebody else's.
  let created := s!"the repository was created — check '{org}' for '{name}' before retrying"
  let .ok respJson := Json.parse respBody
    | throw (.userError s!"creating '{org}/{name}': GitHub answered HTTP {status} with a body \
        that is not JSON, so the repository cannot be identified, but {created}")
  let .ok fullName := respJson.getObjValAs? String "full_name"
    | throw (.userError s!"creating '{org}/{name}': the response carries no 'full_name', so the \
        repository cannot be identified, but {created}\n  {githubErrorDetail respBody}")
  let .ok repo := Repository.parse fullName
    | throw (.userError s!"creating '{org}/{name}': GitHub named the repository {repr fullName}, \
        which is not an 'owner/repo'; {created}")
  -- Scoped to the repository GitHub says it made, not to the one that was asked for: those are
  -- the same name in every case anyone has seen, and where they are not, the token has to match
  -- the repository the caller is being handed.
  --
  -- Caught rather than thrown, because by this line the repository exists. A caller told only
  -- "creating failed" retries under the same name, meets the 422, and reads it as somebody else's
  -- repository — leaving an orphan in the organisation on every attempt and never learning that
  -- the first one was its own. The repository comes back either way; the token is the part that
  -- may be missing.
  try
    return (repo, .ok (← createInstallationToken jwt instId [repo.name]))
  catch e =>
    return (repo, .error (toString e))

/-- Configure `gh` CLI to use the given token, by writing it to `~/.config/gh/hosts.yml`.

    **Process-global, and shared with every other process run by this user.** Only safe in a
    one-shot CLI command that runs a single task. The queue daemon must not call it: it runs
    tasks concurrently, each with its own installation token, and whichever task authenticated
    last would supply the credentials for all of them. Pass the token explicitly instead —
    `Repo`'s helpers take one, `GitHub`'s take a `pat`/`token` argument, and `Sandbox` injects
    `GH_TOKEN` into the agent's environment.

    Rejects an empty token rather than passing it on: `gh auth login --with-token` given no token
    does not fail, it falls back to an interactive device-code prompt and blocks forever — which
    in the daemon is an unattended hang with nothing in the log to explain it.

    The token goes over stdin rather than being interpolated into `sh -c "echo ... | gh ..."`, so
    there is no shell to quote it for, and a failure is reported as `gh failed` rather than the
    considerably less helpful `sh failed`. -/
def setupGhAuth (token : String) : IO Unit := do
  if token.isEmpty then
    throw (.userError
      "refusing to run `gh auth login` with an empty token (it would block on an interactive \
       prompt). Check github_app.app_id and github_app.private_key_path in config.json.")
  runCmd' "gh" #["auth", "login", "--with-token"] (input := token)

/-- Ensure the given labels exist on a repository.
    Labels that are missing are created with a default colour; existing ones are not modified. -/
def ensureLabels (token : String) (repo : Repository) (labels : List String) : IO Unit := do
  let env := if token.isEmpty then #[] else #[("GH_TOKEN", some token)]
  for label in labels do
    try
      let _ ← runCmd "gh" #["label", "create", label, "--repo", repo.toString, "--color", "0075ca"]
        (env := env)
    catch _ => pure ()

/-- Create a pull request on the upstream repo using a PAT. -/
def createPullRequest (pat : String) (upstream : Repository)
    (head base title body : String) (labels : List String := []) : IO String := do
  unless labels.isEmpty do
    ensureLabels pat upstream labels
  let labelArgs : Array String := (labels.flatMap fun l => ["--label", l]).toArray
  runCmd "gh" (#[
    "pr", "create",
    "--repo", upstream.toString,
    "--head", head,
    "--base", base,
    "--title", title,
    "--body", body
  ] ++ labelArgs) (env := #[("GH_TOKEN", some pat)])

/-- Create a pull request entirely within a single repository (no cross-repo
    `owner:branch` head prefix), authenticated by `token` — typically a fresh
    GitHub App installation token. Used when the agent wants to open a PR on
    its fork rather than the upstream. -/
def createPullRequestOnRepo (token : String) (repo : Repository)
    (head base title body : String) (labels : List String := []) : IO String := do
  unless labels.isEmpty do
    ensureLabels token repo labels
  let labelArgs : Array String := (labels.flatMap fun l => ["--label", l]).toArray
  runCmd "gh" (#[
    "pr", "create",
    "--repo", repo.toString,
    "--head", head,
    "--base", base,
    "--title", title,
    "--body", body
  ] ++ labelArgs) (env := #[("GH_TOKEN", some token)])

/-- How a pull request should be merged: the three methods GitHub offers. -/
inductive MergeMethod where
  | merge
  | squash
  | rebase
deriving Repr, Inhabited, DecidableEq

/-- Parse a merge method as a tool call spells it. -/
def MergeMethod.ofString? : String → Option MergeMethod
  | "merge"  => some .merge
  | "squash" => some .squash
  | "rebase" => some .rebase
  | _        => none

/-- The `gh pr merge` flag selecting this method. -/
def MergeMethod.flag : MergeMethod → String
  | .merge  => "--merge"
  | .squash => "--squash"
  | .rebase => "--rebase"

/-- Why a pull request cannot be merged as it stands, or `none` when nothing about its state
    says it can't. The three arguments are `gh pr view`'s `state`, `mergeable` and
    `mergeStateStatus`; a field that could not be read is passed as `""` and settles nothing.

    This exists for the error text. `gh pr merge` reports every refusal as one sentence about the
    pull request not being mergeable, which leaves whoever asked for the merge unable to say
    whether to rebase, wait for a check, or stop trying — and an agent calling `merge_pr` has to
    report exactly that back. Pure, so the mapping is tested without a network.

    `UNSTABLE` — a failing check the base branch does not require — is deliberately not a blocker:
    GitHub merges those itself, and refusing here would be stricter than the repository's own
    rules. Neither is an `UNKNOWN` mergeability, which is GitHub still computing the answer; the
    merge below settles it either way. -/
def mergeBlockedReason (state mergeable mergeStateStatus : String) : Option String :=
  if state == "MERGED" then
    some "it is already merged"
  else if state == "CLOSED" then
    some "it is closed without having been merged; reopen it first"
  else if mergeable == "CONFLICTING" || mergeStateStatus == "DIRTY" then
    some "it conflicts with its base branch; rebase it or merge the base into it, push, and try \
      again"
  else match mergeStateStatus with
    | "DRAFT"   => some "it is a draft; mark it ready for review first"
    | "BLOCKED" => some "the base branch's protection rules block it — a required review is \
      missing, or a required check is failing or has not run yet"
    | "BEHIND"  => some "it is behind its base branch, which this repository requires it to be up \
      to date with; update the branch and push before merging"
    | _         => none

/-- The `state`, `mergeable` and `mergeStateStatus` of a pull request on `repo`, as the JSON
    object `gh pr view` prints. Read before a merge so a refusal can say what is wrong; see
    `mergeBlockedReason` and the generic `GitHub.mergePullRequest` in `Orchestra.Effects.GitHubPat`. -/
def pullRequestMergeState (pat : String) (repo : Repository) (number : Nat) : IO String := do
  let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
  runCmd "gh" #[
    "pr", "view", toString number,
    "--repo", repo.toString,
    "--json", "state,mergeable,mergeStateStatus"
  ] (env := env)

/-- Ask GitHub to merge a pull request on `repo` using a PAT, returning `gh`'s own confirmation.
    GitHub remains the authority on whether it may. -/
def requestMerge (pat : String) (repo : Repository) (number : Nat)
    (method : MergeMethod) (deleteBranch : Bool) : IO String := do
  let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
  let deleteArgs : Array String := if deleteBranch then #["--delete-branch"] else #[]
  runCmd "gh" (#[
    "pr", "merge", toString number,
    "--repo", repo.toString,
    method.flag
  ] ++ deleteArgs) (env := env)

/--
Fetch review threads for a pull request via the GitHub GraphQL API.
Returns the raw parsed JSON response.
If `pat` is non-empty it is used as the GH_TOKEN; otherwise the token already
configured by `setupGhAuth` is used.
-/
def getPrReviewThreads (upstream : Repository) (prNumber : Nat) (pat : String) : IO Json := do
  let query :=
    "query($owner:String!,$repo:String!,$number:Int!){" ++
    "repository(owner:$owner,name:$repo){" ++
    "pullRequest(number:$number){" ++
    "reviewThreads(first:100){nodes{isResolved isOutdated " ++
    "comments(first:100){nodes{" ++
    "body path line author{login}}}}}}}}"
  let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
  let result ← runCmd "gh" #[
    "api", "graphql",
    "-f", s!"query={query}",
    "-f", s!"owner={upstream.owner}",
    "-f", s!"repo={upstream.name}",
    "-F", s!"number={prNumber}"
  ] (env := env)
  match Json.parse result with
  | .error e => throw (.userError s!"failed to parse GraphQL response: {e}")
  | .ok j => return j

/-- Add labels to a GitHub issue or pull request. -/
def addIssueLabels (pat : String) (repo : Repository) (issueNumber : Nat) (labels : List String) : IO Unit := do
  unless labels.isEmpty do
    let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
    let payload := Json.mkObj [("labels", Json.arr (labels.map Json.str |>.toArray))]
    let _ ← runCmd "gh" #[
      "api", "--method", "POST",
      s!"/repos/{repo.owner}/{repo.name}/issues/{issueNumber}/labels",
      "--input", "-"
    ] (input := payload.compress) (env := env)

/-- Percent-encode a string for use as a single URL path segment.

    `gh api` passes the path it is given through verbatim, and a label name may contain
    characters a path may not — "good first issue" is the usual one. Unreserved characters are
    left alone and every other byte, including the ones a multi-byte character is made of,
    becomes `%XX`.

    Not private: it is the whole of what keeps `good first issue` removable, which is worth a
    test of its own. -/
def percentEncode (s : String) : String :=
  String.join <| s.toUTF8.toList.map fun b =>
    let c := Char.ofNat b.toNat
    if c.isAlphanum || c == '-' || c == '_' || c == '.' || c == '~' then
      c.toString
    else
      let digits := Nat.toDigits 16 b.toNat
      let padded := if digits.length == 1 then '0' :: digits else digits
      "%" ++ String.ofList (padded.map Char.toUpper)

/-- Remove a label from a GitHub issue or pull request. -/
def removeIssueLabel (pat : String) (repo : Repository) (issueNumber : Nat) (label : String) : IO Unit := do
  let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
  let _ ← runCmd "gh" #[
    "api", "--method", "DELETE",
    s!"/repos/{repo.owner}/{repo.name}/issues/{issueNumber}/labels/{percentEncode label}"
  ] (env := env)

/-- The names of the labels a repository defines. The limit is far above what a project's label
    vocabulary runs to; a repository past it would have names beyond it treated as unknown. -/
def listRepoLabels (pat : String) (repo : Repository) : IO (List String) := do
  let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
  let out ← runCmd "gh" #[
    "label", "list", "--repo", repo.toString, "--limit", "500", "--json", "name", "-q", ".[].name"
  ] (env := env)
  return out.splitOn "\n" |>.map (·.trimAscii.toString) |>.filter (!·.isEmpty)

/-- The names of the labels currently on an issue or pull request.

    The issues endpoint serves pull requests too, so a pull request number works here — unlike
    `gh issue view`, which refuses one. Paginated: the endpoint serves 30 labels a page, and a
    label past the first page would be one the caller believes the issue does not carry. -/
def listIssueLabels (pat : String) (repo : Repository) (issueNumber : Nat) : IO (List String) := do
  let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
  let out ← runCmd "gh" #[
    "api", "--paginate",
    s!"/repos/{repo.owner}/{repo.name}/issues/{issueNumber}/labels", "-q", ".[].name"
  ] (env := env)
  return out.splitOn "\n" |>.map (·.trimAscii.toString) |>.filter (!·.isEmpty)

/-! Relabelling is decided before it is performed, and by rules kept apart from the GitHub calls — so
`LabelChange` and `planLabelChange` live in `Orchestra.Utils.Labels`, re-exported here where every
existing caller (and `setIssueLabels` in `Orchestra.Effects.GitHubPat`) still finds them. -/

export Orchestra.Utils.Labels (LabelChange planLabelChange)

/-- The marker the `comment` tool appends to everything an agent posts through it: an HTML comment,
    so it does not show on GitHub. Agents post as the PAT's owner, who may be in a listener's
    `authorized_users`; a listener skips what carries this (`isAgentComment`), so that a comment
    posted through the tool never triggers another task. Text an agent posts some other way carries
    no marker; `Listener.isAuthorizedAuthor` keeps that out unless the PAT's account is listed by
    name. -/
def agentCommentMarker : String := "<!-- orchestra:agent-comment -->"

/-- `body` with `agentCommentMarker` appended, unless it already carries it. -/
def markAgentComment (body : String) : String :=
  if (body.splitOn agentCommentMarker).length > 1 then body
  else body ++ "\n\n" ++ agentCommentMarker

/-- Whether `body` was posted by an agent through the `comment` tool (`markAgentComment`). -/
def isAgentComment (body : String) : Bool :=
  (body.splitOn agentCommentMarker).length > 1

/-- Post a comment on an issue or pull request. -/
def createIssueComment (pat : String) (upstream : Repository) (issueNumber : Nat) (body : String) : IO String := do
  let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
  let payload := Json.mkObj [("body", body)]
  runCmd "gh" #[
    "api", "--method", "POST",
    s!"/repos/{upstream.owner}/{upstream.name}/issues/{issueNumber}/comments",
    "--input", "-"
  ] (input := payload.compress) (env := env)

/-- Reply to an inline PR review comment. -/
def replyToPrReviewComment (pat : String) (upstream : Repository) (prNumber : Nat) (commentId : Nat) (body : String) : IO String := do
  let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
  let payload := Json.mkObj [("body", body)]
  runCmd "gh" #[
    "api", "--method", "POST",
    s!"/repos/{upstream.owner}/{upstream.name}/pulls/{prNumber}/comments/{commentId}/replies",
    "--input", "-"
  ] (input := payload.compress) (env := env)

/-- Get the latest commit SHA of a pull request. -/
private def getPrLatestCommit (pat : String) (upstream : Repository) (prNumber : Nat) : IO String := do
  let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
  runCmd "gh" #[
    "api",
    s!"/repos/{upstream.owner}/{upstream.name}/pulls/{prNumber}",
    "--jq", ".head.sha"
  ] (env := env)

/-- Create a new inline PR review comment on a specific file and line. -/
def createPrReviewComment (pat : String) (upstream : Repository) (prNumber : Nat)
    (body path : String) (line : Nat) (side : String) : IO String := do
  let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
  let commitId ← getPrLatestCommit pat upstream prNumber
  let payload := Json.mkObj [
    ("body", body),
    ("path", path),
    ("side", side),
    ("commit_id", commitId),
    ("line", Json.num ⟨(line : Int), 0⟩)
  ]
  runCmd "gh" #[
    "api", "--method", "POST",
    s!"/repos/{upstream.owner}/{upstream.name}/pulls/{prNumber}/comments",
    "--input", "-"
  ] (input := payload.compress) (env := env)

/-- Post a review (with optional inline comments) on a pull request. -/
def createPrReview (pat : String) (upstream : Repository) (prNumber : Nat)
    (body : String) (comments : Array InlineComment := #[]) : IO String := do
  let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
  let commitId ← if comments.isEmpty then pure ""
                 else getPrLatestCommit pat upstream prNumber
  let commentsJson := comments.map fun c =>
    Json.mkObj [
      ("path", c.path),
      ("line", Json.num ⟨(c.line : Int), 0⟩),
      ("body", c.body),
      ("side", c.side)
    ]
  let baseFields : List (String × Json) :=
    [("body", body), ("event", "COMMENT"), ("comments", Json.arr commentsJson)]
  let payload := Json.mkObj (
    baseFields ++ if commitId.isEmpty then [] else [("commit_id", Json.str commitId)])
  runCmd "gh" #[
    "api", "--method", "POST",
    s!"/repos/{upstream.owner}/{upstream.name}/pulls/{prNumber}/reviews",
    "--input", "-"
  ] (input := payload.compress) (env := env)

/-- Format a raw `getPrReviewThreads` GraphQL response as human-readable text.
    Applies `unresolvedOnly` and `excludeOutdated` filters. -/
def formatPrReviewThreads (response : Json) (unresolvedOnly excludeOutdated : Bool) : String :=
  Id.run do
    let threads :=
      response.getObjVal? "data"             |>.toOption
      |>.bind (·.getObjVal? "repository"    |>.toOption)
      |>.bind (·.getObjVal? "pullRequest"   |>.toOption)
      |>.bind (·.getObjVal? "reviewThreads" |>.toOption)
      |>.bind (·.getObjVal? "nodes"         |>.toOption)
      |>.bind (·.getArr?                    |>.toOption)
      |>.getD #[]
    let mut lines : Array String := #[]
    let mut shown := 0
    let mut filtered := 0
    for thread in threads do
      let isResolved := thread.getObjValAs? Bool "isResolved" |>.toOption |>.getD false
      let isOutdated := thread.getObjValAs? Bool "isOutdated" |>.toOption |>.getD false
      if unresolvedOnly && isResolved then filtered := filtered + 1; continue
      if excludeOutdated && isOutdated then filtered := filtered + 1; continue
      shown := shown + 1
      let mut tags : Array String := #[]
      if !isResolved then tags := tags.push "unresolved"
      if isResolved  then tags := tags.push "resolved"
      if isOutdated  then tags := tags.push "outdated"
      let tagStr :=
        if tags.isEmpty then ""
        else s!" ({String.join (tags.toList.intersperse ", ")})"
      lines := lines.push s!"--- Thread {shown}{tagStr}"
      let comments :=
        thread.getObjVal? "comments" |>.toOption
        |>.bind (·.getObjVal? "nodes" |>.toOption)
        |>.bind (·.getArr?            |>.toOption)
        |>.getD #[]
      for comment in comments do
        let path   := comment.getObjValAs? String "path" |>.toOption |>.getD ""
        let body   := comment.getObjValAs? String "body" |>.toOption |>.getD ""
        let author := comment.getObjVal? "author" |>.toOption
          |>.bind (·.getObjValAs? String "login" |>.toOption)
          |>.getD "unknown"
        let lineStr := match comment.getObjValAs? Nat "line" |>.toOption with
          | some l => s!":{l}"
          | none   => ""
        lines := lines.push s!"  @{author} — {path}{lineStr}"
        for bodyLine in body.splitOn "\n" do
          lines := lines.push s!"    {bodyLine}"
      lines := lines.push ""
    let summary :=
      if filtered == 0 then s!"({shown} thread(s))"
      else s!"({shown} thread(s) shown, {filtered} filtered)"
    lines := lines.push summary
    return String.join (lines.toList.intersperse "\n")

/-- Return the pull-request number that a review comment belongs to. -/
def getPrReviewCommentPrNumber (pat : String) (upstream : Repository) (commentId : Nat) : IO Nat := do
  let env := if pat.isEmpty then #[] else #[("GH_TOKEN", some pat)]
  let url ← runCmd "gh" #[
    "api",
    s!"/repos/{upstream.owner}/{upstream.name}/pulls/comments/{commentId}",
    "--jq", ".pull_request_url"
  ] (env := env)
  let trimmed : String := url.trimAscii.toString
  match trimmed.splitOn "/" |>.getLast? with
  | some s => match s.toNat? with
    | some n => return n
    | none => throw (.userError s!"unexpected pull_request_url: {trimmed}")
  | none => throw (.userError s!"unexpected pull_request_url: {trimmed}")

end Orchestra.GitHub
