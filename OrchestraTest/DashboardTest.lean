import OrchestraTest.TestM
import Orchestra

open Orchestra
open Orchestra.Dashboard
open Orchestra.Secret (constantTimeEq)

namespace OrchestraTest.Dashboard

/-!
# Dashboard request handling

Everything covered here is a pure decision the server makes about a string that arrived over
a socket: where a path is allowed to land, whether a credential matches, and which endpoint a
URL names. They are the parts that must not quietly regress, and the only parts that can be
tested without a running server.
-/

/-! ## Static file serving -/

private def root : System.FilePath := "/srv/site"

@[test]
def staticCandidate_resolvesTheBuiltLayout : Test := do
  TestM.assertEqual (staticCandidate root "/") (some root)
    (msg := "the root path is the directory itself (the caller then looks for index.html)")
  TestM.assertEqual (staticCandidate root "/assets/index-abc123.js")
    (some (root / "assets" / "index-abc123.js"))
  TestM.assertEqual (staticCandidate root "/index.html") (some (root / "index.html"))

@[test]
def staticCandidate_rejectsTraversal : Test := do
  -- Rejected, not normalised: `..` never gets the chance to cancel a segment, so no
  -- arrangement of them lands outside the site directory.
  TestM.assertEqual (staticCandidate root "/../etc/passwd") none (msg := "leading ..")
  TestM.assertEqual (staticCandidate root "/assets/../../etc/passwd") none
    (msg := ".. after a legitimate segment")
  TestM.assertEqual (staticCandidate root "/./index.html") none (msg := "single dot")
  TestM.assertEqual (staticCandidate root "/a\\..\\b") none
    (msg := "a backslash, in case the separator is ever read as one")

@[test]
def staticCandidate_doesNotDecodeEscapes : Test := do
  -- Percent-decoding is what would turn `%2e%2e` into a second spelling of `..`; not decoding
  -- leaves it an ordinary filename, which simply does not exist in the built site.
  TestM.assertEqual (staticCandidate root "/%2e%2e/etc/passwd")
    (some (root / "%2e%2e" / "etc" / "passwd"))
    (msg := "an undecoded escape stays a (nonexistent) name, never a traversal")

@[test]
def wantsAppShell_distinguishesRoutesFromAssets : Test := do
  -- Client-side routes have no file behind them, so reloading one must return the app shell.
  TestM.assert (wantsAppShell "/") (msg := "the root is the app shell")
  TestM.assert (wantsAppShell "/tasks") (msg := "a list route")
  TestM.assert (wantsAppShell "/tasks/abc123") (msg := "a detail route")
  TestM.assert (wantsAppShell "/concerts/42") (msg := "a numeric detail route")
  -- A missing asset must 404 rather than return HTML the browser then fails to parse.
  TestM.assert (!wantsAppShell "/assets/index-abc123.js") (msg := "a missing script")
  TestM.assert (!wantsAppShell "/assets/index-abc123.css") (msg := "a missing stylesheet")
  TestM.assert (!wantsAppShell "/favicon.ico") (msg := "a missing icon")

/-! ## Credential comparison

`constantTimeEq` moved to `Orchestra.Secret` when the CLI became an HTTP client and needed it
too; it is still the comparison every credential in this module goes through, so it is still
pinned here. -/

@[test]
def constantTimeEq_matchesOrdinaryEquality : Test := do
  TestM.assert (constantTimeEq "s3cret" "s3cret") (msg := "identical strings match")
  TestM.assert (!constantTimeEq "s3cret" "s3creT") (msg := "a differing last byte fails")
  TestM.assert (!constantTimeEq "s3cret" "S3cret") (msg := "a differing first byte fails")
  TestM.assert (!constantTimeEq "s3cret" "s3cret ") (msg := "a longer candidate fails")
  TestM.assert (!constantTimeEq "s3cret" "s3cre") (msg := "a shorter candidate fails")
  TestM.assert (!constantTimeEq "s3cret" "") (msg := "the empty string never matches")
  TestM.assert (constantTimeEq "" "") (msg := "empty matches empty")
  -- Multi-byte content is compared per byte, not per character; both must still agree.
  TestM.assert (constantTimeEq "pässwörd" "pässwörd") (msg := "identical non-ASCII matches")
  TestM.assert (!constantTimeEq "pässwörd" "pässword") (msg := "differing non-ASCII fails")

/-! ## URL decoding and path components -/

@[test]
def percentDecode_handlesEscapesAndRejectsGarbage : Test := do
  TestM.assertEqual (percentDecode "plain") (some "plain")
  TestM.assertEqual (percentDecode "with%20space") (some "with space")
  TestM.assertEqual (percentDecode "%2e%2e") (some "..")
  TestM.assertEqual (percentDecode "%2F") (some "/") (msg := "uppercase hex decodes too")
  -- Multi-byte characters arrive as a run of escapes and must reassemble.
  TestM.assertEqual (percentDecode "caf%C3%A9") (some "café")
  TestM.assertEqual (percentDecode "%zz") none (msg := "non-hex digits are a rejection")
  TestM.assertEqual (percentDecode "%2") none (msg := "a truncated escape is a rejection")
  TestM.assertEqual (percentDecode "%FF") none
    (msg := "an escape that is not valid UTF-8 is a rejection, not a mangled string")

@[test]
def safeSegment_acceptsIdsAndRejectsPaths : Test := do
  TestM.assertEqual (safeSegment "abc123") (some "abc123")
  TestM.assertEqual (safeSegment "my-listener") (some "my-listener")
  TestM.assertEqual (safeSegment "with%20space") (some "with space")
    (msg := "the client percent-encodes, so a name with a space must survive the round trip")
  -- Every detail endpoint turns its component into a filename, so a component that can name
  -- a directory or an ancestor must never get that far.
  TestM.assertEqual (safeSegment "..") none (msg := "the parent directory")
  TestM.assertEqual (safeSegment ".") none (msg := "the current directory")
  TestM.assertEqual (safeSegment "%2e%2e") none
    (msg := "the check runs after decoding, so an escaped .. is caught too")
  TestM.assertEqual (safeSegment "..%2F..%2Fetc%2Fpasswd") none (msg := "an escaped traversal")
  TestM.assertEqual (safeSegment "a/b") none (msg := "a raw separator")
  TestM.assertEqual (safeSegment "a%2Fb") none (msg := "an escaped separator")
  TestM.assertEqual (safeSegment "a\\b") none (msg := "a backslash separator")
  TestM.assertEqual (safeSegment "") none (msg := "the empty component")
  TestM.assertEqual (safeSegment "a%00b") none (msg := "an embedded NUL")
  TestM.assertEqual (safeSegment "a%0Ab") none (msg := "an embedded newline")

@[test]
def apiKind_stripsOnlyItsOwnPrefix : Test := do
  TestM.assertEqual (apiKind "/api/" "/api/overview") (some "overview")
  TestM.assertEqual (apiKind "/api/" "/api/tasks/abc123") (some "tasks/abc123")
  TestM.assertEqual (apiKind "/sse/" "/sse/queue") (some "queue")
  TestM.assertEqual (apiKind "/api/" "/sse/queue") none
    (msg := "an SSE path is not an API path")
  TestM.assertEqual (apiKind "/api/" "/index.html") none

/-! ## Request targets

Parsing a request is `Std.Http`'s job, not this module's, so there is nothing here about
malformed request lines or truncated bodies — the library rejects those before a handler runs.

What *is* covered is the one property of that parse the guards above are built on: the
request-target arrives verbatim. `Std.Http` does not decode percent-escapes and does not
normalise dot-segments, which is what keeps `%2e%2e` an ordinary filename rather than a second
spelling of `..`. That is a property of the toolchain rather than of this code, and if a future
version starts normalising, `staticCandidate` would silently be handed traversals it was never
designed to see. Hence: pinned. -/

private def parsedPath (raw : String) : String :=
  pathOf (Std.Http.RequestTarget.parse! raw)

@[test]
def pathOf_leavesTheRequestTargetVerbatim : Test := do
  TestM.assertEqual (parsedPath "/api/overview") "/api/overview"
  TestM.assertEqual (parsedPath "/api/tasks/abc123?x=1") "/api/tasks/abc123"
    (msg := "the query string is not part of the path")
  -- The two that matter. Either one normalised is a traversal `staticCandidate` cannot see.
  TestM.assertEqual (parsedPath "/%2e%2e/etc/passwd") "/%2e%2e/etc/passwd"
    (msg := "percent-escapes are not decoded")
  TestM.assertEqual (parsedPath "/assets/../../etc/passwd") "/assets/../../etc/passwd"
    (msg := "dot-segments are not normalised away")
  TestM.assertEqual (parsedPath "/tasks/with%20space") "/tasks/with%20space"
    (msg := "an escaped space survives for safeSegment to decode")

/-! ## The published contract

`docs/openapi.json` is embedded in the binary and served, so a client's description of the API
and the API itself ship together. That is only worth anything if the two agree, and nothing
about writing a spec by hand makes them agree — so the agreement is checked here rather than
assumed. A route added without a spec entry, or a spec entry for a route that was removed,
fails the suite. -/

private def specJson : Except String Lean.Json := Lean.Json.parse openApiSpec

private def specPaths : Except String (Array String) := do
  let paths ← (← specJson).getObjVal? "paths"
  let obj ← paths.getObj?
  return obj.toArray.map (·.1)

/-- Every documented `(path, methods)` pair. Only the HTTP verbs are kept: a path item may also
    carry `parameters` and `summary`, which are not operations. -/
private def specOperations : Except String (Array (String × Array String)) := do
  let verbs := #["get", "put", "post", "delete", "patch", "head", "options"]
  let paths ← (← specJson).getObjVal? "paths"
  let obj ← paths.getObj?
  return obj.toArray.map fun (path, item) =>
    let ops := (item.getObj?.toOption.map (·.toArray.map (·.1))).getD #[]
    (path, ops.filter verbs.contains)

/-- The paths every one of whose operations declares `"security": []`. -/
private def specUnsecured : Except String (Array String) := do
  let paths ← (← specJson).getObjVal? "paths"
  let obj ← paths.getObj?
  let mut out : Array String := #[]
  for (path, item) in obj.toArray do
    let ops := (item.getObj?.toOption.map (·.toArray)).getD #[]
    let waives := ops.any fun (_, op) =>
      match op.getObjVal? "security" |>.toOption with
      | some (.arr #[]) => true
      | _               => false
    if waives then out := out.push path
  return out

@[test]
def openApiSpec_isValidAndDescribesEveryRoute : Test := do
  match specPaths with
  | .error e => TestM.fail s!"docs/openapi.json is not parseable JSON: {e}"
  | .ok paths =>
    TestM.assert (paths.size > 0) (msg := "the spec documents at least one path")
    -- Every kind the dispatcher serves is documented …
    for (kind, _) in apiRoutes do
      let expected := s!"/api/{apiVersion}/{kind}"
      TestM.assert (paths.contains expected)
        (msg := s!"{expected} is served but missing from docs/openapi.json")
    -- … and nothing under the version prefix is documented that is not served.
    let prefix_ := s!"/api/{apiVersion}/"
    let servedKinds := apiRoutes.map (·.1)
    for path in paths do
      if path.startsWith prefix_ then
        let kind := (path.drop prefix_.length).toString
        TestM.assert (servedKinds.contains kind)
          (msg := s!"docs/openapi.json documents {path}, which no route serves")

/-- The methods too, not only the paths.

    Writes made this worth checking: a `PUT` that exists and is undocumented is invisible to
    every client that reads the spec, and a `DELETE` that is documented and does not exist is
    worse — it is a promise. -/
@[test]
def openApiSpec_documentsEveryMethodOfEveryRoute : Test := do
  match specOperations with
  | .error e => TestM.fail s!"docs/openapi.json is not parseable JSON: {e}"
  | .ok documented =>
    for (kind, methods) in apiRoutes do
      let path := s!"/api/{apiVersion}/{kind}"
      let spec := (documented.find? (·.1 == path)).map (·.2) |>.getD #[]
      for m in methods do
        TestM.assert (spec.contains m)
          (msg := s!"{m.toUpper} {path} is served but not documented in docs/openapi.json")
      for m in spec do
        TestM.assert (methods.contains m)
          (msg := s!"docs/openapi.json documents {m.toUpper} {path}, which no route serves")

/-- Nothing under the version prefix may waive authentication.

    The spec is the place this is checkable as data: an operation that opts out of the global
    security requirement says so with `"security": []`, so the set of uncredentialed operations
    is exactly readable, and it must be exactly `publicPaths`. -/
@[test]
def openApiSpec_waivesAuthenticationOnlyWhereTheServerDoes : Test := do
  match specUnsecured with
  | .error e => TestM.fail s!"docs/openapi.json is not parseable JSON: {e}"
  | .ok unsecured =>
    for path in unsecured do
      TestM.assert (publicPaths.contains path)
        (msg := s!"docs/openapi.json marks {path} as needing no credential, but the server \
gates it")
    for path in publicPaths do
      TestM.assert (unsecured.contains path)
        (msg := s!"the server serves {path} without a credential, but the spec does not say so")

@[test]
def publicPaths_containsNothingUnderTheVersionPrefix : Test := do
  -- The gate in `route` is one check with `publicPaths` as its exemption list, so anything that
  -- ends up in this array is reachable by anyone who can reach the port. No read belongs here,
  -- and a write certainly does not.
  for path in publicPaths do
    TestM.assert (!path.startsWith s!"/api/{apiVersion}/")
      (msg := s!"{path} waives authentication and is under the version prefix")

/-! ## Cancelling

The one route under the version prefix that changes something outside the configuration store:
it reaches the daemon and stops one running task. Three facts about its shape are worth pinning,
because each is load-bearing and none is visible from the route arm alone. -/

@[test]
def queueCancel_isAPostOnOneEntry : Test := do
  let methods := (apiRoutes.find? (·.1 == "queue/{id}/cancel")).map (·.2) |>.getD #[]
  -- No `GET`: a link, an image, a prefetch or a browser's own back-forward cache must never be
  -- able to stop an agent, and "it is a POST" is what makes the content-type lock apply at all.
  TestM.assertEqual methods #["post"] (msg := "cancelling is a POST, and only a POST")
  -- The id is in the path. A cancel that took its target from the body would be one typo away
  -- from a cancel that took no target at all, and this route has no all-of-them spelling.
  TestM.assert (!apiRoutes.any (·.1 == "queue/cancel"))
    (msg := "there is no unaddressed cancel; every one of them names its entry")
  -- `apiKinds` is exactly the set `/sse/v1/` streams. An action has nothing to subscribe to,
  -- and it is derived rather than listed, so this holds only as long as it serves no `GET`.
  TestM.assert (!apiKinds.contains "queue/{id}/cancel")
    (msg := "cancelling is not a read, so it is not a stream either")

/-! ## The content-type gate

The second of the two locks on a cookie-authenticated write (see `Orchestra.Dashboard`). It is a
decision about a header string, so it is pinned here rather than argued about in a comment. -/

@[test]
def isJsonContentType_acceptsJsonAndRejectsFormEncodings : Test := do
  TestM.assert (isJsonContentType (some "application/json"))
  TestM.assert (isJsonContentType (some "application/json; charset=utf-8"))
    (msg := "a charset parameter does not change the type")
  TestM.assert (isJsonContentType (some "Application/JSON"))
    (msg := "media types are case-insensitive")
  TestM.assert (isJsonContentType (some " application/json "))
    (msg := "surrounding whitespace is not part of the type")
  TestM.assert (isJsonContentType (some "application/merge-patch+json"))
    (msg := "the +json structured suffix is JSON")
  -- The three an HTML form can send. Each of these accepted would be a form-reachable write.
  TestM.assert (!isJsonContentType (some "application/x-www-form-urlencoded"))
  TestM.assert (!isJsonContentType (some "multipart/form-data; boundary=x"))
  TestM.assert (!isJsonContentType (some "text/plain"))
  TestM.assert (!isJsonContentType (some "text/plain; charset=utf-8"))
  TestM.assert (!isJsonContentType none) (msg := "no header at all is not a declaration of JSON")
  TestM.assert (!isJsonContentType (some "application/jsonish"))
    (msg := "a type that merely starts with the right letters is not JSON")

@[test]
def openApiSpec_documentsTheAuthenticationSurface : Test := do
  match specPaths with
  | .error _ => TestM.fail "docs/openapi.json is not parseable JSON"
  | .ok paths =>
    -- These three sit outside the version prefix, so the sweep above cannot see them; they
    -- are also the only routes a client can reach without a credential.
    for path in ["/api/login", "/api/logout", "/api/session", "/api/openapi.json"] do
      TestM.assert (paths.contains path) (msg := s!"{path} is served but not documented")

/-! ## Cookies -/

@[test]
def cookieValue_findsTheSessionAmongOthers : Test := do
  TestM.assertEqual (cookieValue "orchestra_session=abc123" sessionCookieName) (some "abc123")
  TestM.assertEqual (cookieValue "theme=dark; orchestra_session=abc123; tz=UTC" sessionCookieName)
    (some "abc123")
    (msg := "the dashboard's cookie must be found next to unrelated ones")
  TestM.assertEqual (cookieValue "theme=dark" sessionCookieName) none
  TestM.assertEqual (cookieValue "" sessionCookieName) none
  TestM.assertEqual (cookieValue "orchestra_session=" sessionCookieName) (some "")
    (msg := "a cleared cookie reads as empty, which no session id ever equals")

/-! ## Switching the password login off

`--no-password-login` refuses `POST /api/login` and tells the login screen to leave the form out,
while the password stays the bearer token scripts and the CLI send. -/

@[test]
def resolvePasswordLogin_readsTheFlagAndTheEnvironment : Test := do
  let read (flag : Bool) (env : Option String) := (resolvePasswordLogin flag env).toOption
  TestM.assertEqual (read false none) (some true) (msg := "on by default")
  TestM.assertEqual (read false (some "  ")) (some true)
    (msg := "a blank variable is the default, as compose writes an unset one")
  TestM.assertEqual (read true none) (some false) (msg := "the flag turns it off")
  TestM.assertEqual (read true (some "true")) (some false)
    (msg := "and the flag wins over the variable")
  for v in ["false", "FALSE", "0", "no", "off", " false "] do
    TestM.assertEqual (read false (some v)) (some false) (msg := s!"'{v}' is off")
  for v in ["true", "1", "yes", "On"] do
    TestM.assertEqual (read false (some v)) (some true) (msg := s!"'{v}' is on")
  TestM.assert (resolvePasswordLogin false (some "flase") matches .error _)
    (msg := "a misspelt value is an error, not a guess")

private def someProvider : Oidc.Config :=
  { issuer := "https://id.example.com", clientId := "orchestra",
    publicUrl := "http://127.0.0.1:8080", allow := { subjects := #["alice"] }, displayName := "pyle" }

@[test]
def checkPasswordLogin_refusesToStartWithNoWayIn : Test := do
  TestM.assert (checkPasswordLogin false none matches .error _)
    (msg := "no password login and no provider: no browser could log in, so the server refuses")
  TestM.assert (checkPasswordLogin false (some someProvider) matches .ok ())
    (msg := "with a provider it starts")
  TestM.assert (checkPasswordLogin true none matches .ok ())
    (msg := "the default, with no provider, is unchanged")
  TestM.assert (checkPasswordLogin true (some someProvider) matches .ok ())
    (msg := "and so is the default with one")

@[test]
def startupPasswordLogin_refusesBeforeThePortIsBound : Test := do
  TestM.assert (startupPasswordLogin true none none matches .error _)
    (msg := "--no-password-login with no provider does not start")
  TestM.assert (startupPasswordLogin false (some "false") none matches .error _)
    (msg := "nor does the variable set to false with no provider")
  let misspelt := startupPasswordLogin false (some "flase") (some someProvider)
  TestM.assert (match misspelt with
      | .error e => e.startsWith s!"${passwordLoginEnvVar} must be true or false"
      | .ok _ => false)
    "a misspelt variable does not start, even with a provider, and says why"
  TestM.assertEqual (startupPasswordLogin true none (some someProvider)).toOption (some false)
    (msg := "with a provider it starts with the form off")
  TestM.assertEqual (startupPasswordLogin false none none).toOption (some true)
    (msg := "the default starts with the form on")

private def password : String := "operator-password-0123456789"

/-- Status line and body of one request to a server on `port`. -/
private def curl (port : UInt16) (args : Array String) (path : String) : IO (String × String) := do
  let out ← IO.Process.output { cmd := "curl", args := #["-s", "-m", "5",
    "-w", "\n%{http_code}"] ++ args ++ #[s!"http://127.0.0.1:{port}{path}"] }
  let lines := out.stdout.splitOn "\n"
  return (lines.getLast!, "\n".intercalate lines.dropLast)

private def loginArgs (pw : String) : Array String :=
  #["-X", "POST", "-H", "Content-Type: application/json", "-d", s!"\{\"password\": \"{pw}\"}"]

/-- What a server answers to a password login, a bearer request and the session probe. -/
private def askServer (cfg : ServeConfig) :
    IO ((String × String) × (String × String) × (String × String)) :=
  Orchestra.withTempData "password-login" do
    let (port, stop) ← Dashboard.serve cfg
    tryFinally (do
        let login ← curl port (loginArgs password) "/api/login"
        let bearer ← curl port #["-o", "/dev/null", "-H", s!"Authorization: Bearer {password}"]
          "/api/v1/overview"
        let session ← curl port #[] "/api/session"
        pure (login, bearer, session)) stop

private def clientToken : String := "client-token-0123456789abcdef012345"

/-- One API client, holding `clientToken`. -/
private def oneClient (token : String) : IO (Option ApiClient.ApiClient) :=
  pure <| if constantTimeEq token clientToken then
    some { name := "pm", token := clientToken, defaults := {}, policy := {} } else none

/-- Ten wrong passwords from one address, on the login form or as bearer tokens, use up its
    window: past it even the right password is refused, on the form and as a bearer token. Right
    ones before that are never refused and not counted against it. An API client's token is
    never refused for the limit, so wrong tokens sent from the same address (one proxy, one
    host) do not lock its clients out. -/
@[test]
def passwordLogin_failuresFromOneAddressAreLimited : Test := do
  let cfg : ServeConfig := { password, port := 0, clientFor := oneClient }
  let bearer (pw : String) := #["-o", "/dev/null", "-H", s!"Authorization: Bearer {pw}"]
  let (first, rights, wrong, refused, rightBearer, wrongBearer, clientBearer) ←
    Orchestra.withTempData "login-limit" do
      let (port, stop) ← Dashboard.serve cfg
      tryFinally (do
          let first ← curl port (loginArgs password) "/api/login"
          let mut rights := #[]
          for _ in [0:Oidc.loginRateLimit + 2] do
            rights := rights.push (← curl port (bearer password) "/api/v1/overview").1
            rights := rights.push (← curl port (bearer clientToken) "/api/v1/queue").1
          let mut wrong := #[]
          for i in [0:Oidc.loginRateLimit] do
            let r ← if i % 2 == 0 then curl port (loginArgs "wrong-password") "/api/login"
              else curl port (bearer "wrong-password") "/api/v1/overview"
            wrong := wrong.push r.1
          let refused ← curl port (loginArgs password) "/api/login"
          let rightBearer ← curl port (bearer password) "/api/v1/overview"
          let wrongBearer ← curl port (bearer "wrong-password") "/api/v1/overview"
          let clientBearer ← curl port (bearer clientToken) "/api/v1/queue"
          pure (first.1, rights, wrong, refused.1, rightBearer.1, wrongBearer.1,
            clientBearer.1)) stop
  TestM.assertEqual first "200" (msg := "the right password logs in")
  TestM.assert (rights.all (· == "200")) s!"right bearer tokens are not counted: {rights}"
  TestM.assert (wrong.all (· == "401")) s!"each wrong one is refused as such: {wrong}"
  TestM.assertEqual refused "429" (msg := "past the limit even the right password is refused")
  TestM.assertEqual rightBearer "429" (msg := "and the right bearer token")
  TestM.assertEqual wrongBearer "429" (msg := "and a wrong one")
  TestM.assertEqual clientBearer "200" (msg := "but an API client's token still works")
  let t := (Oidc.rateLimitAllow #[] "a" 0).2
  TestM.assert (!Oidc.rateLimitExhausted t "a" 0) "one failure is not the limit"
  let full := (List.range Oidc.loginRateLimit).foldl (fun t _ => (Oidc.rateLimitAllow t "a" 0).2) #[]
  TestM.assert (Oidc.rateLimitExhausted full "a" 1) "the limit's worth is"
  TestM.assert (!Oidc.rateLimitExhausted full "b" 1) "for that address only"
  TestM.assert (!Oidc.rateLimitExhausted full "a" Oidc.loginRateWindowSeconds) "until the window closes"

@[test]
def withoutPasswordLogin_theFormIsRefusedAndTheBearerStillWorks : Test := do
  let ((loginCode, loginBody), (bearerCode, _), (_, session)) ←
    askServer { password, port := 0, oidc := some someProvider, passwordLogin := false }
  TestM.assertEqual loginCode "403" (msg := "the right password is refused at /api/login")
  TestM.assert ((Lean.Json.parse loginBody).toOption.bind
      (·.getObjValAs? String "error" |>.toOption) |>.any (·.startsWith "password login is switched off"))
    s!"with a JSON error that says why: {loginBody}"
  TestM.assertEqual bearerCode "200" (msg := "the password still works as a bearer token")
  let j := (Lean.Json.parse session).toOption
  TestM.assertEqual (j.bind (·.getObjValAs? Bool "passwordLogin" |>.toOption)) (some false)
    (msg := s!"the session probe tells the login screen to hide the form: {session}")
  TestM.assertEqual (j.bind (·.getObjVal? "oidc" |>.toOption)
      |>.bind (·.getObjValAs? String "name" |>.toOption)) (some "pyle")
    (msg := "and still offers the provider")

@[test]
def withoutPasswordLogin_theRefusalDoesNotDependOnTheBody : Test := do
  let bodies : List (String × Array String) :=
    [("the right password", loginArgs password),
     ("a wrong password", loginArgs "not-the-password"),
     ("a malformed body", #["-X", "POST", "-H", "Content-Type: application/json",
        "-d", "{\"password\": "]),
     ("an empty body", #["-X", "POST", "-H", "Content-Type: application/json", "-d", ""])]
  let answers ← Orchestra.withTempData "password-login" do
    let (port, stop) ← Dashboard.serve
      { password, port := 0, oidc := some someProvider, passwordLogin := false }
    tryFinally (bodies.mapM fun (what, args) => do
        pure (what, ← curl port args "/api/login")) stop
  let expected := answers.head?.map (·.2.2) |>.getD ""
  for (what, (code, body)) in answers do
    TestM.assertEqual code "403" (msg := s!"{what} is refused with 403")
    TestM.assertEqual body expected (msg := s!"{what} gets the same error as the right password")

@[test]
def byDefault_thePasswordLogsIn : Test := do
  let ((loginCode, _), (bearerCode, _), (_, session)) ←
    askServer { password, port := 0, oidc := some someProvider }
  TestM.assertEqual loginCode "200" (msg := "the password logs a browser in")
  TestM.assertEqual bearerCode "200" (msg := "and is the bearer token")
  TestM.assertEqual ((Lean.Json.parse session).toOption.bind
      (·.getObjValAs? Bool "passwordLogin" |>.toOption)) (some true)
    (msg := s!"the session probe says the form is on: {session}")

end OrchestraTest.Dashboard

/-! ## Money in a sentence

The one number in this API that a refusal has to name. It exists because `toString` on a `Float`
writes six decimal places, so the bound read "at most 100.000000 USD" — and it rounds down
because the alternative is a message that names a value the bound then rejects. -/

@[test]
def usdLabelReadsAsMoney : Test := do
  TestM.assertEqual (usdLabel 100.0) "100" (msg := "a whole amount has no decimals")
  TestM.assertEqual (usdLabel 20.0) "20" (msg := "the session default")
  TestM.assertEqual (usdLabel 0.5) "0.50" (msg := "cents are always two digits")
  TestM.assertEqual (usdLabel 12.5) "12.50" (msg := "and padded, not truncated")
  TestM.assertEqual (usdLabel 99.99) "99.99" (msg := "two decimals survive")
  TestM.assertEqual (usdLabel 1000.0) "1000" (msg := "no thousands separator to misread")

@[test]
def usdLabelNeverNamesAnAmountTheBoundWouldRefuse : Test := do
  -- `2.675 * 100.0` is 267.4999… in binary. Rounded to nearest this label says "2.68", and a
  -- caller who sends 2.68 is then refused by the message that told them it was allowed. Rounding
  -- down is what makes the sentence true.
  TestM.assertEqual (usdLabel 2.675) "2.67" (msg := "a binary-inexact amount rounds down")
  TestM.assertEqual (usdLabel 1.005) "1" (msg := "and so does one that reads as exact")
  TestM.assertEqual (usdLabel 0.999) "0.99" (msg := "never up to a value that would be refused")

@[test]
def usdLabelIsTotalOnThingsThatAreNotMoney : Test := do
  -- Not reachable from the constant it renders, but it is a `Float` parameter and a panic in a
  -- 400's message would be a 500.
  TestM.assertEqual (usdLabel (-5.0)) "0" (msg := "a negative is not an amount")
  TestM.assertEqual (usdLabel 0.0) "0" (msg := "and neither is nothing")
  TestM.assertEqual (usdLabel 0.001) "0" (msg := "below a cent there is nothing to say")

/-! ## Number literals in request bodies -/

open Orchestra.Utils.JsonBounds in
@[test]
def jsonBodies_refuseOversizedNumberLiterals : Test := do
  let t0 ← IO.monoMsNow
  for body in ["{\"a\": 1e1000000000}", "[1E+999999999999999999999]", "{\"a\": 2.5e-100000}",
      "{\"a\": " ++ String.ofList (List.replicate 1001 '7') ++ "}"] do
    TestM.assert (checkNumbers body).isSome (msg := s!"refused: {String.ofList (body.toList.take 40)}")
  TestM.assert ((← IO.monoMsNow) - t0 < 1000) (msg := "refusing is quick")

open Orchestra.Utils.JsonBounds in
@[test]
def jsonBodies_acceptOrdinaryBodies : Test := do
  for body in ["", "{}", "{\"a\": 1.5e10, \"b\": -3, \"c\": [0, 2E-5, 1e400]}"] do
    TestM.assert (checkNumbers body).isNone (msg := s!"accepted: {body}")
  -- A large prompt, including digits, exponents and escaped quotes inside the string.
  let prompt := String.join (List.replicate 20000 "run 1e1000000000 \\\"2e99999\\\" ")
  TestM.assert (checkNumbers s!"\{\"prompt\": \"{prompt}\"}").isNone
    (msg := "text inside a string is not a number")
