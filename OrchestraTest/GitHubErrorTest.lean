import OrchestraTest.TestM
import Orchestra.GitHub

open Lean (Json)
open Orchestra

namespace OrchestraTest.GitHubError

/-!
# GitHub App error reporting

Every task begins by minting an installation token, so a failure there is the first thing
anyone reads in the log — and it used to read `curl failed (exit 22):` followed by a blank
line. `curl -f` discards the response body on a 4xx and `-s` suppresses curl's own message, so
GitHub's explanation ("Bad credentials", "Integration not found") was fetched and then thrown
away.

The network halves cannot be tested here. These cover the two pure pieces the reporting is
built from: recovering the status curl appends, and pulling GitHub's sentence out of the body.
-/

-- GitHub.splitHttpStatus

private def marker := "\n<<<orchestra-http-status:"

@[test]
def splitHttpStatus_separatesBodyFromStatus : Test := do
  match GitHub.splitHttpStatus ("{\"message\":\"Bad credentials\"}" ++ marker ++ "401") with
  | some (status, body) =>
    TestM.assertEqual status 401 (msg := "status is read back")
    TestM.assertEqual body "{\"message\":\"Bad credentials\"}" (msg := "body is intact")
  | none => TestM.fail "expected a status line"

@[test]
def splitHttpStatus_handlesSuccessAndEmptyBody : Test := do
  match GitHub.splitHttpStatus (marker ++ "204") with
  | some (status, body) =>
    TestM.assertEqual status 204 (msg := "status with no body")
    TestM.assertEqual body "" (msg := "empty body")
  | none => TestM.fail "expected a status line"

@[test]
def splitHttpStatus_noneWhenCurlWroteNothing : Test := do
  -- curl dying before it can write `-w` output (DNS failure, refused connection) leaves only
  -- its own diagnostic, and the caller has to report that verbatim rather than mis-parse it.
  TestM.assertEqual (GitHub.splitHttpStatus "curl: (6) Could not resolve host: api.github.com")
    none (msg := "no marker, no status")
  TestM.assertEqual (GitHub.splitHttpStatus "") none (msg := "no output at all")

@[test]
def splitHttpStatus_bodyContainingTheMarkerSurvives : Test := do
  -- Splitting on the last marker, not the first, so a body that quotes it is not truncated.
  let body := "prefix" ++ marker ++ "not-a-status"
  match GitHub.splitHttpStatus (body ++ marker ++ "500") with
  | some (status, got) =>
    TestM.assertEqual status 500 (msg := "the trailing marker is the status")
    TestM.assertEqual got body (msg := "the embedded one stays in the body")
  | none => TestM.fail "expected a status line"

@[test]
def splitHttpStatus_noneWhenStatusIsNotANumber : Test := do
  TestM.assertEqual (GitHub.splitHttpStatus ("body" ++ marker ++ "nonsense")) none
    (msg := "a non-numeric status is not a status")

-- GitHub.githubErrorDetail

@[test]
def errorDetail_prefersGitHubsOwnMessage : Test := do
  let body := "{\"message\":\"Bad credentials\",\"documentation_url\":\"https://docs.github.com/rest\"}"
  TestM.assertEqual (GitHub.githubErrorDetail body) "Bad credentials"
    (msg := "the sentence a human needs, not the whole envelope")

@[test]
def errorDetail_fallsBackToTheRawBody : Test := do
  -- A proxy or gateway answers with HTML, which has no `message` field. Passing it through is
  -- the point: the failure mode being fixed was discarding evidence, not formatting it badly.
  let html := "<html><body>502 Bad Gateway</body></html>"
  TestM.assertEqual (GitHub.githubErrorDetail html) html (msg := "non-JSON is kept")
  -- Valid JSON without a `message` field likewise.
  TestM.assertEqual (GitHub.githubErrorDetail "{\"error\":\"nope\"}") "{\"error\":\"nope\"}"
    (msg := "JSON without a message field is kept")

@[test]
def errorDetail_keepsTheValidationErrorsBehindTheSentence : Test := do
  -- A 422 says nothing in `message`: "Repository creation failed." is the same sentence whether
  -- the name is taken, malformed, or forbidden by the organisation's policy, and the difference
  -- is the whole question for a caller deciding whether to rename and try again.
  let taken := "{\"message\":\"Repository creation failed.\",\"errors\":[{\"resource\":\
\"Repository\",\"code\":\"custom\",\"field\":\"name\",\"message\":\"name already exists on this \
account\"}]}"
  TestM.assertEqual (GitHub.githubErrorDetail taken)
    "Repository creation failed. (name already exists on this account)"
    (msg := "the reason is appended to the sentence")
  -- `message` is optional on an entry; `code` is not, and names the failure well enough.
  let coded := "{\"message\":\"Validation Failed\",\"errors\":[{\"resource\":\"Repository\",\
\"field\":\"name\",\"code\":\"already_exists\"}]}"
  TestM.assertEqual (GitHub.githubErrorDetail coded) "Validation Failed (already_exists)"
    (msg := "an entry with no message falls back to its code")
  -- Several at once, and the ordinary no-`errors` case is unchanged.
  let two := "{\"message\":\"Validation Failed\",\"errors\":[{\"code\":\"missing_field\"},\
{\"code\":\"invalid\"}]}"
  TestM.assertEqual (GitHub.githubErrorDetail two) "Validation Failed (missing_field; invalid)"
    (msg := "every entry is kept")
  TestM.assertEqual (GitHub.githubErrorDetail "{\"message\":\"Not Found\",\"errors\":[]}")
    "Not Found" (msg := "an empty errors array adds nothing")

@[test]
def errorDetail_saysSoWhenThereIsNoBody : Test := do
  -- Distinguishable from "a body we could not read": a 401 with no body at all is itself a
  -- clue, and an empty string in the log looks like the old bug.
  TestM.assertEqual (GitHub.githubErrorDetail "") "(empty response body)"
    (msg := "empty is reported as empty")
  TestM.assertEqual (GitHub.githubErrorDetail "   \n ") "(empty response body)"
    (msg := "whitespace counts as empty")

end OrchestraTest.GitHubError

-- authHeaderToConfig: credentials stay off curl's command line

/-- The App JWT and installation tokens used to be passed as `-H` arguments, readable by any
    process on the host (a sandboxed agent included) through `/proc/<pid>/cmdline`. -/
@[test]
def authHeaderToConfig_movesTheTokenToStdin : Test := do
  let (args, input) := Orchestra.GitHub.authHeaderToConfig
    #["-X", "GET", "-H", "Authorization: Bearer sekrit", "-H", "Accept: x", "https://api"] none
  TestM.assert (!args.any (·.contains "sekrit")) "the token is not an argument"
  TestM.assertEqual args #["-K", "-", "-X", "GET", "-H", "Accept: x", "https://api"]
  TestM.assertEqual input (some "header = \"Authorization: Bearer sekrit\"\n")

@[test]
def authHeaderToConfig_leavesAnExistingConfigAlone : Test := do
  let args := #["-K", "-", "https://api"]
  let (args', input) := Orchestra.GitHub.authHeaderToConfig args (some "header = \"x\"\n")
  TestM.assertEqual args' args
  TestM.assertEqual input (some "header = \"x\"\n")
