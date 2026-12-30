import OrchestraTest.TestM
import Orchestra.Fork
import OrchestraTest.Fake

open Lean (Json FromJson)
open Orchestra

namespace OrchestraTest.ForkResolve

/-!
# Fork / upstream resolution for tasks with a target repository

Some tasks name a target repository; the agent works on a `fork` it can push to.
When the GitHub App can already push to the target the fork is the target itself, otherwise the
target is forked into `default_organization`. The decision hinges on reading the App's `contents`
permission out of a `GET /repos/{owner}/{repo}/installation` response, on the branch table that
turns that answer into a repository to push to, and on parsing the config option that names the org
to fork into. All three are covered here — the branch table through `resolveForkWith`, which is
generic over the App's capability (`MonadGitHubApp`) and runs against the fake App of
`OrchestraTest.Fake`. What is not covered is the code that actually talks to GitHub.

`existingForkDecision` is covered here too: it is the rule that decides whether the repository
already sitting at the fork's path is the fork, which is what lets a fork that exists be reused
without the source-side installation the fork endpoint would demand.
-/

-- Orchestra.GitHub.installationWriteDecision

/-- An installation holding `contents: write` on the repo can push. -/
@[test]
def access_contentsWriteIsWritable : Test := do
  let body := "{\"id\":1,\"permissions\":{\"contents\":\"write\",\"metadata\":\"read\"}}"
  TestM.assertEqual (GitHub.installationWriteDecision 200 body) (some true)
    (msg := "contents:write ⇒ writable")

/-- `contents: read`, or a `permissions` object that omits `contents` altogether (GitHub leaves
    ungranted permissions out), is a definitive "cannot push". -/
@[test]
def access_contentsNotWriteIsNotWritable : Test := do
  TestM.assertEqual
    (GitHub.installationWriteDecision 200 "{\"permissions\":{\"contents\":\"read\"}}") (some false)
    (msg := "contents:read ⇒ not writable")
  TestM.assertEqual
    (GitHub.installationWriteDecision 200 "{\"permissions\":{\"metadata\":\"read\"}}") (some false)
    (msg := "no contents permission ⇒ not writable")

/-- The repository's *own* `permissions` block — a user's role, all-false under an installation
    token even where the App holds `contents: write` — must not be what settles this. A body
    shaped like that response is a body with no installation `permissions` in it: inconclusive,
    never "can push". -/
@[test]
def access_repoRolePermissionsAreNotTheSignal : Test := do
  let body := "{\"full_name\":\"org/repo\",\
    \"permissions\":{\"admin\":false,\"push\":false,\"pull\":false}}"
  TestM.assertEqual (GitHub.installationWriteDecision 200 body) (some false)
    (msg := "a role block has no contents key ⇒ not writable, not silently writable")

/-- A 404 is no installation of the App reaching the repo — a definitive "cannot push", not an
    inconclusive result, so the caller forks rather than retrying forever. -/
@[test]
def access_notFoundIsNotWritable : Test := do
  TestM.assertEqual (GitHub.installationWriteDecision 404 "{\"message\":\"Not Found\"}")
    (some false) (msg := "404 ⇒ cannot push")

/-- A 403 is *not* a definitive "cannot push": a repo the App cannot see answers 404, so a 403 is
    a rate limit or a blocked App. Reading it as "cannot push" would fork over a rate limit. -/
@[test]
def access_forbiddenIsInconclusive : Test := do
  TestM.assertEqual
    (GitHub.installationWriteDecision 403 "{\"message\":\"API rate limit exceeded\"}") none
    (msg := "403 rate limit ⇒ inconclusive")
  TestM.assertEqual (GitHub.installationWriteDecision 403 "{\"message\":\"Forbidden\"}") none
    (msg := "403 ⇒ inconclusive")

/-- A suspended installation still reports its permissions but cannot use them; that needs a human,
    not a fork, so it is inconclusive. -/
@[test]
def access_suspendedIsInconclusive : Test := do
  let body := "{\"suspended_at\":\"2026-01-01T00:00:00Z\",\"permissions\":{\"contents\":\"write\"}}"
  TestM.assertEqual (GitHub.installationWriteDecision 200 body) none
    (msg := "suspended installation ⇒ inconclusive")
  let live := "{\"suspended_at\":null,\"permissions\":{\"contents\":\"write\"}}"
  TestM.assertEqual (GitHub.installationWriteDecision 200 live) (some true)
    (msg := "suspended_at:null ⇒ not suspended")

/-- A 5xx, an unparseable body, or a 2xx without a `permissions` object is inconclusive (`none`):
    the answer is unknown and the caller should retry rather than assume either way. -/
@[test]
def access_inconclusiveCases : Test := do
  TestM.assertEqual (GitHub.installationWriteDecision 500 "oops") none
    (msg := "5xx ⇒ inconclusive")
  TestM.assertEqual (GitHub.installationWriteDecision 200 "<html>not json</html>") none
    (msg := "unparseable 2xx ⇒ inconclusive")
  TestM.assertEqual (GitHub.installationWriteDecision 200 "{\"id\":1}") none
    (msg := "2xx without permissions ⇒ inconclusive")

-- Orchestra.GitHub.resolveForkWith, against the fake App

private def target : Repository := { owner := "upstream-org", name := "widget" }

/-- `Repository` derives `BEq` but not `DecidableEq`, so `TestM.assertEqual` does not apply to it;
    this renders the two sides itself. -/
private def showRepo : Option Repository → String
  | some r => r.toString
  | none   => "«no repository»"

private def assertRepo (actual expected : Option Repository) (msg : String) : TestM Unit :=
  TestM.assert (actual == expected)
    s!"{msg}: expected {showRepo expected}, got {showRepo actual}"

/-- Resolve `target` in `w` with `org` to fork into: the answer, and the world it left. -/
private def resolveIn (w : Fake.World) (org : Option String := some "my-org") :
    Option Repository × Fake.World :=
  match Fake.run (GitHub.resolveForkWith org target) w with
  | (.ok r, w')    => (r, w')
  | (.error _, w') => (some { owner := "«threw»", name := "" }, w')

/-- A writable target is worked on directly: the fork is the target, and nothing is created. -/
@[test]
def resolve_writableTargetIsUsedDirectly : Test := do
  let (r, w) := resolveIn { pushAccess := [(target, some true)] }
  assertRepo r (some target) "writable ⇒ the target itself"
  TestM.assertEqual w.forksMade.size 0 (msg := "nothing forked")

/-- An unwritable target with an org configured is forked into it. -/
@[test]
def resolve_unwritableTargetIsForked : Test := do
  let (r, w) := resolveIn {}
  assertRepo r (some { owner := "my-org", name := "widget" })
    "unwritable + org ⇒ fork in that org"
  TestM.assertEqual (w.forksMade.map (·.2)) #["my-org"]
  TestM.assert (w.log.any (·.startsWith "[fork] using fork my-org/widget")) "the fork is logged"

/-- An unwritable target with no org configured has nowhere to go, so the task is skipped. -/
@[test]
def resolve_unwritableWithoutOrgIsSkipped : Test := do
  let (r, w) := resolveIn {} (org := none)
  assertRepo r none "unwritable + no org ⇒ skip"
  TestM.assertEqual w.forksMade.size 0 (msg := "nothing forked")

/-- An inconclusive probe skips rather than guessing, and in particular does not fork — that is
    what keeps a rate-limited or unreachable GitHub from creating repositories. -/
@[test]
def resolve_inconclusiveProbeIsSkipped : Test := do
  let (r, w) := resolveIn { pushAccess := [(target, none)] }
  assertRepo r none "inconclusive ⇒ skip without forking"
  TestM.assertEqual w.forksMade.size 0 (msg := "nothing forked")

/-- A fork that fails is a skip, not an exception: callers have one "cannot dispatch" branch. -/
@[test]
def resolve_failedForkIsSkippedNotThrown : Test := do
  let (r, w) := resolveIn { forkFailure := some "boom" }
  assertRepo r none "the fork throws ⇒ skip"
  TestM.assert (w.log.any (·.startsWith "[fork] could not fork upstream-org/widget into 'my-org': boom"))
    "and says why"

/-- A resolution is remembered for the rest of the process, so the next dispatch for the same
    target asks GitHub nothing; one that failed is not, so the next dispatch asks again. -/
@[test]
def resolve_successIsRememberedAndFailureIsNot : Test := do
  let twice := do
    let a ← GitHub.resolveForkWith (some "my-org") target
    let b ← GitHub.resolveForkWith (some "my-org") target
    return (a, b)
  match Fake.run twice {} with
  | (.ok (a, b), w) =>
    assertRepo a (some { owner := "my-org", name := "widget" }) "forked"
    assertRepo b a "the same answer the second time"
    TestM.assertEqual w.pushProbes.size 1 (msg := "asked once")
    TestM.assertEqual w.forksMade.size 1 (msg := "forked once")
  | (.error e, _) => TestM.fail s!"threw: {e}"
  match Fake.run twice { pushAccess := [(target, none)] } with
  | (.ok (a, b), w) =>
    assertRepo a none "inconclusive"
    assertRepo b none "still inconclusive"
    TestM.assertEqual w.pushProbes.size 2 (msg := "an unresolved target is asked about again")
    TestM.assertEqual w.knownForks.size 0 (msg := "nothing remembered")
  | (.error e, _) => TestM.fail s!"threw: {e}"

-- Orchestra.GitHub.canonicalRepoDecision

/-- The name GitHub answers after the redirects of a rename; `notVisible` for a `404` or a `403`,
    which the PAT gets for a repository it cannot see; `unknown` for any other refusal or a body
    that names nothing. -/
@[test]
def canonical_theFullNameOfA2xxIsTheName : Test := do
  let name (status : Nat) (body : String) := GitHub.canonicalRepoDecision status body
  TestM.assert (name 200 "{\"full_name\":\"acme/new-name\"}"
    == (CanonicalName.named { owner := "acme", name := "new-name" })) "200"
  TestM.assert (name 404 "{\"full_name\":\"acme/new-name\"}" == (CanonicalName.notVisible 404)) "404"
  TestM.assert (name 403 "{\"message\":\"Forbidden\"}" == (CanonicalName.notVisible 403)) "403"
  TestM.assert (name 500 "{\"full_name\":\"acme/new-name\"}" == CanonicalName.unknown) "500"
  TestM.assert (name 401 "{\"message\":\"Bad credentials\"}" == CanonicalName.unknown) "401"
  TestM.assert (name 200 "{\"message\":\"Moved\"}" == CanonicalName.unknown) "200"
  TestM.assert (name 200 "not json" == CanonicalName.unknown) "200"

/-- A rate limit is no answer about the repository: a `403` carrying `x-ratelimit-remaining: 0`,
    a `retry-after`, or a message about a rate limit is `unknown`, as is a `429`; a plain `403`
    still says the token cannot see it. -/
@[test]
def canonical_aRateLimitIsUnknownNotInvisible : Test := do
  let name (status : Nat) (headers : Array (String × String)) (body : String) :=
    GitHub.canonicalRepoDecision status body headers
  TestM.assert (name 403 #[("x-ratelimit-remaining", "0")] "{\"message\":\"Forbidden\"}"
    == CanonicalName.unknown) "remaining 0"
  TestM.assert (name 403 #[("retry-after", "60")] "{}" == CanonicalName.unknown) "retry-after"
  TestM.assert (name 403 #[] "{\"message\":\"You have exceeded a secondary Rate Limit.\"}"
    == CanonicalName.unknown) "a message about the rate limit"
  TestM.assert (name 429 #[] "{}" == CanonicalName.unknown) "429"
  TestM.assert (name 403 #[("x-ratelimit-remaining", "4999")] "{\"message\":\"Forbidden\"}"
    == CanonicalName.notVisible 403) "a 403 with requests to spare"
  TestM.assert (name 404 #[("x-ratelimit-remaining", "0")] "{}" == CanonicalName.notVisible 404)
    "a 404 is not a rate limit"

/-- What `canonicalRepository` reads for a renamed repository: with `-L` curl's `-D -` dump holds
    the `301`'s header block (no body) and then the final response's. The final block's headers
    and body are what is decided on, so the rename resolves to the new name, and a rate limit is
    read from the final block, not from the redirect's. -/
@[test]
def canonical_aRedirectIsFollowedToTheFinalResponse : Test := do
  let redirect := "HTTP/2 301\r\nlocation: https://api.github.com/repositories/42\r\n\
x-ratelimit-remaining: 4999\r\n\r\n"
  let decide (dump : String) (status : Nat) :=
    let (headers, body) := Utils.Http.splitHeaders dump (followedRedirects := true)
    GitHub.canonicalRepoDecision status body headers
  TestM.assert (decide (redirect ++ "HTTP/2 200\r\ncontent-type: application/json\r\n\r\n\
{\"full_name\":\"acme/new-name\"}") 200
    == CanonicalName.named { owner := "acme", name := "new-name" }) "301 then 200"
  TestM.assert (decide ("HTTP/1.1 200 Connection established\r\n\r\n" ++ redirect ++
      "HTTP/2 200\r\n\r\n{\"full_name\":\"acme/new-name\"}") 200
    == CanonicalName.named { owner := "acme", name := "new-name" }) "through a proxy"
  TestM.assert (decide (redirect ++ "HTTP/2 403\r\nx-ratelimit-remaining: 0\r\n\r\n\
{\"message\":\"Forbidden\"}") 403 == CanonicalName.unknown)
    "the final block's rate limit, not the redirect's remaining requests"
  -- Without `-L` a 3xx is the response, and what follows it is its body.
  let (headers, _) := Utils.Http.splitHeaders (redirect ++ "HTTP/2 200\r\n\r\n{}")
  TestM.assertEqual (Utils.Http.header? headers "location")
    (some "https://api.github.com/repositories/42") (msg := "a 3xx is kept when not followed")

/-- When the PAT cannot see a repository, the App's installation on its owner is asked: what it
    names is the answer, a rename included; what it cannot see either stays not visible; a failed
    second lookup is `unknown`. An answer the PAT gave is kept without asking. -/
@[test]
def canonical_theInstallationIsAskedWhenThePatCannotSee : Test := do
  let acme (n : String) : Repository := { owner := "acme", name := n }
  let after := GitHub.canonicalAfterInstallation
  TestM.assert (after (.notVisible 404) (some (.named (acme "new"))) == .named (acme "new"))
    "the installation's name"
  TestM.assert (after (.notVisible 403) (some (.notVisible 404)) == .notVisible 403)
    "neither sees it: the PAT's status"
  TestM.assert (after (.notVisible 404) none == .notVisible 404) "no installation on the owner"
  TestM.assert (after (.notVisible 404) (some .unknown) == .unknown) "a failed second lookup"
  TestM.assert (after (.named (acme "x")) (some (.named (acme "y"))) == .named (acme "x"))
    "the PAT's answer stands"
  TestM.assert (after .unknown none == .unknown)

-- Orchestra.GitHub.existingForkDecision

/-- The lookup is a `GET` on `org`'s own side, so these bodies are what that request answers with;
    `org` is the organisation the caller asked about. -/
private def org : String := "my-org"

/-- The steady state: `org` holds a repository whose `parent` is the target, so it is the fork and
    no fork has to be created — the case that works with the App installed on `org` alone. -/
@[test]
def existing_parentMatchingTargetIsTheFork : Test := do
  let body := "{\"full_name\":\"my-org/widget\",\"fork\":true,\
    \"parent\":{\"full_name\":\"upstream-org/widget\"}}"
  assertRepo (GitHub.existingForkDecision 200 body org target)
    (some { owner := "my-org", name := "widget" }) "parent matches ⇒ that repository is the fork"

/-- A body naming a repository other than the one the `GET` asked for is GitHub answering about
    something else, and is refused however good its `parent` looks. Unlike the POST — where GitHub
    may legitimately rename the fork it creates and the name must be read back — a 2xx here
    describes the path that was requested, so a different name can only mean a different
    repository, and dispatching an agent at it is the failure this whole function exists to
    prevent. -/
@[test]
def existing_answerAboutAnotherRepositoryIsRefused : Test := do
  let renamed := "{\"full_name\":\"my-org/widget-1\",\
    \"parent\":{\"full_name\":\"upstream-org/widget\"}}"
  assertRepo (GitHub.existingForkDecision 200 renamed org target) none
    "a different name under org ⇒ not the repository that was asked for"
  let elsewhere := "{\"full_name\":\"other-org/widget\",\
    \"parent\":{\"full_name\":\"upstream-org/widget\"}}"
  assertRepo (GitHub.existingForkDecision 200 elsewhere org target) none
    "a fork in another organisation ⇒ refused"

/-- A repository sitting at the fork's path whose parent is something else is somebody else's
    repository that shares a name. Using it would push a branch and open a pull request at a
    repository nobody nominated, so it is not a fork answer. -/
@[test]
def existing_differentParentIsNotTheFork : Test := do
  let body := "{\"full_name\":\"my-org/widget\",\
    \"parent\":{\"full_name\":\"someone-else/widget\"}}"
  assertRepo (GitHub.existingForkDecision 200 body org target) none
    "a fork of a different upstream ⇒ not our fork"

/-- A repository that is not a fork at all carries no `parent`, and a name collision is exactly
    what that looks like. A `parent` explicitly `null` is the same answer. -/
@[test]
def existing_noParentIsNotTheFork : Test := do
  assertRepo (GitHub.existingForkDecision 200 "{\"full_name\":\"my-org/widget\"}" org target) none
    "no parent ⇒ not a fork"
  assertRepo (GitHub.existingForkDecision 200
    "{\"full_name\":\"my-org/widget\",\"parent\":null}" org target) none
    "parent:null ⇒ not a fork"

/-- Owner and repository names are compared case-insensitively, because GitHub's are and both the
    target and the organisation are written by hand, in a config file. -/
@[test]
def existing_comparisonIsCaseInsensitive : Test := do
  let body := "{\"full_name\":\"My-Org/Widget\",\
    \"parent\":{\"full_name\":\"Upstream-Org/Widget\"}}"
  assertRepo (GitHub.existingForkDecision 200 body org target)
    (some { owner := "My-Org", name := "Widget" })
    "case differences still match, and GitHub's spelling is what is returned"

/-- Nothing at the path (404), a repository that has since been renamed (301, which
    `curlWithStatus` does not follow), and anything else that does not describe a repository all
    send the caller on to the fork endpoint rather than answering. -/
@[test]
def existing_absentOrUnreadableIsNoAnswer : Test := do
  assertRepo (GitHub.existingForkDecision 404 "{\"message\":\"Not Found\"}" org target) none
    "404 ⇒ nothing to reuse"
  assertRepo (GitHub.existingForkDecision 301 "{\"message\":\"Moved Permanently\"}" org target) none
    "301 ⇒ no answer; the redirect is not followed"
  assertRepo (GitHub.existingForkDecision 200 "<html>not json</html>" org target) none
    "unparseable 2xx ⇒ no answer"
  assertRepo (GitHub.existingForkDecision 500 "oops" org target) none
    "5xx ⇒ no answer"
  assertRepo (GitHub.existingForkDecision 200
    "{\"parent\":{\"full_name\":\"upstream-org/widget\"}}" org target) none
    "no full_name ⇒ the fork cannot be identified"

-- Orchestra.AppConfig default_organization parsing

private def parseConfig (s : String) : Except String AppConfig := do
  match Json.parse s with
  | .error e => .error e
  | .ok j    => FromJson.fromJson? j

@[test]
def config_defaultOrganizationParsed : Test := do
  let cfg := parseConfig "{\"github_app\":{\"app_id\":1,\"private_key_path\":\"/k\"},\
    \"default_organization\":\"my-org\"}"
  match cfg with
  | .ok c  => TestM.assertEqual c.defaultOrganization (some "my-org")
                (msg := "default_organization is read")
  | .error e => TestM.fail s!"config failed to parse: {e}"

@[test]
def config_defaultOrganizationDefaultsToNone : Test := do
  let cfg := parseConfig "{\"github_app\":{\"app_id\":1,\"private_key_path\":\"/k\"}}"
  match cfg with
  | .ok c  => TestM.assertEqual c.defaultOrganization none
                (msg := "absent default_organization ⇒ none")
  | .error e => TestM.fail s!"config failed to parse: {e}"

end OrchestraTest.ForkResolve
