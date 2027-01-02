import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Lean (Json)
open Orchestra
open Orchestra.Server

/-!
# The GitHub tools, end to end, in a fake world

`MergePrTest`, `LabelIssueTest` and `CreateRepositoryTest` cover the refusals that come before
anything reaches GitHub, through `evalToolCall` in `IO`. What they could not reach is everything
after: which pull request is opened, on which repository, with which credential; what a blocked
merge answers; which labels a relabelling writes; where a comment goes. Those needed a real
GitHub. Here `evalGitHubTool` runs in `Fake.M` (`OrchestraTest.Fake`), where GitHub records what
it was asked to do instead of doing it.
-/

namespace OrchestraTest.GitHubEffects

private def upstream : Repository := { owner := "up", name := "repo" }
private def fork : Repository := { owner := "fork", name := "repo" }

/-- A task on `up/repo` (forked to `fork/repo`), granted `tools`, launched from issue 7. -/
private def scope (tools : List String) (installationId : Option Nat := some 42)
    (issueNumber : Option Nat := some 7) (prLabels : List String := [])
    (defaultOrganization : Option String := some "agents") : GitHubToolScope :=
  { repo := some { upstream, fork }, allowedTools := tools, installationId, issueNumber, prLabels
    defaultOrganization }

/-- Run one tool call in `w`: the tool's text, whether it is an error, and the world it left.
    The tool never throws — a GitHub failure is its error answer — so a throw fails the test. -/
private def call (s : GitHubToolScope) (c : ToolCall) (w : Fake.World := {}) :
    TestM (String × Bool × Fake.World) := do
  match Fake.run (evalGitHubTool s c) w with
  | (.ok j, w') =>
    let text := j.getObjVal? "content" |>.toOption |>.bind (·.getArr? |>.toOption)
      |>.bind (·[0]?) |>.bind (·.getObjValAs? String "text" |>.toOption) |>.getD ""
    return (text, j.getObjValAs? Bool "isError" |>.toOption |>.getD false, w')
  | (.error e, w') =>
    TestM.fail s!"evalGitHubTool threw: {e}"
    return ("", true, w')

/-- Nothing was done on GitHub: no pull request, merge, label, comment, token or repository. -/
private def untouched (w : Fake.World) : Bool :=
  w.prsOpened.isEmpty && w.merges.isEmpty && w.issueLabels.isEmpty && w.comments.isEmpty &&
    w.tokensMinted.isEmpty && w.reposCreated.isEmpty

/-! ## create_pr -/

@[test]
def createPr_upstreamOpensACrossRepoPrWithThePat : Test := do
  let (text, err, w) ← call (scope ["create_pr"] (prLabels := ["agent"]))
    (.createPr "Fix it" "Closes #7" "fix-branch" "main" .upstream)
  TestM.assert (!err) s!"opened: {text}"
  TestM.assertEqual text "https://github.com/up/repo/pull/1"
  let expected : Fake.PullRequest :=
    { repo := upstream, head := "fork:fix-branch", base := "main", title := "Fix it"
      body := "Closes #7", labels := ["agent"], credential := .pat }
  TestM.assert (w.prsOpened == #[expected])
    s!"one PR, on the upstream, headed at the fork's branch, with the PAT: {repr w.prsOpened}"
  TestM.assertEqual w.repoLabels ["agent"] (msg := "the configured label was created first")
  TestM.assert w.tokensMinted.isEmpty "no App token is spent on an upstream PR"
  TestM.assert (w.log.contains "[mcp] tool create_pr: ok: https://github.com/up/repo/pull/1")
    s!"the success is logged as before: {w.log}"

@[test]
def createPr_forkOpensASameRepoPrAsTheAppWithoutAPat : Test := do
  let (text, err, w) ← call (scope ["create_pr"]) (.createPr "t" "b" "feature" "master" .fork)
    { hasPat := false }
  TestM.assert (!err) s!"opened: {text}"
  let expected : Fake.PullRequest :=
    { repo := fork, head := "feature", base := "master", title := "t", body := "b"
      labels := [], credential := .installation 42 }
  TestM.assert (w.prsOpened == #[expected])
    s!"one PR, on the fork, with a bare head, as the installation: {repr w.prsOpened}"
  TestM.assertEqual w.tokensMinted #[42] (msg := "one token, from the task's installation")

@[test]
def createPr_upstreamWithoutAPatIsRefusedAndOpensNothing : Test := do
  let (text, err, w) ← call (scope ["create_pr"]) (.createPr "t" "b" "x" "main" .upstream)
    { hasPat := false }
  TestM.assert err "a refusal"
  TestM.assert (text.contains "target=\"fork\"") s!"it points at the App path: {text}"
  TestM.assert (untouched w) "nothing reached GitHub"

@[test]
def createPr_notGrantedOpensNothing : Test := do
  for target in [PrTarget.upstream, .fork] do
    let (text, err, w) ←
      call (scope ["merge_pr", "comment"]) (.createPr "t" "b" "x" "main" target)
    TestM.assert (err && text.contains "not enabled") s!"refused: {text}"
    TestM.assert (untouched w) "nothing reached GitHub, not even a token"

@[test]
def createPr_forkWithoutAnInstallationMintsNothing : Test := do
  let (text, err, w) ← call (scope ["create_pr"] (installationId := none))
    (.createPr "t" "b" "x" "main" .fork)
  TestM.assert (err && text.contains "no GitHub App installation") s!"refused: {text}"
  TestM.assert (untouched w) "nothing reached GitHub"

@[test]
def createPr_aGitHubFailureIsTheToolsErrorAndIsLogged : Test := do
  let (text, err, w) ← call (scope ["create_pr"]) (.createPr "t" "b" "x" "main" .upstream)
    { gitHubFailure := some "gh failed (exit 1):\nHTTP 422" }
  TestM.assert err "an error answer, not a throw"
  TestM.assertEqual text "gh failed (exit 1):\nHTTP 422" (msg := "GitHub's own explanation")
  TestM.assert (w.log.any (·.startsWith "[mcp] tool create_pr: error: gh failed"))
    s!"the failure is logged: {w.log}"

/-! ## merge_pr -/

private def prView (state mergeable status : String) : String :=
  (Json.mkObj [("state", state), ("mergeable", mergeable), ("mergeStateStatus", status)]).compress

@[test]
def mergePr_aCleanPrIsMergedAsAsked : Test := do
  let (text, err, w) ← call (scope ["merge_pr"]) (.mergePr 12 .rebase false)
    { prViews := [(12, prView "OPEN" "MERGEABLE" "CLEAN")] }
  TestM.assert (!err) s!"merged: {text}"
  let expected : Fake.Merge :=
    { repo := upstream, number := 12, method := .rebase, deleteBranch := false }
  TestM.assert (w.merges == #[expected])
    s!"one merge, with the method and branch flag asked for: {repr w.merges}"

@[test]
def mergePr_aBlockedPrIsRefusedWithTheReasonAndNotMerged : Test := do
  let cases : List (String × String × String × String) :=
    [ ("OPEN", "CONFLICTING", "DIRTY", "conflicts with its base branch")
    , ("OPEN", "MERGEABLE", "BEHIND", "behind its base branch")
    , ("OPEN", "MERGEABLE", "DRAFT", "is a draft")
    , ("MERGED", "UNKNOWN", "UNKNOWN", "already merged") ]
  for (state, mergeable, status, why) in cases do
    let (text, err, w) ← call (scope ["merge_pr"]) (.mergePr 12 .squash true)
      { prViews := [(12, prView state mergeable status)] }
    TestM.assert err s!"{status}: refused"
    TestM.assert (text.startsWith "up/repo#12 was not merged: " && text.contains why)
      s!"{status}: the refusal says why: {text}"
    TestM.assert w.merges.isEmpty s!"{status}: no merge was requested"

@[test]
def mergePr_anUnstableCheckIsLeftToGitHub : Test := do
  -- A failing check the base branch does not require is not ours to refuse.
  let (_, err, w) ← call (scope ["merge_pr"]) (.mergePr 3 .squash true)
    { prViews := [(3, prView "OPEN" "MERGEABLE" "UNSTABLE")] }
  TestM.assert (!err) "merged"
  TestM.assertEqual w.merges.size 1

/-! ## label_issue -/

@[test]
def labelIssue_writesOnlyWhatChanges : Test := do
  let w0 : Fake.World := { repoLabels := ["t-bug", "t-feature", "triage"]
                           issueLabels := [(12, ["triage"])] }
  let (text, err, w) ←
    call (scope ["label_issue"]) (.labelIssue 12 ["t-bug"] ["triage", "t-feature"]) w0
  TestM.assert (!err) s!"relabelled: {text}"
  TestM.assertEqual (Fake.labelsOf w 12) ["t-bug"]
    (msg := "the new label added, the present one removed, the absent one not sent")

@[test]
def labelIssue_anUnknownLabelIsRefusedBeforeAnythingIsWritten : Test := do
  let w0 : Fake.World := { repoLabels := ["t-bug"], issueLabels := [(12, ["t-bug"])] }
  let (text, err, w) ← call (scope ["label_issue"]) (.labelIssue 12 ["t-nope"] ["t-bug"]) w0
  TestM.assert err "refused"
  TestM.assert (text.startsWith "up/repo#12 was not relabelled") s!"says so: {text}"
  TestM.assertEqual (Fake.labelsOf w 12) ["t-bug"] (msg := "the removal was not done either")

/-! ## comment -/

@[test]
def comment_goesToTheTasksIssueOnTheUpstream : Test := do
  let (_, err, w) ← call (scope ["comment"]) (.comment (.issue "hello"))
  TestM.assert (!err) "posted"
  TestM.assert (w.comments == #[.issue upstream 7 (GitHub.markAgentComment "hello")]) s!"one comment: {repr w.comments}"

@[test]
def comment_aReviewCarriesItsInlineComments : Test := do
  let inline : GitHub.InlineComment :=
    { path := "a.lean", line := 3, body := "nit", side := "RIGHT" }
  let (_, err, w) ← call (scope ["comment"]) (.comment (.review "looks good" #[inline]))
  TestM.assert (!err) "posted"
  TestM.assert (w.comments == #[.review upstream 7 (GitHub.markAgentComment "looks good")
    [("a.lean", 3, GitHub.markAgentComment "nit", "RIGHT")]])
    s!"one review: {repr w.comments}"

@[test]
def comment_aReplyToAnotherPrsCommentIsRefusedAndNotPosted : Test := do
  let w0 : Fake.World := { reviewCommentPrs := [(500, 7), (501, 8)] }
  let (_, err, w) ← call (scope ["comment"]) (.comment (.replyInline "yes" 500)) w0
  TestM.assert (!err) "a reply on the task's own PR"
  TestM.assert (w.comments == #[.reply upstream 7 500 (GitHub.markAgentComment "yes")]) s!"posted: {repr w.comments}"
  let (text, err, w) ← call (scope ["comment"]) (.comment (.replyInline "yes" 501)) w0
  TestM.assert (err && text.contains "does not belong to issue #7") s!"refused: {text}"
  TestM.assert w.comments.isEmpty "nothing posted"

@[test]
def comment_aNewInlineCommentNamesItsLine : Test := do
  let (_, err, w) ← call (scope ["comment"])
    (.comment (.newInline { path := "b.lean", line := 9, body := "why?", side := "LEFT" }))
  TestM.assert (!err) "posted"
  TestM.assert (w.comments == #[.inline upstream 7 (GitHub.markAgentComment "why?") "b.lean" 9 "LEFT"])
    s!"one inline comment: {repr w.comments}"

@[test]
def comment_withoutAnIssueNumberPostsNothing : Test := do
  let (text, err, w) ← call (scope ["comment"] (issueNumber := none)) (.comment (.issue "x"))
  TestM.assert (err && text.contains "no issue_number") s!"refused: {text}"
  TestM.assert (untouched w) "nothing reached GitHub"

/-! ## The App: refresh_token, create_repository -/

@[test]
def refreshToken_mintsFromTheTasksInstallation : Test := do
  let (text, err, w) ← call (scope []) .refreshToken
  TestM.assert (!err) "minted"
  TestM.assertEqual text "ghs-fake-42-1" (msg := "the token itself is the answer")
  TestM.assertEqual w.tokensMinted #[42]
  TestM.assert (!w.log.any (·.contains text)) "and it is never logged"

/-- A read-only task's refresh is narrowed as its first token was (`GitHubToolScope.tokenScope`). -/
@[test]
def refreshToken_keepsAReadOnlyTasksScope : Test := do
  let s : TokenScope := { repositories := ["widget"], permissions := [("contents", "read")] }
  let (text, err, w) ← call { scope [] with tokenScope := some s } .refreshToken
  TestM.assert (!err) "minted"
  TestM.assertEqual text "ghs-scoped-42-1"
  TestM.assertEqual w.scopedTokens #[(42, s)]

@[test]
def createRepository_createsInTheConfiguredOrgOnly : Test := do
  let (text, err, w) ← call (scope ["create_repository"]) (.createRepository "lib" "d" true false)
  TestM.assert (!err) s!"created: {text}"
  let expected : Fake.CreatedRepo :=
    { org := "agents", name := "lib", description := "d", isPrivate := true, autoInit := false }
  TestM.assert (w.reposCreated == #[expected]) s!"in the configured org: {repr w.reposCreated}"
  TestM.assert (text.contains "x-access-token:ghs-push-lib@github.com/agents/lib")
    s!"the push token is handed back in a URL: {text}"
  TestM.assert (!w.log.any (·.contains "ghs-push-lib")) "and never logged"
  let (_, err, w) ← call (scope ["create_repository"] (defaultOrganization := none))
    (.createRepository "lib" "d" true false)
  TestM.assert (err && untouched w) "without an org nothing is created"

/-! ## Generic code in a stack with a second error type

`MonadExcept` fixes one error type per monad (an `outParam`), so `ExceptT String IO` has
`MonadExcept String` and no `MonadExcept IO.Error`. Generic code therefore asks for
`MonadExceptOf IO.Error`, which every layer over `IO` or `Fake.M` passes through. These would not
elaborate with `[MonadExcept IO.Error m]` (`docs/effects.md`, §4.2). -/

example (cfg : AppConfig) : ExceptT String IO (Except String Bool) :=
  Usage.refresh cfg "claude" "a"

example (s : GitHubToolScope) (c : ToolCall) : ExceptT String IO Json :=
  withApp 1 "key.pem" <| withPat "pat" <| evalGitHubTool s c

example : ExceptT String Fake.M String := GitHub.mergePullRequest upstream 1 .squash true

@[test]
def mergePullRequest_throwsIOErrorThroughAnExceptTOfItsOwn : Test := do
  -- The refusal is an `IO.Error`; the `ExceptT String` layer's own errors are a separate channel.
  let x : ExceptT String Fake.M String := do
    try GitHub.mergePullRequest upstream 1 .squash true
    catch e : IO.Error => return s!"caught: {e}"
  match Fake.run x.run { prViews := [(1, prView "CLOSED" "UNKNOWN" "UNKNOWN")] } with
  | (.ok (.ok msg), w) =>
    TestM.assert (msg.startsWith "caught: up/repo#1 was not merged: it is closed") msg
    TestM.assert w.merges.isEmpty "not merged"
  | _ => TestM.fail "expected the refusal to be caught as an IO.Error"

/-! ## One list of GitHub tools

`ToolCall.gitHubToolName?` is the only list of the tools that act on GitHub. The kleis gate in
`evalToolCall`, its dispatch to `evalGitHubTool`, `evalGitHubTool` itself and the names
`toolsList` withholds behind kleis (`kleisReplacedTools`) must all agree with it, or a GitHub tool
could be served past the proxy's grants. -/

/-- A number per kind of `ToolCall`. Exhaustive without a wildcard, so that a new kind of call does
    not compile until it is added here and to `everyKindOfCall`. -/
private def kindOf : ToolCall → Nat
  | .health => 0 | .refreshToken => 1 | .createPr .. => 2 | .mergePr .. => 3
  | .labelIssue .. => 4 | .createRepository .. => 5 | .getPrComments .. => 6 | .comment _ => 7
  | .getTaskInput => 8 | .submitTaskOutput _ => 9 | .queueTask _ => 10 | .resident .. => 11
  | .unknown _ => 12 | .parseError _ => 13 | .readTaskLog _ => 14

/-- One call of every kind. -/
private def everyKindOfCall : List ToolCall :=
  [.health, .refreshToken, .createPr "t" "b" "h" "" .upstream, .mergePr 1 .squash false,
   .labelIssue 7 ["bug"] [], .createRepository "r" "" false false, .getPrComments 1 false false,
   .comment (.issue "hi"), .getTaskInput, .submitTaskOutput Json.null, .queueTask (.error "x"),
   .resident "watch" Json.null, .unknown "nope", .parseError "bad", .readTaskLog (.error "x")]

/-- The text and error flag of a tool answer. -/
private def answer (j : Json) : String × Bool :=
  (j.getObjVal? "content" |>.toOption |>.bind (·.getArr? |>.toOption)
      |>.bind (·[0]?) |>.bind (·.getObjValAs? String "text" |>.toOption) |>.getD "",
   j.getObjValAs? Bool "isError" |>.toOption |>.getD false)

/-- A server state that grants nothing and has no repository or installation, so that every
    GitHub tool is refused before it could reach GitHub. -/
private def bareState (kleis : Option KleisConfig) : State :=
  { repo := none, allowedTools := [], appId := 0, privateKeyPath := "", installationId := none
    pat := "", kleis }

@[test]
def gitHubTools_theGateTheDispatchAndTheToolAgree : Test := do
  TestM.assertEqual ((everyKindOfCall.map kindOf).eraseDups.length) 15
    (msg := "the sample has one call of every kind")
  let kleis : KleisConfig := { url := "http://127.0.0.1:8080/", issuerToken := "issuer" }
  for c in everyKindOfCall do
    let isGitHub := c.isGitHubTool
    let name := (c.gitHubToolName?).getD s!"kind {kindOf c}"
    -- The kleis gate turns away exactly the GitHub tools.
    let (gated, _) := answer (← evalToolCall (bareState (some kleis)) c)
    TestM.assertEqual (gated.contains "is not offered here") isGitHub
      (msg := s!"{name}: refused behind kleis exactly when it is a GitHub tool")
    -- Without kleis, `evalToolCall` hands exactly the GitHub tools to `evalGitHubTool`.
    let (direct, _) := answer (← evalToolCall (bareState none) c)
    TestM.assert (!direct.contains "not a GitHub tool" && !direct.contains "not a tool this server")
      s!"{name}: served by its own arm or by evalGitHubTool, not dropped: {direct}"
    -- `evalGitHubTool` serves exactly the GitHub tools.
    let (served, _, _) ← call (scope []) c
    TestM.assertEqual (served == "not a GitHub tool") (!isGitHub)
      (msg := s!"{name}: evalGitHubTool serves it exactly when it is a GitHub tool")
  let names := everyKindOfCall.filterMap (·.gitHubToolName?)
  TestM.assert (names.length == kleisReplacedTools.length
      && names.all kleisReplacedTools.contains && kleisReplacedTools.all names.contains)
    s!"tools/list withholds exactly the GitHub tools behind kleis: {names} vs {kleisReplacedTools}"

end OrchestraTest.GitHubEffects
