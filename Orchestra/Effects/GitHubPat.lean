import Orchestra.GitHub

/-!
# The GitHub personal access token, as a capability

`MonadGitHubPat m` is the right to act on GitHub as the owner of the configured PAT: open a pull
request on an upstream, merge one, relabel an issue, post a comment or a review, read review
threads. A function without the constraint cannot do any of that, whatever strings it holds.

**The credential is in the instance, not in the arguments** (`docs/effects.md`, §7.1). No
operation takes a token. In production the instance is `PatT`, a `ReaderT` over the PAT, and the
code that holds the PAT, the MCP server, runs the generic tool code with `withPat pat do …`.
Before this class, each `GitHub` helper took the PAT as a `String`, so anything that could read
one could act with it.

Each operation is one request (or one `gh` command) of the `IO` implementation, which is the
`GitHub` helper it replaces, called with the PAT from the reader. Where the old API decided
something between two requests (whether a pull request may be merged, which labels a relabelling
adds and removes), the decision is generic code here (`GitHub.mergePullRequest`,
`GitHub.setIssueLabels`, below) on top of the single requests, so a test runs the decision against a
fake GitHub rather than replacing it.

Every operation throws `IO.Error` when the request fails, as the `gh` helpers do.
-/

open Lean (Json)

namespace Orchestra

/-- The personal access token for the repository a server serves. Empty means none is
    configured for it; see `MonadGitHubPat.hasPat`. -/
structure GitHubPat where
  token : String

/-- Code that holds the PAT: a reader over it. The only `MonadGitHubPat` instance in production. -/
abbrev PatT := ReaderT GitHubPat

/-- Run `x` with `pat` as its PAT. -/
def withPat (pat : String) (x : PatT m α) : m α := x.run { token := pat }

/-- Acting on GitHub as the PAT's owner. -/
class MonadGitHubPat (m : Type → Type) where
  /-- Whether a PAT is configured at all. Asked before acting, so a tool can refuse with a
      sentence instead of running `gh` unauthenticated. -/
  hasPat : m Bool
  /-- Open a pull request on `upstream` from `head` (`owner:branch`) onto `base`, creating any of
      `labels` the repository lacks first. Returns `gh`'s output, the pull request's URL. -/
  openPullRequest : (upstream : Repository) → (head base title body : String) →
    (labels : List String) → m String
  /-- `gh pr view`'s JSON object with `state`, `mergeable` and `mergeStateStatus`. -/
  pullRequestMergeState : (repo : Repository) → (number : Nat) → m String
  /-- Ask GitHub to merge a pull request. Returns `gh`'s confirmation. -/
  requestMerge : (repo : Repository) → (number : Nat) → GitHub.MergeMethod →
    (deleteBranch : Bool) → m String
  /-- The names of the labels `repo` defines. -/
  repoLabels : (repo : Repository) → m (List String)
  /-- The names of the labels on an issue or pull request. -/
  issueLabels : (repo : Repository) → (issueNumber : Nat) → m (List String)
  /-- Add labels to an issue or pull request. Does nothing for an empty list. -/
  addIssueLabels : (repo : Repository) → (issueNumber : Nat) → (labels : List String) → m Unit
  /-- Remove one label from an issue or pull request. -/
  removeIssueLabel : (repo : Repository) → (issueNumber : Nat) → (label : String) → m Unit
  /-- A pull request's review threads, as the GraphQL response. -/
  prReviewThreads : (repo : Repository) → (prNumber : Nat) → m Json
  /-- Post a top-level comment on an issue or pull request. Returns the API response. -/
  postIssueComment : (repo : Repository) → (issueNumber : Nat) → (body : String) → m String
  /-- Post a `COMMENT` review with optional inline comments. Returns the API response. -/
  postPrReview : (repo : Repository) → (prNumber : Nat) → (body : String) →
    (inline : Array GitHub.InlineComment) → m String
  /-- The pull request a review comment belongs to. -/
  reviewCommentPr : (repo : Repository) → (commentId : Nat) → m Nat
  /-- Reply to an inline review comment. Returns the API response. -/
  replyToReviewComment : (repo : Repository) → (prNumber commentId : Nat) → (body : String) →
    m String
  /-- Post a new inline review comment on the pull request's latest commit. Returns the API
      response. -/
  postReviewComment : (repo : Repository) → (prNumber : Nat) → (body path : String) →
    (line : Nat) → (side : String) → m String

export MonadGitHubPat (hasPat openPullRequest pullRequestMergeState requestMerge repoLabels
  issueLabels addIssueLabels removeIssueLabel prReviewThreads postIssueComment postPrReview
  reviewCommentPr replyToReviewComment postReviewComment)

/-- The PAT from the reader, spent through the `GitHub` helpers that took it as an argument. -/
instance [Monad m] [MonadLiftT IO m] : MonadGitHubPat (PatT m) where
  hasPat := return !(← read).token.isEmpty
  openPullRequest upstream head base title body labels := do
    GitHub.createPullRequest (← read).token upstream head base title body labels
  pullRequestMergeState repo number := do
    GitHub.pullRequestMergeState (← read).token repo number
  requestMerge repo number method deleteBranch := do
    GitHub.requestMerge (← read).token repo number method deleteBranch
  repoLabels repo := do GitHub.listRepoLabels (← read).token repo
  issueLabels repo n := do GitHub.listIssueLabels (← read).token repo n
  addIssueLabels repo n labels := do GitHub.addIssueLabels (← read).token repo n labels
  removeIssueLabel repo n label := do GitHub.removeIssueLabel (← read).token repo n label
  -- The one helper that takes the PAT last.
  prReviewThreads repo n := do GitHub.getPrReviewThreads repo n (← read).token
  postIssueComment repo n body := do GitHub.createIssueComment (← read).token repo n body
  postPrReview repo n body inline := do GitHub.createPrReview (← read).token repo n body inline
  reviewCommentPr repo cid := do GitHub.getPrReviewCommentPrNumber (← read).token repo cid
  replyToReviewComment repo n cid body := do
    GitHub.replyToPrReviewComment (← read).token repo n cid body
  postReviewComment repo n body path line side := do
    GitHub.createPrReviewComment (← read).token repo n body path line side

instance (priority := low) (m n) [MonadLift m n] [MonadGitHubPat m] : MonadGitHubPat n where
  hasPat := liftM (hasPat : m Bool)
  openPullRequest u h b t bd l := liftM (openPullRequest u h b t bd l : m String)
  pullRequestMergeState r n := liftM (pullRequestMergeState r n : m String)
  requestMerge r n meth d := liftM (requestMerge r n meth d : m String)
  repoLabels r := liftM (repoLabels r : m (List String))
  issueLabels r n := liftM (issueLabels r n : m (List String))
  addIssueLabels r n l := liftM (addIssueLabels r n l : m Unit)
  removeIssueLabel r n l := liftM (removeIssueLabel r n l : m Unit)
  prReviewThreads r n := liftM (prReviewThreads r n : m Json)
  postIssueComment r n b := liftM (postIssueComment r n b : m String)
  postPrReview r n b i := liftM (postPrReview r n b i : m String)
  reviewCommentPr r c := liftM (reviewCommentPr r c : m Nat)
  replyToReviewComment r n c b := liftM (replyToReviewComment r n c b : m String)
  postReviewComment r n b p l s := liftM (postReviewComment r n b p l s : m String)

namespace GitHub

/-- Merge a pull request on `repo` using the PAT, returning `gh`'s own confirmation.

    The pull request's state is read first so a refusal can say what is wrong with it rather than
    only that it was refused — see `mergeBlockedReason`. That check is advisory: anything it does
    not cover is left to GitHub, which is asked to merge and remains the authority on whether it
    may. -/
def mergePullRequest {m : Type → Type} [Monad m] [MonadExceptOf IO.Error m] [MonadGitHubPat m]
    (repo : Repository) (number : Nat) (method : MergeMethod) (deleteBranch : Bool) :
    m String := do
  let view ← MonadGitHubPat.pullRequestMergeState repo number
  let viewJson := Json.parse view |>.toOption |>.getD Json.null
  let field (name : String) : String :=
    viewJson.getObjValAs? String name |>.toOption |>.getD ""
  if let some why := mergeBlockedReason (field "state") (field "mergeable")
      (field "mergeStateStatus") then
    throwThe IO.Error (.userError s!"{repo}#{number} was not merged: {why}")
  MonadGitHubPat.requestMerge repo number method deleteBranch

/-- Add and remove labels on an issue or pull request of `repo`, reporting what changed.

    Both label sets are resolved against the repository's own labels and against the ones the
    issue already carries before anything is written — see `planLabelChange`. A removal the
    issue does not need is skipped rather than sent, since GitHub answers a `DELETE` for an
    absent label with a 404 that would fail the whole call over a label that is already gone. -/
def setIssueLabels {m : Type → Type} [Monad m] [MonadExceptOf IO.Error m] [MonadGitHubPat m]
    (repo : Repository) (issueNumber : Nat) (add remove : List String) : m LabelChange := do
  let known ← MonadGitHubPat.repoLabels repo
  let current ← MonadGitHubPat.issueLabels repo issueNumber
  match planLabelChange known current add remove with
  | .error why => throwThe IO.Error (.userError s!"{repo}#{issueNumber} was not relabelled: {why}")
  | .ok change =>
    MonadGitHubPat.addIssueLabels repo issueNumber change.add
    for label in change.remove do
      MonadGitHubPat.removeIssueLabel repo issueNumber label
    return change

end GitHub

end Orchestra
