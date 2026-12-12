import Orchestra.Project.Basic

/-!
# Reading the project tracker, as a capability

`MonadTaxisRead m` is the right to read taxis as the dispatchers do: a project, its issues, one
issue with its attached pull requests, an issue's comment thread and context notes, and the
issues a label puts in scope. It cannot write anything; claims, comments and status changes stay with the agent-side
tools.

The operations are the `Project` functions the listener's dispatchers call, at the level they
already had. Several of them are more than one request (`Project.loadIssues` lists the tracker
and walks parent pointers; `Project.issuesWithLabel` also resolves each issue's target), but what
they decide is pure and tested on its own (`DispatchCandidatesTest`), so the dispatcher is what
this class makes testable. Splitting them into single requests can come with taxis's own writes.

In `IO` each operation reads the configured taxis instance (`Taxis.getConfig`), as before.
-/

namespace Orchestra

/-- Reading the project tracker. -/
class MonadTaxisRead (m : Type → Type) where
  /-- The project anchored at `pid`, or `none` when taxis cannot answer for it. -/
  taxisProject : (pid : Taxis.IssueId) → m (Option Project.Project)
  /-- Every issue under `pid`, with `attachedPRs` left empty (`Project.loadIssues`). -/
  taxisIssues : (pid : Taxis.IssueId) → m (Array Project.Issue)
  /-- Issue `iid` of project `pid` with its attached pull requests, or `none` when it cannot be
      read. -/
  taxisIssue : (pid iid : Taxis.IssueId) → m (Option Project.Issue)
  /-- An issue's comments, oldest first. Throws when the thread cannot be read. -/
  taxisComments : (iid : Taxis.IssueId) → m (Array Taxis.Comment)
  /-- The sets the label dispatcher works from (`Project.issuesWithLabel`), or `none` when no
      label of that name exists. -/
  taxisLabelSets : (label : String) → (excludeRoots : Bool) → m (Option Project.LabelDispatchSets)
  /-- An issue's comment thread rendered for a prompt, or `none` when it has no comments
      (`Project.renderCommentThread`). Throws when the thread cannot be read. -/
  taxisCommentThread : (iid : Taxis.IssueId) → m (Option String)
  /-- An issue's context notes rendered for a prompt, within the prompt's budget, or `none` when
      it has none (`Project.renderContextNotesForPrompt`). Throws when they cannot be read. -/
  taxisContextNotes : (iid : Taxis.IssueId) → m (Option String)

export MonadTaxisRead (taxisProject taxisIssues taxisIssue taxisComments taxisLabelSets
  taxisCommentThread taxisContextNotes)

instance : MonadTaxisRead IO where
  taxisProject := Project.loadProject
  taxisIssues := Project.loadIssues
  taxisIssue := Project.loadIssue
  taxisComments := Project.loadComments
  taxisLabelSets label excludeRoots := Project.issuesWithLabel label excludeRoots
  taxisCommentThread iid := Project.renderCommentThread iid
  taxisContextNotes iid := Project.renderContextNotesForPrompt iid

instance (priority := low) (m n) [MonadLift m n] [MonadTaxisRead m] : MonadTaxisRead n where
  taxisProject p := liftM (taxisProject p : m (Option Project.Project))
  taxisIssues p := liftM (taxisIssues p : m (Array Project.Issue))
  taxisIssue p i := liftM (taxisIssue p i : m (Option Project.Issue))
  taxisComments i := liftM (taxisComments i : m (Array Taxis.Comment))
  taxisLabelSets l e := liftM (taxisLabelSets l e : m (Option Project.LabelDispatchSets))
  taxisCommentThread i := liftM (taxisCommentThread i : m (Option String))
  taxisContextNotes i := liftM (taxisContextNotes i : m (Option String))

end Orchestra
