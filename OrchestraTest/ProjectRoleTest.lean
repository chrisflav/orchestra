import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra
open Orchestra.Project
open Orchestra.Listener

namespace OrchestraTest.ProjectRole

/-! Roles stay file-based even after the taxis migration (see the "Migrate Project/Issue data
    layer" tracking issue — out of scope there), so `projectRolesDir`/`globalRolesDir` isolation
    via `withTempHome` still applies unchanged. The dispatcher tests below don't touch taxis at
    all: `dispatcherTick` is a pure function over `Project`/`Issue` values, so fixtures are built
    as plain record literals with fabricated ids rather than round-tripped through a real
    tracker — there's nothing here for a taxis instance to add. -/

private def withTempHome (act : IO α) : IO α := do
  let tmpRoot : System.FilePath :=
    System.FilePath.mk "/tmp" / s!"orchestra-role-test-{← IO.monoNanosNow}"
  let projectsRoot := tmpRoot / "projects"
  let globalRoles  := tmpRoot / "global-roles"
  IO.FS.createDirAll projectsRoot
  IO.FS.createDirAll globalRoles
  setProjectsDirOverride (some projectsRoot)
  setGlobalRolesDirOverride (some globalRoles)
  try act
  finally
    setProjectsDirOverride none
    setGlobalRolesDirOverride none

private def writeRole (dir : System.FilePath) (name : String) (json : String) : IO Unit := do
  IO.FS.createDirAll dir
  IO.FS.writeFile (dir / s!"{name}.json") json

/-- A fixture project, not backed by any real tracker — just enough of a `Project` value for
    `projectRolesDir`/`dispatcherTick` to work with. -/
private def fixtureProject (id : Int64 := 1) : Project :=
  { id := ⟨id⟩, name := "demo", createdAt := "2026-01-01T00:00:00Z" }

/-- A fixture issue belonging to `fixtureProject`, not backed by any real tracker. -/
private def fixtureIssue (id : Int64) (project : Project) (status : IssueStatus := .open)
    (title : String := "i") (dependencies : Array Taxis.IssueId := #[]) : Issue :=
  { id := ⟨id⟩, projectId := project.id, title, description := "x", status, dependencies
  , target := some { repo := { owner := "o", name := "r" }, branch := "main" }
  , createdAt := "2026-01-01T00:00:00Z", updatedAt := "2026-01-01T00:00:00Z" }

@[test]
def renderSubstitutesPlaceholders : Test := do
  let vars : RenderVars :=
    { projectId := "p1", projectName := "API",
      instructions := "go", issueId := some "i1",
      issueTitle := some "do x",
      targetRepo := some "o/r", targetBranch := some "main" }
  let out := render
    "[{{project_name}} / {{issue_id}}] {{issue_title}} on {{target_repo}}@{{target_branch}}: {{instructions}}"
    vars
  TestM.assertEqual out "[API / i1] do x on o/r@main: go" (msg := "render substitution")

/-- The issue body has to reach the agent through the prompt: `get_issue` is the only tool that
    renders it and it needs `manage_issues`, which worker roles don't have. Before
    `{{issue_description}}` existed, a template asking for it got an empty string and the agent
    was left with only a title — so this pins both the substitution and that the shipped
    implementor template actually uses it. -/
@[test]
def renderSubstitutesIssueDescription : Test := do
  let vars : RenderVars :=
    { projectId := "9", projectName := "Formal schemes",
      instructions := "", issueId := some "9",
      issueTitle := some "Formal schemes",
      issueDescription := some "Suggested reference EGA I.",
      targetRepo := some "o/r", targetBranch := some "master" }
  TestM.assertEqual (render "{{issue_description}}" vars) "Suggested reference EGA I."
    (msg := "issue_description substitution")
  -- An issue-less render (planner-style) leaves it empty rather than failing.
  let noIssue : RenderVars := { projectId := "1", projectName := "P", instructions := "" }
  TestM.assertEqual (render "[{{issue_description}}]" noIssue) "[]"
    (msg := "absent description renders empty")

@[test]
def shippedImplementorTemplateCarriesTheIssueBody : Test := do
  let raw ← IO.FS.readFile "examples/projects/roles/implementor.json"
  match Json.parse raw >>= FromJson.fromJson? (α := Role) with
  | .error e => TestM.fail s!"implementor.json: {e}"
  | .ok role =>
    TestM.assert ((role.promptTemplate.splitOn "{{issue_description}}").length > 1)
      "the shipped implementor template must include {{issue_description}}"

/-- The shipped do-everything role has to be unbound *and* unclaimed at spawn: `pre_claim` on an
    `always` role would be a no-op the reader could easily mistake for a working reservation, and
    the whole point is that the agent claims for itself through the daemon. -/
@[test]
def shippedMaintainerIsAlwaysTriggeredAndNotPreClaimed : Test := do
  let raw ← IO.FS.readFile "examples/projects/roles/maintainer.json"
  match Json.parse raw >>= FromJson.fromJson? (α := Role) with
  | .error e => TestM.fail s!"maintainer.json: {e}"
  | .ok role =>
    match role.dispatch with
    | none => TestM.fail "maintainer.json must carry a dispatch policy"
    | some d =>
      TestM.assertEqual (toString (repr d.trigger)) (toString (repr Project.RoleTrigger.always))
        (msg := "maintainer trigger")
      TestM.assert (!d.preClaim) "an always role must not set pre_claim"
    TestM.assert ((role.promptTemplate.splitOn "claim_issue").length > 1)
      "the maintainer template must tell the agent to claim before working"
    for p in ["manage_issues", "work_issues", "review_issues"] do
      TestM.assert (role.permissions.contains p) s!"maintainer needs {p}"

@[test]
def projectRoleOverridesGlobal : Test := do
  let outcome ← (withTempHome do
    let project := fixtureProject
    let global ← globalRolesDir
    writeRole global "worker" r#"{"name":"worker","permissions":["a"],"prompt_template":"GLOBAL"}"#
    let pdir ← projectRolesDir project.id
    writeRole pdir "worker" r#"{"name":"worker","permissions":["a","b"],"prompt_template":"PROJECT"}"#
    let r ← loadRole project.id "worker"
    return r.map (fun r => (r.promptTemplate, r.permissions)))
  TestM.assertEqual outcome (some ("PROJECT", ["a","b"])) (msg := "project file wins")

@[test]
def loadAllRolesMergesGlobalsThatArentShadowed : Test := do
  let names ← (withTempHome do
    let project := fixtureProject
    let global ← globalRolesDir
    let pdir ← projectRolesDir project.id
    writeRole global "planner"  r#"{"name":"planner","permissions":["manage_issues"],"prompt_template":"P"}"#
    writeRole global "reviewer" r#"{"name":"reviewer","permissions":["review_issues"],"prompt_template":"R"}"#
    -- Project shadows planner with a different impl, leaves reviewer untouched.
    writeRole pdir   "planner"  r#"{"name":"planner","permissions":["manage_issues","comment"],"prompt_template":"PP"}"#
    let rs ← loadAllRoles project.id
    return (rs.map (·.name)).qsort (· < ·))
  TestM.assertEqual names #["planner", "reviewer"] (msg := "merged set")

@[test]
def dispatcherSpawnsWorkerWhenOpenIssueAndCapAllows : Test := do
  let project := fixtureProject
  let issue := fixtureIssue 101 project (status := .open) (title := "do it")
  let role : Role :=
    { name := "implementor", permissions := ["work_issues", "create_pr"]
    , promptTemplate := "implement"
    , dispatch := some { trigger := .hasOpenIssues, max := 1, preClaim := true } }
  let result := dispatcherTick
    { activeByRole := {}, issues := #[issue], caps := [("implementor", 2)], roles := #[role] }
  TestM.assertEqual result.size 1 (msg := "exactly one spawn")
  match result[0]? with
  | some s =>
    TestM.assertEqual s.roleName "implementor" (msg := "role name")
    TestM.assert s.issueId.isSome  "spawn must bind to an issue"
  | none => TestM.fail "expected one spawn"

/-- A reviewer spawn has to carry the issue it is reviewing. The label-dispatcher takes an entry's
    repository and branch from the issue's own artifacts, so an unbound spawn has no target and is
    dropped — which silently meant reviewers were never dispatched there. -/
@[test]
def dispatcherBindsReviewerToInReviewIssue : Test := do
  let project := fixtureProject
  let issues := #[fixtureIssue 101 project .open]
  -- Awaiting review is no longer a status: the caller resolves it (open issue, unmerged PR
  -- attached) and hands the result in as `reviewable`.
  let reviewable := #[fixtureIssue 102 project .open]
  let role : Role :=
    { name := "reviewer", permissions := ["review_issues"]
    , promptTemplate := "review"
    , dispatch := some { trigger := .hasInReviewIssues, max := 1, preClaim := false } }
  let result := dispatcherTick
    { activeByRole := {}, issues, reviewable, caps := [("reviewer", 1)], roles := #[role] }
  TestM.assertEqual result.size 1 (msg := "exactly one reviewer spawn")
  match result[0]? with
  | some s =>
    TestM.assert s.issueId.isSome "reviewer spawn must bind to an issue"
    TestM.assertEqual (s.issueId.map (·.toString)) (some "102")
      (msg := "bound to the reviewable issue, not the one a worker would take")
  | none => TestM.fail "expected one spawn"

/-- No in-review issue means no reviewer, bound or otherwise. -/
@[test]
def dispatcherSkipsReviewerWithoutInReviewIssues : Test := do
  let project := fixtureProject
  let role : Role :=
    { name := "reviewer", permissions := ["review_issues"]
    , promptTemplate := "review"
    , dispatch := some { trigger := .hasInReviewIssues, max := 1 } }
  let result := dispatcherTick
    { activeByRole := {}, issues := #[fixtureIssue 101 project .open]
    , reviewable := #[], caps := [("reviewer", 1)], roles := #[role] }
  TestM.assert result.isEmpty "nothing awaiting review, so no reviewer"

@[test]
def dispatcherRespectsCap : Test := do
  let project := fixtureProject
  let issues := #[fixtureIssue 101 project .open, fixtureIssue 102 project .open]
  let role : Role :=
    { name := "implementor", permissions := []
    , promptTemplate := "x"
    , dispatch := some { trigger := .hasOpenIssues, max := 5 } }
  let active : Std.HashMap String Nat := ({} : Std.HashMap String Nat).insert "implementor" 2
  let count := (dispatcherTick
    { activeByRole := active, issues, caps := [("implementor", 2)], roles := #[role] }).size
  TestM.assertEqual count 0 (msg := "active==cap blocks spawn")

@[test]
def dispatcherIdleTriggerOnlyWhenNoWork : Test := do
  let project := fixtureProject
  let role : Role :=
    { name := "planner", permissions := ["manage_issues"]
    , promptTemplate := "plan"
    , dispatch := some { trigger := .idle, max := 1 } }
  let resEmpty := dispatcherTick
    { activeByRole := {}, issues := #[], caps := [("planner", 1)], roles := #[role] }
  let resWithOpen := dispatcherTick
    { activeByRole := {}, issues := #[fixtureIssue 101 project .open]
    , caps := [("planner", 1)], roles := #[role] }
  TestM.assertEqual resEmpty.size 1     (msg := "idle role spawns when no work")
  TestM.assertEqual resWithOpen.size 0  (msg := "idle role suppressed when open issues exist")

/-- The `always` trigger is the opposite of `idle`: it fires whatever the workload looks like,
    and never binds an issue. The agent chooses its own work and claims it through
    `claim_issue`, so there is nothing for the dispatcher to reserve up front. -/
@[test]
def dispatcherAlwaysTriggerSpawnsUnboundRegardlessOfWorkload : Test := do
  let project := fixtureProject
  let role : Role :=
    { name := "maintainer", permissions := ["manage_issues", "work_issues", "review_issues"]
    , promptTemplate := "drive the project"
    , dispatch := some { trigger := .always, max := 1 } }
  let inputs : List (Array Issue × Array Issue) :=
    [ (#[], #[])
    , (#[fixtureIssue 101 project .open], #[])
    , (#[], #[fixtureIssue 102 project .open])
    , (#[fixtureIssue 101 project .open], #[fixtureIssue 102 project .open]) ]
  for (issues, reviewable) in inputs do
    let result := dispatcherTick
      { activeByRole := {}, issues, reviewable, caps := [("maintainer", 1)], roles := #[role] }
    TestM.assertEqual result.size 1
      (msg := s!"always spawns with {issues.size} workable / {reviewable.size} reviewable")
    match result[0]? with
    | some s => TestM.assertEqual s.issueId none (msg := "always spawn must be unbound")
    | none   => TestM.fail "expected one spawn"

/-- The cap is the only thing throttling an `always` role, so it had better hold. -/
@[test]
def dispatcherAlwaysTriggerRespectsCap : Test := do
  let role : Role :=
    { name := "maintainer", permissions := []
    , promptTemplate := "x"
    , dispatch := some { trigger := .always, max := 5 } }
  let active : Std.HashMap String Nat := ({} : Std.HashMap String Nat).insert "maintainer" 2
  let count := (dispatcherTick
    { activeByRole := active, issues := #[], caps := [("maintainer", 2)], roles := #[role] }).size
  TestM.assertEqual count 0 (msg := "active==cap blocks an always spawn like any other")

/-- An unbound spawn must not consume an issue from the tick's `taken` set: it has not claimed
    anything yet, and reserving on its behalf would starve the bound roles for no reason. -/
@[test]
def dispatcherAlwaysTriggerDoesNotReserveAnIssue : Test := do
  let project := fixtureProject
  let maintainer : Role :=
    { name := "maintainer", permissions := [], promptTemplate := "x"
    , dispatch := some { trigger := .always, max := 1 } }
  let implementor : Role :=
    { name := "implementor", permissions := [], promptTemplate := "y"
    , dispatch := some { trigger := .hasOpenIssues, max := 1 } }
  let result := dispatcherTick
    { activeByRole := {}, issues := #[fixtureIssue 101 project .open]
    , caps := [("maintainer", 1), ("implementor", 1)]
    , roles := #[maintainer, implementor] }
  TestM.assertEqual result.size 2 (msg := "both roles spawn")
  let bound := result.filterMap (·.issueId)
  TestM.assertEqual (bound.map (·.toString)) #["101"]
    (msg := "the implementor still gets the only open issue; the maintainer took nothing")

@[test]
def dispatcherEmitsAtMostOnePerRolePerTick : Test := do
  let project := fixtureProject
  let issues := #[fixtureIssue 101 project .open, fixtureIssue 102 project .open, fixtureIssue 103 project .open]
  let role : Role :=
    { name := "implementor", permissions := []
    , promptTemplate := "x"
    , dispatch := some { trigger := .hasOpenIssues, max := 10 } }
  let count := (dispatcherTick
    { activeByRole := {}, issues, caps := [("implementor", 10)], roles := #[role] }).size
  TestM.assertEqual count 1 (msg := "≤1 spawn per role per tick (gradual ramp)")


/-- The comment thread reaches an agent only through the prompt for worker roles: reading it needs
    a tool call the agent has to know to make, and a rejection lives nowhere else now that there
    is no rejected status. -/
@[test]
def renderSubstitutesIssueComments : Test := do
  let vars : RenderVars :=
    { projectId := "9", projectName := "P", instructions := ""
    , issueId := some "57", issueTitle := some "t"
    , issueComments := some "  reviewer at 2026-01-01 [review: requestChanges]\n    fix the proof" }
  let out := render "thread:\n{{issue_comments}}" vars
  TestM.assert ((out.splitOn "fix the proof").length > 1) "comment body substituted"
  -- Absent thread renders empty rather than leaving the placeholder visible.
  let noComments : RenderVars := { projectId := "1", projectName := "P", instructions := "" }
  TestM.assertEqual (render "[{{issue_comments}}]" noComments) "[]"
    (msg := "no thread renders empty")

/-- The context notes reach an agent through the prompt for the same reason the thread does, and
    with one more: taxis folds them away, so an agent that does not know they exist will
    rediscover whatever the last one already worked out. -/
@[test]
def renderSubstitutesIssueContext : Test := do
  let vars : RenderVars :=
    { projectId := "9", projectName := "P", instructions := ""
    , issueId := some "57", issueTitle := some "t"
    , issueContext := some "  [12] Repro\n    Fails only with --jobs 1" }
  let out := render "notes:\n{{issue_context}}" vars
  TestM.assert ((out.splitOn "Fails only with").length > 1) "note body substituted"
  let noNotes : RenderVars := { projectId := "1", projectName := "P", instructions := "" }
  TestM.assertEqual (render "[{{issue_context}}]" noNotes) "[]"
    (msg := "no notes render empty")

/-- Every dispatch path has to pass the notes through `renderVarsFor`, and each one passes them
    as an optional argument that defaults to `none` — so a caller that forgets loses them
    silently, rendering the block its template declares as empty forever. -/
@[test]
def renderVarsForCarriesTheNotesItIsGiven : Test := do
  let issue : Issue :=
    { id := ⟨57⟩, projectId := ⟨9⟩, title := "t", description := "d", status := .open
    , createdAt := "2026-01-01T00:00:00Z", updatedAt := "2026-01-01T00:00:00Z" }
  let vars := renderVarsFor (fixtureProject 9) (some issue) ""
    (comments := some "thread") (context := some "notes")
  TestM.assertEqual (vars.issueContext.getD "-") "notes"
  TestM.assertEqual (vars.issueComments.getD "-") "thread"

@[test]
def shippedWorkerTemplatesCarryTheThread : Test := do
  for name in ["implementor", "reviewer"] do
    let raw ← IO.FS.readFile s!"examples/projects/roles/{name}.json"
    match Json.parse raw >>= FromJson.fromJson? (α := Role) with
    | .error e => TestM.fail s!"{name}.json: {e}"
    | .ok role =>
      TestM.assert ((role.promptTemplate.splitOn "{{issue_comments}}").length > 1)
        s!"the shipped {name} template must carry the issue comment thread"
      TestM.assert ((role.promptTemplate.splitOn "{{issue_context}}").length > 1)
        s!"the shipped {name} template must carry the issue's context notes"

/-! ## When an issue can be worked on

    `workableIssues` is the whole rule for the project-dispatcher: open, no open children, no open
    dependencies. It is applied over every issue in the project, because deciding it from a set
    already narrowed to open issues cannot tell "done" from "absent" — which is exactly how issues
    with dependencies came to be blocked forever. -/

private def workableIds (issues : Array Issue) : List String :=
  ((workableIssues issues).map (·.id.toString)).toList

@[test]
def openDependencyBlocksWork : Test := do
  let p := fixtureProject
  let issues := #[fixtureIssue 101 p .open, fixtureIssue 102 p .open (dependencies := #[⟨101⟩])]
  TestM.assertEqual (workableIds issues) ["101"]
    (msg := "102 waits on an open 101")

@[test]
def closedDependencyReleasesWork : Test := do
  let p := fixtureProject
  let done := #[fixtureIssue 101 p .completed, fixtureIssue 102 p .open (dependencies := #[⟨101⟩])]
  TestM.assertEqual (workableIds done) ["102"] (msg := "a completed dependency releases")
  -- Abandoning is a decision the work will not happen, so it must not strand what follows.
  let dropped := #[fixtureIssue 101 p .abandoned, fixtureIssue 102 p .open (dependencies := #[⟨101⟩])]
  TestM.assertEqual (workableIds dropped) ["102"] (msg := "an abandoned dependency releases")

@[test]
def openChildBlocksWork : Test := do
  let p := fixtureProject
  let parent := fixtureIssue 101 p .open
  let child  := { fixtureIssue 102 p .open with parentId := some ⟨101⟩ }
  TestM.assertEqual (workableIds #[parent, child]) ["102"]
    (msg := "the parent is a container while its child is open")
  let doneChild := { fixtureIssue 102 p .completed with parentId := some ⟨101⟩ }
  TestM.assertEqual (workableIds #[parent, doneChild]) ["101"]
    (msg := "and becomes workable once the child closes")

/-- Both conditions at once, which is the rule as stated: workable means no open children *and*
    no open dependencies. -/
@[test]
def bothConditionsMustHold : Test := do
  let p := fixtureProject
  let blocker := fixtureIssue 100 p .open
  let parent  := fixtureIssue 101 p .open (dependencies := #[⟨100⟩])
  let child   := { fixtureIssue 102 p .open with parentId := some ⟨101⟩ }
  -- 101 has both an open child and an open dependency; only the leaf 102 and the leaf 100 qualify.
  TestM.assertEqual (workableIds #[blocker, parent, child]) ["100", "102"]
    (msg := "only issues clear on both counts")

/-- A dependency the caller cannot see does not block. Blocking on an unknown id would strand the
    dependent permanently, which is the worse failure. -/
@[test]
def invisibleDependencyDoesNotBlock : Test := do
  let p := fixtureProject
  TestM.assertEqual (workableIds #[fixtureIssue 102 p .open (dependencies := #[⟨999⟩])]) ["102"]
    (msg := "an id outside the set is treated as satisfied")

/-! ## Decision reporting

    `dispatcherDecisions` reports a verdict for every role the listener names, and `dispatcherTick`
    is just the spawns among them — so the log lines and the behaviour cannot drift apart. -/

@[test]
def everyNamedRoleGetsAVerdict : Test := do
  let p := fixtureProject
  let reviewer : Role :=
    { name := "reviewer", permissions := [], promptTemplate := "r"
    , dispatch := some { trigger := .hasInReviewIssues, max := 1 } }
  let ds := dispatcherDecisions
    { activeByRole := {}, issues := #[], reviewable := #[]
    , caps := [("reviewer", 1), ("ghost", 1), ("implementor", 0)], roles := #[reviewer] }
  TestM.assertEqual (ds.map (·.roleName)).toList ["reviewer", "ghost", "implementor"]
    (msg := "a verdict per named role, including ones that cannot run")
  TestM.assert (ds.any fun d => match d.outcome with | .nothingToReview => true | _ => false)
    "reviewer with nothing to review reports why"
  TestM.assert (ds.any fun d => match d.outcome with | .roleMissing => true | _ => false)
    "a cap naming a role with no file reports that"
  TestM.assert (ds.any fun d => match d.outcome with | .notEnabled => true | _ => false)
    "a zero cap reports that auto-dispatch is off"

/-- A reviewer is dispatched from `reviewable`, never from `issues`. This is the wiring that broke
    twice: a caller that builds the input without `reviewable` silently gets no reviewers, because
    the field defaults to empty and nothing else complains. -/
@[test]
def reviewerComesFromReviewableNotIssues : Test := do
  let p := fixtureProject
  let reviewer : Role :=
    { name := "reviewer", permissions := [], promptTemplate := "r"
    , dispatch := some { trigger := .hasInReviewIssues, max := 1 } }
  let withReviewable := dispatcherTick
    { activeByRole := {}, issues := #[fixtureIssue 101 p .open]
    , reviewable := #[fixtureIssue 102 p .open], caps := [("reviewer", 1)], roles := #[reviewer] }
  TestM.assertEqual (withReviewable.map (·.issueId.map (·.toString))).toList [some "102"]
    (msg := "bound to the reviewable issue")
  -- Omitting `reviewable` must yield nothing, not fall back to `issues`.
  let withoutIt := dispatcherTick
    { activeByRole := {}, issues := #[fixtureIssue 101 p .open]
    , caps := [("reviewer", 1)], roles := #[reviewer] }
  TestM.assert withoutIt.isEmpty "no reviewable set means no reviewer, never a worker issue"

/-- A completed or closed project is dispatched nothing, whatever the trigger. The `idle` planner
    is the case that matters: with no issues and nothing in review it is otherwise always due, so
    a finished project kept getting a planner every tick. -/
@[test]
def finishedProjectDispatchesNothing : Test := do
  let planner : Role :=
    { name := "planner", permissions := [], promptTemplate := "p"
    , dispatch := some { trigger := .idle, max := 1 } }
  let maintainer : Role :=
    { name := "maintainer", permissions := [], promptTemplate := "m"
    , dispatch := some { trigger := .always, max := 1 } }
  let input : DispatcherInput :=
    { issues := #[], caps := [("planner", 1), ("maintainer", 1)], roles := #[planner, maintainer] }
  TestM.assertEqual (dispatcherTick input).size 2
    (msg := "an open project with nothing in flight gets its planner and its maintainer")
  let finished := { input with projectFinished := true }
  TestM.assert (dispatcherTick finished).isEmpty "a finished project gets neither"
  let ds := dispatcherDecisions finished
  TestM.assert (ds.all fun d => match d.outcome with | .projectFinished => true | _ => false)
    "every role says why it was skipped"
  TestM.assert (ds.all fun d => (renderDecision d).contains "completed or closed")
    "and the log line names the reason"

@[test]
def projectIsFinishedWhenItsAnchorIsCompletedOrClosed : Test := do
  TestM.assertEqual (projectStatusOf .open) .open (msg := "an open anchor is an open project")
  TestM.assertEqual (projectStatusOf .completed) .completed (msg := "completed reads as completed")
  TestM.assertEqual (projectStatusOf .closed) .abandoned (msg := "closed reads as abandoned")
  let p := fixtureProject
  TestM.assert (!p.isFinished) "a project is open by default"
  TestM.assert { p with status := .completed }.isFinished "a completed project is finished"
  TestM.assert { p with status := .abandoned }.isFinished "so is a closed one"

/-! ## Review routing

`dispositionOf` and `splitForDispatch` are the pure halves of the reviewer/implementor split;
the impure half is the two network calls that establish their inputs. -/

@[test]
def dispositionRoutesEachCaseToOneRole : Test := do
  TestM.assertEqual (Listener.dispositionOf (anyUnmerged := true) (requestsChanges := false))
    Listener.ReviewDisposition.awaitingReview
    (msg := "an unreviewed pull request is a reviewer's")
  TestM.assertEqual (Listener.dispositionOf (anyUnmerged := true) (requestsChanges := true))
    Listener.ReviewDisposition.changesRequested
    (msg := "a rejection sends it back to an implementor, not round to another reviewer")
  TestM.assertEqual (Listener.dispositionOf (anyUnmerged := false) (requestsChanges := false))
    Listener.ReviewDisposition.merged
    (msg := "a landed PR still needs the decide_issue complete call")
  -- A stale rejection on an issue whose PR has since merged must not resurrect it as work.
  TestM.assertEqual (Listener.dispositionOf (anyUnmerged := false) (requestsChanges := true))
    Listener.ReviewDisposition.merged
    (msg := "merge wins over an older change request")

@[test]
def splitForDispatchKeepsTheSetsDisjoint : Test := do
  -- The regression: an issue awaiting review is `.open`, so it satisfies the structural
  -- workable test too and was offered to both roles. The implementor is evaluated first
  -- (caps sort alphabetically), took it, and the reviewer was never dispatched.
  let p := fixtureProject
  let awaiting := fixtureIssue 101 p .open
  let rework   := fixtureIssue 102 p .open
  let landed   := fixtureIssue 103 p .open
  let plain    := fixtureIssue 104 p .open
  let (workable, reviewable) := Listener.splitForDispatch
    #[awaiting, rework, landed, plain]
    #[ (awaiting, .awaitingReview), (rework, .changesRequested), (landed, .merged) ]
  TestM.assertEqual (workable.map (·.id.toString)).toList ["102", "104"]
    (msg := "an implementor gets the rejected issue and the one with no PR")
  TestM.assertEqual (reviewable.map (·.id.toString)).toList ["101", "103"]
    (msg := "a reviewer gets the unreviewed and the landed one")
  let overlap := workable.filter (fun w => (reviewable.map (·.id.val)).contains w.id.val)
  TestM.assert overlap.isEmpty "the two sets must never share an issue"

/-- A proposal to complete an issue without a PR puts it in front of a reviewer exactly as a PR
    does — and only while it is open, as for a PR: a claimed issue is still someone's work. -/
@[test]
def aProposalAwaitsAReviewer : Test := do
  let p := fixtureProject
  let plain := fixtureIssue 301 p .open
  let proposed := { fixtureIssue 302 p .open with proposedComplete := true }
  let withPr := { fixtureIssue 303 p .open with
    attachedPRs := #[{ repo := { owner := "o", name := "r" }, number := 1, branch := "b" }] }
  let claimed := { fixtureIssue 304 p .claimed with proposedComplete := true }
  TestM.assert (!plain.awaitsReviewer) "an issue with neither is an implementor's"
  TestM.assert proposed.awaitsReviewer "a proposal without a PR is a reviewer's"
  TestM.assert withPr.awaitsReviewer "as is an unmerged PR"
  TestM.assert (!claimed.awaitsReviewer) "but not while the issue is claimed"
  let (workable, reviewable) := Listener.splitForDispatch #[plain, proposed]
    #[(proposed, .proposedComplete)]
  TestM.assertEqual (workable.map (·.id.toString)).toList ["301"]
    (msg := "the proposed issue is taken away from the implementor")
  TestM.assertEqual (reviewable.map (·.id.toString)).toList ["302"]
    (msg := "and handed to the reviewer")

@[test]
def splitForDispatchLeavesStructuralExclusionsAlone : Test := do
  -- A container with a PR of its own is reviewable even though it is not workable — the
  -- reviewable set is not a subset of the workable one, so the split must not assume it is.
  let p := fixtureProject
  let container := fixtureIssue 201 p .open
  let (workable, reviewable) := Listener.splitForDispatch #[] #[(container, .awaitingReview)]
  TestM.assert workable.isEmpty "nothing structurally workable stays that way"
  TestM.assertEqual (reviewable.map (·.id.toString)).toList ["201"]
    (msg := "and the container is still reviewed")

end OrchestraTest.ProjectRole
