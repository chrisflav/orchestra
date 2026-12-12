import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra
open Orchestra.Listener
open Lean (Json)

/-!
# A listener's poll, in a fake world

`pollSource` decides which GitHub items and taxis issues become events: who may trigger one, which
comments carry the trigger, which pull request still needs a reviewer, how many agents a role may
have. It used to run `gh` and read taxis itself, so none of that could be tested short of a real
repository and a real tracker. Here it runs in `Fake.M` (`OrchestraTest.Fake`): GitHub answers
from a table of endpoints and records what was read and reacted to, taxis is a list of issues, and
the roles are values. The last section tests `dispatchPrepared`, the daemon's concert dispatch.
-/

namespace OrchestraTest.ListenerPoll

/-- 2026-07-24T00:00:00Z. -/
private def t0 : Int := 1784851200

private def json (s : String) : Json := (Json.parse s).toOption.getD .null

private def repoA : Repository := { owner := "o", name := "a" }
private def repoB : Repository := { owner := "o", name := "b" }
private def entryA : RepoEntry := { upstream := repoA, fork := { owner := "f", name := "a" } }
private def entryB : RepoEntry := { upstream := repoB, fork := { owner := "f", name := "b" } }

private def blank : ListenerState := { lastChecked := "", processedIds := #[] }

private def say (line : String) : Fake.M Unit := logLine s!"say:{line}"

private def noShell (_ : String) (_ : List String) : Fake.M String :=
  throwThe IO.Error (IO.userError "no shell here")

private def poll (source : SourceConfig) (state : ListenerState := blank)
    (users : List String := []) (shell := noShell) :
    Fake.M (Array (String × List (String × String)) × Option (Array String)) :=
  pollSource source state say shell users

private def runFake (x : Fake.M α) (w : Fake.World := { epoch := t0 }) :
    TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

private def ids (r : Option (Array (String × List (String × String)) × Option (Array String))) :
    List String :=
  (r.map fun (evs, _) => evs.toList.map (·.1)).getD []

private def var (r : Option (Array (String × List (String × String)) × Option (Array String)))
    (i : Nat) (k : String) : Option String :=
  r.bind fun (evs, _) => evs[i]?.bind fun (_, vars) => vars.lookup k

/-! ## GitHub sources -/

private def issuesOf (repo : Repository) : String :=
  s!"/repos/{repo}/issues?state=open&per_page=100"

@[test]
def poll_githubIssuesAuthorisesTriggersAndSkipsPullRequests : Test := do
  let w : Fake.World := { epoch := t0, gitHubPages := [
    (issuesOf repoA, json r#"[
      {"number": 1, "user": {"login": "alice"}, "title": "t1", "body": "please /go"},
      {"number": 2, "user": {"login": "mallory"}, "body": "/go"},
      {"number": 3, "user": {"login": "alice"}, "body": "/go", "pull_request": {}},
      {"number": 4, "user": {"login": "alice"}, "body": "no trigger"},
      {"number": 5, "user": {"login": "alice"}, "body": "/go"}]"#),
    (issuesOf repoB, json r#"[{"number": 1, "user": {"login": "alice"}, "body": "/go"}]"#)] }
  let state := { blank with processedIds := #["o/a:5"] }
  let (r, w) ← runFake (poll (.githubIssues [entryA, entryB] [] "/go" []) state ["alice"]) w
  TestM.assertEqual (ids r) ["o/a:1", "o/b:1"]
    (msg := "an outsider, a pull request, a body without the trigger and a processed one are not")
  TestM.assertEqual (var r 0 "title") (some "t1")
  TestM.assertEqual (var r 1 "fork") (some "f/b")
  TestM.assertEqual (w.gitHubGets.toList.map (toString ·.1)) ["o/a", "o/b"]
    (msg := "each repository is read with its own PAT")
  -- The global list applies when the source names none; an empty one lets everyone in.
  let (r, _) ← runFake (poll (.githubIssues [entryA] [] "/go" []) state ["mallory"]) w
  TestM.assertEqual (ids r) ["o/a:2"]
  let (r, _) ← runFake (poll (.githubIssues [entryA] [] "/go" []) state) w
  TestM.assertEqual (ids r) ["o/a:1", "o/a:2"]

@[test]
def poll_githubCommentsReactsOnlyToWhatItTakes : Test := do
  let comments : SourceConfig := .githubComments [entryA] [] "/go" ["alice"]
  -- The first tick only sets the cursor: no history is replayed, and nothing is read.
  let (r, w) ← runFake (poll comments)
  TestM.assertEqual (ids r) []
  TestM.assertEqual w.gitHubGets.size 0
  let since := "2026-07-23T00:00:00Z"
  let w : Fake.World := { epoch := t0, gitHubPages := [
    (s!"/repos/o/a/issues/comments?since={since}&per_page=100&direction=asc", json r#"[
      {"id": 10, "user": {"login": "alice"}, "body": "do /go", "issue_url": "https://x/issues/7"},
      {"id": 11, "user": {"login": "mallory"}, "body": "/go"},
      {"id": 13, "user": {"login": "alice"}, "body": "no trigger"}]"#),
    (s!"/repos/o/a/pulls/comments?since={since}&per_page=100&direction=asc", json r#"[
      {"id": 12, "user": {"login": "alice"}, "body": "/go", "pull_request_url": "https://x/pulls/8"}]"#)] }
  let (r, w) ← runFake (poll comments { blank with lastChecked := since }) w
  TestM.assertEqual (ids r) ["o/a:10", "o/a:inline:12"]
  TestM.assertEqual (var r 0 "issue_number") (some "7")
  TestM.assertEqual (var r 1 "inline_comment_id") (some "12")
  TestM.assertEqual (w.reactions.toList.map fun (r, c, i) => s!"{r} {c} {i}") ["o/a 10 false", "o/a 12 true"]
    (msg := "only the comments taken get a 🚀, an inline one on the pull request's endpoint")

@[test]
def poll_githubCommentsSurvivesARefusedReaction : Test := do
  let since := "2026-07-23T00:00:00Z"
  let endpoint := s!"/repos/o/a/issues/comments?since={since}&per_page=100&direction=asc"
  let page := json r#"[{"id": 10, "user": {"login": "alice"}, "body": "/go"}]"#
  let w : Fake.World :=
    { epoch := t0, reactionFailure := some "secondary rate limit", gitHubPages := [(endpoint, page)] }
  let (r, w) ← runFake (poll (.githubComments [entryA] [] "/go" []) { blank with lastChecked := since }) w
  TestM.assertEqual (ids r) ["o/a:10"] (msg := "the 🚀 is best effort")
  TestM.assertEqual w.reactions.size 0

@[test]
def poll_githubLabelsReFiresWhenALabelComesBack : Test := do
  let source : SourceConfig := .githubLabels [entryA] ["ready"] "all" []
  let page (items : String) : Fake.World :=
    { epoch := t0, gitHubPages := [(s!"{issuesOf repoA}&labels=ready", json items)] }
  let state := { blank with processedIds := #["o/a:1", "o/a:2"] }
  -- #2 lost its label: nothing fires, and #2 is forgotten.
  let (r, _) ← runFake (poll source state)
    (page r#"[{"number": 1, "labels": [{"name": "ready"}]}]"#)
  TestM.assertEqual (ids r) []
  TestM.assertEqual (r.bind (·.2)) (some #["o/a:1"])
  -- The label is back: #2 fires again.
  let (r, _) ← runFake (poll source { blank with processedIds := #["o/a:1"] })
    (page r#"[{"number": 1, "labels": [{"name": "ready"}]},
              {"number": 2, "labels": [{"name": "ready"}, {"name": "x"}]}]"#)
  TestM.assertEqual (ids r) ["o/a:2"]
  TestM.assertEqual (var r 0 "matched_labels") (some "ready")
  TestM.assertEqual (r.bind (·.2)) (some #["o/a:1", "o/a:2"])

@[test]
def poll_githubLabelCountAsksForWhatIsMissing : Test := do
  let w : Fake.World := { epoch := t0, gitHubPages := [(s!"{issuesOf repoA}&labels=todo",
    json r#"[{"number": 1}, {"number": 2, "pull_request": {}}]"#)] }
  let (r, _) ← runFake (poll (.githubLabelCount [entryA] ["todo"] 3 "issues")) w
  TestM.assertEqual (ids r) [""]
  TestM.assertEqual (var r 0 "count") (some "1")
  TestM.assertEqual (var r 0 "needed") (some "2")
  -- An unreachable GitHub reads as no items at all, so it asks for the whole cap.
  let (r, _) ← runFake (poll (.githubLabelCount [entryA] ["todo"] 3 "issues"))
    { w with gitHubFailure := some "down" }
  TestM.assertEqual (var r 0 "needed") (some "3")

@[test]
def poll_shellSourceHandsOverItsTrimmedOutput : Test := do
  let shell (out : String) (cmd : String) (args : List String) : Fake.M String := do
    logLine s!"ran {cmd} {args}"
    return out
  let (r, w) ← runFake (poll (.shell "check" ["-q"]) (shell := shell "  ready \n"))
  TestM.assertEqual (ids r) [""]
  TestM.assertEqual (var r 0 "output") (some "ready")
  TestM.assertEqual w.log.toList ["ran check [-q]"]
  let (r, _) ← runFake (poll (.shell "check" []) (shell := shell " \n"))
  TestM.assertEqual (ids r) [] (msg := "no output, no event")

/-! ## The project dispatcher -/

private def pid : Taxis.IssueId := { val := 100 }

private def issue (n : Int64) (prs : Array Project.PRRef := #[]) : Project.Issue :=
  { id := { val := n }, projectId := pid, title := s!"issue {n}", description := ""
    attachedPRs := prs, createdAt := "", updatedAt := "" }

private def pr (n : Nat) : Project.PRRef := { repo := repoA, number := n, branch := s!"b{n}" }

private def role (name : String) (trigger : Project.RoleTrigger) : Project.Role :=
  { name, permissions := [], promptTemplate := "", dispatch := some { trigger } }

private def changesRequested (n : Int64) : Int64 × Array Orchestra.Taxis.Comment :=
  (n, #[{ id := { val := 1 }, issueId := { val := n }, body := "no", review := some .requestChanges
          createdAt := { epochSeconds := 0 }, updatedAt := { epochSeconds := 0 } }])

/-- A project with one plain issue (101), one awaiting review whose thread cannot be read (102),
    one sent back for changes (103) and one whose pull request has merged (104). -/
private def tracker : Fake.World :=
  { epoch := t0
    projects := #[{ id := pid, name := "p", createdAt := "" }]
    issues := #[issue 101, issue 102 #[pr 2], issue 103 #[pr 3], issue 104 #[pr 4]]
    issueComments := [changesRequested 103, (104, #[])]
    mergedPrs := [(repoA, 4)]
    globalRoles := #[role "implementer" .hasOpenIssues, role "reviewer" .hasInReviewIssues] }

private def spawns (r : Option (Array (String × List (String × String)) × Option (Array String))) :
    List (String × String) :=
  (r.map fun (evs, _) => evs.toList.map fun (_, vars) =>
    ((vars.lookup "role_name").getD "", (vars.lookup "issue_id").getD "")).getD []

@[test]
def poll_projectDispatcherRoutesEachIssueToOneRole : Test := do
  let caps := [("implementer", 2), ("reviewer", 2)]
  let (r, w) ← runFake (poll (.projectDispatcher pid caps)) tracker
  TestM.assertEqual (spawns r) [("implementer", "101"), ("reviewer", "102")]
  -- What decided it: the review split of each issue that carries a pull request.
  TestM.assert (w.log.any (·.startsWith
    "say:[dispatcher] project 100: 4 issues, 2 workable (of which 1 sent back for changes), \
2 awaiting review")) "the tick's summary is said"
  TestM.assertEqual w.gitHubGets.size 0 (msg := "merge state is asked, nothing else is read")
  -- With the reviewer's issue taken by one already running, the next tick binds the other.
  let busy : Queue.QueueEntry :=
    { id := "q1", createdAt := "2026-07-23T00:00:00Z", repo := none, prompt := ""
      projectId := some pid, role := some "implementer" }
  let (r, w) ← runFake (do Queue.saveEntry busy; poll (.projectDispatcher pid [("implementer", 1)]))
    tracker
  TestM.assertEqual (spawns r) [] (msg := "a role at its cap is not dispatched")
  TestM.assert (w.log.any (·.endsWith "skip: 1 active, cap 1")) "and the cap is said"

@[test]
def poll_projectDispatcherUnreachableGitHubSendsToAReviewer : Test := do
  let (r, _) ← runFake (poll (.projectDispatcher pid [("reviewer", 3), ("implementer", 3)]))
    { tracker with gitHubFailure := some "down" }
  -- 104 cannot be told merged, so it is awaiting review, ahead of nothing being lost.
  TestM.assertEqual (spawns r) [("reviewer", "102"), ("implementer", "101")]

@[test]
def poll_projectDispatcherAProjectsOwnRoleShadowsAGlobalOne : Test := do
  let own := { role "implementer" .hasOpenIssues with dispatch := none }
  let (r, w) ← runFake (poll (.projectDispatcher pid [("implementer", 2)]))
    { tracker with projectRoles := [(100, #[own])] }
  TestM.assertEqual (spawns r) []
  TestM.assert (w.log.any (·.endsWith "manual-spawn only")) "the project's own role decided"

@[test]
def poll_projectDispatcherAFinishedProjectReadsNoIssues : Test := do
  let w := { tracker with projects := #[{ id := pid, name := "p", createdAt := "", status := .completed }] }
  let (r, w) ← runFake (poll (.projectDispatcher pid [("implementer", 2)])) w
  TestM.assertEqual (spawns r) []
  TestM.assertEqual w.taxisReads.toList ["project"]
  TestM.assert (w.log.any (·.endsWith "skip: the project is completed or closed")) "said"

@[test]
def poll_projectDispatcherAMissingProjectIsLoggedAndSkipped : Test := do
  let (r, w) ← runFake (poll (.projectDispatcher { val := 7 } [("implementer", 2)])) tracker
  TestM.assertEqual (spawns r) []
  TestM.assertEqual w.log.toList ["[dispatcher] project 7 not found; skipping"]

/-! ## The label dispatcher -/

@[test]
def poll_labelDispatcherAnUnknownLabelIsLoggedAndSkipped : Test := do
  let (r, w) ← runFake (poll (.labelDispatcher "nope" [("implementer", 1)] false false)) tracker
  TestM.assertEqual (spawns r) []
  TestM.assertEqual w.log.toList
    ["[dispatcher] label 'nope' does not exist on the taxis instance; skipping"]

@[test]
def poll_labelDispatcherBindsTheWorkToItsTarget : Test := do
  let target : Project.RepoTarget := { repo := repoB, branch := "main" }
  let sets : Project.LabelDispatchSets :=
    { work := #[(issue 101, target)], reviewable := #[(issue 102 #[pr 2], target)], gaps := #[]
      roots := #[], openByRoot := {} }
  let (r, _) ← runFake (poll (.labelDispatcher "go" [("implementer", 1), ("reviewer", 1)] false false))
    { tracker with labelSets := [("go", sets)] }
  TestM.assertEqual (spawns r) [("implementer", "101"), ("reviewer", "102")]
  TestM.assertEqual (var r 0 "target_repo") (some "o/b")
  TestM.assertEqual (var r 1 "target_branch") (some "main")

/-! ## A dispatch prepared before it is counted

The daemon's concert dispatch reads and parses a workflow file and records the run before it
starts it, inside a `catch` that reports a workflow that cannot be loaded. -/

private def name : String := "watch"

private def oneAnHour : List RateLimit := [{ max := 1, windowSeconds := 3600 }]

private def cfg : ListenerConfig :=
  { source := .shell "x" [], action := { promptTemplate := "" }, rateLimits := oneAnHour }

private def pollOf (ids : List String) (_ : ListenerState) :
    Fake.M (Array (String × List (String × String)) × Option (Array String)) :=
  return (ids.toArray.map fun i => (i, []), none)

private def started (w : Fake.World) : List String :=
  (w.log.filterMap fun l => if l.startsWith "started " then some (l.drop 8).toString else none).toList

/-- The concert dispatch as the daemon makes it: prepare, and start once counted. -/
private def concertDispatch (eventId : String) (_ : List (String × String)) :
    StateT TickState Fake.M Unit :=
  dispatchPrepared name oneAnHour
    (prepare := do
      if eventId == "bad" then throwThe IO.Error (IO.userError "no such workflow")
      return some (logLine s!"started {eventId}"))
    (onError := fun e => logLine s!"failed to load workflow: {e}")

/-- The shape it had before: the count inside the `catch`, ahead of the start. -/
private def countedInsideTheCatch (eventId : String) (_ : List (String × String)) :
    StateT TickState Fake.M Unit := do
  try
    noteDispatch name oneAnHour
    logLine s!"started {eventId}"
  catch e : IO.Error =>
    logLine s!"failed to load workflow: {e}"

private def stateIn (w : Fake.World) : ListenerState :=
  match Fake.run (loadListenerState name) w with
  | (.ok s, _) => s
  | _ => { lastChecked := "?", processedIds := #[] }

@[test]
def dispatchPrepared_aStampThatCannotBeWrittenLosesNoEvent : Test := do
  -- The write of the first stamp fails; the store is back for the next tick.
  let w : Fake.World := { epoch := t0, failListenerWrites := 1 }
  let (r, w1) := Fake.run (runTick name cfg say (pollOf ["a", "b"]) concertDispatch) w
  TestM.assert (match r with | .error _ => true | .ok _ => false) "the tick throws"
  TestM.assertEqual (started w1) [] (msg := "nothing is started that was not counted")
  TestM.assertEqual (stateIn w1).processedIds #[]
  let (_, w2) ← runFake (do Fake.advance 60; runTick name cfg say (pollOf ["a", "b"]) concertDispatch)
    { w1 with log := #[] }
  TestM.assertEqual (started w2) ["a"] (msg := "the next tick starts it, and holds the rest")
  TestM.assertEqual (stateIn w2).processedIds #["a"]
  TestM.assertEqual (stateIn w2).dispatches.size 1
  -- Before: the failure was caught with the stamp rolled back and reported as a workflow that
  -- would not load, and the tick went on with a count that disagreed with the store. `a` was
  -- marked processed without ever starting.
  let (_, old) := Fake.run (runTick name cfg say (pollOf ["a", "b"]) countedInsideTheCatch) w
  TestM.assertEqual (started old) ["b"]
  TestM.assertEqual (stateIn old).processedIds #["a", "b"] (msg := "the old shape lost `a`")

@[test]
def dispatchPrepared_aFailedPreparationIsReportedAndNotCounted : Test := do
  let (_, w) ← runFake (runTick name cfg say (pollOf ["bad", "a", "b"]) concertDispatch)
  TestM.assertEqual (started w) ["a"] (msg := "the window of one is spent on the first start")
  TestM.assert (w.log.any (·.startsWith "failed to load workflow: no such workflow")) "reported"
  TestM.assertEqual (stateIn w).dispatches.size 1
  TestM.assertEqual (stateIn w).processedIds #["bad", "a"]
    (msg := "a workflow that cannot be loaded is not offered again; the held event is")

/-- The concert dispatch as the daemon makes it since the run is recorded with the start
    (`dispatchConcert`). -/
private def recordedConcertDispatch (eventId : String) (_ : List (String × String)) :
    StateT TickState Fake.M Unit :=
  dispatchConcert name oneAnHour
    (prepare := return some ({ id := s!"run-{eventId}", startedAt := "" },
      logLine s!"started {eventId}"))
    (onError := fun e => logLine s!"failed to load workflow: {e}")

/-- The shape it had before: the run recorded while preparing, ahead of the count. -/
private def recordedWhilePreparing (eventId : String) (_ : List (String × String)) :
    StateT TickState Fake.M Unit :=
  dispatchPrepared name oneAnHour
    (prepare := do
      Queue.saveConcertRun { id := s!"run-{eventId}", startedAt := "" }
      return some (logLine s!"started {eventId}"))
    (onError := fun e => logLine s!"failed to load workflow: {e}")

@[test]
def dispatchConcert_aStampThatCannotBeWrittenLeavesNoRunBehind : Test := do
  let w : Fake.World := { epoch := t0, failListenerWrites := 1 }
  let (_, w1) := Fake.run (runTick name cfg say (pollOf ["a"]) recordedConcertDispatch) w
  TestM.assertEqual w1.concertRuns.size 0 (msg := "nothing recorded that was not started")
  let (_, w2) ← runFake (do Fake.advance 60; runTick name cfg say (pollOf ["a"]) recordedConcertDispatch)
    { w1 with log := #[] }
  TestM.assertEqual (w2.concertRuns.map (·.id)) #["run-a"] (msg := "the next tick records it")
  TestM.assertEqual (w2.concertRuns.map (·.status)) #["running"]
  TestM.assertEqual (started w2) ["a"]
  -- Before: the run was recorded, the count failed, and nothing ever started it.
  let (_, old) := Fake.run (runTick name cfg say (pollOf ["a"]) recordedWhilePreparing) w
  TestM.assertEqual (old.concertRuns.map (·.status)) #["running"]
  TestM.assertEqual (started old) [] (msg := "the old shape left a run nobody would finish")

/-! ## `PollT`: a PAT per repository -/

/-- Commands that answer with the token they were handed, and log it. -/
private def echoing : GitHub.PollCommands Fake.M where
  get endpoint token := do
    logLine s!"get {endpoint} as {token}"
    return some (Json.str token)
  react repo commentId token _ := logLine s!"react {repo} {commentId} as {token}"
  merged token repo number := do
    logLine s!"merged {repo}#{number} as {token}"
    return token == "pat-b"

@[test]
def pollT_eachRepositoryIsReadWithItsOwnPat : Test := do
  let patFor (r : Repository) : String :=
    if r == repoA then "pat-a" else if r == repoB then "pat-b" else ""
  let reads : PollT Fake.M (Option Json × Bool × Bool) :=
    letI := echoing.instPoll
    do
      let got ← gitHubGet repoA "/repos/o/a/issues"
      reactRocket repoB 5 false
      let mergedA ← prMerged repoA 1
      let mergedB ← prMerged repoB 2
      let _ ← gitHubGet { owner := "x", name := "y" } "/repos/x/y/issues"
      return (got, mergedA, mergedB)
  let (r, w) ← runFake (withPats patFor reads)
  TestM.assert (r.map (·.1) == some (some (Json.str "pat-a"))) "repoA is read with its PAT"
  TestM.assert (r.map (·.2) == some (false, true)) "each merge is asked with its own PAT"
  TestM.assertEqual w.log.toList
    ["get /repos/o/a/issues as pat-a", "react o/b 5 as pat-b", "merged o/a#1 as pat-a",
     "merged o/b#2 as pat-b", "get /repos/x/y/issues as "]
    (msg := "a repository with no PAT is read with none")

end OrchestraTest.ListenerPoll
