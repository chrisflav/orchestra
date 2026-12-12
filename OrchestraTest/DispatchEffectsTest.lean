import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra

/-!
# Building the entries a dispatch queues, against the fake world

A role dispatched by a project's listener, a merger queued when an issue is approved and a
reviewer queued when a pull request is attached each build a queue entry: where the task pushes,
its id and timestamp, its prompt. That needed the GitHub App's key, a reachable taxis and a
running database before (`docs/effects.md`, §5.7). Here the App, taxis, the id source, the clock
and the queue are the fake world's, so a test can say which repositories the App may push to and
see what was asked and what was queued.
-/

namespace OrchestraTest.DispatchEffects

/-- 2026-07-24T00:00:00Z. -/
private def t0 : Int := 1784851200

private def target : Repository := { owner := "up", name := "widget" }

private def pid : Taxis.IssueId := { val := 100 }

private def project : Project.Project :=
  { id := pid, name := "p", createdAt := ""
    defaultTarget := some { repo := target, branch := "main" } }

private def issue : Project.Issue :=
  { id := { val := 101 }, projectId := pid, title := "fix it", description := ""
    createdAt := "", updatedAt := "" }

private def role : Project.Role :=
  { name := "implementer", permissions := ["create_pr"], priority := 30
    promptTemplate := "{{issue_title}}|{{target_repo}}|{{issue_comments}}|{{issue_context}}" }

private def cfg (org : Option String := some "forks") : AppConfig :=
  { appId := 1, privateKeyPath := "", defaultOrganization := org }

private def runFake (x : Fake.M α) (w : Fake.World) : TestM (Option α × Fake.World) := do
  match Fake.run x w with
  | (.ok a, w')    => return (some a, w')
  | (.error e, w') =>
    TestM.fail s!"the fake run threw: {e}"
    return (none, w')

private def again : Orchestra.Taxis.Comment :=
  { id := { val := 1 }, issueId := { val := 101 }, body := "again", authorName := some "ann"
    createdAt := { epochSeconds := 0 }, updatedAt := { epochSeconds := 0 } }

private def world : Fake.World :=
  { epoch := t0, issueComments := [(101, #[again])], contextNotes := [(101, "tried X")] }

private def noEntry (e : Option (Option Queue.QueueEntry)) : TestM Unit :=
  match e with
  | some none => pure ()
  | _ => TestM.fail "an entry was built"

/-! ## `Listener.buildRoleEntry` -/

@[test]
def buildRoleEntry_aWritableTargetIsWorkedOnDirectly : Test := do
  let (e, w) ← runFake (Listener.buildRoleEntry (cfg) project role (some issue))
    { world with pushAccess := [(target, some true)] }
  let some (some e) := e | TestM.fail "no entry"; return
  TestM.assertEqual e.id "id-100001"
  TestM.assertEqual e.createdAt "2026-07-24T00:00:00Z" (msg := "stamped from the clock")
  TestM.assert (e.repo.map (fun r => r.upstream == target && r.fork == target) == some true)
    "pushes to the target itself"
  TestM.assertEqual e.prompt "fix it|up/widget|ann: again|tried X"
    (msg := "the thread and the context notes are in the prompt")
  TestM.assertEqual e.priority 30
  TestM.assertEqual e.role (some "implementer")
  TestM.assertEqual w.forksMade.size 0 (msg := "nothing forked")
  TestM.assertEqual w.queueEntries.size 0 (msg := "building queues nothing")

@[test]
def buildRoleEntry_anUnwritableTargetIsForkedIntoTheOrganisation : Test := do
  let (e, w) ← runFake (Listener.buildRoleEntry (cfg) project role (some issue)) world
  let some (some e) := e | TestM.fail "no entry"; return
  TestM.assert (e.repo.map (fun r => r.upstream == target && r.fork.toString == "forks/widget")
    == some true) "pushes to the fork, pull requests land in the target"
  TestM.assertEqual (w.forksMade.map (·.2)) #["forks"]

@[test]
def buildRoleEntry_nothingToPushToMintsNothingAndReadsNothing : Test := do
  -- No organisation to fork into: no entry, no id spent, no taxis read.
  let (e, w) ← runFake (Listener.buildRoleEntry (cfg none) project role (some issue)) world
  noEntry e
  TestM.assertEqual w.idsMinted 0
  TestM.assertEqual w.taxisReads #[]
  -- No target at all: GitHub is not asked either.
  let (e, w) ← runFake (Listener.buildRoleEntry (cfg) { project with defaultTarget := none }
    role (some issue)) world
  noEntry e
  TestM.assertEqual w.pushProbes.size 0

@[test]
def buildRoleEntry_anUnboundRoleReadsNoThread : Test := do
  let (e, w) ← runFake (Listener.buildRoleEntry (cfg) project role none)
    { world with pushAccess := [(target, some true)] }
  let some (some e) := e | TestM.fail "no entry"; return
  TestM.assertEqual e.prompt "|||"
  TestM.assertEqual e.issueId none
  TestM.assertEqual w.taxisReads #[]

/-! ## The merger and the reviewer an issue's verdict queues -/

private def pr : Project.PRRef := { repo := target, number := 7, branch := "b7" }

@[test]
def enqueueMerger_isQueuedOnlyWhereTheAppCanPush : Test := do
  let merge := TaskRunner.enqueueMergerImpl pid issue.id pr
  let (r, w) ← runFake merge { epoch := t0, pushAccess := [(target, some true)] }
  TestM.assertEqual r (some (.ok "id-100001"))
  let (e, _) ← runFake (Queue.loadEntry "id-100001") w
  let some (some e) := e | TestM.fail "not queued"; return
  TestM.assertEqual e.backend (some "merger")
  TestM.assertEqual e.priority 100
  TestM.assertEqual e.createdAt "2026-07-24T00:00:00Z"
  TestM.assert (e.repo.map (fun r => r.upstream == target && r.fork == target) == some true)
    "the merger works in the pull request's own repository"
  TestM.assertEqual (w.queueEvents.map (·.actor)) #[some "daemon"]
  -- Cannot push, or cannot tell: refused with the reason, nothing queued, no fork asked for.
  let cases : List (Option Bool × String) :=
    [(some false, "cannot push to"), (none, "could not determine")]
  for (access, why) in cases do
    let (r, w) ← runFake merge { epoch := t0, pushAccess := [(target, access)] }
    match r with
    | some (.error e) => TestM.assert ((e.splitOn why).length > 1) s!"names the reason: {e}"
    | _ => TestM.fail "a merger was queued"
    TestM.assertEqual w.queueEntries.size 0
    TestM.assertEqual w.forksMade.size 0
    TestM.assertEqual w.idsMinted 0

@[test]
def enqueueReviewer_queuesAReadOnlyReviewOfThePullRequest : Test := do
  let (r, w) ← runFake (TaskRunner.enqueueReviewerImpl project issue.id pr
    { promptTemplate := "review {{repo}}#{{pr_number}}" }) { epoch := t0 }
  TestM.assertEqual r (some (.ok "id-100001"))
  let (e, _) ← runFake (Queue.loadEntry "id-100001") w
  let some (some e) := e | TestM.fail "not queued"; return
  TestM.assertEqual e.prompt "review up/widget#7"
  TestM.assert e.readOnly "read-only"
  TestM.assertEqual e.tools (some ["review_issues", "comment", "get_pr_comments"])
  TestM.assertEqual e.issueNumber (some 7)
  TestM.assertEqual w.pushProbes.size 0 (msg := "a reviewer never asks where to push")

end OrchestraTest.DispatchEffects
