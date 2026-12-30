import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Orchestra
open Orchestra.Listener
open Lean (Json)

/-!
# A listener's poll, in a fake world

`pollSource` decides which GitHub items become events: who may trigger one, which comments carry
the trigger, how many items a label count asks for. It used to run `gh` itself, so none of that
could be tested short of a real repository. Here it runs in `Fake.M` (`OrchestraTest.Fake`):
GitHub answers from a table of endpoints and records what was read and reacted to. The last
section tests `dispatchPrepared`, the daemon's concert dispatch, and `dispatchEntry`, its
single-task dispatch.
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
  pollSource source state shell users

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
  -- The global list applies when the source names none; `*` lets everyone in, and an empty
  -- one nobody.
  let (r, _) ← runFake (poll (.githubIssues [entryA] [] "/go" []) state ["mallory"]) w
  TestM.assertEqual (ids r) ["o/a:2"]
  let (r, _) ← runFake (poll (.githubIssues [entryA] [] "/go" ["*"]) state) w
  TestM.assertEqual (ids r) ["o/a:1", "o/a:2"]
  let (r, _) ← runFake (poll (.githubIssues [entryA] [] "/go" []) state) w
  TestM.assertEqual (ids r) [] (msg := "an empty list admits nobody")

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

/-- What an agent posts through the `comment` tool carries `GitHub.agentCommentMarker`, and no
    listener takes it — even when it is posted as an authorized user, which the PAT's owner
    usually is. A person's comment beside it still is. -/
@[test]
def poll_skipsCommentsAnAgentPosted : Test := do
  let since := "2026-07-23T00:00:00Z"
  let marked := (GitHub.markAgentComment "done, /go again").replace "\n" "\\n"
  let w : Fake.World := { epoch := t0, gitHubPages := [
    (s!"/repos/o/a/issues/comments?since={since}&per_page=100&direction=asc", json s!"[
      \{\"id\": 10, \"user\": \{\"login\": \"alice\"}, \"body\": \"{marked}\"},
      \{\"id\": 11, \"user\": \{\"login\": \"alice\"}, \"body\": \"/go\"}]"),
    (s!"/repos/o/a/pulls/comments?since={since}&per_page=100&direction=asc", json "[]")] }
  let (r, w) ← runFake (poll (.githubComments [entryA] [] "/go" ["alice"])
    { blank with lastChecked := since }) w
  TestM.assertEqual (ids r) ["o/a:11"] (msg := "the agent's comment is skipped, the person's is not")
  TestM.assertEqual w.reactions.size 1 (msg := "and the skipped one gets no 🚀")

/-- An unmarked comment by the PAT's own account (an agent posting with `gh api`, say) is not taken
    under `"*"`; it is when `authorized_users` names that account. -/
@[test]
def poll_skipsThePatOwnerUnlessListed : Test := do
  let since := "2026-07-23T00:00:00Z"
  let w : Fake.World := { epoch := t0, patOwner := some "Orchestra-Bot", gitHubPages := [
    (s!"/repos/o/a/issues/comments?since={since}&per_page=100&direction=asc", json r#"[
      {"id": 10, "user": {"login": "orchestra-bot"}, "body": "/go",
       "created_at": "2026-07-23T10:00:00Z"},
      {"id": 11, "user": {"login": "alice"}, "body": "/go"}]"#),
    (s!"/repos/o/a/pulls/comments?since={since}&per_page=100&direction=asc", json "[]")] }
  let state := { blank with lastChecked := since }
  let (r, _) ← runFake (poll (.githubComments [entryA] [] "/go" ["*"]) state) w
  TestM.assertEqual (ids r) ["o/a:11"] (msg := "`*` does not admit the PAT's account")
  let (r, _) ← runFake (poll (.githubComments [entryA] [] "/go" ["orchestra-bot", "alice"]) state) w
  TestM.assertEqual (ids r) ["o/a:10", "o/a:11"] (msg := "naming it does")

/-- A queue entry on `repo`, queued at `createdAt`, in `status`. -/
private def queued (id : String) (repo : Repository) (createdAt : String)
    (status : Queue.QueueStatus) : Store.QueueEntryRow :=
  Queue.QueueEntry.toRow {
    id, createdAt, status, prompt := "work"
    repo := some { upstream := repo, fork := { owner := "f", name := repo.name } } }

/-- A recorded status change of entry `entryId` at `changedAt`. -/
private def changed (n : Int) (entryId changedAt status : String) : Store.QueueEntryEventRow :=
  { id := n, entry_id := entryId, changed_at := changedAt, status, actor := none, reason := none }

/-- When `authorized_users` names the PAT's account, what that account wrote while a task on the
    same upstream was queued or running — two minutes either side — is still not a trigger; what
    it wrote outside every such window is, and nobody else's comment is held back. -/
@[test]
def poll_skipsWhatThePatAccountWroteWhileATaskRan : Test := do
  let since := "2026-07-23T00:00:00Z"
  let comment (id : Nat) (login at_ : String) : String :=
    s!"\{\"id\": {id}, \"user\": \{\"login\": \"{login}\"}, \"body\": \"/go\", \"created_at\": \"{at_}\"}"
  let page := "[" ++ ", ".intercalate [
    comment 10 "orchestra-bot" "2026-07-23T10:15:00Z",   -- during the task
    comment 11 "orchestra-bot" "2026-07-23T10:31:30Z",   -- after it, inside the margin
    comment 12 "orchestra-bot" "2026-07-23T11:00:00Z",   -- after it
    comment 13 "orchestra-bot" "2026-07-23T09:57:00Z",   -- before it was queued
    comment 14 "alice" "2026-07-23T10:15:00Z",           -- someone else, during it
    comment 15 "orchestra-bot" "2026-07-23T13:00:00Z",   -- while a task on o/b runs
    comment 16 "orchestra-bot" "not a time"] ++ "]"
  let w : Fake.World := {
    epoch := t0, patOwner := some "Orchestra-Bot", gitHubPages := [
      (s!"/repos/o/a/issues/comments?since={since}&per_page=100&direction=asc", json page),
      (s!"/repos/o/a/pulls/comments?since={since}&per_page=100&direction=asc", json "[]")]
    queueEntries := #[queued "e1" repoA "2026-07-23T10:00:00Z" .done,
                      queued "e2" repoB "2026-07-23T12:00:00Z" .running]
    queueEvents := #[changed 1 "e1" "2026-07-23T10:00:00Z" "pending",
                     changed 2 "e1" "2026-07-23T10:01:00Z" "running",
                     changed 3 "e1" "2026-07-23T10:30:00Z" "done"] }
  let source : SourceConfig := .githubComments [entryA] [] "/go" ["orchestra-bot", "alice"]
  let (r, w') ← runFake (poll source { blank with lastChecked := since }) w
  TestM.assertEqual (ids r) ["o/a:12", "o/a:13", "o/a:14", "o/a:15"]
    (msg := "the account's comments inside the task's window, or at no readable time, are not taken")
  TestM.assertEqual w'.reactions.size 4 (msg := "and the held-back ones get no 🚀")
  -- A task still running holds the window open, however long ago it was queued.
  let open_ := queued "e3" repoA "2026-07-20T00:00:00Z" .running
  let w := { w with queueEntries := w.queueEntries.push open_ }
  let (r, _) ← runFake (poll source { blank with lastChecked := since }) w
  TestM.assertEqual (ids r) ["o/a:14"]

/-- The same rule for an issue the PAT's account opened, by its `created_at`, and a review, by its
    `submitted_at`. -/
@[test]
def poll_skipsIssuesAndReviewsThePatAccountWroteWhileATaskRan : Test := do
  let tasks : Fake.World := {
    epoch := t0, patOwner := some "orchestra-bot"
    queueEntries := #[queued "e1" repoA "2026-07-23T10:00:00Z" .pending] }
  let w := { tasks with gitHubPages := [(issuesOf repoA, json r#"[
      {"number": 1, "user": {"login": "orchestra-bot"}, "body": "/go",
       "created_at": "2026-07-23T10:05:00Z"},
      {"number": 2, "user": {"login": "orchestra-bot"}, "body": "/go",
       "created_at": "2026-07-23T09:00:00Z"}]"#)] }
  let (r, _) ← runFake (poll (.githubIssues [entryA] [] "/go" ["orchestra-bot"])) w
  TestM.assertEqual (ids r) ["o/a:2"]
  let w := { tasks with gitHubPages := [
    (s!"/repos/o/a/pulls?state=open&per_page=100", json r#"[{"number": 3}]"#),
    (s!"/repos/o/a/pulls/3/reviews?per_page=100", json r#"[
      {"id": 7, "state": "COMMENTED", "user": {"login": "orchestra-bot"}, "body": "/go",
       "submitted_at": "2026-07-23T10:05:00Z"},
      {"id": 8, "state": "COMMENTED", "user": {"login": "orchestra-bot"}, "body": "/go",
       "submitted_at": "2026-07-23T09:00:00Z"}]"#)] }
  let (r, _) ← runFake (poll (.githubPrReviews [entryA] [] "/go" ["orchestra-bot"])) w
  TestM.assertEqual (ids r) ["o/a:8"]

/-- The events page of an item that `login` labelled `ready` at `at_`. -/
private def labelledBy (login at_ : String) : String :=
  s!"[\{\"event\": \"labeled\", \"label\": \{\"name\": \"ready\"}, \
\"actor\": \{\"login\": \"{login}\"}, \"created_at\": \"{at_}\"}]"

/-- `issues/comments?since=` answers comments by their last update, so an edit brings an old
    comment back. The PAT's account editing its own comment during a task holds it back as if it
    were written then; anyone's edited comment is held back while a task on the upstream is
    open, and taken once none is. The held-back comments are logged. -/
@[test]
def poll_holdsBackCommentsEditedDuringATask : Test := do
  let since := "2026-07-23T00:00:00Z"
  let comment (id : Nat) (login created updated : String) : String :=
    s!"\{\"id\": {id}, \"user\": \{\"login\": \"{login}\"}, \"body\": \"/go\", \
\"created_at\": \"{created}\", \"updated_at\": \"{updated}\"}"
  let page := "[" ++ ", ".intercalate [
    comment 10 "orchestra-bot" "2026-07-23T08:00:00Z" "2026-07-23T10:15:00Z", -- edited in e1
    comment 11 "orchestra-bot" "2026-07-23T08:00:00Z" "2026-07-23T08:00:30Z", -- not edited
    comment 12 "alice" "2026-07-23T08:00:00Z" "2026-07-23T10:15:00Z"] ++ "]"
  let pages := [
      (s!"/repos/o/a/issues/comments?since={since}&per_page=100&direction=asc", json page),
      (s!"/repos/o/a/pulls/comments?since={since}&per_page=100&direction=asc", json "[]")]
  let ended : Fake.World := {
    epoch := t0, patOwner := some "orchestra-bot", gitHubPages := pages
    queueEntries := #[queued "e1" repoA "2026-07-23T10:00:00Z" .done]
    queueEvents := #[changed 1 "e1" "2026-07-23T10:00:00Z" "pending",
                     changed 2 "e1" "2026-07-23T10:30:00Z" "done"] }
  let source : SourceConfig := .githubComments [entryA] [] "/go" ["orchestra-bot", "alice"]
  let (r, w') ← runFake (poll source { blank with lastChecked := since }) ended
  TestM.assertEqual (ids r) ["o/a:11", "o/a:12"]
    (msg := "the account's edit inside the task's window holds its comment back; alice's edit, with no task open, does not")
  TestM.assert (w'.log.any fun l => (l.splitOn "o/a:10").length > 1 && (l.splitOn "PAT's account").length > 1)
    (msg := s!"the held-back comment is logged: {w'.log}")
  let e2 := queued "e2" repoA "2026-07-23T12:00:00Z" .running
  let running := { ended with queueEntries := ended.queueEntries.push e2 }
  let (r, w') ← runFake (poll source { blank with lastChecked := since }) running
  TestM.assertEqual (ids r) ["o/a:11"] (msg := "while a task is open, nobody's edited comment is taken")
  TestM.assert (w'.log.any fun l => (l.splitOn "o/a:12").length > 1 && (l.splitOn "edited").length > 1)
    (msg := s!"{w'.log}")
  -- An edit on a task on another upstream does not count.
  let e2 := queued "e2" repoB "2026-07-23T12:00:00Z" .running
  let elsewhere := { ended with queueEntries := ended.queueEntries.push e2 }
  let (r, _) ← runFake (poll source { blank with lastChecked := since }) elsewhere
  TestM.assertEqual (ids r) ["o/a:11", "o/a:12"]

/-- A task that waited on the queue for days before it ran still covers what was written while
    it ran: the entries looked at are found by their status changes, not by their queueing. -/
@[test]
def poll_holdsBackWhatALongQueuedTaskWrote : Test := do
  let w : Fake.World := {
    epoch := t0, patOwner := some "orchestra-bot"
    gitHubPages := [(issuesOf repoA, json r#"[
      {"number": 1, "user": {"login": "orchestra-bot"}, "body": "/go",
       "created_at": "2026-07-23T10:15:00Z"}]"#)]
    queueEntries := #[queued "e1" repoA "2026-07-19T10:00:00Z" .done]
    queueEvents := #[changed 1 "e1" "2026-07-19T10:00:00Z" "pending",
                     changed 2 "e1" "2026-07-23T10:00:00Z" "running",
                     changed 3 "e1" "2026-07-23T10:30:00Z" "done"] }
  let (r, _) ← runFake (poll (.githubIssues [entryA] [] "/go" ["orchestra-bot"])) w
  TestM.assertEqual (ids r) []
  -- Held back for good: marked processed, so later ticks do not weigh (and log) it again.
  TestM.assertEqual (r.bind (·.2)) (some #["o/a:1"])

/-- A label listener decides by the labelling event: an old issue the PAT's account labels while
    a task runs is not a trigger, though the issue was written long before; the same label from
    someone else is. When the events cannot be read, the item waits for a later tick. -/
@[test]
def poll_githubLabelsHoldsBackALabelThePatAccountAddedDuringATask : Test := do
  let item := json r#"[{"number": 1, "user": {"login": "alice"}, "labels": [{"name": "ready"}],
    "created_at": "2026-07-01T09:00:00Z", "updated_at": "2026-07-23T10:15:00Z"}]"#
  let base : Fake.World := {
    epoch := t0, patOwner := some "orchestra-bot"
    queueEntries := #[queued "e1" repoA "2026-07-23T10:00:00Z" .done]
    queueEvents := #[changed 1 "e1" "2026-07-23T10:00:00Z" "pending",
                     changed 2 "e1" "2026-07-23T10:30:00Z" "done"] }
  let withEvents (events : String) : Fake.World := { base with gitHubPages := [
    (s!"{issuesOf repoA}&labels=ready", item),
    ("/repos/o/a/issues/1/events?per_page=100", json events)] }
  let source : SourceConfig := .githubLabels [entryA] ["ready"] "all" ["alice"]
  let (r, w') ← runFake (poll source) (withEvents (labelledBy "orchestra-bot" "2026-07-23T10:15:00Z"))
  TestM.assertEqual (ids r) [] (msg := "labelled by the PAT's account during the task")
  TestM.assertEqual (r.bind (·.2)) (some #["o/a:1"]) (msg := "and settled while the label stays")
  TestM.assert (w'.log.any fun l => (l.splitOn "o/a:1").length > 1) (msg := s!"{w'.log}")
  let (r, _) ← runFake (poll source) (withEvents (labelledBy "orchestra-bot" "2026-07-23T12:00:00Z"))
  TestM.assertEqual (ids r) ["o/a:1"] (msg := "labelled by it after the task")
  let (r, _) ← runFake (poll source) (withEvents (labelledBy "alice" "2026-07-23T10:15:00Z"))
  TestM.assertEqual (ids r) ["o/a:1"] (msg := "labelled by someone else during the task")
  let (r, _) ← runFake (poll source) (withEvents "[]")
  TestM.assertEqual (ids r) []
    (msg := "no labelling event on record: the item's `updated_at` stands in, as the PAT's account's")
  let (r, _) ← runFake (poll source) { base with gitHubPages := [(s!"{issuesOf repoA}&labels=ready", item)] }
  TestM.assertEqual (ids r) [] (msg := "events unreadable")
  TestM.assertEqual (r.bind (·.2)) (some #[]) (msg := "and not settled: a later tick decides")

@[test]
def markAgentComment_isIdempotentAndRecognised : Test := do
  let once := GitHub.markAgentComment "hello"
  TestM.assert (GitHub.isAgentComment once)
  TestM.assertEqual (GitHub.markAgentComment once) once (msg := "marked once only")
  TestM.assert (!GitHub.isAgentComment "hello") (msg := "an unmarked comment is a person's")

@[test]
def poll_githubCommentsSurvivesARefusedReaction : Test := do
  let since := "2026-07-23T00:00:00Z"
  let endpoint := s!"/repos/o/a/issues/comments?since={since}&per_page=100&direction=asc"
  let page := json r#"[{"id": 10, "user": {"login": "alice"}, "body": "/go"}]"#
  let w : Fake.World :=
    { epoch := t0, reactionFailure := some "secondary rate limit", gitHubPages := [(endpoint, page)] }
  let (r, w) ← runFake (poll (.githubComments [entryA] [] "/go" ["*"]) { blank with lastChecked := since }) w
  TestM.assertEqual (ids r) ["o/a:10"] (msg := "the 🚀 is best effort")
  TestM.assertEqual w.reactions.size 0

@[test]
def poll_githubLabelsReFiresWhenALabelComesBack : Test := do
  let source : SourceConfig := .githubLabels [entryA] ["ready"] "all" ["*"]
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

/-- A labelled item the PAT's own account opened (an agent's, say) does not fire under `"*"`; it
    does when `authorized_users` names that account. -/
@[test]
def poll_githubLabelsSkipsThePatOwnerUnlessListed : Test := do
  let w : Fake.World := { epoch := t0, patOwner := some "Orchestra-Bot", gitHubPages := [
    (s!"{issuesOf repoA}&labels=ready", json r#"[
      {"number": 1, "user": {"login": "orchestra-bot"}, "labels": [{"name": "ready"}],
       "created_at": "2026-07-23T10:00:00Z"},
      {"number": 2, "user": {"login": "alice"}, "labels": [{"name": "ready"}]}]"#),
    ("/repos/o/a/issues/1/events?per_page=100", json (labelledBy "alice" "2026-07-23T10:00:00Z")),
    ("/repos/o/a/issues/2/events?per_page=100", json (labelledBy "alice" "2026-07-23T10:00:00Z"))] }
  let (r, _) ← runFake (poll (.githubLabels [entryA] ["ready"] "all" ["*"])) w
  TestM.assertEqual (ids r) ["o/a:2"] (msg := "`*` does not admit the PAT's account")
  let (r, _) ← runFake (poll (.githubLabels [entryA] ["ready"] "all" ["orchestra-bot", "alice"])) w
  TestM.assertEqual (ids r) ["o/a:1", "o/a:2"] (msg := "naming it does")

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

/-- The single-task dispatch as the daemon makes it: a fresh entry per event, counted and then
    queued (`dispatchEntry`). -/
private def entryDispatch (eventId : String) (_ : List (String × String)) :
    StateT TickState Fake.M Unit := do
  let id ← freshId
  dispatchEntry name oneAnHour { id, createdAt := "", repo := none, prompt := s!"handle {eventId}" }

/-- The shape it had before: queued, then counted. -/
private def queuedBeforeCounted (eventId : String) (_ : List (String × String)) :
    StateT TickState Fake.M Unit := do
  let id ← freshId
  Queue.saveEntry ({ id, createdAt := "", repo := none, prompt := s!"handle {eventId}" } : Queue.QueueEntry)
  noteDispatch name oneAnHour

@[test]
def dispatchEntry_aStampThatCannotBeWrittenQueuesNothingTwice : Test := do
  let w : Fake.World := { epoch := t0, failListenerWrites := 1 }
  let (_, w1) := Fake.run (runTick name cfg say (pollOf ["a"]) entryDispatch) w
  TestM.assertEqual w1.queueEntries.size 0 (msg := "nothing queued that was not counted")
  let (_, w2) ← runFake (do Fake.advance 60; runTick name cfg say (pollOf ["a"]) entryDispatch) w1
  TestM.assertEqual (w2.queueEntries.map (·.prompt)) #["handle a"]
    (msg := "the next tick queues it, once")
  TestM.assertEqual (stateIn w2).processedIds #["a"]
  TestM.assertEqual (stateIn w2).dispatches.size 1
  -- Before: the entry was queued, the count failed, and the next tick queued the event again.
  let (_, old1) := Fake.run (runTick name cfg say (pollOf ["a"]) queuedBeforeCounted) w
  let (_, old2) := Fake.run (do Fake.advance 60; runTick name cfg say (pollOf ["a"]) queuedBeforeCounted)
    old1
  TestM.assertEqual (old2.queueEntries.map (·.prompt)) #["handle a", "handle a"]
    (msg := "the old shape queued `a` twice")

/-! ## `PollT`: a PAT per repository -/

/-- Commands that answer with the token they were handed, and log it. -/
private def echoing : GitHub.PollCommands Fake.M where
  get endpoint token := do
    logLine s!"get {endpoint} as {token}"
    return some (Json.str token)
  react repo commentId token _ := logLine s!"react {repo} {commentId} as {token}"
  login _ := pure none

@[test]
def pollT_eachRepositoryIsReadWithItsOwnPat : Test := do
  let patFor (r : Repository) : String :=
    if r == repoA then "pat-a" else if r == repoB then "pat-b" else ""
  let reads : PollT Fake.M (Option Json) :=
    letI := echoing.instPoll
    do
      let got ← gitHubGet repoA "/repos/o/a/issues"
      reactRocket repoB 5 false
      let _ ← gitHubGet { owner := "x", name := "y" } "/repos/x/y/issues"
      return got
  let (r, w) ← runFake (withPats patFor reads)
  TestM.assert (r == some (some (Json.str "pat-a"))) "repoA is read with its PAT"
  TestM.assertEqual w.log.toList
    ["get /repos/o/a/issues as pat-a", "react o/b 5 as pat-b",
     "get /repos/x/y/issues as "]
    (msg := "a repository with no PAT is read with none")

end OrchestraTest.ListenerPoll
