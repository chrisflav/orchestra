import OrchestraTest.TestM
import Orchestra

open Orchestra
open Lean (Json ToJson FromJson)

/-!
# The records survive the round trip through the database

A record store is only as good as what comes back out of it, and the way this one can go wrong is
narrow and specific: a field that has no column, a column read into the wrong field, an enumeration
whose name does not round-trip, a list stored as NULL and read back as absent. So the two big
records are written out with *every* optional field set and every default overridden, saved, loaded
and compared whole — a field that got lost on the way has nowhere to hide in that comparison.

Beside that: the write is an upsert and not a second row; the listings come back in the order the
callers rely on, ties broken the way the old in-memory sort broke them; a row this build cannot
read costs that row and no more; the declared schema and the migrations agree; and the legacy
import carries a directory over exactly once.
-/

namespace OrchestraTest.StoreTest

private def withTempData (act : IO α) : IO α := Orchestra.withTempData "store" act

/-! ## Records with nothing left at its default -/

/-- A task record with every optional field set, every default overridden, and a budget that
    only survives as a float — `0.1` is not representable, so a column that rounded or reprinted
    it would come back different. -/
private def fullTask : TaskStore.TaskRecord := {
  id            := "t-full"
  createdAt     := "2026-09-13T10:04:12Z"
  repo          := some { upstream := { owner := "acme", name := "widgets" }
                          fork     := { owner := "bot",  name := "widgets" } }
  mode          := .pr
  prompt        := "rewrite the parser\nwith a second line"
  goal          := some "the suite is green"
  sessionId     := some "sess-1"
  status        := .unfinished
  continuesFrom := some "t-earlier"
  series        := some "parser"
  backend       := some "claude"
  model         := some "opus"
  agent         := some "reviewer"
  systemPrompt  := some "system.md"
  prependPrompt := some "prepend.md"
  budget        := some 0.1
  priority      := 7
  identity      := some "ada"
  kleisToken    := some "{{ada_token}}"
  kleisSpec     := some "secretary"
  kleisRoleSpec := some "worker"
  kleisNarrow   := ["mail: only read", "caldav: only read"]
  number        := some 42
}

/-- A queue entry with the same treatment: every option set, every list non-empty, both JSON
    payloads present, and a spawn policy that is not the empty one. -/
private def fullEntry : Queue.QueueEntry := {
  id                 := "q-full"
  createdAt          := "2026-09-13T10:04:12Z"
  status             := .running
  repo               := some { upstream := { owner := "acme", name := "widgets" }
                               fork     := { owner := "bot",  name := "widgets" } }
  mode               := .pr
  prompt             := "rewrite the parser"
  goal               := some "the suite is green"
  agent              := some "reviewer"
  systemPrompt       := some "system.md"
  prependPrompt      := some "prepend.md"
  backend            := some "claude"
  model              := some "opus"
  continuesFrom      := some "t-earlier"
  series             := some "parser"
  taskId             := some "t-full"
  slot               := some 3
  configPath         := some "/etc/orchestra.json"
  budget             := some 0.1
  memory             := .project
  identity           := some "ada"
  kleisToken         := some "{{ada_token}}"
  kleisSpec          := some "secretary"
  kleisRoleSpec      := some "worker"
  kleisNarrow        := ["mail: only read"]
  authSource         := some "primary"
  resolvedAuthSource := some "spare"
  authSources        := ["primary", "spare"]
  authMode           := some .distribute
  tools              := some ["create_pr", "comment"]
  readOnly           := true
  priority           := 7
  concertStepKey     := some "step-3"
  concertId          := some "c-1"
  inputType          := .string
  outputType         := .list .string
  inputJson          := some (Json.str "go")
  outputJson         := some (Json.mkObj [("done", Json.bool true)])
  issueNumber        := some 42
  prLabels           := ["automated"]
  triageAddLabels    := ["needs-triage"]
  triageRemoveLabels := ["stale"]
  listenerName       := some "labels"
  spawnPolicy        := some { backends := ["claude"], models := ["opus"], tools := ["comment"]
                               repos := [{ repo := { owner := "acme", name := "widgets" } }]
                               maxTasks := 3, maxBudget := some 2.5
                               priority := 4, readOnly := some false }
  spawnedBy          := some "t-parent"
  number             := some 43
}

private def sameJson [ToJson α] (a b : α) : Bool :=
  (ToJson.toJson a).compress == (ToJson.toJson b).compress

@[test]
def aFullTaskRecordSurvivesTheRoundTrip : Test := do
  let loaded ← withTempData do
    TaskStore.saveTask fullTask
    TaskStore.loadTask "t-full"
  match loaded with
  | none   => TestM.fail "the record did not come back"
  | some r =>
    TestM.assert (sameJson r fullTask)
      s!"every field survives: got {(ToJson.toJson r).compress}"
    -- Spelled out as well as compared whole, so that a failure says which half went wrong.
    TestM.assert (r.budget == some 0.1) "the budget is the float that was written"
    TestM.assertEqual r.priority 7 (msg := "priority")
    TestM.assert (r.repo.isSome) "the repository pair came back"

@[test]
def runningAgentsAreCountedOnTheSourceThatRunsThem : Test := do
  let count ← withTempData do
    -- Resolved at claim from the pool: counted where it landed, with nothing asked for.
    Queue.saveEntry { id := "q-pooled", createdAt := "2026-10-10T00:00:00Z", prompt := "a", repo := none,
                      status := .running, resolvedAuthSource := some "spare" }
    -- Running from before the column existed: what it asked for is all there is to go by.
    Queue.saveEntry { id := "q-legacy", createdAt := "2026-10-10T00:00:01Z", prompt := "b", repo := none,
                      status := .running, authSource := some "primary" }
    -- Pinned to one source and resolved to another (an earlier build, or a pool named in the
    -- pin's place): the one it runs on is the one counted.
    Queue.saveEntry { id := "q-both", createdAt := "2026-10-10T00:00:03Z", prompt := "d", repo := none,
                      status := .running, authSource := some "primary",
                      resolvedAuthSource := some "third" }
    -- Pending, and asking for nothing in particular: not running anywhere yet.
    Queue.saveEntry { id := "q-waiting", createdAt := "2026-10-10T00:00:02Z", prompt := "c", repo := none,
                      resolvedAuthSource := some "spare" }
    Queue.runningPerAuthSource
  TestM.assertEqual (count "spare") 1 (msg := "the pooled entry, on the account it landed on")
  TestM.assertEqual (count "primary") 1 (msg := "the legacy entry, on the account it named")
  TestM.assertEqual (count "third") 1 (msg := "an entry with both, on the one it resolved to")

@[test]
def aFullQueueEntrySurvivesTheRoundTrip : Test := do
  let loaded ← withTempData do
    Queue.saveEntry fullEntry
    Queue.loadEntry "q-full"
  match loaded with
  | none   => TestM.fail "the entry did not come back"
  | some e =>
    TestM.assert (sameJson e fullEntry)
      s!"every field survives: got {(ToJson.toJson e).compress}"
    TestM.assert (e.authSources == ["primary", "spare"]) "the candidate sources came back"
    TestM.assert (e.authSource == some "primary" && e.resolvedAuthSource == some "spare")
      "the source asked for and the source that ran it come back apart"
    TestM.assert (e.tools == some ["create_pr", "comment"]) "the tool list came back"
    TestM.assert (e.spawnPolicy.isSome) "the spawn policy came back"
    TestM.assert (e.inputJson == some (Json.str "go")) "the task input came back"
    -- Not covered by the comparison above: `slot` is in neither JSON instance, so the whole-record
    -- check would pass on an entry that lost it. The column is what a continuation asks for to
    -- find the clone its predecessor left behind, and it has to survive a daemon restart.
    TestM.assertEqual e.slot (some 3) (msg := "the clone slot the entry ran in")

@[test]
def aConcertRunSurvivesTheRoundTrip : Test := do
  let run : Queue.ConcertRun := {
    id := "c-1", startedAt := "2026-09-13T10:04:12Z", status := .cancelled
    name := some "nightly", workflowFile := some "nightly.yaml"
    finishedAt := some "2026-09-13T11:00:00Z" }
  let loaded ← withTempData do
    Queue.saveConcertRun run
    Queue.loadConcertRun "c-1"
  match loaded with
  | none   => TestM.fail "the run did not come back"
  | some r => TestM.assert (sameJson r run) "every field survives"

/-! ## Numbers a column cannot hold

NaN and the infinities have no SQL literal, so the library's renderer refuses them and a save
carrying one throws with a syntax error — losing the whole record over a number nothing can act on
anyway. `toRow` maps them out on the way in. -/

/-- A budget that has gone non-finite still leaves a record that saves and comes back. -/
@[test]
def aNonFiniteNumberDoesNotCostTheRecord : Test := do
  let nan := (0.0 : Float) / 0.0
  let inf := (1.0 : Float) / 0.0
  let (task, entry, session) ← withTempData do
    TaskStore.saveTask { fullTask with budget := some nan }
    Queue.saveEntry { fullEntry with budget := some inf }
    Interactive.saveSession {
      id := "i-nan", createdAt := "2026-09-13T10:04:12Z"
      lastActivityAt := "2026-09-13T10:04:12Z"
      upstream := some { owner := "acme", name := "widgets" }
      fork := some { owner := "bot", name := "widgets" }
      budget := inf, costUsd := nan }
    pure (← TaskStore.loadTask "t-full", ← Queue.loadEntry "q-full",
          ← Interactive.loadSession "i-nan")
  match task, entry, session with
  | some t, some e, some s =>
    TestM.assert t.budget.isNone "an unusable budget is stored as no budget"
    TestM.assert e.budget.isNone "and the same on a queue entry"
    TestM.assert (s.budget == 0.0 && s.costUsd == 0.0)
      "a session's budget and cost are not optional, so an unusable one is zero"
  | _, _, _ =>
    TestM.fail "a non-finite number took the whole record down with it"

/-! ## A save replaces, and does not accumulate -/

@[test]
def savingTwiceLeavesOneRecord : Test := do
  let (all, status) ← withTempData do
    TaskStore.saveTask fullTask
    TaskStore.saveTask { fullTask with status := .completed }
    let all ← TaskStore.loadAllTasks
    pure (all, (← TaskStore.loadTask "t-full").map (·.status))
  TestM.assertEqual all.size 1 (msg := "one row, not two")
  TestM.assert (status == some .completed) "and it is the second write that stands"

@[test]
def savingAnEntryTwiceLeavesOneEntry : Test := do
  let (all, status) ← withTempData do
    Queue.saveEntry fullEntry
    Queue.saveEntry { fullEntry with status := .done }
    let all ← Queue.loadAllEntries
    pure (all, (← Queue.loadEntry "q-full").map (·.status))
  TestM.assertEqual all.size 1 (msg := "one row, not two")
  TestM.assert (status == some .done) "and it is the second write that stands"

/-! ## The order the listings come back in

Newest by `created_at`, with the id breaking ties — which is what `Time.sortNewestFirst` computed
in memory and what the `(created_at, id)` indexes are declared for. The tie matters: ids come from
a clock that restarts at boot, so ordering by id alone puts every pre-reboot record on top. -/

private def stampedTask (id stamp : String) : TaskStore.TaskRecord :=
  { id, createdAt := stamp, repo := none, prompt := "p" }

private def stampedEntry (id stamp : String) : Queue.QueueEntry :=
  { id, createdAt := stamp, repo := none, prompt := "p" }

@[test]
def tasksComeBackNewestFirst : Test := do
  let ids ← withTempData do
    TaskStore.saveTask (stampedTask "t-a" "2026-09-13T10:00:00Z")
    TaskStore.saveTask (stampedTask "t-c" "2026-09-13T09:00:00Z")
    TaskStore.saveTask (stampedTask "t-b" "2026-09-13T10:00:00Z")
    return (← TaskStore.loadAllTasks).map (·.id)
  TestM.assertEqual ids.toList ["t-b", "t-a", "t-c"]
    (msg := "newest first, id breaking the tie")

@[test]
def entriesComeBackNewestFirst : Test := do
  let ids ← withTempData do
    Queue.saveEntry (stampedEntry "q-a" "2026-09-13T10:00:00Z")
    Queue.saveEntry (stampedEntry "q-c" "2026-09-13T09:00:00Z")
    Queue.saveEntry (stampedEntry "q-b" "2026-09-13T10:00:00Z")
    return (← Queue.loadAllEntries).map (·.id)
  TestM.assertEqual ids.toList ["q-b", "q-a", "q-c"]
    (msg := "newest first, id breaking the tie")

/-! ## A row this build cannot read -/

/-- A status name orchestra does not know — what a newer version writing a new state would leave
    behind. The listing loses that row and nothing else; refusing the whole listing would mean one
    such row hiding the entire history. -/
@[test]
def anUnreadableRowIsSkippedNotFatal : Test := do
  let (all, direct) ← withTempData do
    TaskStore.saveTask (stampedTask "t-good" "2026-09-13T10:00:00Z")
    Orchestra.Store.run <| HasModel.insert ({
      id := "t-alien", created_at := "2026-09-13T11:00:00Z"
      upstream := none, fork := none, mode := "fork", prompt := "p"
      goal := none, session_id := none, status := "levitating"
      continues_from := none, series := none, backend := none, model := none
      agent := none, system_prompt := none, prepend_prompt := none
      budget := none, priority := 10, identity := none, kleis_token := none, kleis_spec := none
      kleis_role_spec := none, kleis_narrow := none, number := none } : Orchestra.Store.TaskRow)
    pure (← TaskStore.loadAllTasks, ← TaskStore.loadTask "t-alien")
  TestM.assertEqual (all.map (·.id)).toList ["t-good"] (msg := "the readable row still comes back")
  TestM.assert direct.isNone "and the unreadable one reads as absent rather than throwing"

/-- The columns `FromJson QueueEntry` reads leniently are read leniently here too: a value this
    build cannot make sense of costs that column, and not the entry.

    `loadEntry` turns a failure into "no such entry", and an entry holding a pre-claimed issue
    that cannot be loaded is a task that never runs and a claim nobody ever releases — which is
    why the JSON instance degrades these to their defaults rather than refusing the document. -/
@[test]
def aBadValueInALenientColumnCostsThatColumnOnly : Test := do
  let loaded ← withTempData do
    Orchestra.Store.run <| HasModel.insert { (stampedEntry "q-bad" "2026-09-13T10:00:00Z").toRow with
      tools                := some "not json at all"
      auth_sources         := "{"
      pr_labels            := "7"
      triage_add_labels    := "{"
      triage_remove_labels := "{"
      input_type           := "\"no such type\""
      output_type          := "{"
      spawn_policy         := some "{" }
    Queue.loadEntry "q-bad"
  match loaded with
  | none   => TestM.fail "the entry read as absent, which is what a claim nobody releases looks like"
  | some e =>
    TestM.assertEqual e.tools none (msg := "tools")
    TestM.assertEqual e.authSources [] (msg := "auth_sources")
    TestM.assertEqual e.prLabels [] (msg := "pr_labels")
    TestM.assertEqual e.triageAddLabels [] (msg := "triage_add_labels")
    TestM.assertEqual e.triageRemoveLabels [] (msg := "triage_remove_labels")
    TestM.assert (e.inputType == .unit && e.outputType == .unit) "the declared types"
    TestM.assert e.spawnPolicy.isNone "the spawn policy"
    TestM.assertEqual e.prompt "p" (msg := "and the strict columns are still what was written")

/-! ## The schema and the migrations say the same thing -/

/-- A model change without a migration fails here rather than on a deployment. -/
@[test]
def theMigrationsBuildTheDeclaredSchema : Test := do
  match Db.Migration.planSteps Orchestra.Store.migrations Orchestra.Store.target with
  | .error e    => TestM.fail s!"the schema could not be diffed: {e}"
  | .ok []      => TestM.assert true
  | .ok steps@(_ :: _) =>
    TestM.fail s!"the declared schema is {steps.length} step(s) ahead of the migrations; \
      run `makemigrations` and add the result to `Orchestra.Store.migrations`"

/-! ## The legacy import -/

private def writeJson (path : System.FilePath) (j : Json) : IO Unit := do
  if let some parent := path.parent then IO.FS.createDirAll parent
  IO.FS.writeFile path j.compress

/-- Lay out the four legacy directories as the file stores left them. -/
private def writeLegacyFiles : IO Unit := do
  let base ← Dirs.dataBase
  writeJson (base / "tasks" / "t-old.json") (ToJson.toJson (stampedTask "t-old" "2026-01-01T00:00:00Z"))
  writeJson (base / "tasks" / "t-broken.json") (Json.str "this is not a task record")
  writeJson (base / "series" / "parser.json") (Json.mkObj [("latest_task_id", Json.str "t-old")])
  writeJson (base / "queue" / "q-old.json") (ToJson.toJson (stampedEntry "q-old" "2026-01-01T00:00:00Z"))
  writeJson (base / "concerts" / "c-old.json")
    (ToJson.toJson ({ id := "c-old", startedAt := "2026-01-01T00:00:00Z" } : Queue.ConcertRun))
  -- Not a record: the daemon's own furniture lives in the queue directory too, and the import
  -- has to step over it rather than report it as a file that did not parse.
  IO.FS.writeFile (base / "queue" / "daemon.pid") "4242"

private def markers : IO (Array (String × Int)) := do
  let rows ← Orchestra.Store.run <|
    HasModel.fetch (QuerySet.all (α := Orchestra.Store.LegacyImportRow))
  return rows.map fun r => (r.store, r.records)

@[test]
def theImportCarriesTheFilesOver : Test := do
  let (task, series, entry, run, marks) ← withTempData do
    writeLegacyFiles
    Orchestra.Store.Import.run
    pure (← TaskStore.loadTask "t-old", ← TaskStore.latestInSeries "parser",
          ← Queue.loadEntry "q-old", ← Queue.loadConcertRun "c-old", ← markers)
  TestM.assert task.isSome "the task record is in the database"
  TestM.assert (series == some "t-old") "the series pointer is in the database"
  TestM.assert entry.isSome "the queue entry is in the database"
  TestM.assert run.isSome "the concert run is in the database"
  let named := (marks.map (·.1)).toList
  TestM.assert (named.contains "tasks" && named.contains "series"
      && named.contains "queue entries" && named.contains "concert runs")
    s!"every store is marked as imported: {named}"
  TestM.assert (marks.contains ("tasks", 1))
    s!"the file that did not parse is skipped, not counted: {marks.toList}"

/-- The second run is a no-op, and specifically not one that overwrites what has happened since:
    the marker is what says the directory has been carried over, so a task saved after the import
    must still be there — and must not be replaced by the older file it was written from. -/
@[test]
def theImportRunsOnlyOnce : Test := do
  let (status, marks) ← withTempData do
    writeLegacyFiles
    Orchestra.Store.Import.run
    TaskStore.saveTask { stampedTask "t-old" "2026-01-01T00:00:00Z" with status := .completed }
    Orchestra.Store.Import.run
    pure ((← TaskStore.loadTask "t-old").map (·.status), ← markers)
  TestM.assert (status == some .completed) "the record saved in between is not clobbered"
  TestM.assertEqual marks.size 4 (msg := "one marker per store, still")

/-- Nothing to import is not an event: a fresh installation has no legacy directories, so the
    import writes no markers and says nothing. -/
@[test]
def aFreshInstallationImportsNothing : Test := do
  let marks ← withTempData do
    Orchestra.Store.Import.run
    markers
  TestM.assertEqual marks.size 0 (msg := "no markers at all")

/-- A live directory that holds no records is not a store that has been carried over.

    `<data>/queue` is the daemon's own — pid file, socket, log — and exists after one start on a
    fresh installation, as does `<data>/tasks` with the `--debug` transcripts in it. Marking those
    would claim an import that never happened, and would then ignore the legacy files a later
    `orchestra migrate` copies into them. -/
@[test]
def aDirectoryWithNoRecordsIsNotMarked : Test := do
  let (first, second, entry) ← withTempData do
    let base ← Dirs.dataBase
    IO.FS.createDirAll (base / "queue")
    IO.FS.writeFile (base / "queue" / "daemon.pid") "4242"
    IO.FS.writeFile (base / "queue" / "daemon.log") "started\n"
    Orchestra.Store.Import.run
    let first ← markers
    -- What `orchestra migrate` does later: the directory gains the records it did not have.
    writeJson (base / "queue" / "q-old.json") (ToJson.toJson (stampedEntry "q-old" "2026-01-01T00:00:00Z"))
    Orchestra.Store.Import.run
    pure (first, ← markers, ← Queue.loadEntry "q-old")
  TestM.assertEqual first.size 0 (msg := "the daemon's own directory is not a store to claim")
  TestM.assert (second.contains ("queue entries", 1))
    s!"and the directory is still looked at once it holds records: {second.toList}"
  TestM.assert entry.isSome "so the entry copied in afterwards is imported"

/-- A record the database already has is left as it is, and the import goes on.

    The stored copy is the newer truth — it is what a running orchestra wrote, where the file is
    what it was written from. Before this the insert threw, which rolled the whole store back with
    no marker and left every store after it unimported, on that start and on every one after. -/
@[test]
def theImportKeepsTheStoredCopy : Test := do
  let (status, other, marks) ← withTempData do
    TaskStore.saveTask { stampedTask "t-old" "2026-01-01T00:00:00Z" with status := .completed }
    writeLegacyFiles
    Orchestra.Store.Import.run
    pure ((← TaskStore.loadTask "t-old").map (·.status), ← Queue.loadEntry "q-old", ← markers)
  TestM.assert (status == some .completed) "the database copy stands"
  TestM.assert other.isSome "and the stores after the collision are imported all the same"
  TestM.assert (marks.contains ("tasks", 0))
    s!"the store is marked, having carried nothing over: {marks.toList}"

/-- A legacy file that cannot be read at all — here a name that is a directory, as a checkout
    copied by hand can leave behind — costs that record and no more. -/
@[test]
def anUnreadableLegacyFileIsSkipped : Test := do
  let (task, marks) ← withTempData do
    let base ← Dirs.dataBase
    writeLegacyFiles
    IO.FS.createDirAll (base / "tasks" / "t-adirectory.json")
    Orchestra.Store.Import.run
    pure (← TaskStore.loadTask "t-old", ← markers)
  TestM.assert task.isSome "the readable record is still carried over"
  TestM.assert (marks.contains ("tasks", 1))
    s!"and only it is counted: {marks.toList}"

/-- One store's import failing does not take the ones after it down.

    A `<data>/tasks` that is a file rather than a directory is the cheapest way to make one fail
    outright. Every later store used to go unimported because of it — on every start, forever. -/
@[test]
def oneStoreFailingLeavesTheOthers : Test := do
  let (entry, run, marks) ← withTempData do
    let base ← Dirs.dataBase
    writeJson (base / "queue" / "q-old.json") (ToJson.toJson (stampedEntry "q-old" "2026-01-01T00:00:00Z"))
    writeJson (base / "concerts" / "c-old.json")
      (ToJson.toJson ({ id := "c-old", startedAt := "2026-01-01T00:00:00Z" } : Queue.ConcertRun))
    IO.FS.writeFile (base / "tasks") "this is not a directory"
    Orchestra.Store.Import.run
    pure (← Queue.loadEntry "q-old", ← Queue.loadConcertRun "c-old", ← markers)
  TestM.assert entry.isSome "the queue entries are imported"
  TestM.assert run.isSome "and so are the concert runs"
  TestM.assert (!(marks.map (·.1)).contains "tasks")
    s!"the store that failed is not marked, so the next start tries it again: {marks.toList}"

/-! ## Connections are kept between calls -/

/-- The server process behind the connection a `Store.run` was given. -/
private def backendPid : IO String := do
  let rows ← Orchestra.Store.run <| PostgreSQL.rowsOf "SELECT pg_backend_pid() AS pid"
  return ((rows[0]?.bind (·.get? "pid")).join).getD ""

/-- A connection a call is done with serves the next one, rather than each call paying for a
    handshake and an authentication of its own. That cost is what made a dashboard page that reads
    fifty listeners' states open fifty connections every time it was rendered. -/
@[test]
def aConnectionIsReusedByTheNextCall : Test := do
  let (first, second) ← withTempData do
    Orchestra.Store.closeIdleConnections
    pure (← backendPid, ← backendPid)
  TestM.assert (!first.isEmpty) "the backend pid is read"
  TestM.assertEqual second first (msg := "the second call runs on the first call's connection")

/-- Calls running at the same time are never handed the same connection: a connection is held by
    one call for as long as it runs, so one thread's transaction cannot wrap another's statements. -/
@[test]
def callsRunningAtOnceHoldConnectionsOfTheirOwn : Test := do
  let pids ← withTempData do
    Orchestra.Store.closeIdleConnections
    let tasks ← (List.range 4).mapM fun _ => IO.asTask (prio := .dedicated) do
      Orchestra.Store.run do
        let rows ← PostgreSQL.rowsOf "SELECT pg_backend_pid() AS pid, pg_sleep(0.3)"
        pure (((rows[0]?.bind (·.get? "pid")).join).getD "")
    tasks.mapM fun t => do IO.ofExcept (← IO.wait t)
  TestM.assertEqual pids.eraseDups.length 4
    (msg := s!"four overlapping calls ran on four connections: {pids}")

/-- A connection left inside a transaction — an `IO` error thrown out of the middle of one — is not
    handed to the next caller, whose statements would otherwise run inside that transaction. -/
@[test]
def aConnectionLeftInATransactionIsNotReused : Test := do
  let (inside, after, open_) ← withTempData do
    Orchestra.Store.closeIdleConnections
    let inside ← backendPid
    let _ ← (Orchestra.Store.run do
        PostgreSQL.execIgnoring "BEGIN"
        let _ ← (throw (IO.userError "interrupted") : IO Unit)
        pure ()).toBaseIO
    let after ← backendPid
    let rows ← Orchestra.Store.run <|
      PostgreSQL.rowsOf "SELECT CASE WHEN now() = statement_timestamp() THEN 'no' ELSE 'yes' END AS t"
    pure (inside, after, ((rows[0]?.bind (·.get? "t")).join).getD "")
  TestM.assert (inside != after) "the connection the failed call held is not the one handed out next"
  TestM.assertEqual open_ "no" (msg := "and the next call is not inside anybody's transaction")

/-- How many idle connections are kept is bounded, whatever was open at once before. -/
@[test]
def theIdleConnectionsAreBounded : Test := do
  let open_ ← withTempData do
    Orchestra.Store.closeIdleConnections
    let tasks ← (List.range (Orchestra.Store.maxIdle + 4)).mapM fun _ =>
      IO.asTask (prio := .dedicated) do
        Orchestra.Store.run (PostgreSQL.execIgnoring "SELECT pg_sleep(0.2)")
    for t in tasks do let _ ← IO.wait t
    let rows ← Orchestra.Store.run <| PostgreSQL.rowsOf
      "SELECT count(*) AS n FROM pg_stat_activity WHERE pid <> pg_backend_pid() \
       AND datname = current_database() AND state = 'idle' AND application_name = ''"
    pure (((rows[0]?.bind (·.get? "n")).join).bind String.toNat? |>.getD 0)
  TestM.assert (open_ + 1 ≤ Orchestra.Store.maxIdle)
    s!"at most {Orchestra.Store.maxIdle} connections are kept, the one in use among them: {open_}"

/-- The overview's count of running concerts is the database's count of them, whatever else the
    history holds. -/
@[test]
def runningConcertsAreCountedByTheDatabase : Test := do
  let n ← withTempData do
    for (id, status) in [("c1", Queue.ConcertStatus.running), ("c2", .done), ("c3", .running),
                         ("c4", .failed), ("c5", .cancelled)] do
      Queue.saveConcertRun { id, startedAt := s!"2026-09-13T10:0{id.drop 1}:00Z", status }
    Queue.runningConcertCount
  TestM.assertEqual n 2

end OrchestraTest.StoreTest
