import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Lean (Json)
open Orchestra

/-!
# Scenarios: the daemon end to end, in the fake world

A small language for tests that follow work through orchestra from its submission to the
notification that it ended: given a world (`Fake.World`: the queue, the configuration files, the
scripted agents, processes and GitHub) and a daemon (`Daemon`: its configuration), do things to
it — submit an entry, run the daemon a step or until it is idle, let CI finish, restart the
daemon, sweep the completions to the residents — and then read what happened off the world: the
entries' states, the pull requests, labels and comments GitHub recorded, the task records, the
inbox, the dashboard's answers, the lines the daemon said.

A step is the daemon's own code, not a copy of it: the claim (`Daemon.decideClaim`,
`Daemon.recordClaim`), the per-slot step (`Daemon.runSlot`) and in it the task's start
(`TaskRunner.startTask`) and run (`TaskRunner.runPrepared`), the start-up sweep and resume
(`Daemon.sweepAtStart`, `Daemon.resumeAtStart`), the completions (`QueueNotify.sweepWith`). What
the scheduler here stands in for is the skeleton `Daemon.run` keeps in `IO` (`docs/effects.md`
§4.3): one worker, which claims an entry and runs it to its end before it claims the next, so
there is no slot table to keep; and the hooks the skeleton hands the generic code, answered from
the fake world (`taskHooks`, `slotHooks`).

A scenario reads as

```
let (r, w) ← Scenario.run (world := w) (daemon := d) do
  submit (entry "q-1")
  let n ← runUntilIdle
  ...
```

and the checks are on `w` (`statusOf`, `said`, `Fake.World.prsOpened`, …).
-/

namespace OrchestraTest.Scenario

/-- The daemon a scenario runs: its configuration, and what it keeps in memory between claims. -/
structure Daemon where
  config : AppConfig := { appId := 1, privateKeyPath := "" }
  /-- Whether a clone slot keeps the tree the last task left (`Queue.ClaimContext.slotsHoldTrees`):
      off for a backend that keeps each task's workspace itself, where a restart resumes. -/
  slotsHoldTrees : Bool := true
  /-- What the claim keeps from one claim to the next. In memory: a restart forgets it. -/
  claimState : Daemon.ClaimState := {}
  /-- Where the residents' completion sweep has got to (`QueueNotify.sweepWith`); kept in the
      database by the real daemon, so a restart keeps it. -/
  notifyCursor : Nat := 0
  /-- Dead since `AgentStep.daemonDies`, until `restart`. -/
  dead : Bool := false
  /-- What a run is given to watch for a cancel (`RunSpec.cancel`): the fake only asks whether
      there is one, and a cancel is `World.cancelled`. `runOk` makes one. -/
  cancelToken : Option Std.CancellationToken := none

/-- A scenario: the daemon's state over the fake world. -/
abbrev M := StateT Daemon Fake.M

/-- Run a `Fake.M` action in a scenario. -/
def fake (x : Fake.M α) : M α := liftM x

/-- What the daemon prints on its standard output, kept in the log as `say:<line>`. -/
def say (line : String) : Fake.M Unit := logLine s!"say:{line}"

/-! ## The hooks the skeleton hands the generic code -/

/-- What a launch writes on orchestra's side: the run's events go to `World.runLogs` under the
    task's id, which is where the task's log (`TaskLog`) is read from below. -/
def agentHost (taskId : String) : Sandbox.AgentHost Fake.M where
  setupMcp _ _ _ := pure ("mcp-ctx", #[], #[])
  cleanup _ := pure ()
  extractSessionId _ := pure none
  say line := say line
  openLogs _ := pure {
    raw := fun _ => pure ()
    event := fun l => modify fun w => { w with runLogs := w.runLogs.push (taskId, l) } }

/-- `TaskHooks` for task `taskId`, answered from the fake world: the MCP server is `World.mcpServer`
    for as long as it runs, serving what `runPrepared` decided the task gets; the agent's
    credentials, prompts and logs are the scenario's. -/
def taskHooks (taskId : String) : TaskRunner.TaskHooks Fake.M where
  say := say
  pluginDirs := pure #[]
  mcpBinding := pure ("127.0.0.1", none, none)
  serveMcp state _ _ _ := do
    modify fun w => { w with
      mcpServer := some { scope := state.gitHubScope, throughKleis := state.kleis.isSome }
      mcpOutput := none }
    logLine s!"mcp started for {taskId}"
    return (4000, modify fun w => { w with mcpServer := none }, do return (← get).mcpOutput)
  enterReattachable _ := pure ()
  leaveReattachable _ := pure ()
  markStarted := pure ()
  selectAuthSource := pure none
  resolveAuthEnv _ _ label := pure (match label with
    | some l => #[("CLAUDE_CODE_OAUTH_TOKEN", some s!"token-of-{l}")]
    | none => #[])
  loadSystemPrompt _ := pure none
  loadPrependPrompt _ := pure none
  logFiles _ _ := pure (none, none)
  agentHost _ _ _ := agentHost taskId
  writeValidation attempt passed _ _ := logLine s!"validation {taskId} {attempt} {passed}"
  cancelRequested := Fake.cancelRequested

/-- The task of `claim` under `cfg`, as `TaskRunner.runTask` runs it for the daemon: started
    (`TaskRunner.startTask`), then run in the fake sandbox (`TaskRunner.runPrepared`). The
    execution backend is the fake's (`World.sandboxBackendName`), and it keeps workspaces
    exactly when slots do not hold trees. -/
def runTask (d : Daemon) (claim : Queue.Claim) (cfg : AppConfig) (task : Task) :
    Fake.M (String × TaskStore.TaskStatus × Option Json) := do
  let entry := claim.entry
  let ioTask := task.ioTask
  let started ← TaskRunner.startTask cfg ioTask entry.continuesFrom entry.series none
    (Daemon.announceTask entry) say
  let p : TaskRunner.Prepared task.i task.o :=
    { appConfig := cfg, ioTask, input := default, idx := 0, debug := false
      taskId := started.taskId, initialRecord := started.initialRecord
      continuesFrom := entry.continuesFrom, series := entry.series, interactive := false
      cancelToken := d.cancelToken
      slotOverride := some { slot := claim.slot, occupant := some entry.id
                             resumeFrom := claim.resumeFrom }
      preresolvedAuth := claim.authSource
      identity := started.identity, auth := started.auth
      initialResume := started.initialResume, sessionOwnerId := started.sessionOwnerId
      predecessorOver := started.predecessorOver
      backendName := (← get).sandboxBackendName, persistent := !d.slotsHoldTrees }
  let ((taskId, status), _, out) ←
    TaskRunner.runPrepared (n := Fake.M) (fun _ x => x) (taskHooks started.taskId) p
  return (taskId, status, out)

/-- `SlotHooks` for one claim: the task runner above, the concert told in the log, the cancel the
    fake's (`World.cancelled`, which `AgentStep.cancel` sets). -/
def slotHooks (d : Daemon) (claim : Queue.Claim) : Daemon.SlotHooks Fake.M where
  runTask cfg task := runTask d claim cfg task
  signalConcert key _ := logLine s!"concert {key}"
  takeCancelNote := pure none
  cancelRequested := Fake.cancelRequested
  stopping := pure false
  reattachStarted := pure none
  abandonAdoption := pure true
  withResumeLock act := act
  say := say

/-! ## The daemon -/

/-- One step of the daemon's one worker: claim the next entry and run it to its end. `false` when
    there was nothing to claim (or the daemon is dead). If the daemon dies during the step
    (`AgentStep.daemonDies`), the world is put back to what it was then, and the daemon stays dead
    until `restart`. -/
def step : M Bool := do
  let d ← get
  if d.dead then return false
  let ctx : Queue.ClaimContext :=
    { occupiedSlots := {}, total := 0, exclusiveActive := false, parallelLimit := 1
      perRepoLimit := 1, parallelSafe := TaskRunner.backendIsParallelSafe
      slotsHoldTrees := d.slotsHoldTrees }
  let decide : StateT Daemon.ClaimState Fake.M (Option Queue.Claim) :=
    Daemon.decideClaim d.config ctx (fun f s => liftM (poolOccupant f s : Fake.M _))
      (fun l => liftM (say l))
  let (claim?, claimState) ← fake (decide.run d.claimState)
  set { d with claimState }
  let some claim := claim? | return false
  fake do
    Daemon.recordClaim claim
    -- A new run: its own cancel token, no server yet.
    modify fun w => { w with cancelled := false, mcpServer := none }
    Daemon.runSlot d.config d.slotsHoldTrees (slotHooks d claim) claim.entry
  if let some at_ := (← fake get).diedAt then
    fake <| set { at_ with log := at_.log.push "--- the daemon died ---" }
    modify ({ · with dead := true })
  return true

/-- Run the daemon until it has nothing to claim, at most `limit` steps; how many it ran. -/
def runUntilIdle (limit : Nat := 20) : M Nat := do
  let mut n := 0
  for _ in [0:limit] do
    unless ← step do break
    n := n + 1
  return n

/-- Restart the daemon: what it kept in memory is gone; at its start it sweeps what the last one
    left (`Daemon.sweepAtStart`) and resumes what that interrupted (`Daemon.resumeAtStart`). -/
def restart : M Unit := do
  let d ← get
  set { d with claimState := {}, dead := false }
  fake do
    say "--- the daemon starts ---"
    Daemon.sweepAtStart #[] say
    Daemon.resumeAtStart d.config d.slotsHoldTrees say

/-! ## What happens around it -/

/-- Submit an entry, as `orchestra queue add` does (the socket's `add_task`). -/
def submit (e : Queue.QueueEntry) (actor : String := "cli") : M Unit :=
  fake <| Queue.saveEntry e { actor }

/-- Change the world: CI finishing, a person merging, time passing. -/
def world (f : Fake.World → Fake.World) : M Unit := fake <| modify f

/-- Let `secs` seconds pass. -/
def advance (secs : Int) : M Unit := fake <| Fake.advance secs

/-- `orchestra queue retry` of entry `id`: the same work queued again as entry `newId`, continuing
    the run it became (`Queue.retryEntryFor`). -/
def retry (id newId : String) : M Unit := fake do
  let some e ← Queue.loadEntry id | throwThe IO.Error (IO.userError s!"no entry {id}")
  let createdAt := Time.secsToIso8601 (← epochSecs)
  Queue.saveEntry (Queue.retryEntryFor e e.taskId newId createdAt) { actor := "cli" }

/-! ## The logs and the completions -/

/-- Task `id`'s log, as `TaskLog` reads it: what its runs wrote (`World.runLogs`). -/
def taskLogLines (id : String) : Fake.M (List String) := do
  return ((← get).runLogs.filter (·.1 == id)).toList.map (·.2)

/-- The completions' host: the logs above, and no cache. -/
def completionHost : QueueNotify.CompletionHost Fake.M where
  taskLog _ id secrets := do return TaskLog.collect #[(← taskLogLines id).toArray] #[] secrets
  cached? _ := return none
  keep _ _ := return ()

/-- The dashboard's host: the logs above, no listener files, no feeds, no secrets. -/
def hostReads : Dashboard.HostReads Fake.M where
  taskLogLines _ id := taskLogLines id
  taskLogSummary _ id := return TaskLog.summarizeLog (← taskLogLines id)
  listenerCount := return 0
  residentDay _ := return "2026-12-20"
  residentFeeds _ := return []
  feedStatus _ := return none
  secrets := return []
  completions := completionHost

/-- What the dashboard answers for `kind` (`queue/<id>`, `tasks/<id>`, …), read as the operator. -/
def dashboard (kind : String) : M (Option Json) := fake do
  match ← Dashboard.renderStoreApi hostReads none kind .empty none with
  | some (Dashboard.ApiResult.ok j) => return some j
  | _ => return none

/-- The residents' completion sweep (`QueueNotify.sweepWith`), with the API clients `clients`:
    what it said. -/
def notifyResidents (clients : List ApiClient.ApiClient := []) : M (Array String) := do
  let d ← get
  let (lines, cursor) ← fake <| QueueNotify.sweepWith completionHost d.notifyCursor []
    (fun n => return clients.find? (·.name == n)) (fun _ => pure ())
  set { d with notifyCursor := cursor }
  return lines

/-! ## Running one, and reading the world -/

/-- Run scenario `s` on `world` with `daemon`: its result, or why it threw, and the world after. -/
def run (s : M α) (world : Fake.World) (daemon : Daemon := {}) : Except String α × Fake.World :=
  match Fake.run (s.run' daemon) world with
  | (.ok a, w) => (.ok a, w)
  | (.error e, w) => (.error (toString e), w)

/-- `run`, failing the test if the scenario threw. -/
def runOk (s : M α) (world : Fake.World) (daemon : Daemon := {}) : TestM (Option α × Fake.World) := do
  let daemon := { daemon with cancelToken := daemon.cancelToken <|> some (← Std.CancellationToken.new) }
  match run s world daemon with
  | (.ok a, w) => return (some a, w)
  | (.error e, w) =>
    TestM.fail s!"the scenario threw: {e}"
    return (none, w)

/-- Entry `id` as the world holds it. -/
def entryIn (w : Fake.World) (id : String) : Option Queue.QueueEntry :=
  match Fake.run (Queue.loadEntry id) w with
  | (.ok e, _) => e
  | _ => none

/-- Entry `id`'s status, by its name in the store (`pending`, `running`, `done`, …). -/
def statusOf (w : Fake.World) (id : String) : String :=
  match entryIn w id with
  | some e => Store.enumColumn e.status
  | none => "absent"

/-- Every entry, oldest first, with its status. -/
def statuses (w : Fake.World) : List (String × String) :=
  match Fake.run Queue.loadAllEntries w with
  | (.ok es, _) => (es.toList.map fun e => (e.id, Store.enumColumn e.status)).reverse
  | _ => []

/-- Task `id`'s record. -/
def taskIn (w : Fake.World) (id : String) : Option TaskStore.TaskRecord :=
  match Fake.run (TaskStore.loadTask id) w with
  | (.ok t, _) => t
  | _ => none

/-- What the daemon said on its standard output, in order. -/
def said (w : Fake.World) : List String :=
  w.log.toList.filterMap fun l => if l.startsWith "say:" then some (l.drop 4).toString else none

/-- Whether `hay` contains `needle`. -/
def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

/-- Whether any line the daemon said or logged mentions `needle`. -/
def logged (w : Fake.World) (needle : String) : Bool := w.log.any (mentions · needle)

/-! ## Worlds -/

/-- The upstream and the fork the scenarios' tasks work on. -/
def upstream : Repository := { owner := "chrisflav", name := "orchestra" }
def fork : Repository := { owner := "chrisflav-agents", name := "orchestra" }

/-- 2026-12-20T00:00:00Z. -/
def t0 : Int := 1797724800

/-- GitHub with `upstream` holding `files` on `main` and `fork` at the same commit, the App
    installed on the fork's owner, at `t0`. -/
def gitHub (files : List (String × String) := [("README.md", "orchestra\n")]) : Fake.World :=
  let w := Fake.withRemote (Fake.urlOf upstream) files { epoch := t0 }
  let first := w.gitCommits[0]!.id
  { w with
    gitRemotes := w.gitRemotes ++ [{ url := Fake.urlOf fork, branches := [("main", first)] }]
    installations := [(fork.owner, 7)] }

/-- An entry on `upstream`, pushing to `fork`. -/
def entry (id : String) (prompt : String := s!"work on {id}") (tools : List String := []) :
    Queue.QueueEntry :=
  { id, createdAt := Time.secsToIso8601 t0, repo := some { upstream, fork }, prompt
    tools := some tools }

/-- A stream-json line announcing session `sid`. -/
def initLine (sid : String) : String :=
  s!"\{\"type\":\"system\",\"subtype\":\"init\",\"session_id\":\"{sid}\",\"model\":\"m\"}"

/-- A stream-json result line. -/
def resultLine (text : String) (isError : Bool := false) : String :=
  s!"\{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":{isError},\"result\":\"{text}\"}"

end OrchestraTest.Scenario
