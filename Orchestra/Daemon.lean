import Std.Sync
import Orchestra.Concert
import Orchestra.ConcertManager
import Orchestra.Config
import Orchestra.DaemonRequest
import Orchestra.GitHub
import Orchestra.Listener
import Orchestra.Project
import Orchestra.Queue
import Orchestra.Interactive
import Orchestra.Resident.Zulip
import Orchestra.Resident.Schedule
import Orchestra.Repo
import Orchestra.RepoConfig
import Orchestra.TaskRunner
import Orchestra.TaskStore
import Orchestra.Usage
import Orchestra.Utils.Signals
import Orchestra.Utils.UnixSocket
import Orchestra.Workflow
import Orchestra.WorkflowParser
import Orchestra.ApiClient

/-!
# The queue daemon

The long-running half of orchestra: the process that claims queued entries, launches agents in
sandboxes, polls listeners, and answers the control socket. It lives in the library rather than
in a `Main` because it is the *server*, and since taxis #433 the server and the CLI are separate
binaries — `orchestrad` runs this, `orchestra` talks to it. Leaving it in the CLI's root module
would have compiled a task runner, a sandbox launcher and a socket server into a binary that only
ever needs to make HTTP requests.

Nothing here is new behaviour; it is `orchestra queue start` as it stood, with the flags it used
to read out of a `Cli.Parsed` lifted into `Config` so that a caller other than a command line can
supply them, and with one change: the set of listeners is now rescanned while the daemon runs
(see `run`), because configuration became writable at run time and a listener that only existed
after a restart would not be.

Its sibling is `Orchestra.Dashboard`, which serves the HTTP API over the same state. The two are
independent: either can run without the other, and `orchestrad serve` runs both in one process.
-/

open Lean (Json)
open Orchestra.DaemonRequest (DaemonRequest DaemonResponse)

namespace Orchestra.Daemon

/-- How a daemon run is configured. Every field mirrors a flag `orchestrad queue` accepts; the
    two `Option`s fall back to the `queue` block in `config.json` rather than to a constant, so
    an unset flag is genuinely "whatever the config says" rather than a second default that could
    disagree with it. -/
structure Config where
  /-- `config.json` to run against; `none` uses the XDG default. -/
  configPath : Option String := none
  /-- Print each agent's sandbox command before executing it. -/
  debug : Bool := false
  /-- Maximum tasks running at once across all repositories. -/
  parallel : Option Nat := none
  /-- Maximum tasks running at once on any one repository. -/
  parallelPerRepo : Option Nat := none

/-- A task the daemon is running right now, together with the handle that stops it.

    `tokenId` is the daemon's own key for the row, allocated at claim time under the claim mutex
    (see `claimNextEntry`). `entryId` is the queue entry's id, which is what a client that wants
    to stop *one* task has: entries are what the queue, the concert steps and the dashboard all
    name a run by. Cancelling by that id rather than by the token id is what keeps this table an
    implementation detail of the daemon rather than something a caller has to have been told.

    This table is also the daemon's answer to "is that entry still alive", which the reaper and
    a failed `cancel` both ask. That reading rests on an invariant worth stating plainly, since
    it is spread across two places and neither is obviously about the other: **a row exists from
    before its entry is written `running` to disk until after that entry stops being `running`.**
    `claimNextEntry` supplies the near end by minting and pushing the token under the same lock
    that writes the entry; `runEntry`'s `finally` supplies the far end by retiring the row only
    once the body has finished writing its terminal status. In between, an entry that is
    `running` on disk and absent from here has no worker and never will again. -/
structure ActiveTask where
  tokenId : Nat
  entryId : String
  token   : Std.CancellationToken

def handleSocketRequest
    (conn             : Utils.UnixSocket.Connection)
    (appConfig        : Orchestra.AppConfig)
    (concertMgr       : ConcertManager.ConcertManager)
    (debug            : Bool)
    (shutdownToken    : Std.CancellationToken)
    (activeTaskTokens : Std.Mutex (Array ActiveTask))
    -- Repairs an entry that is `running` with no worker; see `run`. Answers whether it did.
    (reapIfAbandoned  : String → IO Bool)
    -- Withdraws an entry that is still pending, under the claim lock; see `run`.
    (withdrawPending  : String → Queue.Transition → IO Bool)
    (interactive      : Interactive.Manager)
    : IO Unit := do
  let residentReply : Except String Interactive.HumanOutcome → IO DaemonRequest.DaemonResponse
    | .ok (.sent seq)        => pure (.withId (toString seq))
    | .ok (.queued item why) => pure (.queued item why)
    | .error e               => pure (.error e)
  try
    let line ← conn.recvLine
    let response : DaemonRequest.DaemonResponse ← match Lean.Json.parse line with
      | .error e => pure (.error s!"invalid JSON: {e}")
      | .ok j    =>
        match (Lean.FromJson.fromJson? j : Except String DaemonRequest.DaemonRequest) with
        | .error e => pure (.error s!"invalid request: {e}")
        | .ok msg  => match msg with
        | .addTask entry who? =>
          Queue.saveEntry entry (who?.getD { actor := "" })
          pure (.withId entry.id)
        | .addConcert wfPath vars cfgPath =>
          let result : Except String String ← try
            let yaml ← IO.FS.readFile wfPath
            match Workflow.WorkflowProgram.parseYaml yaml with
            | .error e => pure (Except.error s!"workflow parse failed: {e}")
            | .ok prog =>
              let concertId ← TaskStore.generateId
              let varsList := vars
                |>.bind (·.getObj?.toOption)
                |>.map (·.toList)
                |>.getD []
              let cfg ← match cfgPath with
                | none    => pure appConfig
                | some cp => loadAppConfig (some (System.FilePath.mk cp))
              let concert := Workflow.WorkflowProgram.toConcert prog varsList
              let run : Queue.ConcertRun := {
                id           := concertId
                startedAt    := ← TaskStore.currentIso8601
                name         := if prog.name.isEmpty then none else some prog.name
                workflowFile := some wfPath
              }
              Queue.saveConcertRun run
              IO.println s!"  Concert {concertId}: starting from {wfPath}"
              let _concertTask ← IO.asTask (prio := .dedicated) do
                try
                  Concert.evalQueued concertMgr cfg debug none (some concertId) concert
                  let t ← TaskStore.currentIso8601
                  Queue.saveConcertRun { run with status := .done, finishedAt := some t }
                catch e =>
                  IO.eprintln s!"  Concert {concertId} failed: {e}"
                  let t ← TaskStore.currentIso8601
                  Queue.saveConcertRun { run with status := .failed, finishedAt := some t }
              pure (Except.ok concertId)
          catch e => pure (Except.error s!"failed to start concert: {e}")
          match result with
          | .ok id   => pure (.withId id)
          | .error e => pure (.error e)
        | .cancel id who? =>
          let actives ← activeTaskTokens.atomically (·.get)
          -- Who is cancelling, for the entry's history: the sender's say, or the operator, whose
          -- socket this is.
          let who := who?.getD { actor := "operator", reason := some "cancelled over the queue socket" }
          match id with
          -- No id: every running task, which is what `orchestra queue cancel` has always meant
          -- and what a second termination signal does.
          | none =>
            for a in actives do
              Queue.noteCancel a.entryId who
              a.token.cancel .cancel
            pure DaemonRequest.DaemonResponse.ok
          -- One named task. An id that names nothing running is reported rather than passed
          -- over in silence: to the caller, "cancelled" and "was never running" are different
          -- answers, and only this process can tell them apart.
          | some entryId =>
            match actives.find? (·.entryId == entryId) with
            | some a =>
              Queue.noteCancel a.entryId who
              a.token.cancel .cancel
              pure (DaemonRequest.DaemonResponse.withId entryId)
            | none =>
              -- Reaching here *is* the discovery that the entry is abandoned: the caller was
              -- looking at something the queue calls `running`, and this process — the only one
              -- that could be running it — has no worker for it. Repairing it on the spot is
              -- what turns a button that reported a contradiction into one that resolves it.
              -- The reaper would reach the same entry within the interval anyway; this is that
              -- verdict, arrived at sooner because someone asked.
              if ← reapIfAbandoned entryId then
                pure (DaemonRequest.DaemonResponse.error
                  s!"entry {entryId} was already gone — no worker was running it. \
Marked unfinished.")
              else
                pure (DaemonRequest.DaemonResponse.error s!"no running task with id {entryId}")
        | .shutdown force handOff =>
          if force then
            let actives ← activeTaskTokens.atomically (·.get)
            for a in actives do
              Queue.noteCancel a.entryId
                { actor := "operator", reason := some "the daemon was shut down with --force" }
              a.token.cancel .cancel
          -- Only when asked for: a plain `queue shutdown` drains, as it always has.
          if handOff && !force then Exec.requestHandOff
          Exec.requestStop
          shutdownToken.cancel .shutdown
          -- Which kind of stop this became, for the client to say: a hand-off asked of a daemon that
          -- does not hand over (`reattach_after_restart` off) is a drain.
          pure (DaemonRequest.DaemonResponse.withId
            (if force then "cancel" else if handOff && appConfig.queue.reattachAfterRestart
             then "hand-off" else "drain"))
        -- The four interactive verbs. Each answers the id it acted on, or a sentence saying why
        -- it could not — the HTTP route in front of them turns that sentence into a status, in
        -- exactly the way `POST /api/v1/queue/{id}/cancel` already does.
        | .interactiveStart spec =>
          match ← interactive.start appConfig spec debug with
          | .ok record => pure (.withId record.id)
          | .error e   => pure (.error e)
        | .interactiveMessage id text =>
          -- A resident's turns go through its inbox: a person writing while it is busy is
          -- queued rather than refused (`docs/design/resident-sessions.md` §4.2).
          match ← (try (·.bind (·.resident)) <$> Interactive.loadSession id catch _ => pure none) with
          | some name => residentReply (← interactive.residentMessage appConfig name text debug)
          | none =>
            match ← interactive.send appConfig id text debug with
            | .ok seq  => pure (.withId (toString seq))
            | .error e => pure (.error e)
        | .residentMessage name text =>
          residentReply (← interactive.residentMessage appConfig name text debug)
        | .residentControl name action =>
          let result ← match action with
            | "pause"  => interactive.pauseResident name
            | "resume" => interactive.resumeResident name
            | _        => interactive.resetResident name
          match result with
          | .ok ()   => pure (.withId name)
          | .error e => pure (.error e)
        | .residentWatch name action args =>
          -- The tool's own implementation, so a watch added over the API is checked exactly as
          -- one the agent adds with its tool: against what the bot can see on the live feed.
          -- The answer is the sentence the tool would have shown, carried as the id.
          if (← Interactive.loadResidentSession name).isNone then
            pure (.error s!"no resident named '{name}'")
          else
            match ← Resident.Zulip.residentTool name action args with
            | .ok text => pure (.withId text)
            | .error e => pure (.error e)
        | .resolveFork upstream =>
          match ← GitHub.resolveFork appConfig upstream with
          | some fork => pure (.withId fork.toString)
          | none => pure (.error s!"the GitHub App cannot push to {upstream} and could not fork it")
        | .interactiveInterrupt id =>
          match ← interactive.interrupt id with
          | .ok ()   => pure (.withId id)
          | .error e => pure (.error e)
        | .interactiveEnd id =>
          match ← interactive.close id with
          | .ok ()   => pure (.withId id)
          | .error e => pure (.error e)
        | .withdraw id who? =>
          let who := who?.getD { actor := "operator", reason := some "withdrawn over the queue socket" }
          if ← withdrawPending id who then pure (.withId id)
          else pure (.error s!"entry {id} is no longer pending")
        | .claimIssue pid iid taskId agent series =>
          let now ← TaskStore.currentIso8601
          match ← Project.tryClaim TaskRunner.globalClaimManager pid iid taskId agent now series with
          | .acquired _            => pure (.withId taskId)
          | .alreadyClaimed exist  => pure (.error s!"already_claimed by task {exist.taskId}")
          | .invalid reason        => pure (.error reason)
    conn.sendLine (Lean.ToJson.toJson response).compress
  catch e =>
    IO.eprintln s!"Socket request error: {e}"
  try conn.close catch _ => pure ()

/-- Whether an execution environment opened for some id is a leftover a starting daemon may
    remove (`Backend.reclaim`), from what this daemon's database says about the id: the status of
    the task record by that id, and of the interactive session by that id, either of which may be
    missing.

    Only an id the database knows and has *stopped* is one: a task record that is not `running`
    (the startup sweep and `reconcileStaleTaskRecords` have already turned the killed ones
    `unfinished`), or a session that is dormant or over (`Interactive.reconcile` has put every live
    one to sleep). An id it does not know is someone else's — another daemon with another
    database, a backend's own helper — and a record still `running` is a run some process is
    doing, an `orchestra run` in the foreground most likely, since nothing reconciles those.
    Either is left alone. -/
def isLeftoverStatus (task : Option TaskStore.TaskStatus)
    (session : Option Interactive.SessionStatus) : Bool :=
  match task, session with
  | some t, _    => t != .running
  | none, some s => s == .dormant || s == .paused || s.isTerminal
  | none, none   => false

/-- `isLeftoverStatus`, for the id as the database has it. An id that cannot even be looked up — a
    session id must look like one before the store will query it — is unknown, and kept. -/
def isLeftover (id : String) : IO Bool := do
  let task ← try (·.map (·.status)) <$> TaskStore.loadTask id catch _ => pure none
  let session ← if task.isSome then pure none else
    try (·.map (·.status)) <$> Interactive.loadSession id catch _ => pure none
  return isLeftoverStatus task session

/-- Whether two applications of the daemon run under the same execution configuration. -/
def sameExecutionAs (a b : AppConfig) : Bool :=
  a.execution.backend == b.execution.backend && a.execution.options == b.execution.options

/-- Whether `entry` runs under the daemon's own execution configuration: no `config_path`, or one
    that selects the same execution block. One that cannot be read is not. -/
def entrySameExecution (appConfig : AppConfig) (entry : Queue.QueueEntry) : IO Bool := do
  match entry.configPath with
  | none    => return true
  | some cp =>
    try return sameExecutionAs (← loadAppConfig (some (System.FilePath.mk cp))) appConfig
    catch _ => return false

/-- Forget what task `taskId` recorded for a hand-over that will not happen, revoking the kleis
    token it held first: once the row is gone nothing could revoke it any more. Best effort. -/
def forgetRunState (appConfig : AppConfig) (taskId : String)
    (state : Option RunState.RunState) : IO Unit := do
  if let (some kc, some k) := (appConfig.kleis, state.bind (·.kleis)) then
    try Kleis.revoke kc { token := k.token, revocationId := k.revocationId, expires := k.expires }
    catch e => IO.eprintln s!"  Could not revoke the kleis token of task {taskId}: {e}"
  try RunState.delete taskId catch _ => pure ()

/-- The running entries the previous daemon handed over (`Exec.tryHandOff`) that this one can carry
    on from where they are, each with what it needs to (`TaskRunner.Reattach`).

    Asked before the startup sweep, which marks every other running entry interrupted: an entry
    is picked up when its run's record is still `running`, it recorded where it was
    (`Queue.adoptionDecision`), and the backend does not find its environment gone
    (`Exec.Backend.probe`). A cluster that does not answer is not a pod that is gone: such an entry
    is picked up, and its worker tries to reopen the pod again (and falls back to the restart
    resume if it still cannot). The pods are asked about in parallel, so a slow API server costs
    the start one timeout, not one per task.

    Whatever an entry that is not picked up had recorded is forgotten — its kleis token revoked,
    the row deleted — so a later start cannot mistake it for something to carry on; so is every
    row whose task is not running at all any more. Each decision is logged, and one that cannot be
    made leaves the entry to the sweep. -/
def findAdoptions (appConfig : AppConfig) : IO (Array (Queue.QueueEntry × TaskRunner.Reattach)) := do
  let running ← Queue.runningEntries
  let backend? : Option Exec.Backend := match Exec.factoryOf? appConfig.execution.backend with
    | some factory => (factory.make appConfig.execution.options).toOption
    | none => none
  -- Decided from the database first, entry by entry.
  let mut candidates : Array (Queue.QueueEntry × TaskStore.TaskRecord × RunState.RunState) := #[]
  for entry in running do
    let some tid := entry.taskId
      | IO.println s!"  Not picking up entry {entry.id}: it never started a run"
    try
      let record ← TaskStore.loadTask tid
      let state ← RunState.load tid
      let sameExecution ← entrySameExecution appConfig entry
      let decided : Except String RunState.RunState := match backend? with
        | none => .error "this daemon's execution backend cannot be built"
        | some b => match b.reattach with
          | none => .error s!"the '{b.name}' backend cannot hand tasks over"
          | some _ => Queue.adoptionDecision entry
              (record.map fun (r : TaskStore.TaskRecord) => r.status) state b.name sameExecution
      match decided, record with
      | .ok st, some rec => candidates := candidates.push (entry, rec, st)
      | .ok _, none => pure ()
      | .error why, _ =>
        IO.println s!"  Not picking up entry {entry.id} (task {tid}): {why}"
        if state.isSome then
          forgetRunState appConfig tid (state.bind (·.toOption))
    catch e =>
      IO.eprintln s!"  Could not decide whether to pick up entry {entry.id}; leaving it to the \
restart resume: {e}"
  -- Then the environments, all at once.
  let mut out := #[]
  if let some backend := backend? then
    let probes ← candidates.mapM fun (_, _, st) =>
      IO.asTask (prio := .dedicated) (backend.probe st.session)
    for ((entry, rec, st), probe) in candidates.zip probes do
      let result ← match ← IO.wait probe with
        | .ok r => pure r
        | .error e => pure (.unknown (toString e))
      match result with
      | .gone why =>
        IO.println s!"  Not picking up entry {entry.id} (task {rec.id}): {why}"
        forgetRunState appConfig rec.id (some st)
      | .alive | .unknown _ =>
        if let .unknown why := result then
          IO.println s!"  Could not see entry {entry.id}'s pod ({why}); picking it up anyway, and \
resuming it instead if its pod cannot be reached"
        IO.println s!"  Picking up entry {entry.id} (task {rec.id}) where it was: \
{st.phase.toString}{if st.phase == .init then "" else s!" {st.attempt + 1}"}"
        out := out.push (entry, { record := rec, state := st, started := ← IO.mkRef false })
  -- Rows no running entry explains: a task that ended without its daemon getting to delete the
  -- row (it was killed rather than handed over), or one swept above.
  try
    let keep := out.map (·.2.record.id)
    for tid in ← RunState.allTaskIds do
      unless keep.contains tid do
        let st := (← RunState.load tid).bind (·.toOption)
        forgetRunState appConfig tid st
  catch e => IO.eprintln s!"  Could not sweep leftover task_run_state rows: {e}"
  return out

/-- Whether a picked-up task whose run threw goes back to being resumed from its conversation,
    rather than being failed: when it said it could not be picked up (`Exec.reattachFailed`), and
    whenever it threw before it was a running task again (`TaskRunner.Reattach.started`) — a token
    that could not be minted, an identity no longer configured, a backend that would not build.
    Failing it there would leave its agent working in a pod nobody watches. -/
def fallsBackToResume (reattachFailed started : Bool) : Bool :=
  reattachFailed || !started

/-- Let go of everything a picked-up task held that will not be used now: its pod (and with it
    whatever is still running there — a continuation is about to take its workspace), its record of
    where it was and the kleis token on it, the MCP port kept for it. Its task record is marked
    unfinished first. Idempotent: much of it is already done when the task got as far as reopening
    its pod, whose close does the same.

    Answers whether the pod is *confirmed* gone (`Exec.removeTask`). Only then may a continuation be
    queued: one queued beside a pod that could not be removed — the API server unreachable for a
    minute — would be a second agent on the same branch. -/
def abandonAdoption (appConfig : AppConfig) (r : TaskRunner.Reattach) : IO Bool := do
  let tid := r.record.id
  try discard <| Queue.markTaskUnfinished tid catch _ => pure ()
  forgetRunState appConfig tid (some r.state)
  Server.releasePort (UInt16.ofNat r.state.mcpPort)
  try Exec.removeTask appConfig.execution tid
  catch e =>
    IO.eprintln s!"  Could not remove the pod of task {tid}: {e}"
    return false

/-- The repositories a listener's source watches, for the sources that name any. -/
private def sourceRepos : Listener.SourceConfig → List Listener.RepoEntry
  | .githubIssues (repos := r) .. => r
  | .githubPrReviews (repos := r) .. => r
  | .githubComments (repos := r) .. => r
  | .githubLabelCount (repos := r) .. => r
  | .githubLabels (repos := r) .. => r
  | _ => []

/-- The keys of `kcfg`'s `images` that no repository in `known` names, where an `owner/*` entry of
    a policy's `repos` names every repository of that owner (`Repository.covers`): a pin for
    `lana-agents/oka` is matched by a policy that admits `lana-agents/*`, since that is a
    repository the policy lets work run against. Without its wildcard, which is no repository's
    name, it would be reported as matching nothing. Without regard to case, as
    `Kubernetes.Config.unmatchedPins` is. -/
def unmatchedPinsCovering (kcfg : Exec.Kubernetes.Config) (known : List String) : List String :=
  let lowered (s : String) : Option Repository := (Repository.parse s.toLower).toOption
  let wildcards := known.filterMap lowered |>.filter (·.name == "*")
  kcfg.unmatchedPins known |>.filter fun pin =>
    match lowered pin with
    | some r => !wildcards.any (·.covers r)
    | none => true

/-- Say once, at startup, which `execution.options.images` keys name no repository orchestra has
    been told about anywhere — a listener's sources and action, a role's or a listener's
    `spawn_policy.repos`, an API client's `queue_policy.repos`, where an `owner/*` there names all
    of the owner's (`unmatchedPinsCovering`). A pin under a misspelt key pins nothing, and an
    absolute one that matches nothing is a guarantee that does not hold.

    Only what is on this disk is read; projects live on the tracker and are not consulted, so a
    repository only a project names is reported here too, and the line says so. Best effort. -/
def warnUnmatchedPins (appConfig : AppConfig) : IO Unit := do
  try
    unless appConfig.execution.backend == "kubernetes" do return
    let .ok kcfg := Exec.Kubernetes.Config.fromJson appConfig.execution.options | return
    if kcfg.repoImages.isEmpty then return
    let mut known : Array String := #[]
    for (_, l) in ← Listener.loadAllListenerConfigs do
      known := known ++ ((sourceRepos l.source).map (·.upstream.toString)).toArray
      if !l.action.upstream.isEmpty && (l.action.upstream.splitOn "{{").length == 1 then
        known := known.push l.action.upstream
      known := known ++ ((l.action.spawnPolicy.map (·.repos)).getD []).toArray.map (·.toString)
    for r in ← Project.loadGlobalRoles do
      known := known ++ ((r.spawnPolicy.map (·.repos)).getD []).toArray.map (·.toString)
    for c in ← ApiClient.loadAllClients do
      known := known ++ c.policy.repos.toArray.map (·.toString)
    let unmatched := unmatchedPinsCovering kcfg known.toList
    unless unmatched.isEmpty do
      IO.eprintln s!"Warning: execution.options.images pins {String.intercalate ", " unmatched}, \
which no listener, role, API client or spawn policy names (projects on the tracker were not \
checked; matching ignores case). A misspelt key pins nothing."
  catch e => IO.eprintln s!"Could not check execution.options.images against the configured \
repositories: {e}"

/-- What a queue entry records once its run has returned: the queue status and the reason, read
    from the status `TaskRunner.runTask` returned and nothing else.

    The queue entry records exactly what the task record says. These used to be computed
    separately, and a run that exhausted its budget ended up `unfinished` in the task store and
    `done` in the queue — so `queue retry`, which reads queue status, could never pick it up.

    In particular a cancel is a cancel only if the run says so (`TaskRunner.attemptLoop`). The
    task's cancel token stays live until the entry is released, through `after.sh`, the closing of
    the environment and the writing of the record; a cancel that lands there finds the work done,
    and reading the token here would file a completed task as `cancelled` — which `queue retry`
    would run again. -/
def entryOutcome : TaskStore.TaskStatus → Queue.QueueStatus × String
  | .completed  => (.done, "the task completed")
  | .unfinished => (.unfinished,
      "the task stopped before it finished (a usage limit, its budget, or an interruption)")
  | .failed     => (.failed, "the task failed")
  | .cancelled  => (.cancelled, "cancelled")
  | .running    => (.done, "the task ended")

/-- Run the queue daemon in the foreground until it is asked to stop, and exit the process.

    Does not return: a graceful shutdown ends in `IO.Process.exit 0` once the last in-flight task
    has landed, which is what the drain on `SIGTERM` depends on. Returns `1` without starting
    anything if a daemon is already running, or if
    the execution backend's settings cannot be read. -/
def run (cfg : Config) : IO UInt32 := do
  -- Foreground mode
  if ← Queue.daemonRunning then
    IO.eprintln "Queue daemon is already running."
    return 1
  -- First, before anything slow. As PID 1 the daemon drops a signal it has no handler for, and
  -- the sweeps below take a minute and more on a large queue: a `docker stop` landing in that
  -- window was lost, so the daemon went on to claim work as if nothing had been asked and was
  -- SIGKILLed mid-task when the grace period ran out. The handler only counts; the watcher
  -- started further down reads a count already above zero and drains from its first tick.
  Utils.Signals.install
  let pid ← Queue.ownPid
  Queue.writePid pid
  IO.println s!"Queue daemon started (PID {pid})"
  -- Read before the sweep, which now depends on it: what a task can be carried on in is the
  -- execution backend's business.
  let appConfig ← loadAppConfig (cfg.configPath.map System.FilePath.mk)
  -- The execution backend's own settings, read once now. A backend whose `execution.options`
  -- cannot be read fails every task it is given, and some of what it reads strictly is a statement
  -- of what must not happen — an `absolute` image pin, an `allowed_task_images` list — so a daemon
  -- that started anyway would be one running tasks while its operator believes those hold.
  if let some f := Exec.factoryOf? appConfig.execution.backend then
    if let .error e := f.make appConfig.execution.options then
      IO.eprintln s!"Not starting: execution backend '{f.name}' is misconfigured: {e}"
      Queue.deletePid
      return 1
  warnUnmatchedPins appConfig
  -- Tasks the previous daemon handed over when it stopped (`Exec.tryHandOff`), still running in
  -- their pods: decided before the sweep, which would otherwise mark them interrupted, and carried
  -- on below once the daemon is up (`findAdoptions`). Their MCP ports are set aside at once, so
  -- that no task this daemon starts can be handed one an agent's relay is about to dial.
  let adoptions ← if appConfig.queue.reattachAfterRestart then
      try findAdoptions appConfig
      catch e => do
        IO.eprintln s!"Could not look for tasks to pick up; they will be resumed instead: {e}"
        pure #[]
    else pure #[]
  Server.reservePorts (adoptions.map fun (_, r) => UInt16.ofNat r.state.mcpPort)
  -- The per-task checkouts they were opened on are what their configuration is read from; the
  -- sweep of old ones below goes by age, and a task that has run for a day is still this one's.
  -- A checkout task's configuration copy and scratch directory sit beside its tree under the same
  -- name (`Repo.checkoutConfigPath`), and are as much the live task's.
  for (_, r) in adoptions do
    for p in [r.state.repoPath, r.state.repoPath ++ ".config", r.state.repoPath ++ ".tmp"] do
      if ← System.FilePath.pathExists p then
        try discard <| IO.Process.output { cmd := "touch", args := #[p] }
        catch _ => pure ()
  -- Startup cleanup. The entries swept here are recorded (`Queue.interruptedFile`): they are the
  -- tasks this restart interrupted, which `Queue.resumeInterrupted` below may pick up again.
  let _ ← Queue.markStaleRunningAsUnfinished (keep := adoptions.map (·.1.id))
  Queue.cancelStaleConcertEntries
  for (id, why) in ← Queue.failRemovedBackendEntries do
    IO.eprintln s!"Failed queue entry {id}: {why}"
  Queue.cancelStaleRunningConcerts
  -- After the entry sweeps, not before: the sweep is what makes the entries of the last
  -- daemon's in-flight tasks non-`running`, and non-`running` is what this reads as proof that
  -- the record beside them is stale. It repairs the historical backlog in the same pass, since
  -- an entry that stopped being `running` several daemons ago says exactly the same thing.
  let repairedRecords ← Queue.reconcileStaleTaskRecords
  if repairedRecords > 0 then
    IO.println s!"Marked {repairedRecords} stranded task record(s) unfinished."
  -- Which PAT a repository resolves to is otherwise invisible until a call fails, and it fails as
  -- a 404 — GitHub's answer for a private repository the token cannot see is the same as its
  -- answer for one that does not exist. Printed once at startup so the mapping is on the record
  -- before anything goes looking for it. Labels only; the tokens themselves are never logged.
  let patCoverage := appConfig.patCoverage
  unless patCoverage.isEmpty do
    IO.println s!"GitHub PAT sources ({patCoverage.size}, most specific match wins; anything \
uncovered falls back to {if appConfig.pat.isEmpty then "an unset github.pat" else "github.pat"}):"
    for line in patCoverage do
      IO.println s!"  {line}"
  -- Concurrency limits: the `queue` block in config.json, overridden by the flags for a single
  -- run. Resolved here rather than at the top of the handler because it needs the config, and
  -- `max 1` because zero workers would be a daemon that silently never runs anything.
  let parallelLimit := max 1 <|
    cfg.parallel.getD appConfig.queue.parallel
  let parallelLimitPerRepo := max 1 <|
    cfg.parallelPerRepo.getD appConfig.queue.parallelPerRepo
  -- On a backend that keeps each task's workspace itself, a slot is only a count: no tree in it is
  -- worth waiting for. See `Queue.ClaimContext.slotsHoldTrees`.
  let slotsHoldTrees := !Exec.keepsWorkspaces appConfig.execution
  if !slotsHoldTrees then
    IO.println "Execution backend keeps task workspaces itself; clone slots only count tasks."
  -- Per-task checkouts a dead task left: on every backend, since a task checked out at a commit
  -- gets one wherever it runs. And whatever their age, the temporary refs a checkout made while it
  -- was being prepared (`Repo.clearCrashLeftovers`).
  Repo.sweepTaskDirs
  Repo.clearCrashLeftovers
  -- Shared concurrency primitives
  let shutdownToken  ← Std.CancellationToken.new
  -- Every task running right now and the token that stops it (one row per worker), which is
  -- what a `cancel` off the control socket reaches — for one entry, or for all of them.
  let activeTaskTokens ← Std.Mutex.new (Array.empty : Array ActiveTask)
  let nextTokenId ← IO.mkRef (0 : Nat)
  -- Mutex serialising the "find next pending + mark running" claim operation.
  let claimMutex ← Std.BaseMutex.new
  -- Serialises resuming a picked-up task that could not be carried on (`runEntryBody`): each such
  -- resume decides from a snapshot of the whole queue, and two at once could queue one task's
  -- continuation twice.
  let resumeMutex ← Std.BaseMutex.new
  -- Tracks which task slots are currently occupied per repo (fork key), and the total
  -- number of running tasks. Both are protected by claimMutex.
  let activeSlots ← IO.mkRef ({} : Std.HashMap String (Array Nat))
  let totalActive ← IO.mkRef (0 : Nat)
  -- Set while a task on a backend that is not parallel-safe holds the daemon exclusively.
  -- Also protected by claimMutex.
  let exclusiveActive ← IO.mkRef false
  -- The tasks being picked up are this daemon's running tasks from the start: each gets its row in
  -- `activeTaskTokens` and its slot counted *now*, before the socket server, the reaper or any
  -- worker exists — the reaper reads an entry that is `running` with no row as abandoned, and a
  -- worker reads `totalActive` as the room it has. Their workers start further down, once
  -- `runEntry` exists. No lock: nothing else is running yet.
  let mut adopted : Array (Queue.QueueEntry × TaskRunner.Reattach × Nat × Nat ×
      Std.CancellationToken) := #[]
  for (entry, r) in adoptions do
    let tokenId ← nextTokenId.modifyGet (fun n => (n, n + 1))
    let token ← Std.CancellationToken.new
    activeTaskTokens.atomically (·.modify (·.push { tokenId, entryId := entry.id, token }))
    let occupied := (← activeSlots.get).getD entry.slotKey #[]
    let slot := entry.slot.getD ((List.range (occupied.size + 1)).find? (!occupied.contains ·)
      |>.getD occupied.size)
    activeSlots.modify (fun m => m.insert entry.slotKey (occupied.push slot))
    totalActive.modify (· + 1)
    if !TaskRunner.backendIsParallelSafe entry.backend then exclusiveActive.set true
    adopted := adopted.push (entry, r, slot, tokenId, token)
  -- Repair one entry that is `running` on disk with no worker behind it, and say whether it
  -- needed repairing. Defined up here beside the two things it consults, because both the
  -- reaper fiber and a `cancel` that finds nothing to cancel ask exactly this question — the
  -- socket handler is spawned long before the reaper is.
  let reapIfAbandoned (entryId : String) : IO Bool := do
    -- The decision and the write are one critical section, under the lock a claim also takes.
    -- Read-then-act would let an entry claimed between the two — `running` on disk, its row
    -- pushed a moment after this read of the table — be reaped while its worker was starting.
    -- Both facts are therefore re-established here rather than carried in from the scan.
    --
    -- The table is this process's, so this is sound only while one daemon runs against a data
    -- directory, which `daemonRunning` and the pid file already enforce for the queue (the
    -- compose deployment's second service is `orchestrad dashboard`, which runs no workers).
    -- Two queue daemons over one directory would each see the other's live entries as
    -- abandoned and reap them within the tick.
    claimMutex.lock
    try
      -- The table is read *before* the entry, never after. A live set sampled after a `running`
      -- snapshot can have lost a row that the snapshot predates — worker lands the task, writes
      -- the entry terminal, retires its row, all between the two reads — and the resulting pair
      -- ("running", "no worker") would reap a run that had already finished, reverting a `done`
      -- entry to `unfinished`. In this order that pair cannot arise: a table still holding the
      -- row fails `shouldReap`'s second test, and a table that has lost it means the terminal
      -- write already landed, which fails the first. Neither `finish` nor the retirement takes
      -- `claimMutex`, so the lock does not stand in for this.
      let live ← activeTaskTokens.atomically (·.get)
      let some current ← Queue.loadEntry entryId | return false
      unless Queue.shouldReap (live.map (·.entryId)) current do return false
      Queue.saveEntry { current with status := .unfinished }
        { actor := "daemon", reason := some "no worker was running it; marked unfinished" }
      -- `unfinished` rather than `failed`, matching the startup sweep: nothing here knows
      -- whether the run was going to succeed, and `unfinished` is the status that leaves the
      -- entry retryable instead of passing a verdict the daemon never actually reached.
      if let some taskId := current.taskId then
        let _ ← Queue.markTaskUnfinished taskId
      return true
    finally
      claimMutex.unlock
  -- Withdraw one pending entry, deciding and writing under the lock a claim takes, for the same
  -- reason `reapIfAbandoned` does: an entry claimed between a read and a write would otherwise
  -- run while its row says `cancelled`.
  let withdrawPending (entryId : String) (who : Queue.Transition) : IO Bool := do
    claimMutex.lock
    try Queue.cancelIfStillPending entryId who
    finally claimMutex.unlock
  -- Concert manager: handles suspended concert fibers waiting for task results.
  let concertMgr ← ConcertManager.new
  -- Interactive sessions. Their clone slots come out of the same table the queue claims from,
  -- through the two closures below, so a session and a task can never be handed the same slot.
  -- Reserving through `claimMutex` — the mutex the claim path already holds — is what makes
  -- that true rather than merely likely.
  --
  -- A session's slot is *not* counted in `totalActive`: that number bounds how many agents are
  -- working at once, and a session waiting for someone to type is not working. The per-repo
  -- limit is a different question — it bounds how many working trees a repository has — and a
  -- session holds one of those for as long as it lives, so it is counted there.
  let reserveInteractiveSlot (fork : Repository) : IO (Option Nat) := do
    claimMutex.lock
    try
      let occupied := (← activeSlots.get).getD fork.toString #[]
      let some (slot, _) := Queue.chooseSlot occupied parallelLimitPerRepo none | return none
      activeSlots.modify (fun m => m.insert fork.toString (occupied.push slot))
      return some slot
    finally claimMutex.unlock
  let releaseInteractiveSlot (fork : Repository) (slot : Nat) : IO Unit := do
    claimMutex.lock
    try
      let occupied := (← activeSlots.get).getD fork.toString #[]
      activeSlots.modify (fun m => m.insert fork.toString (occupied.filter (· != slot)))
    finally claimMutex.unlock
  let interactive ← Interactive.Manager.new
    { maxSessions        := appConfig.interactive.maxSessions
      idleTimeoutSeconds := appConfig.interactive.idleTimeoutSeconds
      residents          := appConfig.residents }
    reserveInteractiveSlot releaseInteractiveSlot
  -- Sessions on disk describe agent processes that died with the last daemon. Closed before
  -- anything can read them, so a client never attaches to a conversation that will not answer.
  Interactive.reconcile
  -- And the kleis tokens those processes held, which a daemon that died did not revoke.
  try Interactive.revokeLeftoverSessionTokens appConfig.kleis
  catch e => IO.eprintln s!"Could not revoke the sessions' leftover kleis tokens: {e}"
  -- Each resident's session, created asleep if it has none (`docs/design/resident-sessions.md`
  -- §3.1), before anything can address one by name. Never at the cost of the start.
  try interactive.refreshResidents
  catch e => IO.eprintln s!"Could not prepare the residents: {e}"
  -- What the last daemon left running on the execution backend — pods, for kubernetes — goes
  -- now: after the sweeps and `Interactive.reconcile`, so every run and session this database
  -- knows of has stopped being `running`, and before the first worker or session of this daemon
  -- exists. A leftover is decided by this database alone (`isLeftover`): an id it knows and
  -- does not have running. With task volumes it is also what lets the resumes queued next take
  -- their workspace back, which `acquireWorkspaceClaim` refuses while a holder's pod is alive.
  -- Best effort: a backend that cannot be reached here costs capacity until the pods' own
  -- deadline, not a daemon that will not start.
  try Exec.reclaim appConfig.execution isLeftover
  catch e => IO.eprintln s!"Could not clean up after the previous daemon: {e}"
  -- Tasks a restart interrupted, picked up again where they stopped (`Queue.resumeEntryFor`
  -- says which qualify). Only where the conversation and the tree it is about outlive the run —
  -- on a backend that keeps workspaces; elsewhere a slot may have been reset under them, and
  -- the entries stay `unfinished` for `orchestra queue retry` as before. Queued before the
  -- workers start so they are claimed in the usual order, with nothing special about them
  -- beyond the prompt. Read from what the sweep recorded (`Queue.interruptedFile`), so a daemon
  -- that died between its sweep and here leaves the list to this one.
  if appConfig.queue.resumeAfterRestart && !slotsHoldTrees then
    -- Never at the cost of the start: a resume that cannot be decided leaves its entry
    -- `unfinished`, which is where it was without this.
    try
      let resumed ← Queue.resumeInterrupted appConfig.execution (← Usage.nowEpoch)
      if resumed > 0 then
        IO.println s!"Queued {resumed} continuation(s) of tasks the restart interrupted."
    catch e => IO.eprintln s!"Could not resume the tasks the restart interrupted: {e}"
  else
    -- Nothing will be resumed under this configuration, so the list is not kept for a later
    -- start that might: by then those runs are not the restart's to pick up.
    try Queue.clearInterrupted catch _ => pure ()
  -- Socket server: receives control requests (add_task, add_concert, cancel, shutdown).
  let socketPath ← Queue.socketFile
  try Utils.UnixSocket.Server.unlink socketPath catch _ => pure ()
  let socketServerRef ← IO.mkRef (none : Option Utils.UnixSocket.Server)
  let _socketTask ← IO.asTask (prio := .dedicated) do
    try
      let server ← Utils.UnixSocket.Server.listen socketPath
      socketServerRef.set (some server)
      repeat do
        let conn ← server.accept
        let _h ← IO.asTask (prio := .dedicated) do
          handleSocketRequest conn appConfig concertMgr cfg.debug shutdownToken activeTaskTokens
            reapIfAbandoned
            withdrawPending
            interactive
    catch _ => pure ()
  -- Signal watcher: turns SIGTERM/SIGINT into the same graceful drain as `queue shutdown`.
  -- Needed because the daemon is PID 1 in the container image, where `docker stop` is the way in
  -- and `queue shutdown` is not: draining works, but the daemon's exit stops the container and
  -- the restart policy immediately brings up a new one. Handling the signal is also what makes
  -- it deliverable at all — PID 1 ignores signals left at their default disposition, so before
  -- this, `docker stop` fell through to SIGKILL and left in-flight entries stuck in `running`.
  --
  -- Polled rather than acted on inside the handler itself: a signal handler may not touch the
  -- Lean heap, so it only bumps a counter (ffi/Signal.c) and the real work happens here. The
  -- 200ms tick is well inside any sane `docker stop` grace period and costs nothing when idle.
  -- The handler itself went in at the top of `run`.
  let _signalTask ← IO.asTask (prio := .dedicated) do
    let mut announced := false
    repeat
      let n ← Utils.Signals.count
      if n > 0 && !announced then
        announced := true
        if appConfig.queue.reattachAfterRestart then
          IO.println "Received termination signal; handing in-flight tasks over to the next \
daemon where they can be, finishing the rest before shutting down."
        else
          IO.println "Received termination signal; finishing in-flight tasks before shutting down."
        IO.println "Send it again to cancel them instead."
        Exec.requestHandOff
        Exec.requestStop
        shutdownToken.cancel .shutdown
      -- A second signal escalates to `queue shutdown --force`: whoever is stopping us has said
      -- once that they are willing to wait, and then changed their mind.
      if n > 1 then
        IO.println "Second termination signal; cancelling in-flight tasks."
        let actives ← activeTaskTokens.atomically (·.get)
        for a in actives do
          Queue.noteCancel a.entryId
            { actor := "daemon", reason := some "a second termination signal cancelled the daemon's running tasks" }
          a.token.cancel .cancel
        break
      IO.sleep 200
  -- Helper: atomically claim the next pending entry, marking it as running.
  -- Serialised by claimMutex so that multiple workers cannot claim the same entry.
  -- Returns (entry, slot, tokenId, token, reuseTree):
  --   slot       index of the per-repo task slot reserved for this entry. Slots are
  --              independent clones, so the entry's agent can create any branch name it
  --              likes without colliding with another task running on the same repository.
  --   tokenId    cancellation-token id, allocated here rather than in `runEntry` because
  --              `IO.Ref.modifyGet` is not atomic across workers: two of them racing on it
  --              are handed the same id, and retiring one would then drop the other task's
  --              token, leaving `queue cancel` unable to reach a running task.
  --   token      the cancellation token itself, minted and registered here rather than by the
  --              worker, so that it is in `activeTaskTokens` before the entry is `running` on
  --              disk. The reaper reads the gap between those two as death, so there must not
  --              be one.
  --   resumeFrom set when this entry continues a previous task and got that task's slot back
  --              *with its tree intact*, naming the predecessor entry.
  -- The decision itself lives in `Queue.claimDecision`, which is a function of its inputs and
  -- therefore testable; this wrapper is only the locking and the bookkeeping around it.
  -- Both helpers unlock via `finally`: reading the queue directory and saving an entry
  -- are file operations that can throw, and leaving the mutex held would wedge every
  -- worker in the pool for the rest of the daemon's life.
  -- Which authentication source an entry may run on, asked once per claim attempt.
  --
  -- Entries whose sources are all usage-limited are reported as `wait`, which leaves them
  -- pending: unlike a cancellation, waiting costs nothing and the entry runs the moment the
  -- window resets, without anyone having to re-queue it. The reason is logged once per entry so
  -- a queue that looks stalled says why it is stalled.
  let authWaitNoted ← IO.mkRef ({} : Std.HashSet String)
  let resolveEntryAuth (running : String → Nat) (e : Queue.QueueEntry)
      : IO Queue.AuthDecision := do
    let backend := e.backend.getD "claude"
    -- Per-entry config, so an entry pinned to a different config file is judged against the
    -- auth sources that file declares.
    let entryCfg ← match e.configPath with
      | none    => pure appConfig
      | some cp => try loadAppConfig (some (System.FilePath.mk cp)) catch _ => pure appConfig
    -- `refresh := false`: this runs under `claimMutex`, and polling stale sources here held the
    -- mutex for hours at a time. The usage poller below keeps the stored numbers current for
    -- `appConfig`'s sources. A source only `entryCfg` declares is never polled here; it learns
    -- its limits from `markLimited` alone, as a backend with polling off does.
    --
    -- `running` is the agents already on each source. Counting them is what keeps a burst of
    -- claims between two polls from all reading the same numbers and landing on one account.
    match ← Usage.resolveLabel entryCfg backend e.authSources e.authSource e.authMode e.model
        (refresh := false) (running := running) with
    | .ok label =>
      authWaitNoted.modify (·.erase e.id)
      -- Stamp the source as used *here*, while `claimMutex` is still held and before any other
      -- worker can resolve. `distribute` breaks ties on least-recently-used, and this is the
      -- only point at which that ordering is serialised: recording it once the task is actually
      -- launching would be several seconds later — a clone and a token mint later — by which
      -- time every other worker claiming in that window has read the same stale timestamp and
      -- picked the same account, which is precisely what `distribute` exists to avoid.
      if let some l := label then Usage.markUsed backend l
      return .use label
    | .error reason =>
      unless (← authWaitNoted.get).contains e.id do
        authWaitNoted.modify (·.insert e.id)
        IO.println s!"  Entry {e.id} waiting on {backend} usage limits: {reason}"
      return .wait reason
  let claimNextEntry : IO (Option (Queue.Claim × Nat × Std.CancellationToken)) := do
    claimMutex.lock
    try
      -- Asked again under the lock: a worker that passed its loop's check just before a stop must
      -- not start a task the stop (a hand-off above all) is no longer accounting for.
      if ← shutdownToken.isCancelled then return none
      let slotMap ← activeSlots.get
      let pending ← Queue.pendingEntries
      if pending.isEmpty then return none
      -- Read once per claim, not once per entry considered: nothing changes it until this claim
      -- writes its entry `running`, and the next claim reads it again. After the pending check,
      -- so an idle worker polling an empty queue every second does not pay for it.
      let running ← Queue.runningPerAuthSource
      let ctx : Queue.ClaimContext := {
        occupiedSlots   := slotMap
        total           := ← totalActive.get
        exclusiveActive := ← exclusiveActive.get
        parallelLimit
        perRepoLimit    := parallelLimitPerRepo
        parallelSafe    := TaskRunner.backendIsParallelSafe
        slotsHoldTrees
        resolveAuth     := resolveEntryAuth running
        now             := some (← Usage.nowEpoch)
      }
      let some claim ← Queue.claimDecision ctx pending Queue.entryForTask Repo.poolOccupant
        | return none
      let e := claim.entry
      let occupied := slotMap.getD e.slotKey #[]
      let tokenId ← nextTokenId.modifyGet (fun n => (n, n + 1))
      -- Ahead of the token and the write, deliberately. This is the last thing in the claim
      -- that can realistically throw — a closed log pipe under `docker stop`, ENOSPC — and the
      -- bookkeeping below it is not rolled back by anything, since `releaseEntry` runs only
      -- from `runEntry` and a throwing claim never reaches it. Printing here means such a throw
      -- escapes with the entry still pending, no row registered and no slot taken, instead of
      -- leaking a clone slot and possibly wedging `exclusiveActive` for the daemon's lifetime.
      if slotsHoldTrees && e.continuesFrom.isSome && claim.resumeFrom.isNone then
        IO.eprintln s!"  Note: queue entry {e.id} continues a previous task but no longer has \
its workspace; it will start from a clean checkout."
      -- The cancellation token goes up *before* the entry is written `running`, and under the
      -- same lock, because "running on disk, absent from this table" is the whole of the
      -- reaper's test for an abandoned run. Minting it where the worker starts instead — a
      -- clone and a config load later — leaves every freshly claimed entry looking exactly
      -- like an abandoned one for as long as that gap lasts, and the reaper would put healthy
      -- tasks down at the moment of their birth. In this order the table covers every entry
      -- that is `running` on disk, with no window and no grace period to tune.
      let taskToken ← Std.CancellationToken.new
      let dropToken : IO Unit :=
        activeTaskTokens.atomically (·.modify (·.filter (·.tokenId != tokenId)))
      activeTaskTokens.atomically
        (·.modify (·.push { tokenId, entryId := e.id, token := taskToken }))
      -- Everything from here to the return is guarded, not only the write. `runEntry`'s
      -- `finally` is the sole thing that retires a row, and it never runs for a claim that
      -- threw — so an exception anywhere in this tail would strand the row for the life of the
      -- daemon. That is worse than the bug the reaper exists to fix rather than an instance of
      -- it: a stranded row is what tells the reaper the entry is *alive*, so the entry becomes
      -- unreapable, and `cancel` reports success while cancelling a token nobody holds. What
      -- remains below is a file write and three `IO.Ref` updates; the note that could also have
      -- thrown was moved above the push rather than guarded here.
      try
        -- Record the resolved source on the entry, so `orchestra queue list` and any later
        -- continuation show which account actually ran it. In its own field: `authSource` is the
        -- request, and an entry run again must be resolved afresh, not sent back to this account.
        let source := claim.authSource.orElse fun _ => e.authSource
        let onSource := match source with
          | some l => s!", on auth source {l}"
          | none   => ""
        Queue.saveEntry { e with
          status := .running, slot := some claim.slot
          resolvedAuthSource := source }
          { actor := "daemon", reason := some s!"claimed into slot {claim.slot}{onSource}" }
        activeSlots.modify (fun m => m.insert e.slotKey (occupied.push claim.slot))
        totalActive.modify (· + 1)
        if !TaskRunner.backendIsParallelSafe e.backend then exclusiveActive.set true
      catch err =>
        dropToken
        throw err
      return some (claim, tokenId, taskToken)
    finally
      claimMutex.unlock
  -- Helper: release the slot held by a completed entry.
  let releaseEntry (entry : Queue.QueueEntry) (slot : Nat) : IO Unit := do
    claimMutex.lock
    try
      let occupied := (← activeSlots.get).getD entry.slotKey #[]
      activeSlots.modify (fun m => m.insert entry.slotKey (occupied.filter (· != slot)))
      totalActive.modify (fun t => if t > 0 then t - 1 else 0)
      if !TaskRunner.backendIsParallelSafe entry.backend then exclusiveActive.set false
    finally
      claimMutex.unlock
  -- Helper: run one queue entry to completion and update its status.
  -- Also signals the ConcertManager if the entry belongs to a concert.
  -- slot: index of the per-repo task slot reserved for this entry by `claimNextEntry`.
  -- The slot directory is prepared (created if absent, otherwise reset to a clean default
  -- branch) inside the try below. The slot is released by `runEntry`, which wraps this.
  let runEntryBody (entry : Queue.QueueEntry) (slot : Nat)
      (taskToken : Std.CancellationToken)
      (resumeFrom : Option String) (authSource : Option String)
      -- A task the previous daemon handed over, carried on rather than started.
      (reattach : Option TaskRunner.Reattach) : IO Unit := do
    -- Terminal writes go through here rather than saving the claim-time snapshot: a socket
    -- `cancel`, a listener, or a cascade from another worker can rewrite this entry's file
    -- while the task runs, and writing the stale snapshot back would silently revert it.
    let finish (status : Queue.QueueStatus) (taskId : Option String)
        (outputJson : Option Lean.Json) (why : Option String := none) : IO Unit := do
      let cur := (← Queue.loadEntry entry.id).getD entry
      -- A cancellation is whoever pulled the token (`Queue.noteCancel`); anything else is this
      -- daemon recording how the run ended.
      -- Taken whatever the status, so a note for a run that landed before its token was read
      -- does not outlive it.
      let note ← Queue.takeCancelNote entry.id
      let note := if status == .cancelled then note else none
      let who : Queue.Transition := note.getD { actor := "daemon", reason := why }
      Queue.saveEntry { cur with
        status
        taskId     := taskId.orElse (fun _ => cur.taskId)
        outputJson := outputJson.orElse (fun _ => cur.outputJson) } who
    -- Record which task this entry became as soon as the task exists, rather than when it ends.
    -- The entry is the only handle the queue, the concert steps and the overview have on a run,
    -- and everything that wants the run itself — the dashboard's log above all — has to get
    -- there through this field. Writing it at `finish` meant a task was linkable only once it
    -- was over: for the whole time an agent was working, its trace was reachable by nothing on
    -- screen. Re-read-then-write like `finish`, for the same reason.
    -- Only on a successful re-read, and only this one field, which is where it parts company
    -- with `finish`. `entry` is the *pre-claim* snapshot: `claimNextEntry` writes `running` and
    -- the slot to disk but hands the worker the original, so falling back to it here would put
    -- a running entry back as pending and slotless — free for another worker to claim and run a
    -- second time. `finish` can afford the fallback because it always writes `status` itself.
    let announce (taskId : String) : IO Unit := do
      if let some cur ← Queue.loadEntry entry.id then
        -- A retry points the entry at its new run, and the record of the old one is orphaned
        -- by that write: nothing references it afterwards, so neither the reaper nor the
        -- startup reconciliation can ever reach it again. If that run died without landing,
        -- this is the last moment its record can be told. Only a record still at `running` is
        -- touched, so a predecessor that finished properly keeps the verdict it earned.
        if let some previous := cur.taskId then
          if previous != taskId then
            let _ ← Queue.markTaskUnfinished previous
        Queue.saveEntry { cur with taskId := some taskId }
    let task : Task := {
      i := entry.inputType, o := entry.outputType
      ioTask := {
        repo             := entry.repo
        mode             := entry.mode
        prompt           := entry.prompt
        goal             := entry.goal
        agent            := entry.agent
        systemPrompt     := entry.systemPrompt
        prependPrompt    := entry.prependPrompt
        backend          := entry.backend
        model            := entry.model
        budget           := entry.budget
        memory           := entry.memory
        identity         := entry.identity
        kleisToken       := entry.kleisToken
        kleisSpec        := entry.kleisSpec
        kleisRoleSpec    := entry.kleisRoleSpec
        kleisNarrow      := entry.kleisNarrow
        authSource       := entry.authSource
        authSources      := entry.authSources
        authMode         := entry.authMode
        tools            := entry.tools
        readOnly         := entry.readOnly
        priority         := entry.priority
        issueNumber        := entry.issueNumber
        projectId          := entry.projectId
        issueId            := entry.issueId
        role               := entry.role
        prLabels           := entry.prLabels
        triageAddLabels    := entry.triageAddLabels
        triageRemoveLabels := entry.triageRemoveLabels
        spawnPolicy        := entry.spawnPolicy
        scopeRoot          := entry.scopeRoot
        executionImage     := entry.executionImage
        checkout           := entry.checkout
        resources          := entry.resources
        nodeSelector       := entry.nodeSelector
        apiClient          := entry.apiClient
      }
    }
    -- If this entry holds a pre-claimed issue, release it back to open on any
    -- unhandled exception so the issue never gets permanently stuck.
    let releaseClaimOnError : IO Unit := do
      match entry.projectId, entry.issueId with
      | some pid, some iid =>
        let now ← TaskStore.currentIso8601
        let _ ← Project.release TaskRunner.globalClaimManager pid iid .open now
      | _, _ => pure ()
    try
      -- Inside the `try` so that a bad per-entry config path is reported as a failed
      -- entry rather than escaping and taking the worker down with it.
      let entryCfg ← match entry.configPath with
        | none    => pure appConfig
        | some cp => loadAppConfig (some (System.FilePath.mk cp))
      -- Preparing the slot sits inside the `try` so that a failure here — a clone that
      -- cannot be created, a fetch that cannot reach GitHub — is reported through the same
      -- path as any other task failure: the entry is marked failed, a pre-claimed issue is
      -- released, and a concert waiting on this step is signalled instead of hanging until
      -- the daemon shuts down.
      -- `resumeFrom` for a continuation that got its predecessor's slot back: the resumed
      -- agent's context describes a tree it expects to still be there. `ensureSlot` re-checks
      -- that the tree really is the predecessor's before keeping it.
      -- `occupant` stamps this entry as the owner of the tree it leaves behind, which is what
      -- a later continuation of *this* task will check.
      -- `runTask` prepares the slot itself, since doing so needs the installation token.
      let (taskId, taskStatus, outputJson) ← TaskRunner.runTask entryCfg task 0 cfg.debug
        (continuesFrom := entry.continuesFrom) (series := entry.series)
        (cancelToken := some taskToken) (interactive := false)
        (slotOverride := some { slot, occupant := some entry.id, resumeFrom })
        (preresolvedAuth := authSource)
        (onStart := announce) (reattach := reattach)
        (handOverable := Queue.handOverable entry (sameExecutionAs entryCfg appConfig))
      let (queueStatus, why) := entryOutcome taskStatus
      if queueStatus == .cancelled then
        finish .cancelled (some taskId) none (some why)
        IO.println s!"  Task cancelled."
        ConcertManager.signal concertMgr (entry.concertStepKey.getD "") outputJson
      else
        finish queueStatus (some taskId) outputJson (some why)
        match taskStatus with
        | .unfinished =>
          -- Nothing is cancelled here any more. The source that ran out is now marked in the
          -- usage store, so entries that would land on it are held back at claim time and every
          -- other entry — different account, different backend, different model family — keeps
          -- running. Dependents still go, because they were queued to continue *this* task's
          -- session and it did not finish.
          Queue.cancelDependents taskId
          IO.println s!"  Task unfinished; entry stays retryable and dependents were cancelled."
          ConcertManager.signal concertMgr (entry.concertStepKey.getD "") none
        | _ =>
          if let some key := entry.concertStepKey then
            ConcertManager.signal concertMgr key outputJson
    catch e =>
      -- With no status to go by, the token is all there is: a run that threw after a cancel
      -- was most likely brought down by it.
      let explicitlyCancelled := (← taskToken.getCancellationReason) == some .cancel
      -- A task picked up from the previous daemon that failed before it was a running task again
      -- (`TaskRunner.Reattach.started`): whatever the error, its agent may still be working in a
      -- pod nobody now watches. That pod goes, with what was kept for it — its record of where it
      -- was, its kleis token, its MCP port — and the task is resumed from its conversation below,
      -- as any task a restart interrupted is.
      let abandoned ← match reattach with
        | some r => pure (fallsBackToResume (Exec.isReattachFailed e) (← r.started.get))
        | none => pure false
      let mut podGone := true
      if abandoned then
        if let some r := reattach then
          IO.eprintln s!"  Queue entry {entry.id} could not be picked up: {e}"
          podGone ← abandonAdoption appConfig r
      if explicitlyCancelled then
        IO.eprintln s!"  Task cancelled (with error: {e})"
        try finish .cancelled none none (some s!"cancelled ({e})") catch _ => pure ()
        ConcertManager.signal concertMgr (entry.concertStepKey.getD "") none
      else if Exec.isNoRoom e then
        -- Nowhere to run it yet, and nothing wrong with it: back in the queue, as if never
        -- claimed. The task record this attempt made is left `running` here and closed as
        -- unfinished by `announce` when the entry is next claimed, or by the startup sweep.
        -- A pre-claimed issue stays with the entry, which still means to work on it.
        -- When a node it may run on is away, held for a while (`QueueEntry.putBackFor`), so that
        -- the slot it frees goes to other work rather than straight back to this one; when the
        -- node is only busy or the quota full, claimable at once in its turn. Unless the daemon is
        -- stopping: then it is put back as it was, for the next start to claim.
        if ← Exec.stopRequested then
          IO.println s!"  Queue entry {entry.id} put back to pending: {e}"
          try finish .pending none none (some s!"put back: the daemon is stopping ({e})") catch _ => pure ()
        else
          try
            let cur := (← Queue.loadEntry entry.id).getD entry
            let back := cur.putBackFor (Exec.isNoRoomAway e) (← Usage.nowEpoch)
            Queue.saveEntry back { actor := "daemon", reason := some s!"put back: no room to run it yet ({e})" }
            if back.notBefore.isSome then
              IO.println s!"  Queue entry {entry.id} put back to pending, not claimed again for \
{Queue.putBackDelaySeconds back.putBacks / 60} min (its node away {back.putBacks} time(s) in a \
row): {e}"
            else
              IO.println s!"  Queue entry {entry.id} put back to pending: {e}"
          catch _ => pure ()
      else if abandoned then
        -- What it would have been without the hand-off: interrupted by the restart, and resumed in
        -- a new pod from its conversation (`Queue.resumeInterrupted`) — this entry alone, under a
        -- lock, so two of these at once cannot both decide from the same snapshot of the queue
        -- and queue the same continuation twice. Only once its old pod is confirmed gone; until
        -- then it is left on the interrupted list for a later start, whose `reclaim` removes the
        -- pod before anything is resumed.
        try
          finish .unfinished none none (some s!"could not be picked up after a daemon restart: {e}")
          if appConfig.queue.resumeAfterRestart && !slotsHoldTrees then
            if !podGone then
              IO.eprintln s!"  Queue entry {entry.id}: its old pod could not be confirmed gone, so \
it is not resumed now; the next start removes the pod and resumes it"
              Queue.recordInterrupted #[entry.id]
            else
              resumeMutex.lock
              try
                let n ← Queue.resumeInterrupted appConfig.execution (← Usage.nowEpoch)
                  (only := some #[entry.id])
                if n == 0 then
                  IO.println s!"  Queue entry {entry.id} stays unfinished (see above for why)"
              finally resumeMutex.unlock
        catch e2 => IO.eprintln s!"  Could not resume queue entry {entry.id} either: {e2}"
      else
        IO.eprintln s!"Queue entry {entry.id} failed: {e}"
        try finish .failed none none (some s!"failed: {e}") catch _ => pure ()
        try releaseClaimOnError catch _ => pure ()
        ConcertManager.signal concertMgr (entry.concertStepKey.getD "") none
  -- The release wraps the *whole* body, not just the part that runs the task: an exception
  -- anywhere in it would otherwise escape past the release and leak the slot. A leaked slot is
  -- never recovered, so a handful of them permanently shrink the pool until the daemon is
  -- restarted.
  --
  -- Retiring the token is part of that same release, and is the *only* place it happens. The
  -- body used to drop it on each of its own exit paths, which put the drop before the terminal
  -- status was written and opened a stretch where a task that had already landed looked, to
  -- anything reading this table, exactly like one that had died. Here it runs after the body
  -- has finished writing, in every case including the one where writing itself threw. That is
  -- the second half of the reaper's invariant: a row is present from before the entry is
  -- `running` on disk until after it stops being so, and its absence therefore means the run
  -- is over rather than merely nearly over.
  let runEntry (entry : Queue.QueueEntry) (slot : Nat) (tokenId : Nat)
      (taskToken : Std.CancellationToken)
      (resumeFrom : Option String) (authSource : Option String)
      (reattach : Option TaskRunner.Reattach) : IO Unit := do
    try runEntryBody entry slot taskToken resumeFrom authSource reattach
    finally
      activeTaskTokens.atomically (·.modify (·.filter (·.tokenId != tokenId)))
      releaseEntry entry slot
  -- Usage poller: refresh every configured OAuth source on a slow cadence.
  --
  -- Claim-time resolution reads the stored numbers and never polls, because it runs under
  -- `claimMutex`. Only concert steps, which pick their source outside that mutex, still refresh
  -- on their own. So this is what notices that a *blocked* source has come back, and what keeps
  -- `orchestra usage` truthful. Errors are swallowed per source inside `refreshAll`; an
  -- unreachable endpoint must not take the fiber down.
  -- Only backends that opt into polling; a fully-disabled config spawns no poll fiber at all.
  let usageBackends := appConfig.agentAuthConfigs.toList.filterMap fun a =>
    if a.pollUsage then some a.name else none
  if !usageBackends.isEmpty then
    let _usageTask ← IO.asTask (prio := .dedicated) do
      while !(← shutdownToken.isCancelled) do
        -- With the agents running on each source, so each poll also teaches how fast they
        -- consume it (`Usage.Estimate`).
        let running ← try some <$> Queue.runningPerAuthSource catch _ => pure none
        for backend in usageBackends do
          try Usage.refreshAll appConfig backend (running := running)
          catch e => IO.eprintln s!"[usage] poll failed for {backend}: {e}"
        -- Five minutes between sweeps: fast enough that a reset is picked up promptly, slow
        -- enough that an idle daemon makes a handful of requests an hour.
        for _ in List.range Usage.pollIntervalSecs.toNat do
          if ← shutdownToken.isCancelled then break
          IO.sleep 1000
  -- Listeners: one fiber each, and the *set* of them is rescanned rather than fixed at
  -- start-up.
  --
  -- Before configuration became writable at run time, reading the directory once was equivalent
  -- to reading it repeatedly: nothing could add a listener to a running daemon. Now the API can,
  -- and a listener created through it that only started polling after the next restart would
  -- make "live configuration" true of every field except the one that decides whether the
  -- listener exists at all. So the supervisor below picks up new config files, and each fiber
  -- retires itself when its own config disappears — which is what makes a delete take effect
  -- too, rather than leaving a fiber polling a config nobody can see any more.
  --
  -- The scan is a directory read every `listenerScanSeconds`, not a filesystem watch: the
  -- listeners directory holds a handful of small files, an inotify watch would be a second
  -- mechanism to get wrong, and fifteen seconds is far inside the interval of any listener.
  let listenerScanSeconds : Nat := 15
  let listenerFibers ← IO.mkRef ({} : Std.HashSet String)
  let spawnListener (name : String) : IO Unit := do
    let _listenerTask ← IO.asTask (prio := .dedicated) do
      -- Fire immediately on first iteration, then respect the configured interval.
      let mut firstRun := true
      let mut interval := 60
      while !(← shutdownToken.isCancelled) do
        if !firstRun then
          IO.sleep (interval * 1000).toUInt32
        firstRun := false
        -- Re-read the config each tick so config changes take effect live; its absence means
        -- the listener was deleted, and this fiber is what is left of it.
        let some liveCfg ← Listener.loadListenerConfig name
          | -- Absent is a deletion. Present but unreadable is a config this fiber cannot act
            -- on, and calling that "gone" sends the operator looking for a deletion that never
            -- happened — the likeliest cause being a field it has just mistyped. Either way the
            -- fiber retires; the supervisor's next scan picks the listener back up once it
            -- parses, and `loadAllListenerConfigs` prints the parse error itself meanwhile.
            let stillOnDisk := (← Listener.loadListenerConfigRaw name).isSome
            if stillOnDisk then
              IO.println s!"  Listener '{name}': config cannot be read, stopping until it parses \
(see the warning from the next config scan for what is wrong with it)"
            else
              IO.println s!"  Listener '{name}': config is gone, stopping"
            listenerFibers.modify (·.erase name)
            break
        interval := liveCfg.intervalSeconds
        try
          let state  ← Listener.loadListenerState name
          if !state.enabled then pure () else
          -- This listener's dispatch ceilings. Empty is the common case — and every listener
          -- written before the field existed — and every use of `limits` below short-circuits
          -- on it, so an unpaced listener reads no clock, keeps no stamp and makes no check.
          let limits := liveCfg.rateLimits
          -- Already full before anything is polled: skip the tick outright rather than poll and
          -- throw the result away. A poll is neither free nor side-effect-free — a `shell`
          -- source runs its command, `github-comments` reacts 🚀 to every comment it picks up —
          -- and for a source that *consumes* what it reads, polling only to hold the result
          -- does not pace the work, it loses it. Nothing is missed by waiting: every source
          -- re-derives its candidates on a later tick, and `lastChecked` stays where it is, so
          -- the one source that pages by time still has its cursor.
          let ceilingHit ← if limits.isEmpty then pure none
            else pure (Listener.rateLimitHit? limits state.dispatches (← Usage.nowEpoch))
          if let some hit := ceilingHit then
            IO.println s!"  Listener '{name}': at its rate limit of {hit.describe}; \
not polling until the window moves"
          else
          let (events, processedIdsReplacement) ← Listener.pollSource liveCfg.source state
            appConfig.patFor
            appConfig.authorizedUsers
          let dispatchesRef ← IO.mkRef state.dispatches
          -- Events this tick declined to handle because a ceiling was already full. They are
          -- deliberately *not* marked processed below, so the listener offers them again once
          -- the window has moved; a rate limit paces work, it does not discard it.
          let heldRef ← IO.mkRef (#[] : Array String)
          -- Called at each point a dispatch actually happened, and written through immediately:
          -- the whole tick runs inside a `catch`, and a tick that dies after dispatching must
          -- not forget what it spent, or the ceiling is one failed poll away from being
          -- exceeded.
          let noteDispatch : IO Unit := do
            if limits.isEmpty then return
            -- Stamped when the dispatch happened rather than when the tick began. `nowEpoch`
            -- reads a clock rather than spawning one, so there is nothing to save by reusing a
            -- stale reading across a tick that may take a while.
            let now ← Usage.nowEpoch
            let stamps := Listener.pruneDispatches limits
              ((← dispatchesRef.get).push (Usage.secsToIso8601 now)) now
            dispatchesRef.set stamps
            let _ ← Listener.modifyListenerState name fun cur => { cur with dispatches := stamps }
          for (eventId, vars) in (events : Array (String × List (String × String))) do
            if !limits.isEmpty then
              -- The tick began with room and filled up part-way through it. What is left over
              -- is held: not marked processed, so a later tick offers it again.
              let now ← Usage.nowEpoch
              if let some hit := Listener.rateLimitHit? limits (← dispatchesRef.get) now then
                -- Once, not once per event: a full window holds back everything left in the
                -- tick, and a busy source would otherwise fill the log with the same sentence.
                if (← heldRef.get).isEmpty then
                  IO.println s!"  Listener '{name}': reached its rate limit of {hit.describe}; \
holding the rest of this tick until the window moves"
                heldRef.modify (·.push eventId)
                continue
            -- github-label-count: skip if a task from this listener is already active.
            if let .githubLabelCount .. := liveCfg.source then
              if ← Queue.hasActiveEntryForListener name then
                IO.println s!"  Listener '{name}': skipping (active entry already in queue)"
                continue
            -- Project-dispatcher source: synthetic events carry only `role_name`
            -- and (optionally) `issue_id`. Build the queue entry directly from
            -- the named role template, pre-claiming through the in-process
            -- ClaimManager when the role wants it.
            match liveCfg.source with
            | .projectDispatcher pid _ =>
              let roleName := vars.find? (·.1 == "role_name") |>.map (·.2) |>.getD ""
              let issueId := vars.find? (·.1 == "issue_id") |>.bind (fun p => Taxis.IssueId.parse? p.2)
              let some project ← Project.loadProject pid | continue
              let some role ← Project.loadRole pid roleName | continue
              let issue? : Option Project.Issue ← match issueId with
                | none => pure none
                | some iid => Project.loadIssue pid iid
              let entryOpt ← Listener.buildRoleEntry appConfig project role issue?
              match entryOpt with
              | none =>
                IO.eprintln s!"  Listener '{name}': cannot dispatch {roleName}: no effective \
                  target, or its target is not writable and could not be forked (see [fork] logs)"
              | some entry =>
                -- Pre-claim if the role wants it and we have an issue.
                let needsClaim :=
                  match role.dispatch with
                  | some d => d.preClaim
                  | none   => false
                let claimed ← match needsClaim, issue? with
                  | true, some i =>
                    let now ← TaskStore.currentIso8601
                    let agent := role.backend.getD "claude"
                    match ← Project.tryClaim TaskRunner.globalClaimManager pid i.id
                                             entry.id agent now none with
                    | .acquired _ => pure true
                    | .alreadyClaimed e =>
                      IO.eprintln s!"  Listener '{name}': skipping {roleName}: \
                        issue {i.id.toString} already claimed by {e.taskId}"
                      pure false
                    | .invalid r =>
                      IO.eprintln s!"  Listener '{name}': skipping {roleName}: {r}"
                      pure false
                  | _, _ => pure true
                if claimed then
                  Queue.saveEntry entry
                  noteDispatch
                  IO.println s!"  Listener '{name}': dispatched {roleName} → {entry.id}"
              continue
            | .labelDispatcher label .. =>
              -- Same shape as the branch above, but the project and target come from the event
              -- rather than the listener config: this source spans projects, and each issue's
              -- target was resolved from its taxis artifacts at poll time
              -- (Project.artifactTarget) rather than inherited from a project default.
              let getVar (k : String) := vars.find? (·.1 == k) |>.map (·.2)
              let roleName := getVar "role_name" |>.getD ""
              -- Absent for an unbound role (`always` trigger): it is scoped to the labelled root
              -- in `project_id` and picks its own issues from there, claiming each through the
              -- daemon. Only a malformed id is an error; no id at all is a valid event.
              let issueIdVar := getVar "issue_id"
              let issueId? := issueIdVar.bind Taxis.IssueId.parse?
              if issueIdVar.isSome && issueId?.isNone then
                IO.eprintln s!"  Listener '{name}': label-dispatcher event with an \
                  unparseable issue_id; skipping"
                continue
              let some projectId := getVar "project_id" |>.bind Taxis.IssueId.parse?
                | IO.eprintln s!"  Listener '{name}': label-dispatcher event without a \
                    usable project_id; skipping"
                  continue
              let target? : Option Project.RepoTarget :=
                match getVar "target_repo", getVar "target_branch" with
                | some r, some b => (Repository.parse r).toOption.map ({ repo := ·, branch := b })
                | _, _ => none
              let some target := target?
                | IO.eprintln s!"  Listener '{name}': label-dispatcher event for \
                    {issueId?.map (·.toString) |>.getD projectId.toString} carried no usable \
                    target; skipping"
                  continue
              let some project ← Project.loadProject projectId | continue
              -- Global roles only: these issues can span projects, so no single project's
              -- roles/ directory takes precedence (see Project.loadGlobalRoles).
              let some role := (← Project.loadGlobalRoles).find? (·.name == roleName)
                | IO.eprintln s!"  Listener '{name}': no global role '{roleName}'; skipping"
                  continue
              let issue? ← match issueId? with
                | none     => pure none
                | some iid => Project.loadIssue projectId iid
              -- A bound event naming an issue that cannot be loaded is a real failure; an
              -- unbound one legitimately has none.
              if issueId?.isSome && issue?.isNone then continue
              let scope := match issue? with
                | some i => s!"issue {i.id.toString}"
                | none   => s!"root {projectId.toString}"
              let entryOpt ← Listener.buildRoleEntry appConfig project role issue?
                (targetOverride := some target)
              match entryOpt with
              | none =>
                IO.eprintln s!"  Listener '{name}': cannot dispatch {roleName} for \
                  {scope}: no effective target, or its target is not writable and could not be \
                  forked (see [fork] logs)"
              | some entry =>
                -- Pre-claiming needs an issue to claim. An unbound role has none by construction;
                -- it claims for itself through the daemon once it picks one, which is the same
                -- mutex this would have taken.
                let needsClaim := match issue?, role.dispatch with
                  | some _, some d => d.preClaim
                  | _,      _      => false
                let claimed ← match issue?, needsClaim with
                  | some issue, true =>
                    let now ← TaskStore.currentIso8601
                    let agent := role.backend.getD "claude"
                    match ← Project.tryClaim TaskRunner.globalClaimManager projectId issue.id
                                             entry.id agent now none with
                    | .acquired _ => pure true
                    | .alreadyClaimed e =>
                      IO.eprintln s!"  Listener '{name}': skipping {roleName}: issue \
                        {issue.id.toString} already claimed by {e.taskId}"
                      pure false
                    | .invalid r =>
                      IO.eprintln s!"  Listener '{name}': skipping {roleName}: {r}"
                      pure false
                  | _, _ => pure true
                if claimed then
                  Queue.saveEntry entry
                  noteDispatch
                  IO.println s!"  Listener '{name}': dispatched {roleName} for \
                    {scope} ({label}) → {entry.id}"
              continue
            | _ => pure ()
            if let some resident := liveCfg.action.deliverTo then
              -- Into a resident's inbox instead of the queue (`docs/design/resident-sessions.md`
              -- §5.5). Deduplicated by the event's id, so an event a dying tick already delivered
              -- is not delivered twice; the delivery loop hands it over.
              let (source, itemEvent, trusted, payload) :=
                Listener.inboxItemFor liveCfg.action vars name eventId (← TaskStore.generateId)
              match ← Resident.insert resident source itemEvent trusted payload with
              | some item =>
                noteDispatch
                IO.println s!"  Listener '{name}': delivered event {itemEvent} to resident \
{resident} (inbox item {item})"
              | none => pure ()
            else if let some wfPath := liveCfg.action.workflowPath then
              -- Concert mode: parse the YAML, fill in what the event supplies, start a concert
              -- fiber. The path is rendered with the repositories alone, which come from the
              -- listener's configuration (`Listener.workflowPathVars`): an event naming which
              -- file is run could point it at a workflow somebody else put on this disk — a
              -- clone's checkout is one. And the event's variables go into the parsed program,
              -- never into the YAML text (`WorkflowProgram.instantiate`): rendered into the text,
              -- an issue title could write any field of a step — its tools, its access.
              -- A relative path is looked up under the config directory's `concerts/`, then
              -- the config directory itself (`Listener.resolveWorkflowPath`).
              let resolvedPath := (← Listener.resolveWorkflowPath (← Dirs.configBase)
                (Listener.renderRestricted wfPath vars Listener.workflowPathVars)).toString
              try
                let rawYaml ← IO.FS.readFile resolvedPath
                match Workflow.WorkflowProgram.parseYamlFor rawYaml vars with
                | .error e =>
                  IO.eprintln s!"  Listener '{name}': workflow parse error: {e}"
                | .ok prog =>
                  let upstreamStr :=
                    let r := Listener.renderTemplate liveCfg.action.upstream vars
                    if r.isEmpty then vars.find? (·.1 == "upstream") |>.map (·.2) |>.getD ""
                    else r
                  let forkStr :=
                    let r := Listener.renderTemplate liveCfg.action.fork vars
                    if r.isEmpty then vars.find? (·.1 == "fork") |>.map (·.2) |>.getD ""
                    else r
                  -- The listener's own repositories win where it names them, and the workflow
                  -- keeps its own where it does not. `orElse` rather than a plain assignment
                  -- because a listener that names none is now a listener with none to give: it
                  -- would otherwise overwrite the workflow's repositories with nothing and turn
                  -- every step repository-independent.
                  let upstream := (Repository.parse upstreamStr).toOption <|> prog.upstream
                  let fork     := (Repository.parse forkStr).toOption     <|> prog.fork
                  let prog := { prog with upstream, fork }
                  -- The action's kleis spec and narrowings hold of every task the workflow runs.
                  let prog := prog.withListenerKleis liveCfg.action.kleisSpec
                    liveCfg.action.kleisNarrow
                  -- And its image, for the steps that name none of their own.
                  let prog := prog.withListenerImage liveCfg.action.executionImage
                  let jsonVars := vars.map fun (k, value) => (k, Lean.Json.str value)
                  let concert := Workflow.WorkflowProgram.toConcert prog jsonVars
                  IO.println s!"  Listener '{name}': starting concert from {resolvedPath}"
                  let concertId ← TaskStore.generateId
                  let concertRun : Queue.ConcertRun := {
                    id           := concertId
                    startedAt    := ← TaskStore.currentIso8601
                    name         := if prog.name.isEmpty then none else some prog.name
                    workflowFile := some resolvedPath
                  }
                  Queue.saveConcertRun concertRun
                  noteDispatch
                  let _concertTask ← IO.asTask (prio := .dedicated) do
                    try
                      Concert.evalQueued concertMgr appConfig cfg.debug none (some concertId) concert
                      let t ← TaskStore.currentIso8601
                      Queue.saveConcertRun { concertRun with status := .done, finishedAt := some t }
                    catch e =>
                      IO.eprintln s!"  Concert {concertId} failed: {e}"
                      let t ← TaskStore.currentIso8601
                      Queue.saveConcertRun { concertRun with status := .failed, finishedAt := some t }
                  pure ()
              catch e =>
                IO.eprintln s!"  Listener '{name}': failed to load workflow: {e}"
            else
              -- Single-task mode: enqueue a QueueEntry as before.
              let qentry ← Listener.buildQueueEntry liveCfg.action vars (some name)
              Queue.saveEntry qentry
              noteDispatch
              IO.println s!"  Listener '{name}': queued entry {qentry.id}"
          let held ← heldRef.get
          let newIds := events.filterMap (fun ev =>
            if (ev.1 : String).isEmpty then none else some ev.1)
          let nowIso ← TaskStore.currentIso8601
          let stamps ← dispatchesRef.get
          let nowEpoch ← Usage.nowEpoch
          -- Applied to the row as it is now, under the state lock, so a disable issued mid-tick
          -- is not overwritten.
          let _ ← Listener.modifyListenerState name fun cur => { cur with
            -- For a source that pages by time, this is a fetch cursor and not just a display:
            -- advancing it past an event this tick held would drop that event rather than
            -- delay it. See `Listener.pagesByTime`. Re-reading the same slice next tick is
            -- free — what was dispatched from it is in `processedIds` and filtered there.
            lastChecked  := if !held.isEmpty && Listener.pagesByTime liveCfg.source
                            then state.lastChecked else nowIso
            processedIds := Listener.nextProcessedIds state.processedIds newIds held
                              processedIdsReplacement
            -- Pruned here as well as in `noteDispatch`, so that stamps left behind by a
            -- `rate_limits` since removed from the config are dropped rather than kept for
            -- ever: `pruneDispatches` answers `#[]` when there are no limits to count them.
            dispatches   := Listener.pruneDispatches limits stamps nowEpoch }
        catch e =>
          IO.eprintln s!"  Listener '{name}' poll error: {e}"
  let _listenerSupervisor ← IO.asTask (prio := .dedicated) do
    let mut firstScan := true
    while !(← shutdownToken.isCancelled) do
      try
        let configs ← Listener.loadAllListenerConfigs
        let known ← listenerFibers.get
        let fresh := configs.filter (fun (name, _) => !known.contains name)
        if firstScan then
          if !configs.isEmpty then IO.println s!"Loaded {configs.size} listener(s)"
        else if !fresh.isEmpty then
          IO.println s!"Picked up {fresh.size} new listener(s): \
{String.intercalate ", " (fresh.toList.map (·.1))}"
        for (name, c) in fresh do
          if c.source.isLongPoll then
            -- A feed: long-polled in a fiber of its own, through kleis with the key of the
            -- resident it delivers to (`docs/design/resident-sessions.md` §5).
            unless appConfig.residents.enabled do continue
            let some kc := appConfig.kleis
              | Resident.Zulip.updateState name fun s => { s with
                  error := some "a feed reads Zulip only through kleis, and no kleis is configured" }
            listenerFibers.modify (·.insert name)
            let _feedTask ← IO.asTask (prio := .dedicated) do
              try Resident.Zulip.runFeed kc name shutdownToken.isCancelled
              catch e => IO.eprintln s!"  Feed '{name}' stopped: {e}"
              listenerFibers.modify (·.erase name)
          else
            listenerFibers.modify (·.insert name)
            spawnListener name
      catch e =>
        IO.eprintln s!"  Listener scan failed: {e}"
      firstScan := false
      -- Slept a second at a time so a shutdown is not held up by the rest of the interval.
      for _ in List.range listenerScanSeconds do
        if ← shutdownToken.isCancelled then break
        IO.sleep 1000
  -- Task reaper: repairs entries this daemon is marked as running but has no worker for.
  --
  -- A worker that dies without landing its task — the process killed, the machine rebooted, an
  -- exception escaping even the handler that writes `failed` — leaves the entry `running` on
  -- disk and the task record `running` beside it. Until this existed the only thing that ever
  -- noticed was the next startup sweep, so a daemon that stayed up for a week showed a week of
  -- dead tasks as live ones, and the dashboard's overview counted them.
  --
  -- `activeTaskTokens` is what makes the question answerable without a heartbeat or a timeout:
  -- by the invariant on `ActiveTask`, every entry that is legitimately `running` on disk has a
  -- row here, so an entry that is `running` with no row is abandoned. That test is exact, which
  -- is why nothing below waits for an entry to look dead twice before believing it.
  --
  -- Its own fiber, on the interactive reaper's cadence, for the same reason that one is: a
  -- worker is blocked for as long as its task runs, and a queue full of stranded entries is
  -- precisely the situation where no worker is coming back to notice anything.
  let _taskReaper ← IO.asTask (prio := .dedicated) do
    while !(← shutdownToken.isCancelled) do
      try
        -- Scanned outside the lock and confirmed inside it: holding the claim mutex across the
        -- scan would stall every worker in the pool for as long as it took.
        for entry in ← Queue.runningEntries do
          if ← reapIfAbandoned entry.id then
            IO.eprintln s!"  Reaped queue entry {entry.id}: marked running, but no worker \
holds it. Marked unfinished."
      catch e => IO.eprintln s!"  Task reaper error: {e}"
      for _ in List.range 30 do
        if ← shutdownToken.isCancelled then break
        IO.sleep 1000
  -- Interactive reaper: closes sessions whose agent has gone and sessions that have sat too
  -- long without a turn. Its own fiber rather than a step in the worker loop, because a worker
  -- blocks for as long as the task it is running and a session waiting to be reaped is holding
  -- a clone slot the queue could otherwise claim.
  let _interactiveReaper ← IO.asTask (prio := .dedicated) do
    while !(← shutdownToken.isCancelled) do
      try interactive.reap
      catch e => IO.eprintln s!"  Interactive reaper error: {e}"
      for _ in List.range 30 do
        if ← shutdownToken.isCancelled then break
        IO.sleep 1000
  -- The residents' delivery loop: once a second, hand each resident what its inbox holds when it
  -- can take it (`Interactive.Manager.deliver`), and now and again re-read which identities are
  -- residents. Its own fiber, for the reaper's reason: a delivery may wake a resident, which takes
  -- as long as starting a session does.
  let _residentLoop ← IO.asTask (prio := .dedicated) do
    let mut ticks := 0
    while !(← shutdownToken.isCancelled) do
      if ticks % 30 == 29 then
        try interactive.refreshResidents
        catch e => IO.eprintln s!"  Resident refresh error: {e}"
      -- Every few seconds, the scheduled wake-ups that are due go into their residents' inboxes
      -- (`Resident.fireDue`), from where this same loop hands them over. Before the delivery,
      -- so a wake-up due now is handed over in this tick rather than the next.
      if ticks % 5 == 0 && appConfig.residents.enabled then
        try
          let names ← interactive.configuredResidents
          for line in ← Resident.fireDue names.toList (← Usage.nowEpoch) do
            IO.println s!"  Scheduler: {line}"
        catch e => IO.eprintln s!"  Resident scheduler error: {e}"
      try interactive.tickResidents appConfig cfg.debug
      catch e => IO.eprintln s!"  Resident delivery error: {e}"
      ticks := ticks + 1
      IO.sleep 1000
  -- Queue worker loop: claim and run one entry at a time.
  -- Spawning parallelLimit copies of this loop enables parallel execution.
  let workerLoop : IO Unit := do
    while !(← shutdownToken.isCancelled) do
      -- A worker must never die on an unhandled exception. `runEntry` already records
      -- per-entry failures, but anything escaping here (or out of `claimNextEntry`)
      -- would silently retire this worker and shrink the pool permanently — invisible
      -- with one worker on the main thread, and invisible *and* silent for the spawned
      -- ones, whose task results are discarded.
      try
        match ← claimNextEntry with
        | none => IO.sleep 1000
        | some (claim, tokenId, taskToken) =>
          runEntry claim.entry claim.slot tokenId taskToken claim.resumeFrom claim.authSource none
      catch e =>
        IO.eprintln s!"Queue worker error: {e}"
        IO.sleep 1000
  -- A stop that arrived during startup is already counted; act on it here rather than leave it
  -- to the watcher's next tick, which a worker could beat to a claim.
  if (← Utils.Signals.count) > 0 then
    Exec.requestHandOff
    Exec.requestStop
    shutdownToken.cancel .shutdown
  -- The tasks picked up from the previous daemon, each on a worker of its own (their rows and
  -- slots were taken at the top). Not counted among `parallelLimit`'s workers, which only claim:
  -- they count against the limit through `totalActive`, exactly as a claimed task does.
  let mut adoptedTasks : Array (_root_.Task (Except IO.Error Unit)) := #[]
  for (entry, r, slot, tokenId, token) in adopted do
    adoptedTasks := adoptedTasks.push (← IO.asTask (prio := .dedicated) do
      try
        runEntry entry slot tokenId token none
          (entry.resolvedAuthSource.orElse fun _ => entry.authSource) (some r)
      catch e => IO.eprintln s!"Queue worker error (picked-up entry {entry.id}): {e}"
      -- However it ended, the port kept for it at startup is no longer anybody's to wait for.
      finally Server.releasePort (UInt16.ofNat r.state.mcpPort))
  if !adopted.isEmpty then
    IO.println s!"Carrying on {adopted.size} task(s) the previous daemon handed over."
  -- Hand-off: once the daemon has been asked to stop in a way that allows it — a termination
  -- signal, `queue shutdown --hand-off`; a plain `queue shutdown` drains as it always did — every
  -- task still running that can be carried on by the next daemon is left running rather than
  -- waited for, and the daemon exits as soon as that is every task (`Exec.tryHandOff`). While any
  -- task cannot be — one on a backend whose runs die with the daemon, a concert step, one still
  -- opening its pod or tearing it down, one that was cancelled and is finishing — the stop is the
  -- drain it always was, and the hand-off is tried again every second until it is decided or
  -- nothing is left. A cancellation (the second signal, `queue shutdown --force`) marks every task
  -- cancelled, which keeps the hand-off from being decided at all.
  --
  -- Leaving is deliberately abrupt: `exitNow` takes the workers with it in the middle of whatever
  -- they are doing, and nothing in a task's `finally` runs — no pod is deleted, no claim released,
  -- no token revoked. That is the point. Every task is at a step the next daemon redoes
  -- (`TaskRunner`), and one that tries to move past that point after the decision stops where it
  -- is (`Exec.leaveReattachable`). In order, once decided: no claim has started since the stop (the
  -- claim-lock barrier below), the control socket stops answering, tool calls already running
  -- finish and new ones are answered with "try again in a minute" (`Server.beginHandOff`),
  -- interactive sessions are closed as on any stop, and the pid file goes.
  if appConfig.queue.reattachAfterRestart then
    discard <| IO.asTask (prio := .dedicated) do
      while !(← shutdownToken.isCancelled) do IO.sleep 500
      unless ← Exec.handOffRequested do return
      -- A barrier, not a hold: once a claim that was already under way has finished, no further
      -- one can start (`claimNextEntry` checks the stop under this lock), so the tasks counted below
      -- are all the tasks there will be. Never kept: closing interactive sessions on the way out
      -- releases their slots through this same lock (`releaseInteractiveSlot`), and it is not
      -- reentrant — holding it here deadlocked the hand-off whenever a session was open.
      claimMutex.lock
      claimMutex.unlock
      let mut noted := false
      repeat
        let actives ← activeTaskTokens.atomically (·.get)
        if actives.isEmpty then break
        let cancelled ← actives.anyM fun a => return (← a.token.getCancellationReason) == some .cancel
        let taskIds ← actives.filterMapM fun a => do
          return (← try Queue.loadEntry a.entryId catch _ => pure none).bind (·.taskId)
        if !cancelled && taskIds.size == actives.size && (← Exec.tryHandOff taskIds) then
          IO.println s!"Handing {actives.size} running task(s) over to the next daemon; their \
pods keep running and it carries them on from where they are."
          match ← socketServerRef.get with
          | some s => try s.close catch _ => pure ()
          | none   => pure ()
          try Utils.UnixSocket.Server.unlink socketPath catch _ => pure ()
          Server.beginHandOff
          -- Bounded: a tool call that hangs must not hold the restart. One cut off here is
          -- answered by the agent's relay with an error (`McpEndpoint.relayScript`).
          for _ in [0:600] do
            if (← Server.toolCallsInFlight) == 0 then break
            IO.sleep 100
          IO.println "  Tool calls in flight are done; closing interactive sessions."
          try interactive.closeAll catch e => IO.eprintln s!"  Closing sessions failed: {e}"
          -- The feeds' event queues and kleis tokens: the next daemon derives its own.
          try Resident.Zulip.stopAll appConfig.kleis catch _ => pure ()
          try Queue.deletePid catch _ => pure ()
          IO.println "Queue daemon handed over."
          Utils.Signals.exitNow 0
        unless noted do
          noted := true
          IO.println "Not every running task can be handed over yet; draining until they can be, \
or until they are done."
        IO.sleep 1000
  -- Spawn additional workers beyond the first (which runs on the main thread below).
  let mut workerTasks : Array (_root_.Task (Except IO.Error Unit)) := #[]
  for _ in List.range (parallelLimit - 1) do
    workerTasks := workerTasks.push (← IO.asTask (prio := .dedicated) workerLoop)
  if parallelLimit > 1 then
    IO.println s!"Queue daemon running with parallelLimit={parallelLimit}, parallelLimitPerRepo={parallelLimitPerRepo}"
  try
    workerLoop
    -- Let the other workers finish their in-flight tasks before the socket server and
    -- PID file are torn down; otherwise `IO.Process.exit 0` below kills them mid-task
    -- and their entries are left stuck in `running`.
    for t in workerTasks do
      let _ ← IO.wait t
    -- And the tasks picked up from the previous daemon, for the same reason.
    for t in adoptedTasks do
      let _ ← IO.wait t
  finally
    -- Before the socket goes: a session outlives the worker loop, and a daemon that exited
    -- without closing one leaves an agent process holding a clone slot with nothing left to
    -- talk to it, and a record on disk that `reconcile` will have to close on the way back up.
    try interactive.closeAll catch e => IO.eprintln s!"  Closing sessions failed: {e}"
    -- The feeds stop with the daemon, and their tokens are revoked (§10).
    try Resident.Zulip.stopAll appConfig.kleis catch e => IO.eprintln s!"  Stopping feeds failed: {e}"
    match ← socketServerRef.get with
    | some s => try s.close catch _ => pure ()
    | none   => pure ()
    try Utils.UnixSocket.Server.unlink socketPath catch _ => pure ()
    ConcertManager.cancelAll concertMgr
    Queue.deletePid
  IO.println "Queue daemon shut down gracefully."
  IO.Process.exit 0
end Orchestra.Daemon
