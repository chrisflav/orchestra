import Orchestra.Daemon.Decisions

/-!
# What one worker does with one claimed entry

The daemon's per-slot step (`docs/effects.md`, §5.16): a queue entry a worker has claimed, run to
its end. The entry's own configuration read, its task run, its outcome written and its concert step
told; and when the run throws, the throw answered: a cancel, a backend with no room for it yet, a
picked-up task that could not be carried on, or a failure.

It is generic. What stays with the daemon's skeleton (`Daemon.run`, §4.3) is handed in as
`SlotHooks`: the task runner, the concert manager, the cancel token and the cancel notes, the stop,
the giving up of a picked-up task's pod and the lock the restart resume runs under. The skeleton
keeps the claim, the slot table and the release around this step, and runs one per worker.
-/

namespace Orchestra.Daemon

/-- The task a queue entry describes. -/
def taskOfEntry (entry : Queue.QueueEntry) : Task := {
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
    prLabels           := entry.prLabels
    triageAddLabels    := entry.triageAddLabels
    triageRemoveLabels := entry.triageRemoveLabels
    spawnPolicy        := entry.spawnPolicy
    executionImage     := entry.executionImage
    checkout           := entry.checkout
    resources          := entry.resources
    nodeSelector       := entry.nodeSelector
    apiClient          := entry.apiClient
    spawnedBy          := entry.spawnedBy
  }
}

/-- Whether a picked-up task whose run threw goes back to being resumed from its conversation,
    rather than being failed: when it said it could not be picked up (`Exec.reattachFailed`), and
    whenever it threw before it was a running task again (`TaskRunner.Reattach.started`) — a token
    that could not be minted, an identity no longer configured, a backend that would not build.
    Failing it there would leave its agent working in a pod nobody watches. -/
def fallsBackToResume (reattachFailed started : Bool) : Bool :=
  reattachFailed || !started

/-- What `runSlot` needs from the daemon's skeleton for one entry. -/
structure SlotHooks (m : Type → Type) where
  /-- Run the entry's task under the entry's configuration (`TaskRunner.runTask`, with the slot,
      the cancel token and the auth source the claim chose): its id, its status and its output. -/
  runTask : AppConfig → Task → m (String × TaskStore.TaskStatus × Option Lean.Json)
  /-- Tell the concert manager that step `key` ended, with its output if it did well. -/
  signalConcert : String → Option Lean.Json → m Unit
  /-- The note whoever cancelled the entry left (`Queue.takeCancelNote`), taken. -/
  takeCancelNote : m (Option Queue.Transition)
  /-- Whether the entry's run was cancelled (`.cancel` on its token). -/
  cancelRequested : m Bool
  /-- Whether the daemon is stopping (`Exec.stopRequested`). -/
  stopping : m Bool
  /-- For a task the previous daemon handed over: whether it had become a running task again
      (`TaskRunner.Reattach.started`); `none` for any other. -/
  reattachStarted : m (Option Bool)
  /-- Give up a picked-up task (`Daemon.abandonAdoption`): whether its pod is confirmed gone. -/
  abandonAdoption : m Bool
  /-- Run under the lock the restart resume takes, so two resumes cannot decide from the same
      snapshot of the queue. -/
  withResumeLock : {α : Type} → m α → m α
  /-- The daemon's standard output. -/
  say : String → m Unit

/-- One claimed entry, run to its end (see the module doc). `slotsHoldTrees` is the daemon's: a
    pod-backed task whose old pod is gone is resumed from its conversation only when slots do not
    hold trees. -/
def runSlot [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadConfig m] [MonadIdGen m]
    [MonadLogger m] [MonadQueueStore m] [MonadTaskRead m] (appConfig : AppConfig)
    (slotsHoldTrees : Bool) (hooks : SlotHooks m) (entry : Queue.QueueEntry) : m Unit := do
  -- Terminal writes (`Daemon.finishEntry`), with the cancel note whoever pulled the token left.
  let finish (status : Queue.QueueStatus) (taskId : Option String)
      (outputJson : Option Lean.Json) (why : Option String := none) : m Unit :=
    finishEntry entry hooks.takeCancelNote status taskId outputJson why
  try
    -- Inside the `try` so that a bad per-entry config path is reported as a failed
    -- entry rather than escaping and taking the worker down with it.
    let entryCfg ← match entry.configPath with
      | none    => pure appConfig
      | some cp => loadConfigAt (System.FilePath.mk cp)
    -- Preparing the slot sits inside the `try` too (the task runner prepares it, since doing so
    -- needs the installation token), so that a failure there — a clone that cannot be created, a
    -- fetch that cannot reach GitHub — is reported through the same path as any other task
    -- failure: the entry is marked failed, a pre-claimed issue is released, and a concert waiting
    -- on this step is signalled instead of hanging until the daemon shuts down.
    let (taskId, taskStatus, outputJson) ← hooks.runTask entryCfg (taskOfEntry entry)
    if let some (key, out) ← recordOutcome entry hooks.takeCancelNote taskId taskStatus
        outputJson hooks.say then
      hooks.signalConcert key out
  catch e : IO.Error =>
    -- With no status to go by, the token is all there is: a run that threw after a cancel
    -- was most likely brought down by it.
    let explicitlyCancelled ← hooks.cancelRequested
    -- A task picked up from the previous daemon that failed before it was a running task again
    -- (`TaskRunner.Reattach.started`): whatever the error, its agent may still be working in a
    -- pod nobody now watches. That pod goes, with what was kept for it — its record of where it
    -- was, its kleis token, its MCP port — and the task is resumed from its conversation below,
    -- as any task a restart interrupted is.
    let abandoned ← match ← hooks.reattachStarted with
      | some started => pure (fallsBackToResume (Exec.isReattachFailed e) started)
      | none => pure false
    let mut podGone := true
    if abandoned then
      logLine s!"  Queue entry {entry.label} could not be picked up: {e}"
      podGone ← hooks.abandonAdoption
    if explicitlyCancelled then
      logLine s!"  Task cancelled (with error: {e})"
      try finish .cancelled none none (some s!"cancelled ({e})") catch _ : IO.Error => pure ()
      hooks.signalConcert (entry.concertStepKey.getD "") none
    else if Exec.isNoRoom e then
      -- Nowhere to run it yet, and nothing wrong with it: back in the queue (`Daemon.putBack`).
      -- Unless the daemon is stopping: then it is put back as it was, for the next start to
      -- claim.
      let stopping ← hooks.stopping
      try
        putBack entry hooks.takeCancelNote stopping (Exec.isNoRoomAway e) (toString e) hooks.say
      catch _ : IO.Error => pure ()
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
            logLine s!"  Queue entry {entry.label}: its old pod could not be confirmed gone, so \
it is not resumed now; the next start removes the pod and resumes it"
            Queue.recordInterrupted #[entry.id]
          else
            hooks.withResumeLock do
              let n ← Queue.resumeInterrupted hooks.say appConfig.execution (← Usage.nowEpoch)
                (only := some #[entry.id])
              if n == 0 then
                hooks.say s!"  Queue entry {entry.label} stays unfinished (see above for why)"
      catch e2 : IO.Error => logLine s!"  Could not resume queue entry {entry.label} either: {e2}"
    else
      logLine s!"Queue entry {entry.label} failed: {e}"
      try finish .failed none none (some s!"failed: {e}") catch _ : IO.Error => pure ()
      hooks.signalConcert (entry.concertStepKey.getD "") none

end Orchestra.Daemon
