import Orchestra.Effects
import Orchestra.Queue
import Orchestra.Usage

/-!
# The daemon's decisions around a run

What the queue daemon (`Orchestra.Daemon`) decides about one entry, from its claim to the write
that records how its run ended: which authentication source it may run on
(`resolveEntryAuth`), whether it is claimed now and into which slot (`decideClaim`, over
`Queue.claimDecision`), what the claim writes (`recordClaim`), which task it became
(`announceTask`), how it ended (`finishEntry`, `recordOutcome`), and how it goes back to the queue
when there is no room to run it yet (`putBack`).

They are generic over the stores and services they use, and the daemon calls them at `IO`. What
stays in `Daemon.run` is the skeleton (`docs/effects.md` §4.3): the claim lock, the slot table and
the counts it guards, the cancellation tokens, the concert manager, the in-memory cancel notes.
The skeleton reads those under its lock and passes them in as values (`Queue.ClaimContext`), or as
the one action that reads them (`takeNote`). The clone slots' occupants are read from the slot
directories (`Repo.poolOccupant`), which stay `IO` with the rest of the workspace (§9), so the
claim takes that read as a function too.
-/

open Lean (Json)

namespace Orchestra.Daemon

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

/-- What the claim keeps from one claim to the next: the entries it has already said are waiting
    on usage limits, so a queue that looks stalled says why once per entry rather than once a
    second. The daemon keeps it in a reference (`StateRefT`), so a claim that throws keeps what it
    noted before the throw. -/
structure ClaimState where
  waitNoted : Std.HashSet String := {}

/-- Which authentication source `e` may run on, asked once per claim attempt.

    Entries whose sources are all usage-limited are reported as `wait`, which leaves them
    pending: unlike a cancellation, waiting costs nothing and the entry runs the moment the
    window resets, without anyone having to re-queue it. The reason is said once per entry on
    `say`, the daemon's standard output.

    The sources are those of the entry's own configuration (`config_path`), so an entry pinned to
    a different config file is judged against the sources that file declares; one that cannot be
    read is judged against `appConfig`'s.

    `refresh := false`: this runs under the daemon's claim lock, and polling stale sources here
    held it for hours at a time. The daemon's usage poller keeps the stored numbers current for
    `appConfig`'s sources. A source only the entry's configuration declares is never polled here;
    it learns its limits from `markLimited` alone, as a backend with polling off does.

    `running` is the agents already on each source. Counting them is what keeps a burst of claims
    between two polls from all reading the same numbers and landing on one account.

    The source is stamped as used here, before the claim lock is released. `distribute` breaks
    ties on least-recently-used, and this is the only point at which that ordering is serialised:
    recording it once the task is actually launching would be several seconds later — a clone and
    a token mint later — by which time every other worker claiming in that window has read the
    same stale timestamp and picked the same account, which is precisely what `distribute` exists
    to avoid. -/
def resolveEntryAuth [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadConfig m]
    [MonadLogger m] [MonadUsageStore m] [MonadUsageProbe m] [MonadStateOf ClaimState m]
    (appConfig : AppConfig) (running : String → Nat) (say : String → m Unit)
    (e : Queue.QueueEntry) : m Queue.AuthDecision := do
  let backend := e.backend.getD "claude"
  let entryCfg ← match e.configPath with
    | none    => pure appConfig
    | some cp =>
      try loadConfigAt (System.FilePath.mk cp) catch _ : IO.Error => pure appConfig
  match ← Usage.resolveLabel entryCfg backend e.authSources e.authSource e.authMode e.model
      (refresh := false) (running := running) with
  | .ok label =>
    modifyThe ClaimState fun s => { s with waitNoted := s.waitNoted.erase e.id }
    if let some l := label then Usage.markUsed backend l
    return .use label
  | .error reason =>
    unless (← getThe ClaimState).waitNoted.contains e.id do
      modifyThe ClaimState fun s => { s with waitNoted := s.waitNoted.insert e.id }
      say s!"  Entry {e.label} waiting on {backend} usage limits: {reason}"
    return .wait reason

/-- The entry to start next, if any: the pending entries in claim order, decided over by
    `Queue.claimDecision` with `ctx`, the occupancy the daemon read under its claim lock, at the
    clock's time, and each candidate's source from `resolveEntryAuth`.

    `slotOccupant` is which entry's tree a clone slot holds (`Repo.poolOccupant`). The pending
    entries are read before anything else and the running ones only when there are any pending, so
    an idle worker polling an empty queue every second does not pay for the second read; it is
    read once per claim, not once per entry considered: nothing changes it until this claim writes
    its entry `running`.

    A continuation that lost its workspace is logged here, before the daemon registers anything
    for the claim: this is the last thing in the claim that can realistically throw short of the
    write, and the daemon's bookkeeping after it is not rolled back. -/
def decideClaim [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadConfig m]
    [MonadLogger m] [MonadQueueRead m] [MonadUsageStore m] [MonadUsageProbe m]
    [MonadStateOf ClaimState m]
    (appConfig : AppConfig) (ctx : Queue.ClaimContext)
    (slotOccupant : Option Repository → Nat → m (Option String)) (say : String → m Unit) :
    m (Option Queue.Claim) := do
  let pending ← Queue.pendingEntries
  if pending.isEmpty then return none
  let running ← Queue.runningPerAuthSource
  let ctx := { ctx with now := some (← Usage.nowEpoch) }
  let some claim ← Queue.claimDecision ctx pending Queue.entryForTask slotOccupant
      (resolveEntryAuth appConfig running say)
    | return none
  let e := claim.entry
  if ctx.slotsHoldTrees && e.continuesFrom.isSome && claim.resumeFrom.isNone then
    logLine s!"  Note: queue entry {e.label} continues a previous task but no longer has \
its workspace; it will start from a clean checkout."
  return some claim

/-- Write a claimed entry `running`, in its slot, with the source it resolved to: in its own field,
    so `orchestra queue list` and any later continuation show which account actually ran it.
    `authSource` is the request, and an entry run again must be resolved afresh, not sent back to
    this account. -/
def recordClaim [Monad m] [MonadQueueStore m] (claim : Queue.Claim) : m Unit := do
  let e := claim.entry
  let source := claim.authSource.orElse fun _ => e.authSource
  let onSource := match source with
    | some l => s!", on auth source {l}"
    | none   => ""
  Queue.saveEntry { e with
    status := .running, slot := some claim.slot
    resolvedAuthSource := source }
    { actor := "daemon", reason := some s!"claimed into slot {claim.slot}{onSource}" }

/-- Record that `entry` became task `taskId`, as soon as the task exists rather than when it ends.

    The entry is the only handle the queue, the concert steps and the overview have on a run, and
    everything that wants the run itself — the dashboard's log above all — has to get there
    through this field. Writing it when the run ended meant a task was linkable only once it was
    over: for the whole time an agent was working, its trace was reachable by nothing on screen.

    Re-read, then written, and only on a successful re-read, and only this one field, which is
    where it parts company with `finishEntry`. `entry` is the *pre-claim* snapshot: the claim
    writes `running` and the slot but hands the worker the original, so falling back to it here
    would put a running entry back as pending and slotless — free for another worker to claim and
    run a second time.

    A retry points the entry at its new run, and the record of the old one is orphaned by that
    write: nothing references it afterwards, so neither the reaper nor the startup reconciliation
    can ever reach it again. If that run died without landing, this is the last moment its record
    can be told. Only a record still at `running` is touched, so a predecessor that finished
    properly keeps the verdict it earned. -/
def announceTask [Monad m] [MonadLogger m] [MonadQueueStore m] [MonadTaskStore m]
    (entry : Queue.QueueEntry) (taskId : String) : m Unit := do
  if let some cur ← Queue.loadEntry entry.id then
    if let some previous := cur.taskId then
      if previous != taskId then
        let _ ← Queue.markTaskUnfinished previous
    Queue.saveEntry { cur with taskId := some taskId }

/-- Write `entry`'s terminal status (or `pending`, for one put back as it was), with the task it
    became and its output where the run gave them.

    Written over the entry as it is now, not the claim-time snapshot: a socket `cancel`, a
    listener, or a cascade from another worker can rewrite the entry while the task runs, and
    writing the stale snapshot back would silently revert it. The snapshot is the fallback for an
    entry that cannot be read back, since the status is written either way.

    A cancellation is whoever pulled the token: `takeNote` takes the note `Queue.noteCancel` left
    for the entry. Anything else is this daemon recording how the run ended. The note is taken
    whatever the status, so a note for a run that landed before its token was read does not
    outlive it. -/
def finishEntry [Monad m] [MonadLogger m] [MonadQueueStore m] (entry : Queue.QueueEntry)
    (takeNote : m (Option Queue.Transition)) (status : Queue.QueueStatus)
    (taskId : Option String) (outputJson : Option Json) (why : Option String := none) :
    m Unit := do
  let cur := (← Queue.loadEntry entry.id).getD entry
  let note ← takeNote
  let note := if status == .cancelled then note else none
  let who : Queue.Transition := note.getD { actor := "daemon", reason := why }
  Queue.saveEntry { cur with
    status
    taskId     := taskId.orElse (fun _ => cur.taskId)
    outputJson := outputJson.orElse (fun _ => cur.outputJson) } who

/-- Record how `entry`'s run as task `taskId` ended (`entryOutcome`), and answer what its concert
    step is to be told: the step's key (empty for an entry that is no concert's) and the output,
    or `none` when nothing is to be told.

    An unfinished run cancels the entries queued to continue it. Nothing else is cancelled: the
    source that ran out is marked in the usage store, so entries that would land on it are held
    back at claim time and every other entry — different account, different backend, different
    model family — keeps running. Dependents still go, because they were queued to continue
    *this* task's session and it did not finish. -/
def recordOutcome [Monad m] [MonadLogger m] [MonadQueueStore m] (entry : Queue.QueueEntry)
    (takeNote : m (Option Queue.Transition)) (taskId : String)
    (taskStatus : TaskStore.TaskStatus) (outputJson : Option Json) (say : String → m Unit) :
    m (Option (String × Option Json)) := do
  let (queueStatus, why) := entryOutcome taskStatus
  if queueStatus == .cancelled then
    finishEntry entry takeNote .cancelled (some taskId) none (some why)
    say "  Task cancelled."
    return some (entry.concertStepKey.getD "", outputJson)
  finishEntry entry takeNote queueStatus (some taskId) outputJson (some why)
  match taskStatus with
  | .unfinished =>
    Queue.cancelDependents taskId
    say "  Task unfinished; entry stays retryable and dependents were cancelled."
    return some (entry.concertStepKey.getD "", none)
  | _ => return entry.concertStepKey.map (·, outputJson)

/-- Put `entry` back to pending because there is nowhere to run it yet (`error`, an
    `Exec.isNoRoom` error), as if never claimed, and say so.

    When a node it may run on is away (`away`, `Exec.isNoRoomAway`), it is held for a while
    (`QueueEntry.putBackFor`), so that the slot it frees goes to other work rather than straight
    back to this one; when the node is only busy or the quota full, it is claimable at once in its
    turn. The task record this attempt made is left `running`, and closed as unfinished by
    `announceTask` when the entry is next claimed, or by the startup sweep. A pre-claimed issue
    stays with the entry, which still means to work on it.

    Unless the daemon is `stopping`: then the entry is written back `pending` as it is, with no
    hold, for the next start to claim (`finishEntry`, with the cancel note `takeNote` takes). -/
def putBack [Monad m] [MonadClock m] [MonadLogger m] [MonadQueueStore m]
    (entry : Queue.QueueEntry) (takeNote : m (Option Queue.Transition)) (stopping away : Bool)
    (error : String) (say : String → m Unit) : m Unit := do
  if stopping then
    say s!"  Queue entry {entry.label} put back to pending: {error}"
    finishEntry entry takeNote .pending none none (some s!"put back: the daemon is stopping ({error})")
    return
  let cur := (← Queue.loadEntry entry.id).getD entry
  let back := cur.putBackFor away (← Usage.nowEpoch)
  Queue.saveEntry back
    { actor := "daemon", reason := some s!"put back: no room to run it yet ({error})" }
  if back.notBefore.isSome then
    say s!"  Queue entry {entry.label} put back to pending, not claimed again for \
{Queue.putBackDelaySeconds back.putBacks / 60} min (its node away {back.putBacks} time(s) in a \
row): {error}"
  else
    say s!"  Queue entry {entry.label} put back to pending: {error}"

/-- What a starting daemon does about the one before it, before any worker exists (`Daemon.run`):
    every entry still `running` is marked unfinished and recorded as interrupted, for
    `resumeAtStart` (`Queue.markStaleRunningAsUnfinished`), except those in `keep`, the tasks being
    picked up (`Daemon.findAdoptions`); a concert's entries and runs that cannot go on are
    cancelled; an entry waiting on a backend orchestra no longer has is failed; and the task records
    left `running` beside entries that are not are closed (`Queue.reconcileStaleTaskRecords`). -/
def sweepAtStart [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m] [MonadQueueStore m]
    [MonadTaskStore m] (keep : Array String) (say : String → m Unit) : m Unit := do
  let _ ← Queue.markStaleRunningAsUnfinished (keep := keep)
  Queue.cancelStaleConcertEntries
  for (id, why) in ← Queue.failRemovedBackendEntries do
    logLine s!"Failed queue entry {id}: {why}"
  Queue.cancelStaleRunningConcerts
  -- After the entry sweeps, not before: the sweep is what makes the entries of the last
  -- daemon's in-flight tasks non-`running`, and non-`running` is what this reads as proof that
  -- the record beside them is stale. It repairs the historical backlog in the same pass, since
  -- an entry that stopped being `running` several daemons ago says exactly the same thing.
  let repairedRecords ← Queue.reconcileStaleTaskRecords
  if repairedRecords > 0 then
    say s!"Marked {repairedRecords} stranded task record(s) unfinished."

/-- The tasks the restart interrupted (`sweepAtStart`), picked up again where they stopped
    (`Queue.resumeInterrupted`): only with `queue.resume_after_restart` on and a backend that keeps
    workspaces (`slotsHoldTrees` off), where the conversation and the tree it is about outlive the
    run. Elsewhere a slot may have been reset under them, the entries stay `unfinished` for
    `orchestra queue retry`, and the list is cleared. -/
def resumeAtStart [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadConfig m]
    [MonadIdGen m] [MonadLogger m] [MonadQueueStore m] [MonadTaskRead m]
    (appConfig : AppConfig) (slotsHoldTrees : Bool) (say : String → m Unit) : m Unit := do
  if appConfig.queue.resumeAfterRestart && !slotsHoldTrees then
    -- Never at the cost of the start: a resume that cannot be decided leaves its entry
    -- `unfinished`, which is where it was without this.
    try
      let resumed ← Queue.resumeInterrupted say appConfig.execution (← Usage.nowEpoch)
      if resumed > 0 then
        say s!"Queued {resumed} continuation(s) of tasks the restart interrupted."
    catch e : IO.Error => logLine s!"Could not resume the tasks the restart interrupted: {e}"
  else
    -- Nothing will be resumed under this configuration, so the list is not kept for a later
    -- start that might: by then those runs are not the restart's to pick up.
    try Queue.clearInterrupted catch _ : IO.Error => pure ()

end Orchestra.Daemon
