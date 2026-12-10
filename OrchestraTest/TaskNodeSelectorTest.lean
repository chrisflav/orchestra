import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra

/-!
# A task's own node selector

A task file, `orchestra queue add --node`/`--node-selector` and a resident's block may name the
`nodeSelector` of the task's pod (`IOTask.nodeSelector`), in place of the configured
`execution.options.node_selector`, for the task that has to run on one node of several. Its shape
is checked where it is read; the queue entry carries it through its JSON, its row, a retry, a
restart resume and a continuation built from a task record; and the kubernetes backend puts it into
the pod manifest whole.

And a pod the scheduler finds no node for goes back to the queue, as one the quota has no room for
does: `podUnschedulable` is what tells that state from every other a pod may fail to start in,
`unschedulableCause` tells a full node from one that will never match, and `podStartPoll` keeps
the room wait and the startup timeout on separate clocks.
-/

namespace OrchestraTest.TaskNodeSelector

private def mentions (msg needle : String) : Bool := (msg.splitOn needle).length > 1

private def onNodeA : Json := Json.mkObj [("kubernetes.io/hostname", "node-a")]

private def taskOf (body : String) : Except String Task :=
  Json.parse body >>= FromJson.fromJson? (α := Task)

/-! ## Where it is read -/

@[test]
def aTaskFileReadsANodeSelectorAsAnObject : Test := do
  let body := s!"\{\"tasks\": [\{\"prompt\": \"build\", \"node_selector\": {onNodeA.compress}}]}"
  match Json.parse body >>= FromJson.fromJson? (α := TaskFile) with
  | .error e => TestM.fail s!"a task file with a node selector should parse: {e}"
  | .ok tf => TestM.assert (tf.tasks[0]?.bind (·.ioTask.nodeSelector) == some onNodeA) "verbatim"
  match taskOf "{\"prompt\": \"build\"}" with
  | .error e => TestM.fail s!"a task without a node selector should parse: {e}"
  | .ok t => TestM.assert t.ioTask.nodeSelector.isNone "absent, the configured one applies"
  match taskOf "{\"prompt\": \"build\", \"node_selector\": null}" with
  | .error e => TestM.fail s!"a null node selector should read as absent: {e}"
  | .ok t => TestM.assert t.ioTask.nodeSelector.isNone "null is absent"

@[test]
def aNodeSelectorThatIsNotLabelsIsRefused : Test := do
  for bad in ["\"node-a\"", "[]", "4", "true", "{\"kubernetes.io/hostname\": 4}"] do
    match taskOf s!"\{\"prompt\": \"build\", \"node_selector\": {bad}}" with
    | .ok _ => TestM.fail s!"node_selector {bad} should be refused"
    | .error e => TestM.assert (mentions e "node_selector") s!"{bad}: {e}"

/-! ## The command line -/

@[test]
def nodeIsShorthandForTheHostnameLabel : Test := do
  TestM.assert ((nodeSelectorFromFlags none (some "node-a")).toOption == some (some onNodeA))
    "--node names the node by its hostname label"
  TestM.assert ((nodeSelectorFromFlags none none).toOption == some none)
    "neither: the task file's applies"
  let zone := Json.mkObj [("topology.kubernetes.io/zone", "attic")]
  TestM.assert ((nodeSelectorFromFlags (some zone.compress) none).toOption == some (some zone))
    "--node-selector is taken as it is written"
  match nodeSelectorFromFlags (some onNodeA.compress) (some "node-a") with
  | .ok _ => TestM.fail "--node and --node-selector together should be refused"
  | .error e => TestM.assert (mentions e "--node") e
  for bad in ["not json", "[\"node-a\"]", "{\"kubernetes.io/hostname\": 4}"] do
    match nodeSelectorFromFlags (some bad) none with
    | .ok _ => TestM.fail s!"--node-selector {bad} should be refused"
    | .error e => TestM.assert (mentions e "--node-selector") s!"{bad}: {e}"
  match nodeSelectorFromFlags none (some "  ") with
  | .ok _ => TestM.fail "an empty --node should be refused"
  | .error _ => pure ()

/-! ## A resident's block -/

@[test]
def aResidentMayNameItsResourcesAndNode : Test := do
  let small := Json.mkObj [("requests", Json.mkObj [("cpu", "100m"), ("memory", "512Mi")])]
  let body := s!"\{\"resources\": {small.compress}, \"node_selector\": {onNodeA.compress}}"
  match Json.parse body >>= Identity.parseResidentSpec "identity 'secretary'" with
  | .error e => TestM.fail s!"the block should parse: {e}"
  | .ok r =>
    TestM.assert (r.resources == some small) "its resources"
    TestM.assert (r.nodeSelector == some onNodeA) "its node selector"
    let s := r.settings {}
    TestM.assert (s.resources == some small && s.nodeSelector == some onNodeA)
      "and they reach its settings"
  for (key, bad) in [("resources", "\"8Gi\""), ("node_selector", "\"node-a\"")] do
    match Json.parse s!"\{\"{key}\": {bad}}" >>= Identity.parseResidentSpec "identity 'x'" with
    | .ok _ => TestM.fail s!"resident.{key} {bad} should be refused"
    | .error e => TestM.assert (mentions e s!"resident.{key}") s!"{key}: {e}"

/-! ## The entry carries it -/

private def pinned : Queue.QueueEntry :=
  { id := "q-1", createdAt := "2026-12-06T08:00:00Z", status := .unfinished
  , repo := none, prompt := "build", taskId := some "t-1", nodeSelector := some onNodeA }

@[test]
def anEntryKeepsItsNodeSelectorThroughJsonRowsRetryAndResume : Test := do
  match (FromJson.fromJson? (ToJson.toJson pinned) : Except String Queue.QueueEntry) with
  | .error e => TestM.fail s!"the entry should read back: {e}"
  | .ok back => TestM.assert (back.nodeSelector == some onNodeA) "through its JSON"
  match Queue.QueueEntry.ofRow? pinned.toRow with
  | .error e => TestM.fail s!"the row should read back: {e}"
  | .ok back => TestM.assert (back.nodeSelector == some onNodeA) "through its row"
  let retried := Queue.retryEntryFor pinned (some "t-1") "q-2" "2026-12-06T09:00:00Z"
  TestM.assert (retried.nodeSelector == some onNodeA) "through a retry"
  let record : TaskStore.TaskRecord :=
    { id := "t-1", createdAt := "2026-12-06T08:00:00Z", status := .unfinished
    , sessionId := some "s", repo := none, prompt := "build" }
  match Queue.resumeEntryFor pinned record { hasSession := true } "q-3" "2026-12-06T09:00:00Z" with
  | .error e => TestM.fail s!"the run should be resumed: {e}"
  | .ok e => TestM.assert (e.nodeSelector == some onNodeA) "through a restart resume"
  TestM.assert ((ToJson.toJson { pinned with nodeSelector := none }).getObjVal? "node_selector"
    |>.isOk |> not) "no node_selector key on an entry without one"

@[test]
def anUnreadableEntryPinCostsOnlyThePin : Test := do
  let j := (ToJson.toJson pinned).setObjVal! "node_selector" (.str "node-a")
  match (FromJson.fromJson? j : Except String Queue.QueueEntry) with
  | .error e => TestM.fail s!"the entry should still read: {e}"
  | .ok back => TestM.assert back.nodeSelector.isNone "the pin is dropped"
  for bad in ["{not json", "\"node-a\"", "[]", "null"] do
    match Queue.QueueEntry.ofRow? { pinned.toRow with node_selector := some bad } with
    | .error e => TestM.fail s!"the row with node_selector {bad} should still read: {e}"
    | .ok back => TestM.assert back.nodeSelector.isNone s!"node_selector {bad} in a row is dropped"

@[test]
def theStoreKeepsTheNodeSelectorAndAContinuationTakesIt : Test := do
  let (stored, carried) ← Orchestra.withTempData "nodeselector" do
    Queue.saveEntry { pinned with status := .done }
    let stored := (← Queue.loadEntry "q-1").bind (·.nodeSelector)
    let carried := (← Queue.carriedForContinuation "t-1").nodeSelector
    return (stored, carried)
  TestM.assert (stored == some onNodeA) "the column round-trips"
  TestM.assert (carried == some onNodeA) "a continuation built from the record takes it"

@[test]
def theNodeSelectorMigrationIsTheFifteenth : Test := do
  let names := Store.migrations.map (·.name)
  TestM.assertEqual ((names.drop 12).take 3)
    ["0013_task_resources", "0014_resident_schedules", "0015_task_node_selector"]

@[test]
def theQueueApiShowsAnEntrysNodeSelector : Test := do
  let shown := Dashboard.queueEntryJson pinned
  TestM.assert ((shown.getObjVal? "nodeSelector").toOption == some onNodeA) "the entry's own"
  let plain := Dashboard.queueEntryJson { pinned with nodeSelector := none }
  TestM.assert ((plain.getObjVal? "nodeSelector").toOption == some .null)
    "null, not missing, for an entry without one"

/-! ## The pod -/

open Orchestra.Exec Orchestra.Exec.Kubernetes in
private def podNodeSelector (configured : Option Json) (asked : Option Json) : Option Json :=
  let opts := Json.mkObj ([("image", .str "ghcr.io/example/agent:1"),
                           ("mcp_host", .str "orchestra.orchestra.svc.cluster.local")]
                          ++ (configured.map fun n => [("node_selector", n)]).getD [])
  match Config.fromJson opts with
  | .error _ => some (.str "<unparsed>")
  | .ok cfg =>
    let spec : SessionSpec :=
      { workdir := System.FilePath.mk "/var/lib/orchestra/work/acme-widgets-slot0"
        label := "t-1", grants := #[], nodeSelector := asked }
    let m := podManifest cfg spec "orchestra-t-1" cfg.image (stagedPaths cfg "/home/daemon" spec)
    m.getObjVal? "spec" |>.toOption |>.bind (·.getObjVal? "nodeSelector" |>.toOption)

@[test]
def aTasksNodeSelectorReplacesTheConfiguredOneWhole : Test := do
  let worker := Json.mkObj [("orchestra.dev/worker", "true"), ("kubernetes.io/arch", "amd64")]
  TestM.assert (podNodeSelector (some worker) (some onNodeA) == some onNodeA)
    "the task's wins, and the configured labels do not come along"
  TestM.assert (podNodeSelector (some worker) none == some worker)
    "without its own, the configured one"
  TestM.assert (podNodeSelector none (some onNodeA) == some onNodeA) "with none configured too"
  TestM.assert (podNodeSelector none none == none) "and neither: no nodeSelector at all"
  TestM.assert (podNodeSelector (some worker) (some (.str "node-a")) == some worker)
    "something that is not an object never reaches the manifest"

/-! ## A pod no node has room for -/

@[test]
def onlyUnschedulableCountsAsNoNode : Test := do
  let why := "0/3 nodes are available: 1 Insufficient cpu, 2 node(s) didn't match Pod's node \
affinity/selector."
  TestM.assert (Exec.Kubernetes.podUnschedulable s!"False\tUnschedulable\t{why}" == some why)
    "the scheduler found no node, and says why"
  TestM.assert (Exec.Kubernetes.podUnschedulable "False\tUnschedulable\t" == some "")
    "even without a message"
  TestM.assert (Exec.Kubernetes.podUnschedulable "True\t\t" == none)
    "placed: an image pull or a crash after this is the task's own failure"
  TestM.assert (Exec.Kubernetes.podUnschedulable "False\tSchedulingGated\tgated" == none)
    "another reason is not a full node"
  TestM.assert (Exec.Kubernetes.podUnschedulable "" == none) "nothing said yet"
  TestM.assert (Exec.Kubernetes.waitTimedOut
    "error: timed out waiting for the condition on pods/orchestra-abc123") "a wait that ran out"
  TestM.assert (!Exec.Kubernetes.waitTimedOut
    "Error from server (NotFound): pods \"orchestra-abc123\" not found") "a pod that is gone"

open Orchestra.Exec.Kubernetes in
@[test]
def onlyANodeWithoutRoomIsWaitedFor : Test := do
  let cases : List (String × Unschedulable) :=
    [ ("0/2 nodes are available: 1 Insufficient cpu, 1 node(s) didn't match Pod's node \
affinity/selector. preemption: 0/2 nodes are available: 1 No preemption victims found for \
incoming pod, 1 Preemption is not helpful for scheduling.", .noRoom false)
    , ("0/1 nodes are available: 1 Insufficient memory.", .noRoom false)
    , ("0/2 nodes are available: 2 Too many pods.", .noRoom false)
    , ("0/2 nodes are available: 1 Insufficient cpu, 1 Insufficient memory, 1 node(s) had volume \
node affinity conflict.", .noRoom false)
    , ("0/2 nodes are available: 2 node(s) didn't match Pod's node affinity/selector. \
preemption: 0/2 nodes are available: 2 Preemption is not helpful for scheduling.", .noMatch)
    , ("0/2 nodes are available: 1 node(s) didn't match Pod's node affinity/selector, 1 node(s) \
had volume node affinity conflict.", .noMatch)
    , ("0/3 nodes are available: 3 node(s) didn't match node selector.", .noMatch)
    -- A pinned node that is away for now is waited for: it exists and matches.
    , ("0/2 nodes are available: 1 node(s) didn't match Pod's node affinity/selector, 1 node(s) \
had untolerated taint {node.kubernetes.io/unreachable: }.", .noRoom true)
    , ("0/1 nodes are available: 1 node(s) had untolerated taint {node.kubernetes.io/not-ready: }. \
preemption: 0/1 nodes are available: 1 Preemption is not helpful for scheduling.", .noRoom true)
    , ("0/2 nodes are available: 1 node(s) had taint {node.kubernetes.io/unreachable: }, that the \
pod didn't tolerate, 1 node(s) didn't match Pod's node affinity/selector.", .noRoom true)
    , ("0/1 nodes are available: 1 node(s) were unschedulable.", .noRoom true)
    -- One node full and another away: the full one may take the pod, so it is not held as away.
    , ("0/2 nodes are available: 1 Insufficient cpu, 1 node(s) had untolerated taint \
{node.kubernetes.io/unreachable: }. preemption: 0/2 nodes are available: 1 No preemption victims \
found for incoming pod, 1 Preemption is not helpful for scheduling.", .noRoom false)
    , ("0/2 nodes are available: 1 node(s) were unschedulable, 1 Too many pods.", .noRoom false)
    -- Any other taint is the operator's, and is not waited out as room.
    , ("0/2 nodes are available: 1 node(s) didn't match Pod's node affinity/selector, 1 node(s) \
had untolerated taint {dedicated: gpu}.", .other)
    , ("0/1 nodes are available: 1 node(s) had taint {dedicated: gpu}, that the pod didn't \
tolerate.", .other)
    , ("0/0 nodes are available.", .other)
    , ("pod has unbound immediate PersistentVolumeClaims", .other)
    , ("", .other) ]
  for (why, cause) in cases do
    TestM.assert (unschedulableCause why == cause) s!"{why}: {repr (unschedulableCause why)}"

open Orchestra.Exec.Kubernetes in
/-- Run `podStartPoll` over a pod's looks at it, each a time (s) and its `PodScheduled` condition,
    with a 600 s startup timeout and a 600 s room wait; the last answer. -/
private def pollAll (looks : List (Nat × String)) : StartPoll := Id.run do
  let mut clock : StartClock := { since := 0, created := 0 }
  let mut last : StartPoll := .wait
  for (t, scheduling) in looks do
    let (c, p) := podStartPoll 600000 600000 clock (t * 1000) scheduling "timed out waiting"
    clock := c
    last := p
  return last

open Orchestra.Exec.Kubernetes in
@[test]
def theStartupTimeoutCountsFromWhenThePodHasANode : Test := do
  let full := "False\tUnschedulable\t0/2 nodes are available: 1 Insufficient cpu, 1 node(s) \
didn't match Pod's node affinity/selector."
  let placed := "True\t\t"
  -- Unschedulable for 580 s, then placed and starting for 30 s: still within its startup time.
  let waited := (List.range 39).map (fun i => (i * 15, full)) ++ [(585, placed), (615, placed)]
  TestM.assert (pollAll waited == .wait) s!"the pod still starts: {repr (pollAll waited)}"
  -- And given the whole startup timeout from there, no more.
  TestM.assert (pollAll (waited ++ [(1180, placed)]) == .wait) "595 s after it got its node"
  TestM.assert (pollAll (waited ++ [(1185, placed)]) == .done (.failed "timed out waiting"))
    "600 s after it got its node"
  -- A pod placed at once has the startup timeout from its creation, as before.
  TestM.assert (pollAll [(15, placed), (600, placed)] == .done (.failed "timed out waiting"))
    "placed from the start"
  -- The room wait is its own clock: it ends the wait however long the pod has existed.
  TestM.assert (pollAll [(15, placed), (30, full), (630, full)] == .done (.noNode
    "0/2 nodes are available: 1 Insufficient cpu, 1 node(s) didn't match Pod's node \
affinity/selector." false)) "ten minutes without room"
  TestM.assert (pollAll [(15, full), (30, full)] == .waitForRoom "0/2 nodes are available: 1 \
Insufficient cpu, 1 node(s) didn't match Pod's node affinity/selector." false)
    "waiting for room, said once"

open Orchestra.Exec.Kubernetes in
@[test]
def aPodNoNodeMatchesFailsAtOnce : Test := do
  let nowhere := "0/2 nodes are available: 2 node(s) didn't match Pod's node affinity/selector."
  TestM.assert (pollAll [(15, s!"False\tUnschedulable\t{nowhere}")] == .done (.unplaceable nowhere))
    "a selector no node matches is not waited on"
  -- Unschedulable for a reason that may pass: the startup timeout, not the room wait, decides.
  let tainted := "False\tUnschedulable\t0/1 nodes are available: 1 node(s) had untolerated \
taint {dedicated: gpu}."
  TestM.assert (pollAll [(15, tainted)] == .wait) "another taint is given time"
  TestM.assert (pollAll [(15, tainted), (600, tainted)] == .done (.failed "timed out waiting"))
    "and fails at the startup timeout"
  -- A cordoned node is waited for as room is, on the room wait's clock.
  let cordoned := "0/1 nodes are available: 1 node(s) were unschedulable."
  TestM.assert (pollAll [(15, s!"False\tUnschedulable\t{cordoned}")] ==
    .waitForRoom cordoned true) "a cordoned node is waited for"

open Orchestra.Exec.Kubernetes in
@[test]
def alternatingReasonsCannotHoldTheSlotForEver : Test := do
  -- 600 s startup and 600 s room wait: the cap is 600 + 2 × 600 = 1800 s from creation.
  TestM.assertEqual (startCapMs 600000 600000) 1800000
  let fullWhy := "0/1 nodes are available: 1 Insufficient cpu."
  let full := s!"False\tUnschedulable\t{fullWhy}"
  let claim := "False\tUnschedulable\tpod has unbound immediate PersistentVolumeClaims"
  -- Full for 500 s, then another reason for 500 s, then full again, and so on: every change
  -- restarts a clock, so neither timeout is ever reached on its own.
  let alternating := (List.range 4).foldl (fun acc k =>
    acc ++ ((List.range 33).map fun i => (k * 1000 + i * 15, full))
        ++ ((List.range 33).map fun i => (k * 1000 + 500 + i * 15, claim))) []
  let upTo (t : Nat) := alternating.filter (·.1 < t)
  TestM.assert (pollAll (upTo 1800) != .done (.failed "timed out waiting") &&
    pollAll (upTo 1800) != .done (.noNode fullWhy false)) "within the cap it goes on"
  -- Past the cap: ended the way the current phase ends.
  TestM.assert (pollAll (upTo 1800 ++ [(1800, full)]) == .done (.noNode fullWhy false))
    "waiting for room at the cap: noNode, back to the queue"
  TestM.assert (pollAll (upTo 1800 ++ [(1800, claim)]) == .done (.failed "timed out waiting"))
    "otherwise at the cap: failed"

/-! ## A put-back entry whose node is away waits its turn -/

@[test]
def anAwayPutBackIsHeldAndTheHoldGrowsToAnHour : Test := do
  TestM.assertEqual ([1, 2, 3, 4, 5, 6, 40].map Queue.putBackDelaySeconds)
    [300, 600, 1200, 2400, 3600, 3600, 3600]
  let once := pinned.putBackFor true 1000
  TestM.assert (once.status == .pending && once.putBacks == 1 && once.notBefore == some 1300)
    "pending, counted, held five minutes"
  let twice := once.putBackFor true 2000
  TestM.assert (twice.putBacks == 2 && twice.notBefore == some 2600) "then ten"

@[test]
def aRoomPutBackIsNotHeldAndResetsTheCount : Test := do
  -- A busy node: back in its turn, at once.
  let busy := pinned.putBackFor false 1000
  TestM.assert (busy.status == .pending && busy.notBefore.isNone && busy.putBacks == 0)
    "a busy node: not held"
  -- After its node was away three times, it came back busy: the backoff is gone with the absence.
  let away := ((pinned.putBackFor true 1000).putBackFor true 2000).putBackFor true 3000
  TestM.assert (away.putBacks == 3 && away.notBefore == some 4200) "away three times: twenty min"
  let back := away.putBackFor false 5000
  TestM.assert (back.notBefore.isNone && back.putBacks == 0) "busy now: hold and count cleared"
  TestM.assert ((back.putBackFor true 6000).notBefore == some 6300) "and away again starts at five"

@[test]
def onlyAnAwayNodeIsSaidToBeAway : Test := do
  -- The marker the daemon reads to decide whether to hold the entry (`Exec.isNoRoomAway`).
  TestM.assert (Exec.isNoRoomAway (Exec.noRoom "no node has room for pod p: …" (away := true)))
    "a pod waiting for an away node"
  TestM.assert (Exec.isNoRoom (Exec.noRoom "x" (away := true))) "is still no room"
  TestM.assert (!Exec.isNoRoomAway (Exec.noRoom "no node has room for pod p: 1 Insufficient cpu"))
    "a busy node is not away"
  -- A full quota, as `openSession` says it: never away, so never held.
  TestM.assert (!Exec.isNoRoomAway (Exec.noRoom "namespace orchestra is at its quota: exceeded"))
    "a full quota is not away"
  TestM.assert (((pinned.putBackFor (Exec.isNoRoomAway
    (Exec.noRoom "namespace orchestra is at its quota: exceeded")) 1000).notBefore).isNone)
    "and its entry is claimable at once"
  -- What the pod's start says when the room wait ends, by the last look's reasons.
  let away := "0/2 nodes are available: 1 node(s) had untolerated taint \
{node.kubernetes.io/unreachable: }, 1 node(s) didn't match Pod's node affinity/selector."
  TestM.assert (pollAll [(15, s!"False\tUnschedulable\t{away}"),
    (630, s!"False\tUnschedulable\t{away}")] == .done (.noNode away true)) "away, at the end"

/-- A context with room for two tasks, nothing running, at `now`. -/
private def claimAt (now : Option Int) : Queue.ClaimContext :=
  { occupiedSlots := {}, total := 0, exclusiveActive := false, parallelLimit := 2
    perRepoLimit := 2, parallelSafe := fun _ => true, now }

@[test]
def aPutBackEntryIsPassedOverUntilItsTime : Test := do
  -- Older, so first in claim order were it not held.
  let back := ({ pinned with status := .pending, taskId := none }).putBackFor true 1000
  let later : Queue.QueueEntry :=
    { id := "q-2", createdAt := "2026-12-06T09:00:00Z", status := .pending
    , repo := none, prompt := "unpinned work" }
  let all := #[back, later]
  let claimed (now : Option Int) : IO (Option String) := do
    return (← Queue.claimDecision (claimAt now) all (fun _ => pure none)
      (fun _ _ => pure none)).map (·.entry.id)
  TestM.assertEqual (← claimed (some 1100)) (some "q-2")
    (msg := "while it is held, the slot goes to the entry behind it")
  TestM.assertEqual (← claimed (some 1300)) (some "q-1")
    (msg := "once its time is up, it is first again")
  TestM.assertEqual (← claimed none) (some "q-1") (msg := "without a time, nothing is held")
  TestM.assertEqual ((Queue.pendingCandidates #[back] {} 1 (some 1299)).map (·.id)) #[]
    (msg := "one second early is still held")

@[test]
def theHoldIsKeptThroughJsonAndTheStore : Test := do
  let back := ({ pinned with status := .pending }).putBackFor true 1000
  match (FromJson.fromJson? (ToJson.toJson back) : Except String Queue.QueueEntry) with
  | .error e => TestM.fail s!"the entry should read back: {e}"
  | .ok b => TestM.assert (b.notBefore == some 1300 && b.putBacks == 1) "through its JSON"
  match Queue.QueueEntry.ofRow? back.toRow with
  | .error e => TestM.fail s!"the row should read back: {e}"
  | .ok b => TestM.assert (b.notBefore == some 1300 && b.putBacks == 1) "through its row"
  let stored ← Orchestra.withTempData "notbefore" do
    Queue.saveEntry back
    return (← Queue.pendingEntries).map fun e => (e.id, e.notBefore, e.putBacks)
  TestM.assert (stored == #[("q-1", some 1300, 1)]) s!"the columns round-trip: {repr stored}"
  let shown := Dashboard.queueEntryJson back
  TestM.assert ((shown.getObjVal? "status").toOption == some (Json.str "pending")) "still pending"
  TestM.assert ((shown.getObjVal? "notBefore").toOption == some (Json.str "1970-01-01T00:21:40Z"))
    "and when it may run"
  TestM.assert ((Queue.retryEntryFor back none "q-9" "2026-12-06T10:00:00Z").notBefore.isNone)
    "a retry is not held"
  TestM.assertEqual (((Store.migrations.map (·.name)).drop 15).take 1) ["0016_queue_not_before"]
    (msg := "its migration is the sixteenth")

/-! ## The accounts go with the node -/

private def onLanasAccounts : Queue.QueueEntry :=
  { pinned with authSources := ["lana-max", "lana-pro"], authMode := some .distribute
                authSource := some "lana-max" }

@[test]
def aRetryKeepsTheNodeAndTheAccounts : Test := do
  let retried := Queue.retryEntryFor onLanasAccounts (some "t-1") "q-2" "2026-12-06T09:00:00Z"
  TestM.assert (retried.nodeSelector == some onNodeA) "the node"
  TestM.assertEqual retried.authSources ["lana-max", "lana-pro"] (msg := "the accounts")
  TestM.assert (retried.authMode == some .distribute && retried.authSource == some "lana-max")
    "and how they are chosen"

@[test]
def aContinuationKeepsTheNodeAndTheAccounts : Test := do
  let carried ← Orchestra.withTempData "carriedauth" do
    Queue.saveEntry { onLanasAccounts with status := .done }
    Queue.carriedForContinuation "t-1"
  TestM.assert (carried.nodeSelector == some onNodeA) "the node"
  TestM.assertEqual carried.authSources ["lana-max", "lana-pro"] (msg := "the accounts")
  TestM.assert (carried.authMode == some .distribute && carried.authSource == some "lana-max")
    "and how they are chosen"

end OrchestraTest.TaskNodeSelector
