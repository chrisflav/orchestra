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
does: `podUnschedulable` is what tells that state from every other a pod may fail to start in.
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
    let carried := (← Queue.carriedForContinuation "t-1").2.2.2
    return (stored, carried)
  TestM.assert (stored == some onNodeA) "the column round-trips"
  TestM.assert (carried == some onNodeA) "a continuation built from the record takes it"

@[test]
def theNodeSelectorMigrationIsTheFourteenth : Test := do
  let names := Store.migrations.map (·.name)
  TestM.assertEqual ((names.drop 12).take 2) ["0013_task_resources", "0014_task_node_selector"]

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

end OrchestraTest.TaskNodeSelector
