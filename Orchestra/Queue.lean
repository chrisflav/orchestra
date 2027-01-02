import Lean.Data.Json
import Orchestra.Config
import Orchestra.RecordNumber
import Orchestra.Store
import Orchestra.TaskStore
import Orchestra.RunState
import Orchestra.Utils.Time
import Orchestra.Effects.Clock
import Orchestra.Effects.Config
import Orchestra.Effects.DaemonClient
import Orchestra.Effects.IdGen
import Orchestra.Effects.Logger
import Orchestra.Effects.QueueStore

/-!
# The queue

What is waiting to run, what is running, and what a run of a concert workflow has got to. Rows of
the `queue_entry` and `concert_run` tables of the record database (`Orchestra.Store`); what is
left in `<data>/queue` is the daemon's pid file, its socket and its log.

An entry is a task's whole launch configuration, written once when it is queued and written back
when it is claimed — the slot it got, the authentication source it drew, the task it became. Three
processes write here at once (the daemon's workers, its claim loop, a CLI enqueueing), which is
what the busy timeout on every connection is for; every save is a single statement.

Below the storage sit the pure decisions the daemon makes out of these records — the claim order,
the slot choice, the reaping rules — which are ordinary functions over the entries and are tested
as such.
-/

open Lean (Json FromJson ToJson)

namespace Orchestra.Queue

variable {m : Type → Type}

-- Types

inductive QueueStatus where
  | pending
  | running
  | done
  | failed
  /-- The agent run was interrupted (usage limit hit or daemon stopped). May be retried. -/
  | unfinished
  /-- Cancelled because a dependency or same-backend task hit the usage limit. -/
  | cancelled
deriving Repr, BEq

instance : ToJson QueueStatus where
  toJson
    | .pending    => "pending"
    | .running    => "running"
    | .done       => "done"
    | .failed     => "failed"
    | .unfinished => "unfinished"
    | .cancelled  => "cancelled"

instance : FromJson QueueStatus where
  fromJson?
    | .str "pending"    => .ok .pending
    | .str "running"    => .ok .running
    | .str "done"       => .ok .done
    | .str "failed"     => .ok .failed
    | .str "unfinished" => .ok .unfinished
    | .str "cancelled"  => .ok .cancelled
    | j => .error s!"expected queue status string, got {j}"

-- Concert run tracking

inductive ConcertStatus where
  | running | done | failed | cancelled
  deriving Repr, BEq

instance : ToJson ConcertStatus where
  toJson | .running => "running" | .done => "done" | .failed => "failed" | .cancelled => "cancelled"

instance : FromJson ConcertStatus where
  fromJson?
    | .str "running"   => .ok .running
    | .str "done"      => .ok .done
    | .str "failed"    => .ok .failed
    | .str "cancelled" => .ok .cancelled
    | j => .error s!"expected concert status, got {j}"

structure ConcertRun where
  id           : String
  startedAt    : String
  status       : ConcertStatus := .running
  name         : Option String := none
  workflowFile : Option String := none
  finishedAt   : Option String := none

instance : ToJson ConcertRun where
  toJson r :=
    let fields : List (String × Json) := [("id", r.id), ("started_at", r.startedAt),
      ("status", ToJson.toJson r.status)]
    let fields := if let some n := r.name         then fields ++ [("name",          Json.str n)] else fields
    let fields := if let some f := r.workflowFile then fields ++ [("workflow_file", Json.str f)] else fields
    let fields := if let some t := r.finishedAt   then fields ++ [("finished_at",   Json.str t)] else fields
    Json.mkObj fields

instance : FromJson ConcertRun where
  fromJson? j := do
    let id          ← j.getObjValAs? String "id"
    let startedAt   ← j.getObjValAs? String "started_at"
    let status      ← j.getObjValAs? ConcertStatus "status"
    let name         := j.getObjValAs? String "name"          |>.toOption
    let workflowFile := j.getObjValAs? String "workflow_file" |>.toOption
    let finishedAt   := j.getObjValAs? String "finished_at"   |>.toOption
    return { id, startedAt, status, name, workflowFile, finishedAt }

-- Queue entries

structure QueueEntry where
  id            : String
  createdAt     : String
  status        : QueueStatus   := .pending
  /-- Repositories this entry works on, or `none` for a repository-independent entry that runs
      in a scratch workspace instead of a clone slot (see `IOTask.repo`). -/
  repo          : Option RepoPair
  mode          : TaskMode      := .fork
  prompt        : String
  /-- Condition the run is held to (mirrors `IOTask.goal`). Carried on the entry so it
      survives enqueue → dequeue → run. -/
  goal          : Option String := none
  agent         : Option String := none
  systemPrompt  : Option String := none
  prependPrompt : Option String := none
  backend       : Option String := none
  model         : Option String := none
  continuesFrom : Option String := none
  series        : Option String := none
  taskId        : Option String := none
  /-- Index of the per-repo clone slot this entry ran in, recorded when it is claimed.

      Persisted rather than kept in daemon memory so that a continuation entry can find the
      workspace its predecessor left behind even across a daemon restart: the successor looks
      up the entry whose `taskId` it continues from and asks for that same slot. -/
  slot          : Option Nat    := none
  configPath    : Option String := none
  /-- Maximum spend in USD. Defaults to 4.0 if not set. -/
  budget        : Option Float  := none
  /-- Which memory directories to make available to the agent. Defaults to `both`. -/
  memory        : MemoryMode    := .both
  /-- The identity this entry is to be run under, by name (`Orchestra.Identity`).

      Resolved when the entry runs rather than when it is queued, like `authSources` and for a
      similar reason: an entry can wait hours for a slot, and the record is configuration that
      may have been rewritten in between. -/
  identity      : Option String := none
  /-- The task's kleis source and narrowings, as `IOTask` carries them (`Orchestra.Kleis`). The
      token is the `{{secret}}` reference, never the token: an entry is a row anybody who can list
      the queue can read. -/
  kleisToken    : Option String := none
  kleisSpec     : Option String := none
  kleisRoleSpec : Option String := none
  kleisNarrow   : List String   := []
  /-- Label of the authentication source to use. Must match a label in the backend's `auth_sources`.

      What whoever queued the entry asked for, and nothing else: the daemon's own choice goes to
      `resolvedAuthSource`. It used to be written back here, and an entry put back to `pending`
      after a failed run then waited for the account that run had landed on, as if pinned to it. -/
  authSource    : Option String := none
  /-- The source the daemon resolved this entry to when it claimed it: which account ran it. -/
  resolvedAuthSource : Option String := none
  /-- Candidate authentication sources for this entry, tried according to `authMode`.

      Resolved when the entry is claimed rather than when it is created: an entry may sit pending
      for hours, and the source that was free when a listener queued it may be exhausted by the
      time a worker is ready for it. -/
  authSources   : List String := []
  /-- How to choose among the candidates. Absent: the entry's own `authSources` are walked
      `ordered`, and without any of its own the backend's pool is walked in its
      `default_auth_mode` (`Usage.resolutionFor`). An entry queued by `queue_task` or an API
      client with candidates of its own carries the backend's `default_auth_mode` here explicitly
      (`ResolvedSpawn.withDefaultAuthMode`). -/
  authMode      : Option AuthMode := none
  /-- Optional tools to enable beyond the always-available ones.
      When absent, allowed tools are derived from `mode` for backwards compatibility. -/
  tools         : Option (List String) := none
  /-- If true, the project folder is mounted read-only in the sandbox. -/
  readOnly      : Bool := false
  /-- Priority of this queue entry. Natural number; higher = more important.
      Defaults to 10 if not set. -/
  priority      : Nat := 10
  /-- Key linking this entry to a suspended concert fiber. When set, the queue
      daemon signals the ConcertManager with the task output after completion. -/
  concertStepKey : Option String := none
  /-- ID of the concert run that created this step entry. -/
  concertId     : Option String := none
  /-- Input type for the task. Controls which MCP tools are exposed. -/
  inputType     : ResultType     := .unit
  /-- Output type for the task. Controls which MCP tools are exposed. -/
  outputType    : ResultType     := .unit
  /-- Serialized task input, delivered via the `get_task_input` MCP tool. -/
  inputJson     : Option Json    := none
  /-- Serialized task output, written by the daemon after the task completes. -/
  outputJson    : Option Json    := none
  /-- Issue or PR number this task was launched from. Enables the `comment` tool. -/
  issueNumber : Option Nat := none
  /-- Labels to apply automatically to every PR created via `create_pr`. -/
  prLabels : List String := []
  /-- Labels to add to the issue or PR when using the `triage` backend. -/
  triageAddLabels : List String := []
  /-- Labels to remove from the issue or PR when using the `triage` backend. -/
  triageRemoveLabels : List String := []
  /-- Name of the listener that created this entry, if any. -/
  listenerName : Option String := none
  /-- What the task this entry becomes may itself put on the queue (`Orchestra.Spawn`).
      `none` means nothing, and the `queue_task` tool is not offered to it.

      Deliberately not inherited by a continuation, unlike the fields `TaskStore.TaskRecord`
      carries across one: `max_tasks` is counted per spawning task id, so a continuation that
      carried the policy would take a fresh allowance under its new id — the exact reset that
      counting over the queue rather than in memory exists to prevent. A continuation that should
      queue work is one to give a policy of its own. -/
  spawnPolicy : Option SpawnPolicy := none
  /-- The id of the task that queued this entry through `queue_task`, when one did.

      Provenance, and the counter behind `SpawnPolicy.maxTasks`: the ceiling is enforced by
      counting the entries carrying a task's id rather than by a tally in memory, so a daemon
      restart mid-run cannot hand an agent its whole allowance a second time. -/
  spawnedBy : Option String := none
  /-- The API client (`Orchestra.ApiClient`) that queued this entry over HTTP, when one did.

      Provenance, and the ownership check behind the client's own routes: a client may read and
      cancel the entries carrying its name and no others. -/
  apiClient : Option String := none
  /-- The client's own id for this piece of work, unique per client. Queueing the same one twice
      answers the entry already there rather than queueing a second, so a client that retries a
      request whose answer it never received cannot double the work. -/
  externalId : Option String := none
  /-- The image the entry's task runs in (`Config.IOTask.executionImage`), when whatever queued it
      named one: a task file, a listener action, a workflow step, or — bounded by their
      policy's `images` — an agent's `queue_task` and an API client's request.

      On the entry rather than looked up again at launch, like the rest of what decides how the
      task runs: the listener it came from may have been edited by then, and a retry or a
      restart resume of the same work needs the same tools as the run it continues. -/
  executionImage : Option String := none
  /-- The commit the task's workspace is checked out at (`Config.CheckoutSpec`), when whatever
      queued it named one. On the entry for the reason the image is: a retry or a resume of a
      review of a pull request's head has to review the same head, not the default branch. -/
  checkout : Option CheckoutSpec := none
  /-- The container `resources` of the task's pod (`Config.IOTask.resources`), when the task file
      named them, in place of `execution.options.resources`. On the entry for the reason the image
      is: a retry of a build that ran out of memory needs the memory it was given, not the
      default's. -/
  resources : Option Json := none
  /-- The `nodeSelector` of the task's pod (`Config.IOTask.nodeSelector`), when the task file or
      `orchestra queue add --node` named one, in place of `execution.options.node_selector`. On the
      entry for the reason `resources` is: a retry of a task pinned to the node whose accounts it
      uses has to run on that node again. -/
  nodeSelector : Option Json := none
  /-- The earliest time (epoch seconds) the daemon may claim this pending entry; `none`, or a time
      past, for any time. Set when the entry is put back because a node it may run on is away
      (`QueueEntry.putBackFor`), so that an entry whose node is gone for now does not take the next
      free slot at once — being older and as urgent as anything behind it, it would be first in
      `claimOrder` every time — while work that could run elsewhere waits. Cleared by a put-back
      for a merely busy node or a full quota, which is claimable at once. -/
  notBefore : Option Int := none
  /-- How many times in a row the entry has been put back because its node was away, which is
      what makes each `notBefore` later than the last (`putBackDelaySeconds`); reset to 0 by a
      put-back for any other want of room. Not carried to a retry: that is a new attempt. -/
  putBacks : Nat := 0
  /-- Whether whoever queued the entry is told when it ends (`Orchestra.QueueNotify`): a resident
      by an inbox item, any API client through `GET /api/v1/queue/completions`. `none` is the
      default, which is to tell; `some false` opts out. Carried to a continuation, which is the
      same piece of work. -/
  notify : Option Bool := none
  /-- The entry's number, `orchestra#1234` (`Orchestra.RecordNumber`): what people are shown and
      may type instead of `id`. Allocated by the store on the entry's first write and read back
      with it; `none` on an entry not yet written. Not the key — `id` is — and a write that
      carries `none` keeps the number on record rather than clearing it. -/
  number : Option Nat := none

/-- The pool this entry draws its workspace slot from.

    One pool per fork repository, plus a single shared pool for repository-independent entries —
    which therefore share the `--parallel-per-repo` budget with each other, and with nothing
    else. Spelled without a `/` so it can never collide with an `owner/repo`. -/
def QueueEntry.slotKey (e : QueueEntry) : String :=
  match e.repo with
  | some r => r.fork.toString
  | none   => "(no repository)"

instance : ToJson QueueEntry where
  toJson e :=
    let fields : List (String × Json) :=
      [("id",     Json.str e.id),
       ("created_at", Json.str e.createdAt),
       ("status", ToJson.toJson e.status)]
      ++ repoPairFields e.repo
      ++ [("mode",   ToJson.toJson e.mode),
          ("prompt", Json.str e.prompt)]
    let fields := if let some s := e.goal          then fields ++ [("goal",            Json.str s)]      else fields
    let fields := if let some s := e.agent         then fields ++ [("agent",           Json.str s)]      else fields
    let fields := if let some s := e.systemPrompt  then fields ++ [("system_prompt",   Json.str s)]      else fields
    let fields := if let some s := e.prependPrompt   then fields ++ [("prepend_prompt",   Json.str s)]      else fields
    let fields := if let some s := e.backend       then fields ++ [("backend",         Json.str s)]      else fields
    let fields := if let some s := e.model         then fields ++ [("model",           Json.str s)]      else fields
    let fields := if let some s := e.continuesFrom then fields ++ [("continues_from",  Json.str s)]      else fields
    let fields := if let some s := e.series        then fields ++ [("series",          Json.str s)]      else fields
    let fields := if let some s := e.taskId        then fields ++ [("task_id",         Json.str s)]      else fields
    let fields := if let some s := e.configPath    then fields ++ [("config_path",     Json.str s)]      else fields
    let fields := if let some b := e.budget        then fields ++ [("budget",          ToJson.toJson b)] else fields
    let fields := fields ++ [("memory", ToJson.toJson e.memory)]
    let fields := if let some s := e.identity      then fields ++ [("identity",        Json.str s)]      else fields
    let fields := if let some s := e.kleisToken    then fields ++ [("kleis_token",     Json.str s)]      else fields
    let fields := if let some s := e.kleisSpec     then fields ++ [("kleis_spec",      Json.str s)]      else fields
    let fields := if let some s := e.kleisRoleSpec then fields ++ [("kleis_role_spec", Json.str s)]      else fields
    let fields := if !e.kleisNarrow.isEmpty        then fields ++ [("kleis_narrow",    ToJson.toJson e.kleisNarrow)] else fields
    let fields := if let some s := e.authSource    then fields ++ [("auth_source",     Json.str s)]      else fields
    let fields := if let some s := e.resolvedAuthSource then fields ++ [("resolved_auth_source", Json.str s)] else fields
    let fields := if !e.authSources.isEmpty        then fields ++ [("auth_sources",    ToJson.toJson e.authSources)] else fields
    let fields := if let some m := e.authMode      then fields ++ [("auth_mode",       ToJson.toJson m)]             else fields
    let fields := if let some t := e.tools         then fields ++ [("tools",           ToJson.toJson t)] else fields
    let fields := if e.readOnly                    then fields ++ [("read_only",        Json.bool true)]  else fields
    let fields := if e.priority != 10              then fields ++ [("priority",         Json.num e.priority)]           else fields
    let fields := if let some s := e.concertStepKey then fields ++ [("concert_step_key", Json.str s)]                  else fields
    let fields := if let some s := e.concertId      then fields ++ [("concert_id",       Json.str s)]                  else fields
    let fields := if e.inputType != .unit           then fields ++ [("input_type",       ToJson.toJson e.inputType)]   else fields
    let fields := if e.outputType != .unit          then fields ++ [("output_type",      ToJson.toJson e.outputType)]  else fields
    let fields := if let some j := e.inputJson       then fields ++ [("input_json",          j)]                           else fields
    let fields := if let some j := e.outputJson      then fields ++ [("output_json",         j)]                           else fields
    let fields := if let some n := e.issueNumber then fields ++ [("issue_number", Json.num n)] else fields
    let fields := if !e.prLabels.isEmpty          then fields ++ [("pr_labels",            ToJson.toJson e.prLabels)]         else fields
    let fields := if !e.triageAddLabels.isEmpty   then fields ++ [("triage_add_labels",    ToJson.toJson e.triageAddLabels)]   else fields
    let fields := if !e.triageRemoveLabels.isEmpty then fields ++ [("triage_remove_labels", ToJson.toJson e.triageRemoveLabels)] else fields
    let fields := if let some s := e.listenerName then fields ++ [("listener_name", Json.str s)]      else fields
    let fields := if let some p := e.spawnPolicy  then fields ++ [("spawn_policy",  ToJson.toJson p)] else fields
    let fields := if let some s := e.spawnedBy    then fields ++ [("spawned_by",    Json.str s)]      else fields
    let fields := if let some s := e.apiClient    then fields ++ [("api_client",    Json.str s)]      else fields
    let fields := if let some s := e.externalId   then fields ++ [("external_id",   Json.str s)]      else fields
    let fields := if let some s := e.executionImage then fields ++ [("execution_image", Json.str s)]  else fields
    let fields := if let some c := e.checkout     then fields ++ [("checkout",      ToJson.toJson c)] else fields
    let fields := if let some r := e.resources    then fields ++ [("resources",     r)]               else fields
    let fields := if let some n := e.nodeSelector then fields ++ [("node_selector", n)]               else fields
    let fields := if let some t := e.notBefore    then fields ++ [("not_before",    Json.num t)]      else fields
    let fields := if e.putBacks > 0 then fields ++ [("put_backs", Json.num e.putBacks)] else fields
    let fields := if let some b := e.notify then fields ++ [("notify", Json.bool b)] else fields
    let fields := if let some n := e.number then fields ++ [("number", Json.num n)] else fields
    Json.mkObj fields

instance : FromJson QueueEntry where
  fromJson? j := do
    let id           ← j.getObjValAs? String "id"
    let createdAt    ← j.getObjValAs? String "created_at"
    let status       ← j.getObjValAs? QueueStatus "status"
    let repo         ← parseRepoPair? j
    let mode         ← parseTaskMode? j
    let prompt       ← j.getObjValAs? String "prompt"
    let goal          := j.getObjValAs? String "goal"           |>.toOption
    let agent         := j.getObjValAs? String "agent"          |>.toOption
    let systemPrompt  := j.getObjValAs? String "system_prompt"  |>.toOption
    let prependPrompt   := j.getObjValAs? String "prepend_prompt"  |>.toOption
    let backend       := j.getObjValAs? String "backend"        |>.toOption
    let model         := j.getObjValAs? String "model"          |>.toOption
    let continuesFrom := j.getObjValAs? String "continues_from" |>.toOption
    let series        := j.getObjValAs? String "series"         |>.toOption
    let taskId        := j.getObjValAs? String "task_id"        |>.toOption
    let configPath    := j.getObjValAs? String "config_path"    |>.toOption
    let budget        := j.getObjValAs? Float      "budget"  |>.toOption
    let memory        := j.getObjValAs? MemoryMode "memory"  |>.toOption |>.getD .both
    let identity      := j.getObjValAs? String "identity"    |>.toOption
    -- Read as written: orchestra wrote them, and they were checked when the task they came from
    -- was read (see the leniency note at `spawnPolicy` below).
    let kleisToken    := j.getObjValAs? String "kleis_token"     |>.toOption
    let kleisSpec     := j.getObjValAs? String "kleis_spec"      |>.toOption
    let kleisRoleSpec := j.getObjValAs? String "kleis_role_spec" |>.toOption
    let kleisNarrow   := j.getObjValAs? (List String) "kleis_narrow" |>.toOption |>.getD []
    let authSource    := j.getObjValAs? String "auth_source" |>.toOption
    let resolvedAuthSource := j.getObjValAs? String "resolved_auth_source" |>.toOption
    let authSources   := j.getObjValAs? (List String) "auth_sources" |>.toOption |>.getD []
    let authMode      := j.getObjValAs? AuthMode "auth_mode" |>.toOption
    let tools         := j.getObjValAs? (List String) "tools" |>.toOption
    let readOnly      := j.getObjValAs? Bool "read_only" |>.toOption |>.getD false
    let priority       := j.getObjValAs? Nat        "priority"         |>.toOption |>.getD 10
    let concertStepKey := j.getObjValAs? String    "concert_step_key" |>.toOption
    let concertId      := j.getObjValAs? String    "concert_id"       |>.toOption
    let inputType      := j.getObjValAs? ResultType "input_type"      |>.toOption |>.getD .unit
    let outputType     := j.getObjValAs? ResultType "output_type"     |>.toOption |>.getD .unit
    let inputJson        := j.getObjVal?   "input_json"          |>.toOption
    let outputJson       := j.getObjVal?   "output_json"         |>.toOption
    let issueNumber := j.getObjValAs? Nat "issue_number" |>.toOption
    let prLabels          := j.getObjValAs? (List String) "pr_labels"           |>.toOption |>.getD []
    let triageAddLabels    := j.getObjValAs? (List String) "triage_add_labels"    |>.toOption |>.getD []
    let triageRemoveLabels := j.getObjValAs? (List String) "triage_remove_labels" |>.toOption |>.getD []
    let listenerName := j.getObjValAs? String "listener_name"    |>.toOption
    -- Lenient, unlike the listener documents that carry the same field. Those are written by
    -- hand, so a typo there is worth refusing; a queue entry is written by orchestra itself, so
    -- nothing here can be typed wrong — and `loadEntry` turns *any* decode failure into "no such
    -- entry", which would mean a task that never runs and never appears in the queue.
    -- The fields of the removed projects subsystem (`project_id`, `issue_id`, `role`,
    -- `scope_root`) that an old entry still carries are ignored.
    let spawnPolicy  := (parseSpawnPolicy? j).toOption.getD none
    let spawnedBy    := j.getObjValAs? String "spawned_by"       |>.toOption
    let apiClient    := j.getObjValAs? String "api_client"       |>.toOption
    let externalId   := j.getObjValAs? String "external_id"      |>.toOption
    let executionImage := j.getObjValAs? String "execution_image" |>.toOption
    -- Strict, unlike the fields around it: a checkout dropped as unreadable would run a review of
    -- one commit on the default branch, or show a scored task the answer.
    let checkout ← parseCheckout? j
    -- Lenient, like the fields around it: it was checked when the task file was read, and an
    -- override that cannot be read costs the override — the task runs with the default — rather
    -- than the whole entry. The same rule as for its row (`taskResourcesObject?`).
    let resources := (j.getObjVal? "resources").toOption.bind taskResourcesObject?
    -- Lenient for the same reason, by its own rule (`taskNodeSelectorObject?`): a selector that
    -- cannot be read costs the pin, and the task runs wherever the configuration puts it.
    let nodeSelector := (j.getObjVal? "node_selector").toOption.bind taskNodeSelectorObject?
    -- Lenient: a hold that cannot be read is no hold, and the entry is claimable at once.
    let notBefore := (j.getObjValAs? Int "not_before").toOption
    let putBacks := (j.getObjValAs? Nat "put_backs").toOption.getD 0
    let notify := (j.getObjValAs? Bool "notify").toOption
    let number := (j.getObjValAs? Nat "number").toOption
    return { id, createdAt, status, repo, mode, prompt, goal,
             agent, systemPrompt, prependPrompt, backend, model, continuesFrom, series, taskId, configPath,
             budget, memory, identity, kleisToken, kleisSpec, kleisRoleSpec, kleisNarrow,
             authSource, resolvedAuthSource, authSources, authMode, tools,
             readOnly, priority, concertStepKey, concertId, inputType, outputType, inputJson, outputJson,
             issueNumber, prLabels, triageAddLabels, triageRemoveLabels,
             listenerName, spawnPolicy, spawnedBy, apiClient, externalId,
             executionImage, checkout, resources, nodeSelector, notBefore, putBacks, notify, number }

-- Directories and paths

-- `queueDir` and `interruptedFile` are in `Orchestra.Effects.QueueStore`, whose `IO` instance
-- reads and writes the latter; `socketFile` is in `Orchestra.Effects.DaemonClient`, whose `IO`
-- instance connects to it.

def pidFile : IO System.FilePath :=
  return (← queueDir) / "daemon.pid"

def daemonLogFile : IO System.FilePath :=
  return (← queueDir) / "daemon.log"

/-- Where the JSON concert runs lived before the database. Read once, by
    `Orchestra.Store.Import`, and then left alone. The entries' own legacy directory is
    `queueDir` itself, which is why that one has no `legacy` twin. -/
def legacyConcertsDir : IO System.FilePath :=
  return (← Dirs.dataBase) / "concerts"

-- The rows an entry and a concert run are stored as

/-- The entry as a row of the `queue_entry` table.

    Everything that is not a scalar goes into a `text` column as the compressed JSON its own
    instance writes — the label lists, the declared input and output types, the spawn policy, and
    the task input and output, which are whatever those types say and so have nothing to be
    decoded into here. An empty list is `[]` rather than NULL: `tools` is the one field where
    absent and empty differ, and it is the one that is nullable. -/
def QueueEntry.toRow (e : QueueEntry) : Store.QueueEntryRow :=
  let (upstream, fork) := Store.repoColumns e.repo
  { id                   := e.id
    created_at           := e.createdAt
    status               := Store.enumColumn e.status
    upstream             := upstream
    fork                 := fork
    mode                 := Store.enumColumn e.mode
    prompt               := e.prompt
    goal                 := e.goal
    agent                := e.agent
    system_prompt        := e.systemPrompt
    prepend_prompt       := e.prependPrompt
    backend              := e.backend
    model                := e.model
    continues_from       := e.continuesFrom
    series               := e.series
    task_id              := e.taskId
    slot                 := e.slot.map Store.natColumn
    config_path          := e.configPath
    -- NaN and the infinities have no SQL literal; an unusable budget is stored as no budget.
    budget               := Store.optFloatColumn e.budget
    memory               := Store.enumColumn e.memory
    identity             := e.identity
    kleis_token          := e.kleisToken
    kleis_spec           := e.kleisSpec
    kleis_role_spec      := e.kleisRoleSpec
    kleis_narrow         := if e.kleisNarrow.isEmpty then none else some (Store.jsonColumn e.kleisNarrow)
    auth_source          := e.authSource
    resolved_auth_source := e.resolvedAuthSource
    auth_sources         := Store.jsonColumn e.authSources
    auth_mode            := e.authMode.map Store.enumColumn
    tools                := e.tools.map Store.jsonColumn
    read_only            := e.readOnly
    priority             := Store.natColumn e.priority
    concert_step_key     := e.concertStepKey
    concert_id           := e.concertId
    input_type           := Store.jsonColumn e.inputType
    output_type          := Store.jsonColumn e.outputType
    input_json           := Store.rawJsonColumn e.inputJson
    output_json          := Store.rawJsonColumn e.outputJson
    issue_number         := e.issueNumber.map Store.natColumn
    pr_labels            := Store.jsonColumn e.prLabels
    triage_add_labels    := Store.jsonColumn e.triageAddLabels
    triage_remove_labels := Store.jsonColumn e.triageRemoveLabels
    listener_name        := e.listenerName
    spawn_policy         := e.spawnPolicy.map Store.jsonColumn
    spawned_by           := e.spawnedBy
    api_client           := e.apiClient
    external_id          := e.externalId
    execution_image      := e.executionImage
    checkout             := e.checkout.map Store.jsonColumn
    resources            := Store.rawJsonColumn e.resources
    node_selector        := Store.rawJsonColumn e.nodeSelector
    not_before           := e.notBefore
    put_backs            := if e.putBacks == 0 then none else some (Int.ofNat e.putBacks)
    notify               := e.notify
    number               := e.number.map Int.ofNat }

/-- The entry a row holds, or why this build cannot read it.

    Lenient column by column exactly where `FromJson QueueEntry` is lenient about the same field,
    and for the reason that instance gives: `loadEntry` turns *any* failure here into "no such
    entry", which means a task that never runs. So a value this build cannot read in one of those columns costs
    that column — it falls back to the default the JSON instance would have given it — rather
    than the whole entry. The id, the timestamp, the status, the mode, the repository pair and
    the memory mode are the strict ones, there as in the JSON. -/
def QueueEntry.ofRow? (row : Store.QueueEntryRow) : Except String QueueEntry := do
  let repo               ← Store.repoOfColumns? row.upstream row.fork
  let status             ← Store.enumOfColumn? "status" row.status
  let mode               ← Store.enumOfColumn? "mode" row.mode
  let memory             ← Store.enumOfColumn? "memory" row.memory
  let authMode           ← row.auth_mode.mapM (Store.enumOfColumn? (α := AuthMode) "auth_mode")
  let authSources        := (Store.jsonOfColumn? (α := List String) "auth_sources"
                              row.auth_sources).toOption.getD []
  let tools              := row.tools.bind fun s =>
                              (Store.jsonOfColumn? (α := List String) "tools" s).toOption
  let inputType          := (Store.jsonOfColumn? (α := ResultType) "input_type"
                              row.input_type).toOption.getD .unit
  let outputType         := (Store.jsonOfColumn? (α := ResultType) "output_type"
                              row.output_type).toOption.getD .unit
  let inputJson          ← Store.rawJsonOfColumn? "input_json" row.input_json
  let outputJson         ← Store.rawJsonOfColumn? "output_json" row.output_json
  let prLabels           := (Store.jsonOfColumn? (α := List String) "pr_labels"
                              row.pr_labels).toOption.getD []
  let triageAddLabels    := (Store.jsonOfColumn? (α := List String) "triage_add_labels"
                              row.triage_add_labels).toOption.getD []
  let triageRemoveLabels := (Store.jsonOfColumn? (α := List String) "triage_remove_labels"
                              row.triage_remove_labels).toOption.getD []
  let spawnPolicy        := row.spawn_policy.bind fun s =>
                              (Store.jsonOfColumn? (α := SpawnPolicy) "spawn_policy" s).toOption
  -- Strict, unlike the lists above: a narrowing that fell back to none would run the task with
  -- access somebody took away from it.
  -- Strict, for the reason `FromJson QueueEntry` gives: a checkout that fell back to none would
  -- run the task on the default branch.
  let checkout           ← row.checkout.mapM fun s =>
                              Store.jsonOfColumn? (α := CheckoutSpec) "checkout" s
  let kleisNarrow        ← (row.kleis_narrow.mapM fun s =>
                              Store.jsonOfColumn? (α := List String) "kleis_narrow" s).map (·.getD [])
  -- Lenient, as in `FromJson QueueEntry`, and by the same rule (`taskResourcesObject?`): an
  -- override that is not JSON, or not an object, falls back to the default.
  let resources          := (Store.rawJsonOfColumn? "resources" row.resources).toOption.join
                              |>.bind taskResourcesObject?
  -- And the node selector, by its own rule (`taskNodeSelectorObject?`).
  let nodeSelector       := (Store.rawJsonOfColumn? "node_selector" row.node_selector).toOption.join
                              |>.bind taskNodeSelectorObject?
  return { id := row.id
           createdAt := row.created_at
           status, repo, mode
           prompt := row.prompt
           goal := row.goal
           agent := row.agent
           systemPrompt := row.system_prompt
           prependPrompt := row.prepend_prompt
           backend := row.backend
           model := row.model
           continuesFrom := row.continues_from
           series := row.series
           taskId := row.task_id
           slot := row.slot.map Int.toNat
           configPath := row.config_path
           budget := row.budget
           memory
           identity := row.identity
           kleisToken := row.kleis_token
           kleisSpec := row.kleis_spec
           kleisRoleSpec := row.kleis_role_spec
           kleisNarrow
           authSource := row.auth_source
           resolvedAuthSource := row.resolved_auth_source
           authSources, authMode, tools
           readOnly := row.read_only
           priority := row.priority.toNat
           concertStepKey := row.concert_step_key
           concertId := row.concert_id
           inputType, outputType, inputJson, outputJson
           issueNumber := row.issue_number.map Int.toNat
           prLabels, triageAddLabels, triageRemoveLabels
           listenerName := row.listener_name
           spawnPolicy
           spawnedBy := row.spawned_by
           apiClient := row.api_client
           externalId := row.external_id
           executionImage := row.execution_image
           checkout, resources, nodeSelector
           notBefore := row.not_before
           putBacks := (row.put_backs.map Int.toNat).getD 0
           notify := row.notify
           number := row.number.map Int.toNat }


/-- The concert run as a row of the `concert_run` table. -/
def ConcertRun.toRow (r : ConcertRun) : Store.ConcertRunRow :=
  { id            := r.id
    started_at    := r.startedAt
    status        := Store.enumColumn r.status
    name          := r.name
    workflow_file := r.workflowFile
    finished_at   := r.finishedAt }

/-- The concert run a row holds, or why this build cannot read it. -/
def ConcertRun.ofRow? (row : Store.ConcertRunRow) : Except String ConcertRun := do
  let status ← Store.enumOfColumn? "status" row.status
  return { id           := row.id
           startedAt    := row.started_at
           status       := status
           name         := row.name
           workflowFile := row.workflow_file
           finishedAt   := row.finished_at }

-- Storage

/-! ### Who changed an entry, and why

Every status an entry passes through is recorded with who moved it there and why
(`queue_entry_event`): what lets whoever queued it find out why it was cancelled, or who queued an
entry it did not expect to see. An actor is `kind` or `kind:name`:

  * `client:<name>` — an API client (`Orchestra.ApiClient`), over HTTP;
  * `resident:<name>` — a resident, with `queue_task`;
  * `task:<id>` — a task, with `queue_task`;
  * `listener:<name>`, `concert:<id>` — what dispatched it;
  * `operator` — a person, through the CLI on the daemon's host or the dashboard's password;
  * `daemon` — the queue daemon itself: a claim, a run ending, a restart, a cascade. -/

/-- Who changed an entry's status, and why. -/
structure Transition where
  actor  : String
  reason : Option String := none
deriving Repr, BEq, Inhabited

/-- One recorded change of an entry's status (`queue_entry_event`). -/
structure QueueEvent where
  changedAt : String
  status : String
  actor  : Option String := none
  reason : Option String := none
deriving Repr, BEq, Inhabited

/-- Who put `e` on the queue, as far as the entry itself says: the actor its creation is recorded
    under when the writer named none. An entry nothing on it attributes is the operator's: the
    queue's socket is on the daemon's host, and every other way in stamps the entry. -/
def QueueEntry.submitter (e : QueueEntry) : String :=
  match e.apiClient with
  | some c => s!"client:{c}"
  | none =>
    match e.spawnedBy with
    | some s =>
      -- `resident-<name>@<day>` (`Interactive`), the name being everything before the last `@`.
      if s.startsWith "resident-" then
        let rest := (s.drop "resident-".length).toString
        let parts := rest.splitOn "@"
        s!"resident:{String.intercalate "@" parts.dropLast}"
      else s!"task:{s}"
    | none =>
      match e.listenerName, e.concertId with
      | some l, _ => s!"listener:{l}"
      | none, some c => s!"concert:{c}"
      | none, none => "operator"

/-- An actor string split into its kind and, where it has one, its name. -/
def actorParts (actor : String) : String × Option String :=
  match actor.splitOn ":" with
  | [kind] => (kind, none)
  | kind :: rest => (kind, some (String.intercalate ":" rest))
  | [] => (actor, none)

/-- Who asked for each running entry to be cancelled, keyed by entry id. A running task is
    stopped through its cancellation token, which carries no more than *that* it was cancelled;
    whoever pulls it notes here who and why, and the worker that then writes `cancelled` onto the
    entry takes the note (`takeCancelNote`). In memory, because the token it explains is. -/
initialize cancelNotes : IO.Ref (Std.HashMap String Transition) ← IO.mkRef {}

/-- Note who is cancelling running entry `id`, before its token is cancelled. -/
def noteCancel (id : String) (t : Transition) : IO Unit :=
  cancelNotes.modify (·.insert id t)

/-- The note `noteCancel` left for `id`, removed. -/
def takeCancelNote (id : String) : IO (Option Transition) :=
  cancelNotes.modifyGet fun m => (m.get? id, m.erase id)

/-- Write the entry, replacing whatever is under its id, and record a status change when there is
    one: the entry's first write (as `who`, or as its `submitter`), or a status other than the one
    on record (as `who`; with no actor when the writer named none — `who`'s empty default).

    Entries are written by the daemon's workers, by its claim loop and by a CLI enqueueing, all at
    once; the busy timeout on each connection is what orders them. The read of the status on
    record and the write are not one transaction: two writers racing to the same new status may
    both record it, which a history can live with, and a transaction would make every other
    writer wait on both. -/
def saveEntry [MonadQueueStore m] (entry : QueueEntry) (who : Transition := { actor := "" }) :
    m Unit :=
  saveQueueEntryRow entry.toRow fun prev =>
    let status := Store.enumColumn entry.status
    let event? : Option Transition := match prev with
      | none =>
        some (if who.actor.isEmpty then { actor := entry.submitter, reason := some "queued" } else who)
      | some prevStatus => if prevStatus == status then none else some who
    event?.map fun t =>
      { actor := if t.actor.isEmpty then none else some t.actor, reason := t.reason }

/-- The recorded status changes of entry `id`, oldest first. Empty for an entry written before
    they were recorded. -/
def entryHistory [Monad m] [MonadQueueRead m] (id : String) : m (Array QueueEvent) := do
  let rows ← queueEntryEventRows id
  return rows.map fun r =>
    { changedAt := r.changed_at, status := r.status, actor := r.actor, reason := r.reason }

def loadEntry [Monad m] [MonadLogger m] [MonadQueueRead m] (id : String) :
    m (Option QueueEntry) := do
  let rows ← queueEntryRows (.byId id)
  return (← Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows)[0]?

/-- The entry `ref` names: the one whose long id it is, else the one whose number it spells
    (`orchestra#1234`, `#1234` or `1234`; `RecordNumber.parse?`). What every command and endpoint
    that takes an entry from a person looks it up with; code that holds an id uses `loadEntry`. -/
def resolveEntry [Monad m] [MonadLogger m] [MonadQueueRead m] (ref : String) :
    m (Option QueueEntry) := do
  if let some e ← loadEntry ref then return some e
  let some n := RecordNumber.parse? ref | return none
  let rows ← queueEntryRows (.byNumber n)
  return (← Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows)[0]?

/-- How the entry is named to people: `orchestra#1234`, or its id before it has a number. -/
def QueueEntry.label (e : QueueEntry) : String := RecordNumber.label e.id e.number

/-- Load all queue entries, newest first.

    By `created_at` rather than id, for the reason `TaskStore.loadAllTasks` gives. -/
def loadAllEntries [Monad m] [MonadLogger m] [MonadQueueRead m] : m (Array QueueEntry) := do
  let rows ← queueEntryRows .all
  Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows

/-- The resident a `queue_task` stamp names: `resident-<name>@<day>`, where the day has no `@`
    and the name may: `resident-pm@ops@<day>` is resident `pm@ops`'s, not `pm`'s. -/
def residentOfStamp (spawnedBy : String) : Option String := do
  guard (spawnedBy.startsWith "resident-")
  let rest := (spawnedBy.drop "resident-".length).toString
  let parts := rest.splitOn "@"
  guard (parts.length ≥ 2)
  let name := "@".intercalate parts.dropLast
  guard (!name.isEmpty)
  return name

/-- Whether entry `e` is API client `client`'s: queued through it, or -- for a client that is a
    resident's (`ApiClient.resident`) -- queued by that resident with `queue_task`, whose entries
    are stamped `spawned_by = "resident-<name>@<day>"`. A resident that moves from the tool to its
    client keeps following the work it queued before. -/
def isClientEntry (client : String) (resident : Option String) (e : QueueEntry) : Bool :=
  e.apiClient == some client ||
    (resident.isSome && e.spawnedBy.bind residentOfStamp == resident)

/-- A page of client `client`'s entries (`isClientEntry`), newest first, and how many there are.
    Filtered here rather than in the query because a resident's entries are matched by a prefix;
    a client's entries are few next to the whole queue. -/
def clientEntriesPage [Monad m] [MonadLogger m] [MonadQueueRead m] (client : String)
    (resident : Option String) (skip take : Nat) (status? : Option QueueStatus := none) :
    m (Array QueueEntry × Nat) := do
  let mine := (← loadAllEntries).filter fun e =>
    isClientEntry client resident e && status?.all (e.status == ·)
  return ((mine.extract skip (skip + take)), mine.size)

/-- Entries in the order the daemon tries them: priority first (higher wins), then oldest.

    Oldest by `created_at`, not by id. Ids are minted from a clock that restarts at boot, so
    across a reboot the smaller id is the *newer* entry: an entry left pending from before the
    reboot sorted last and waited behind everything enqueued since, indefinitely.

    Separate from `pendingCandidates` because `orchestra status` wants the order without the
    slot-availability filter, and reaching it through that filter meant passing a `perRepoLimit`
    chosen to be inert — which stops being inert the moment the argument grows a second use.
    Filtering and ordering are two questions; this answers one of them. -/
def claimOrder (entries : Array QueueEntry) : Array QueueEntry :=
  let keyed := entries.map fun e => (Time.ageKey e.createdAt e.id, e)
  (keyed.qsort fun a b =>
    if a.2.priority != b.2.priority then a.2.priority > b.2.priority
    else Time.AgeKey.before (newest := false) a.1 b.1).map (·.2)

/-- How long an entry put back because its node is away, for the `putBacks`-th time in a row
    (counting from 1), is held before it may be claimed again: 5 minutes, doubling each time, at
    most an hour — 5, 10, 20, 40, 60, 60, … minutes (`QueueEntry.putBackFor`).

    Held at all because a put-back entry is otherwise the first thing claimed when a slot frees:
    it is as old and as urgent as before. While its node is away, every entry pinned there would
    take a slot, mint its credentials, wait out the room wait and come back, over and over, while
    work that could run on another node waited behind it. Growing, because a node that is away for
    an hour is likely away for longer, and each attempt still costs a slot for the whole room wait;
    capped, so that an entry whose node is back runs within the hour. -/
def putBackDelaySeconds (putBacks : Nat) : Nat :=
  min 3600 (300 * 2 ^ (min (putBacks - 1) 4))

/-- The time (epoch seconds) before which `e` may not be claimed: its `notBefore`, or none at all
    (`0`). -/
def heldUntil (e : QueueEntry) : Int := e.notBefore.getD 0

/-- What `orchestra queue list` and `orchestra status` print after an entry still held at `now`
    (epoch seconds): ` (put back; not before <instant>)`, and nothing for any other. A held entry
    is `pending` like the rest, so without this a person reading the list sees the daemon pass it
    over with free slots and no reason. -/
def heldMarker (e : QueueEntry) (now : Int) : String :=
  match e.status, e.notBefore with
  | .pending, some t => if t > now then s!" (put back; not before {Time.secsToIso8601 t})" else ""
  | _, _ => ""

/-- `e` put back to `pending` for want of room at `now` (epoch seconds), `away` when a node it may
    run on was away (`Exec.isNoRoomAway`) rather than busy or the namespace's quota full.

    Away: counted, and held for `putBackDelaySeconds`, so that the slot goes to other work while
    the node is gone. Otherwise not held at all, and the count and any hold an earlier away
    put-back left are cleared: a busy node or a full quota frees up as tasks finish, the room wait
    it has just spent is the pause, and the entry should take the next room in its turn — by
    priority and age, as it always did — rather than sit out an hour's backoff earned while its
    node was away and lose the room to newer or less urgent work. -/
def QueueEntry.putBackFor (e : QueueEntry) (away : Bool) (now : Int) : QueueEntry :=
  if away then
    let n := e.putBacks + 1
    { e with status := .pending, putBacks := n, notBefore := some (now + putBackDelaySeconds n) }
  else { e with status := .pending, putBacks := 0, notBefore := none }

/-- Every pending entry that may start now, in the order the daemon should try them.

    With `now` (epoch seconds), an entry held until later (`heldUntil`, after a put-back) is left
    out, so that the slot goes to the next one. Without it, as for `orchestra status`, nothing is
    held back.

    `activePerRepo` maps a slot-pool key (`QueueEntry.slotKey`) to the number of tasks currently
    running in that pool; entries whose pool is already at `perRepoLimit` are excluded.
    Ordered by `claimOrder`.

    A list rather than a single entry, because an entry can turn out to be unclaimable for a
    reason only the caller knows — a continuation whose predecessor's slot is still busy, or a
    backend that needs the daemon to itself. Returning just the best candidate would let one
    such entry stall every other repository behind it for as long as its blocker runs. -/
def pendingCandidates (all : Array QueueEntry) (activePerRepo : Std.HashMap String Nat)
    (perRepoLimit : Nat) (now : Option Int := none) : Array QueueEntry :=
  let pending := all.filter (fun e =>
    e.status == .pending &&
    activePerRepo.getD e.slotKey 0 < perRepoLimit &&
    now.all (heldUntil e ≤ ·))
  claimOrder pending

/-! ## Query-shaped access

Everything below is a question the callers used to answer by loading the whole queue and
filtering the array: what is pending, what is active, whose entry a task is, how many entries a
task has spawned. Each is one statement against an index `Store.target` declares for exactly it,
inside one `Store.run`.

They sit here rather than up with `saveEntry` because the first of them hands its rows back in
`claimOrder`, the pure ordering just above. -/

/-- Every pending entry, in the order the daemon should try them.

    The order is `claimOrder`'s and is computed here rather than asked of the database: it turns
    on `Time.ageKey`, which decides what an unparseable timestamp is worth, and a record store
    that ordered one way in SQL and another way in memory would be two orders to keep in step.
    The query's business is the filter, which is what used to cost a pass over every entry. -/
def pendingEntries [Monad m] [MonadLogger m] [MonadQueueRead m] : m (Array QueueEntry) := do
  let rows ← queueEntryRows (.status (Store.enumColumn QueueStatus.pending) (newestFirst := false))
  return claimOrder (← Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows)

/-- Every entry that is pending or running, newest first.

    "Active" in the sense every caller of it means: work the daemon either holds or still owes.
    The listener caps and `orchestra status` all count over exactly
    this set. -/
def activeEntries [Monad m] [MonadLogger m] [MonadQueueRead m] : m (Array QueueEntry) := do
  let rows ← queueEntryRows
    (.statusEither (Store.enumColumn QueueStatus.pending) (Store.enumColumn QueueStatus.running))
  Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows

/-- Every entry the queue calls `running`, newest first. What the task reaper sweeps. -/
def runningEntries [Monad m] [MonadLogger m] [MonadQueueRead m] : m (Array QueueEntry) := do
  let rows ← queueEntryRows (.status (Store.enumColumn QueueStatus.running) (newestFirst := true))
  Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows

/-- How many running entries each authentication source has, as a lookup.

    Exact for the daemon's own claims, including ones made a moment ago: a claim writes the entry
    `running`, with the source it resolved, before it releases the claim mutex, so the next
    resolution under that mutex already counts it. Not keyed by backend, because labels are what
    a pool names and two backends sharing a label would be sharing an account. -/
def runningPerAuthSource [Monad m] [MonadLogger m] [MonadQueueRead m] : m (String → Nat) := do
  let mut counts : Std.HashMap String Nat := {}
  for e in ← runningEntries do
    if let some l := e.resolvedAuthSource.orElse (fun _ => e.authSource) then
      counts := counts.insert l (counts.getD l 0 + 1)
  return fun l => counts.getD l 0

/-- The entry whose run became task `taskId`, if there is one.

    A task and the entry it came from are numbered separately, so this is how a continuation
    finds the entry its predecessor was — the lookup the claim loop used to do with
    `all.find? (·.taskId == some tid)` over every entry in the queue.

    Ordered, like `findEntry`, so that the one it answers with is the newest of however many
    entries name that task rather than whichever the database happened to hand back first. -/
def entryForTask [Monad m] [MonadLogger m] [MonadQueueRead m] (taskId : String) :
    m (Option QueueEntry) := do
  let rows ← queueEntryRows (.task taskId)
  return (← Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows)[0]?

/-- What a continuation built from a task record takes from the entry that ran the task, since the
    record keeps none of it (`carriedForContinuation`). Named fields rather than a tuple: it has
    grown one field per review, and a tuple read by position (`.2.2.1`) breaks silently. -/
structure Carried where
  executionImage : Option String := none
  checkout : Option CheckoutSpec := none
  resources : Option Json := none
  nodeSelector : Option Json := none
  authSource : Option String := none
  authSources : List String := []
  authMode : Option AuthMode := none

/-- What entry `e` hands a continuation (`Carried`). -/
def Carried.of (e : QueueEntry) : Carried :=
  { executionImage := e.executionImage, checkout := e.checkout, resources := e.resources
    nodeSelector := e.nodeSelector, authSource := e.authSource, authSources := e.authSources
    authMode := e.authMode }

/-- What a continuation of task `taskId` built from its task record takes from the entry that ran
    it, since the record keeps neither: the image and the checkout. The checkout is carried for the
    same reason as the image — the second half of a review of one commit is a review of that
    commit — and only matters when the continuation does not get its predecessor's tree back,
    since a kept tree is already at it.

    For `orchestra resume <series>`, `orchestra queue add --resume` and `orchestra issue
    continue`, which would otherwise run the second half of a piece of work without the tools, or
    on another commit than, the first half. The entry is still there for every task the daemon
    ran; a task run directly by `orchestra run` has none, and the continuation says so rather
    than silently carrying nothing.

    The pod's `resources` come along too: the second half of a build that needed more memory than
    the default needs it as much as the first half did. And its `node_selector`: the second half
    of work pinned to a node runs on that node, where its accounts and its image are — and so its
    accounts come along as well (`authSource`, `authSources`, `authMode`), as the entry asked for
    them, not the one a run happened to land on (`resolvedAuthSource`). A continuation pinned to a
    node's owner's machine but run on the default account would spend somebody else's
    subscription on that owner's work. -/
def carriedForContinuation [Monad m] [MonadLogger m] [MonadQueueRead m] (taskId : String) :
    m Carried := do
  match ← entryForTask taskId with
  | some e => return Carried.of e
  | none =>
    logLine s!"  note: no queue entry ran task {taskId}, so there is no execution_image, \
checkout, resources, node_selector or auth sources to carry; the continuation runs in whatever \
image its repository and the configuration choose, on the default branch, with the configured \
resources, on whichever node the configuration allows, on the backend's default account"
    return {}

/-- The entry addressed by either of the two ids it answers to: its own, or the task its run
    became.

    The dashboard's task detail and its cancel button are both reached from a link that may carry
    either id, and neither knows which it has. One query over both columns rather than a load of
    the whole queue and a `find?` over it.

    Either number answers too (`orchestra#1234`, `RecordNumber.parse?`) when no long id matches:
    the entry's own, or that of the task its run became. -/
def findEntry [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m] (id : String) :
    m (Option QueueEntry) := do
  let rows ← queueEntryRows (.idOrTask id)
  let entries ← Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows
  -- The entry's own id wins: an entry can carry a task id that is some *other* entry's id only
  -- by accident, and a caller that named an entry meant that entry.
  if let some e := entries.find? (·.id == id) |>.orElse fun _ => entries[0]? then return some e
  let some n := RecordNumber.parse? id | return none
  let rows ← queueEntryRows (.byNumber n)
  if let some e := (← Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows)[0]? then
    return some e
  -- Numbers are one sequence, so a number no entry has may be a task's.
  let some t := (← taskRows (.byNumber n))[0]? | return none
  let rows ← queueEntryRows (.task t.id)
  return (← Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows)[0]?

/-- How many entries task `taskId` has put on the queue.

    Counted by the database. Terminal entries count too: the spawn policy's ceiling is on how
    much work a task may create, not on how much of it is still running. -/
def countSpawnedBy [Monad m] [MonadQueueRead m] (taskId : String) : m Nat := do
  return (← countQueueEntries #[.spawnedBy taskId])[0]?.getD 0

/-- The entries stamped `spawned_by = stamp`, in no particular order. -/
def entriesSpawnedBy [Monad m] [MonadLogger m] [MonadQueueRead m] (stamp : String) :
    m (Array QueueEntry) := do
  let rows ← queueEntryRows (.spawnedBy stamp)
  Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows

/-- The entries that continue the run `taskId`, newest first. -/
def entriesContinuing [Monad m] [MonadLogger m] [MonadQueueRead m] (taskId : String) :
    m (Array QueueEntry) := do
  let rows ← queueEntryRows (.continuing taskId)
  Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows

/-- The entry `client` queued under `externalId`, if it has queued one. At most one exists: the
    pair is unique (`idx_queue_entry_client_external_id`). -/
def findByExternalId [Monad m] [MonadLogger m] [MonadQueueRead m] (client externalId : String) :
    m (Option QueueEntry) := do
  let rows ← queueEntryRows (.external client externalId)
  return (← Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows)[0]?

/-- The entry that continues the run `taskId`, if one has been queued: a restart resume, or a
    retry of an interrupted run. Newest first, since a run can be retried more than once. With
    `client`, only an entry that client queued: an operator's `--continues` of a client's run is
    not the client's, and would point it at an entry it cannot read. -/
def continuationOf [Monad m] [MonadLogger m] [MonadQueueRead m] (taskId : String)
    (client : Option String := none) : m (Option QueueEntry) := do
  let entries ← entriesContinuing taskId
  return match client with
    | some c => entries.find? (·.apiClient == some c)
    | none   => entries[0]?

/-- How many of `client`'s entries are pending or running: what `ApiClient.maxActive` bounds. -/
def countActiveOfClient [Monad m] [MonadQueueRead m] (client : String) : m Nat := do
  let q := .clientStatusEither client (Store.enumColumn QueueStatus.pending)
    (Store.enumColumn QueueStatus.running)
  return (← countQueueEntries #[q])[0]?.getD 0

/-- The steps of one concert run, newest first. -/
def entriesOfConcert [Monad m] [MonadLogger m] [MonadQueueRead m] (concertId : String) :
    m (Array QueueEntry) := do
  let rows ← queueEntryRows (.concert concertId)
  Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows

/-- Every status the queue has, which is what `countByStatus` counts over. -/
def allStatuses : List QueueStatus :=
  [.pending, .running, .done, .failed, .unfinished, .cancelled]

/-- How many entries are in each status.

    Six counts on one connection, which is what the overview needs and all it needs: it prints
    three of them and a total, and used to read every entry in the queue to get them. Returned as
    a function rather than a record so that a status added later is a case here and nowhere
    else. -/
def countByStatus [Monad m] [MonadQueueRead m] : m (QueueStatus → Nat) := do
  let names := allStatuses.toArray.map Store.enumColumn
  let ns ← countQueueEntries (names.map (.status · (newestFirst := false)))
  let counts : Std.HashMap String Nat := (names.zip ns).foldl (init := {}) fun acc (name, n) =>
    acc.insert name n
  return fun status => counts.getD (Store.enumColumn status) 0

/-- One page of the queue, newest first, and how many entries the filter matched.

    `since?` is epoch seconds and keeps the entries created at or after it; `skip` and `take` are
    the window. The total is counted *before* the window, which is the arithmetic the dashboard's
    collection envelope reports and the only thing that makes an offset usable. -/
def entriesPage [Monad m] [MonadLogger m] [MonadQueueRead m] (since? : Option Int)
    (skip take : Nat) (status? : Option QueueStatus := none) : m (Array QueueEntry × Nat) := do
  let bound := Store.sinceBound since?
  let (rows, total) ← queueEntryPage (.since bound (status?.map Store.enumColumn)) skip take
  return (← Store.keepConvertible "queue entry" (·.id) QueueEntry.ofRow? rows, total)

/-- Choose the per-repo clone slot a freshly claimed entry should run in.

    `occupied` are the slot indices currently in use for that repository, `perRepoLimit` is
    the configured `--parallel-per-repo`, and `preferred` is the slot recorded on the entry
    this one continues from, if any.

    Returns `(slot, reuseTree)`, where `reuseTree` asks the caller to leave the working tree
    exactly as the previous task left it, or `none` when the entry cannot start right now and
    should stay pending.

    The three cases that matter:
    * A continuation whose predecessor's slot is free goes back to it and keeps the tree.
      `--resume` restores the conversation but not the filesystem, so anywhere else the agent
      wakes up to a tree missing every edit its context refers to.
    * A continuation whose predecessor's slot is busy **waits** rather than taking a fresh one.
      Starting it elsewhere would silently discard the work it was queued to build on; the
      occupying task will finish, so waiting cannot deadlock.
    * A continuation whose recorded slot is beyond the current limit (the daemon was restarted
      with a smaller `--parallel-per-repo`) falls back to a free slot and resets it, since the
      tree it wanted is not reachable any more.

    `preferred` means "the predecessor's slot, *and* its tree is still sitting there". The
    caller is responsible for that second half — see `claimDecision`. Passing a slot whose
    tree has since been reset by an unrelated task would make this function wait for a
    workspace that no longer exists. -/
def chooseSlot (occupied : Array Nat) (perRepoLimit : Nat) (preferred : Option Nat)
    : Option (Nat × Bool) :=
  let firstFree := (List.range perRepoLimit).find? (!occupied.contains ·)
  match preferred with
  | some p =>
    if occupied.contains p then none
    else if p < perRepoLimit then some (p, true)
    else firstFree.map (·, false)
  | none => firstFree.map (·, false)

/-- What the auth resolver decided about an entry.

    `wait` is deliberately not a failure: an entry whose only authentication source is out of
    quota is not broken, it is early. Cancelling it would throw away work that will be perfectly
    runnable once the window resets, so it stays pending and the daemon moves on to something
    else. -/
inductive AuthDecision where
  /-- Claimable, running on this source (`none` on the legacy config with no named sources). -/
  | use (label : Option String)
  /-- Not claimable right now; every candidate source is usage-limited. -/
  | wait (reason : String)
deriving Repr, Inhabited

/-- Everything the daemon knows about its own occupancy when it goes to claim an entry.

    Bundled into a structure so that the decision below is an ordinary function of its inputs
    rather than a closure over the daemon's `IO.Ref`s, which makes the interesting cases —
    exclusive backends, blocked continuations, per-repo limits — reachable from a test. -/
structure ClaimContext where
  /-- Slot-pool key (`QueueEntry.slotKey`) → slot indices currently in use in that pool. -/
  occupiedSlots : Std.HashMap String (Array Nat)
  /-- Number of tasks running across all repositories. -/
  total : Nat
  /-- Set while a backend that needs the daemon to itself is running. -/
  exclusiveActive : Bool
  /-- `--parallel`. -/
  parallelLimit : Nat
  /-- `--parallel-per-repo`. -/
  perRepoLimit : Nat
  /-- Whether a backend tolerates another task running beside it. Passed in rather than
      imported: `TaskRunner` depends on this module, so the dependency cannot run the other
      way, and the queue has no business knowing about agent backends anyway. -/
  parallelSafe : Option String → Bool
  /-- Whether a slot still holds the tree the last task in it left. True for the backends that run
      in the daemon's own clone slots. False for one that keeps each task's workspace itself
      (`Exec.Backend.persistentWorkspaces`): there a continuation is handed its predecessor's
      workspace by the backend, wherever it runs, so the slot is only a count of how many tasks a
      repository has running and a continuation neither waits for nor prefers one. -/
  slotsHoldTrees : Bool := true
  /-- The time of the claim, in epoch seconds, against which a put-back entry's hold is judged
      (`pendingCandidates`). `none` holds nothing back, which is what a test that is not about
      holds wants; the daemon always passes the time. -/
  now : Option Int := none

/-- The outcome of a successful claim. -/
structure Claim where
  entry : QueueEntry
  /-- Slot the entry will run in. -/
  slot : Nat
  /-- Authentication source resolved for this entry, stamped onto it before it launches.

      Resolved here rather than when the entry was created because an entry can sit pending for
      hours: the account that was free when a listener queued it may be out of quota by the time
      a worker picks it up. -/
  authSource : Option String := none
  /-- Set when the entry is a continuation that got its predecessor's workspace back, naming
      that predecessor. The slot must then be left exactly as it was. -/
  resumeFrom : Option String := none

/-- Pick the entry the daemon should start next, or `none` if nothing can start right now.

    `pending` is the entries that are waiting — `pendingEntries` for the daemon, a literal array
    for a test; the per-repo limit is applied to them here, since only the context knows it.

    `predecessorOf tid` is the entry whose run became task `tid`, which is what a continuation
    has to find before it can ask for its workspace back. A lookup rather than the whole queue:
    the daemon passes `entryForTask`, one indexed query for the one continuation being
    considered, where reading every entry to answer it was most of what a claim used to cost.

    `slotOccupant fork slot` reports which entry's working tree currently sits in a slot — of
    the pool `fork` names, or of the shared repository-independent pool when it is `none`. It
    is consulted for continuations only, and it is what makes resuming safe: a predecessor's
    slot being *free* does not mean the predecessor's tree is still in it, because slots are
    pooled and an unrelated task may have taken it and reset it in between. Resuming onto that
    tree would silently hand the agent someone else's branch and edits while its restored
    conversation describes work that is gone — so when the occupant does not match, the
    continuation is treated as an ordinary entry that resets whatever slot it lands in.

    `resolveAuth e` is which authentication source `e` may run on right now. Passed in for the same
    reason as `ClaimContext.parallelSafe`: the queue has no business knowing about subscriptions.
    The daemon passes `Daemon.resolveEntryAuth`. It defaults to "always claimable on no particular
    source", which is what a test that is not about sources wants.

    Generic in its monad, with no class of its own: everything it reads it reads through the
    three functions, which the daemon answers from the queue store, the clone slots and the usage
    store. -/
def claimDecision [Monad m] (ctx : ClaimContext) (pending : Array QueueEntry)
    (predecessorOf : String → m (Option QueueEntry))
    (slotOccupant : Option Repository → Nat → m (Option String))
    (resolveAuth : QueueEntry → m AuthDecision := fun _ => pure (.use none)) :
    m (Option Claim) := do
  if ctx.total >= ctx.parallelLimit then return none
  -- Once a task on a backend that needs the daemon to itself is running, nothing else may
  -- start alongside it.
  if ctx.exclusiveActive then return none
  let counts := ctx.occupiedSlots.fold (fun m k slots => m.insert k slots.size)
    ({} : Std.HashMap String Nat)
  let candidates := pendingCandidates pending counts ctx.perRepoLimit ctx.now
  for e in candidates do
    -- A backend that keeps per-run state at a fixed global path only starts when nothing else
    -- is running. `total == 0` means the daemon is idle.
    if !ctx.parallelSafe e.backend && ctx.total > 0 then continue
    -- The predecessor entry, and the slot it recorded — the workspace this entry was queued
    -- to build on.
    let predecessor ← match e.continuesFrom with
      | none     => pure none
      | some tid => predecessorOf tid
    -- Where slots hold no trees, nothing above made a continuation of a running task wait (its
    -- predecessor's slot being busy was the wait). Its workspace is still in use, and the backend
    -- would refuse it; waiting is the right answer, and the predecessor will finish.
    if !ctx.slotsHoldTrees && predecessor.any (·.status == .running) then continue
    let preferred ← match (if ctx.slotsHoldTrees then predecessor else none).bind
        (fun p => p.slot.map (p.id, ·)) with
      | none => pure none
      | some (predId, predSlot) =>
        -- Confirm the predecessor's tree is still there before asking to wait for its slot.
        if (← slotOccupant (e.repo.map (·.fork)) predSlot) == some predId then pure (some predSlot)
        else pure none
    let occupied := ctx.occupiedSlots.getD e.slotKey #[]
    let some (slot, reuseTree) := chooseSlot occupied ctx.perRepoLimit preferred | continue
    -- Last, because it is the only check that can cost a network round trip: an entry ruled out
    -- by occupancy never reaches the usage monitor.
    let .use authSource ← resolveAuth e | continue
    return some {
      entry := e
      slot
      resumeFrom := if reuseTree then predecessor.map (·.id) else none
      authSource
    }
  return none

/-- Return true if any entry created by `name` is currently pending or running. -/
def hasActiveEntryForListener [Monad m] [MonadLogger m] [MonadQueueRead m] (name : String) :
    m Bool := do
  return (← activeEntries).any (·.listenerName == some name)

-- PID file management

def writePid (pid : UInt32) : IO Unit := do
  let dir ← queueDir
  IO.FS.createDirAll dir
  IO.FS.writeFile (← pidFile) (toString pid)

def readPid : IO (Option UInt32) := do
  let path ← pidFile
  if !(← path.pathExists) then return none
  let s ← IO.FS.readFile path
  return s.trimAscii.toString.toNat? |>.map (·.toUInt32)

def deletePid : IO Unit :=
  try IO.FS.removeFile (← pidFile) catch _ => pure ()

/-- This process's own PID. -/
def ownPid : IO UInt32 := do
  let stat ← IO.FS.readFile (System.FilePath.mk "/proc/self/stat")
  match stat.splitOn " " with
  | pid :: _ => return (pid.toNat?.getD 0).toUInt32
  | _        => return 0

/-- Process names a live daemon can be running under.

    `orchestrad` is the backend binary that holds the queue; `orchestra` is there because a daemon
    started before the CLI/backend split still runs under the old name, and an upgraded client must
    not conclude that such a daemon is dead and start a second one beside it. -/
private def daemonProcessNames : Array String := #["orchestrad", "orchestra"]

/-- Return true if a daemon process with the stored PID is still alive.

    "The PID is in `/proc`" is not sufficient on its own, for two reasons:

    * **It can be us.** The PID file outlives the process that wrote it, and in a container the
      daemon is PID 1 — so after a restart the next container's PID 1 is the very process running
      this check, which would otherwise conclude a daemon is already running and refuse to start,
      on every restart, forever.
    * **PIDs are recycled.** A daemon that died without cleaning up leaves a PID that some
      unrelated process may later take, wedging `queue start` until the file is deleted by hand.

    An unreadable `comm` (hardened `/proc`, different user) is treated as "running": refusing to
    start is recoverable, whereas two daemons racing on the same queue directory is not. -/
def daemonRunning : IO Bool := do
  match ← readPid with
  | none => return false
  | some pid =>
    if pid == (← ownPid) then return false
    if !(← (System.FilePath.mk s!"/proc/{pid}").pathExists) then return false
    let comm ← try some <$> IO.FS.readFile s!"/proc/{pid}/comm" catch _ => pure none
    match comm with
    | none => return true
    | some c => return daemonProcessNames.contains c.trimAscii.toString

-- Cascade cancellation

/-- Cancel `id` if it is *still* pending, and report whether it was.

    The re-read is what makes cascade cancellation safe under a parallel daemon. The caller
    iterates over a snapshot from `pendingEntries`, and a worker can claim and start any entry in
    that snapshot while the loop is still running; writing the snapshot's version back would
    stamp `cancelled` onto an entry that is at that moment executing. -/
def cancelIfStillPending [Monad m] [MonadLogger m] [MonadQueueStore m] (id : String)
    (who : Transition) : m Bool := do
  let some cur ← loadEntry id | return false
  if cur.status != .pending then return false
  saveEntry { cur with status := .cancelled } who
  return true

/-- Cancel all pending entries that have continuesFrom = taskId, then recurse. -/
partial def cancelDependents [Monad m] [MonadLogger m] [MonadQueueStore m] (taskId : String) :
    m Unit := do
  for entry in ← pendingEntries do
    if entry.continuesFrom == some taskId then
      let why := s!"the task it continues ({taskId}) did not finish, so there is nothing to continue"
      if ← cancelIfStillPending entry.id { actor := "daemon", reason := some why } then
        -- If this entry already ran and has a taskId, cascade further
        if let some tid := entry.taskId then
          cancelDependents tid

/-- Mark the task record behind a dead run `unfinished`, and say whether that changed anything.

    A `TaskRecord` and a `QueueEntry` are two stores describing one run, and only one of them
    ever gets repaired. The record is stamped `running` the moment the run starts and terminal
    only when it lands (`TaskRunner`, step 7), so a worker that dies in between leaves the
    record at `running` for good — which is what the overview reads, while the queue page reads
    the entry beside it and says something else entirely.

    Only a record still sitting at `running` is touched. Anything already terminal is a run that
    landed, and a second writer arriving late must not overwrite the verdict it wrote. -/
def markTaskUnfinished [Monad m] [MonadLogger m] [MonadTaskStore m] (taskId : String) : m Bool := do
  let some record ← TaskStore.loadTask taskId | return false
  if record.status == .running then
    TaskStore.saveTask { record with status := .unfinished }
    return true
  else
    return false

/-- Should this entry be reaped: does the queue call it `running` while no worker holds it?

    The daemon's table of in-flight tasks supplies `liveEntryIds` and is the authority on the
    second half; this is the rule that table is read through. Split out as a function of its
    inputs, in the way `claimDecision` is, so that the case which matters most — a live run,
    which must never be reaped — can be pinned by a test without standing a daemon up. -/
def shouldReap (liveEntryIds : Array String) (entry : QueueEntry) : Bool :=
  entry.status == .running && !liveEntryIds.contains entry.id

-- The list of interrupted entries is `interruptedFile` (`Orchestra.Effects.QueueStore`).

/-- The entry ids `markStaleRunningAsUnfinished` has recorded and nobody has dealt with yet. -/
def loadInterrupted [MonadQueueRead m] : m (Array String) :=
  interruptedEntryIds

/-- Forget the recorded ids, once every one of them has been decided. -/
def clearInterrupted [MonadQueueStore m] : m Unit :=
  clearInterruptedEntryIds

/-- Add `ids` to `interruptedFile`, for `resumeInterrupted`. Throws when it cannot be written. -/
def recordInterrupted [Monad m] [MonadQueueStore m] (ids : Array String) : m Unit := do
  if ids.isEmpty then return
  appendInterruptedEntryIds ids

/-- On daemon startup, mark any entries stuck in 'running' state as unfinished, and answer them
    (as now written). These are left over from a previous daemon that was killed mid-task. Their
    ids are added to `interruptedFile` first, for `resumeInterrupted`: an entry this sweep did not
    touch was not interrupted by a restart and is not a restart's to pick up.

    `keep` are the entries this daemon is picking up where the last one left them
    (`adoptionDecision`): still running, and not interrupted at all. -/
def markStaleRunningAsUnfinished [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m]
    [MonadQueueStore m] (keep : Array String := #[]) : m (Array QueueEntry) := do
  let stale := (← runningEntries).filter (!keep.contains ·.id)
  -- Never at the cost of the sweep or the start: a list that could not be written means these
  -- runs are not resumed automatically, which is what every daemon before this did anyway.
  unless stale.isEmpty do
    try recordInterrupted (stale.map (·.id))
    catch e : IO.Error =>
      logLine s!"Could not record the interrupted entries; they will not be resumed: {e}"
  let mut swept := #[]
  for entry in stale do
    let e := { entry with status := .unfinished }
    saveEntry e { actor := "daemon", reason := some "interrupted: the daemon running it stopped" }
    swept := swept.push e
  return swept

/-! ## Picking running tasks up again

A daemon that hands its running tasks over when it stops (`Exec.tryHandOff`) leaves them `running`,
in environments that are still going, with where each had got to on record (`RunState`). The next
daemon carries each one on (`TaskRunner.runIOTask`'s `reattach`) instead of sweeping it up as
interrupted — as long as everything it needs to do that is there. This decides the part of that
which needs nothing but the database; whether the environment itself is still there is asked of
the backend afterwards (`Exec.Backend.probe`). An entry that is not picked up is swept and resumed
exactly as before. -/

/-- Whether a running entry is one a stopping daemon may hand to the next one at all: exactly the
    entries `adoptionDecision` would not refuse for what they *are*. A concert step's workflow does
    not survive the daemon, and an entry under an execution configuration of its own may be on a
    backend the next daemon does not run — handing either over would only have it swept up as
    interrupted, which is worse than draining it. `sameExecution` as for `adoptionDecision`. -/
def handOverable (entry : QueueEntry) (sameExecution : Bool) : Bool :=
  entry.concertStepKey.isNone && sameExecution

/-- Whether `entry`, `running` when this daemon started, can be carried on from where it is, and
    from what: the progress its run recorded, or why not.

    `record` is the status of the entry's task record, `state` what `RunState.load` said for it,
    `backend` this daemon's execution backend, and `sameExecution` whether the entry's own
    `config_path` (if any) selects the same execution configuration as the daemon's. -/
def adoptionDecision (entry : QueueEntry) (record : Option TaskStore.TaskStatus)
    (state : Option (Except String RunState.RunState)) (backend : String) (sameExecution : Bool) :
    Except String RunState.RunState := do
  if entry.status != .running then throw "it is not running"
  -- Its workflow's fiber died with the daemon, and `cancelStaleConcertEntries` is about to cancel
  -- it; nothing would be waiting for its result.
  if entry.concertStepKey.isSome then throw "it is a concert step, whose workflow did not survive"
  if entry.taskId.isNone then throw "it never started a run"
  match record with
  | none => throw "its run has no record"
  | some s => if s != .running then throw "its run is no longer running"
  let some st := state
    | throw "it left no record of where it was (its environment cannot be handed over, or it was \
still being set up)"
  let st ← match st with
    | .ok s => pure s
    | .error e => throw s!"its record of where it was cannot be read: {e}"
  unless sameExecution do
    throw "it runs under an execution configuration of its own, not this daemon's"
  unless st.backend == backend do
    throw s!"it ran on the '{st.backend}' backend, and this daemon runs '{backend}'"
  return st

/-! ## Resuming after a restart

A deploy drains the daemon and then kills it, and a task still running at that moment loses its
agent mid-sentence. With a backend that keeps workspaces nothing else is lost: the tree, `$HOME`
and the agent's conversation are on the task's volume, and the session id is on the task record
from the moment the agent announced it. So the new daemon queues the continuation a person would
have queued — same work, same settings, `continuesFrom` the dead run — with a prompt that tells
the agent what happened. -/

/-- The first line of every prompt a restart resume is queued with. It is how a resume is told
    apart from a continuation somebody asked for (`restartResumeRun`), so it is never reworded
    without keeping the old spelling recognised. -/
def restartResumeMarker : String := "[orchestra: resumed after a daemon restart]"

/-- The prompt a restart resume is queued with: the next user message in the resumed
    conversation. It says nothing about the task itself, which the conversation already holds. -/
def restartResumePrompt : String :=
  restartResumeMarker ++ "\n\n" ++
  "The orchestra daemon was restarted while you were working on this task, and your previous \
run was stopped part-way through — possibly in the middle of a command or an edit. This is the \
same conversation, in the same working tree and home directory as before.\n\n\
Before carrying on, check where things actually stand rather than relying on what you last \
remember: look at the working tree (`git status`, `git log`, any half-written files), whether a \
command you started may have been cut off, and whether a pull request or comment you meant to \
create already exists. Then continue where you left off and finish the task."

/-- Whether `prompt` is one a restart resume was queued with. -/
def isRestartResumePrompt (prompt : String) : Bool :=
  prompt.startsWith restartResumeMarker

/-- How many restart resumes in a row a chain may get. A task that is killed by this many
    restarts running is more likely the cause than the victim — one that hangs every drain, or
    whose agent brings the daemon down — and resuming it at every start would keep that going
    forever. Past this it is left `unfinished` for somebody to look at. -/
def maxRestartResumes : Nat := 3

/-- How many restart resumes end a chain whose prompts, newest run first, are `prompts`: the
    unbroken run of them at the head. A continuation somebody queued by hand breaks the run, and
    the count starts again behind it — that person has looked at the task. -/
def restartResumeRun (prompts : List String) : Nat :=
  (prompts.takeWhile isRestartResumePrompt).length

/-- The prompts of the chain ending in task `taskId`, newest first, following `continuesFrom`
    through the task records. Stops after `limit` records (only the head of the chain is ever
    asked about) and at a record that is missing or already seen. -/
def chainPrompts [Monad m] [MonadLogger m] [MonadTaskRead m] (taskId : String)
    (limit : Nat := maxRestartResumes + 1) : m (List String) := do
  let mut out : Array String := #[]
  let mut seen : Array String := #[]
  let mut cur := some taskId
  for _ in [0:limit] do
    let some tid := cur | break
    if seen.contains tid then break
    seen := seen.push tid
    let some r ← TaskStore.loadTask tid | break
    out := out.push r.prompt
    cur := r.continuesFrom
  return out.toList

/-- The session a continuation of task `taskId` resumes: that run's own, or — when it is a restart
    resume that was killed before its agent named a conversation — the one it was itself resuming,
    and so on back along the unbroken run of restart resumes. Such a run added nothing to the
    conversation, so the one before it is still the conversation to pick up; without this, a resume
    killed early would end the chain silently. A run somebody queued by hand that has no session is
    a fresh start and gets none: nothing of it can be resumed. Bounded like `chainPrompts`.

    Answers the task the session belongs to as well as the session: when that is not `taskId`
    itself, the dead resume between may never have reached its workspace either, and the
    workspace is then found under the owner's label (`SessionSpec.workspaceFallback`). -/
def sessionOwner [Monad m] [MonadLogger m] [MonadTaskRead m] (taskId : String)
    (limit : Nat := maxRestartResumes + 1) : m (Option (String × String)) := do
  let mut cur := some taskId
  for _ in [0:limit] do
    let some tid := cur | return none
    let some r ← TaskStore.loadTask tid | return none
    if let some sid := r.sessionId then return some (tid, sid)
    unless isRestartResumePrompt r.prompt do return none
    cur := r.continuesFrom
  return none

/-- The session alone (`sessionOwner`). -/
def sessionFor [Monad m] [MonadLogger m] [MonadTaskRead m] (taskId : String)
    (limit : Nat := maxRestartResumes + 1) : m (Option String) :=
  return (← sessionOwner taskId limit).map (·.2)

/-- Whether some entry already carries the work of task `taskId` on: one that continues it and is
    waiting, running or has landed. A cancelled or failed continuation does not count — it carried
    nothing on, and the task is still the one to pick up. Read by the restart resume, which must
    not queue a second agent onto a conversation a series follow-up or a hand-queued continuation
    already took, and by `orchestra queue retry` (`retryCandidates`). -/
def hasLiveContinuation (all : Array QueueEntry) (taskId : String) : Bool :=
  all.any fun e =>
    e.continuesFrom == some taskId
      && (e.status == .pending || e.status == .running || e.status == .done)

/-- What `orchestra queue retry` re-queues, oldest first: every `unfinished` or `cancelled` entry
    (in `series`, if given), except an `unfinished` one whose run something already carries on —
    the daemon's restart resume, typically, which leaves the interrupted entry `unfinished` beside
    it. Retrying that as well would put two agents on one conversation.

    Wider than `hasLiveContinuation`: an `unfinished` continuation hides its predecessor too, so
    only the newest link of a chain is offered — in E → R (unfinished) → R2 (pending) neither E nor
    R is, and in E → R (unfinished) only R is. Offering E there would continue a conversation R
    already moved on, in a workspace R took. Only a cancelled or failed continuation leaves its
    predecessor to be picked up: it carried nothing on.

    A retry of a restart resume copies its marker prompt, and so is itself recognised as one: it
    counts toward `maxRestartResumes`. That is harmless. -/
def retryCandidates (all : Array QueueEntry) (series : Option String := none) : List QueueEntry :=
  let continued : Std.HashSet String := all.foldl (init := {}) fun s e =>
    match e.continuesFrom with
    | some t =>
      if e.status == .cancelled || e.status == .failed then s else s.insert t
    | none => s
  (all.filter fun e =>
    (e.status == .unfinished || e.status == .cancelled)
      && !(e.status == .unfinished && e.taskId.any continued.contains)
      && (series.isNone || e.series == series)).toList.reverse

/-- How far back a restart resume reaches: a run started longer ago than this is left
    `unfinished`. A daemon that was down for days comes back to a world that has moved on — the
    pull request reviewed, the issue closed — and a person is better placed than a prompt to say
    whether the work is still wanted. -/
def resumeHorizonSeconds : Int := 24 * 3600

/-- Everything about an interrupted entry that decides whether it is resumed, other than the entry
    and its run: gathered by `resumeInterrupted`, decided over by `resumeEntryFor`. -/
structure ResumeFacts where
  /-- A conversation to resume (`sessionFor`). -/
  hasSession : Bool
  /-- Some entry already carries the work on (`hasLiveContinuation`). -/
  continued : Bool := false
  /-- `restartResumeRun` of the chain ending in the run, counting the run itself. -/
  run : Nat := 0
  /-- The run started within `resumeHorizonSeconds`. -/
  recent : Bool := true
  /-- The entry runs under the daemon's own execution configuration. An entry with a
      `configPath` of its own may name another backend, one whose workspaces were neither kept
      nor reclaimed here. -/
  sameExecution : Bool := true

/-- The continuation to queue for `entry`, interrupted by a restart, whose run is `record` — or why
    there is none.

    Resumed only when everything a resume needs is there: the entry is `unfinished` and its run is
    `record` and was left `unfinished` too; there is a conversation to resume; the entry is not a
    concert step, whose fiber died with the daemon and which the startup sweep has already
    cancelled; nothing else carries the task on already; the run is recent and on the daemon's own
    execution backend; and the chain has not been resumed `maxRestartResumes` times in a row.

    The new entry is the same work by the same somebody, as `orchestra queue retry` builds it, and
    a little more of it — the tool settings too, since a resume is not a
    new decision about any of them. `executionImage` is carried with them: the conversation being
    resumed was had with the tools that image holds, and it would go on to call them. So are
    the pod's `resources`, which the dead run needed as much as its image, and its
    `nodeSelector`, which put it on the node it has to run on.
    `authSource` is carried, because it is what whoever queued the work asked for;
    `resolvedAuthSource`, the account the daemon picked for the dead run, is not, so a resume is
    not pinned to an account that may be at its limit now. `spawnPolicy` is carried too: an
    orchestrating agent resumed without `queue_task` could not finish what it was doing.
    Its `max_tasks` is counted per spawning task id, so the resume — a new task id — starts a fresh
    allowance; at most `maxRestartResumes` of them a chain, which is the bound on that.
    Deliberately not carried:

    * `prependPrompt`. It was prepended to the first message of this conversation already;
      sending it again in the middle would read as a new instruction.
    * `spawnedBy`: the resume was queued by the daemon, not by the spawning task, and carrying it
      would spend that task's allowance a second time for the same piece of work.
    * `externalId`: it is unique per client and names the entry the client queued, which keeps
      it. `apiClient` is carried, so the client can still read and cancel the work it asked for.
    * The concert fields, the slot, the task id and the output, which belong to the dead run. -/
def resumeEntryFor (entry : QueueEntry) (record : TaskStore.TaskRecord) (facts : ResumeFacts)
    (id createdAt : String) : Except String QueueEntry := do
  unless entry.status == .unfinished do throw "the entry is no longer unfinished"
  unless entry.taskId == some record.id do throw "the entry points at another run"
  unless record.status == .unfinished do throw "its run is not unfinished"
  unless entry.concertStepKey.isNone do throw "it is a concert step"
  unless facts.hasSession do throw "its agent never started a conversation to resume"
  if facts.continued then throw "another entry already continues it"
  unless facts.recent do
    throw s!"it started more than {resumeHorizonSeconds / 3600} hours ago"
  unless facts.sameExecution do
    throw "its config_path names a different execution backend than the daemon's"
  if facts.run ≥ maxRestartResumes then
    throw s!"it was already resumed after {facts.run} restarts in a row"
  return {
    id, createdAt
    repo          := entry.repo
    mode          := entry.mode
    prompt        := restartResumePrompt
    goal          := entry.goal
    agent         := entry.agent
    systemPrompt  := entry.systemPrompt
    backend       := entry.backend
    model         := entry.model
    continuesFrom := some record.id
    series        := entry.series
    configPath    := entry.configPath
    budget        := entry.budget
    memory        := entry.memory
    identity      := entry.identity
    kleisToken    := entry.kleisToken
    kleisSpec     := entry.kleisSpec
    kleisRoleSpec := entry.kleisRoleSpec
    kleisNarrow   := entry.kleisNarrow
    authSource    := entry.authSource
    authSources   := entry.authSources
    authMode      := entry.authMode
    tools         := entry.tools
    readOnly      := entry.readOnly
    priority      := entry.priority
    inputType     := entry.inputType
    outputType    := entry.outputType
    inputJson     := entry.inputJson
    issueNumber   := entry.issueNumber
    prLabels      := entry.prLabels
    triageAddLabels    := entry.triageAddLabels
    triageRemoveLabels := entry.triageRemoveLabels
    listenerName  := entry.listenerName
    spawnPolicy   := entry.spawnPolicy
    apiClient     := entry.apiClient
    notify        := entry.notify
    executionImage := entry.executionImage
    checkout      := entry.checkout
    resources     := entry.resources
    nodeSelector  := entry.nodeSelector }

/-- The entry `orchestra queue retry` queues for `entry`, continuing from `continuesFrom` — which
    the caller decides, since it takes the task store to know whether the dead run left a
    conversation behind.

    A retry is the same work by the same somebody, under the same access and within the same
    bounds. Without the identity the second half of a run is authored by orchestra and reads a
    different memory than the first half did; without the kleis source it runs under the default;
    without the tools, `read_only` and the budget a read-only review comes back as the default — a
    writable task holding `create_pr`, on the default budget; without `apiClient` an entry a
    client queued comes back as one the client can neither see nor cancel; and without
    `executionImage` a task that needs a CLI only its image carries comes back in the default
    image and fails at the first call to it; without `resources` a build that was
    given the memory it needs comes back with the default's, and runs out of it again; and
    without `nodeSelector` a task pinned to one node comes back on whichever node has room; and
    without `authSource`, `authSources` and `authMode` it comes back on that node, but on the
    backend's default account rather than the node's owner's.

    Not its `notBefore` or `putBacks`: those were the last attempt's, and a person asking for the
    work again asks for it now.

    Narrower than `resumeEntryFor`, deliberately: a retry is a person deciding to run the work
    again, and what a listener decided for it is the listener's to decide
    again, not the retry's. -/
def retryEntryFor (entry : QueueEntry) (continuesFrom : Option String) (id createdAt : String) :
    QueueEntry :=
  { id, createdAt
    repo         := entry.repo
    mode         := entry.mode
    prompt       := entry.prompt
    goal         := entry.goal
    agent        := entry.agent
    systemPrompt := entry.systemPrompt
    backend      := entry.backend
    model        := entry.model
    continuesFrom
    series       := entry.series
    configPath   := entry.configPath
    priority     := entry.priority
    identity     := entry.identity
    kleisToken    := entry.kleisToken
    kleisSpec     := entry.kleisSpec
    kleisRoleSpec := entry.kleisRoleSpec
    kleisNarrow   := entry.kleisNarrow
    tools         := entry.tools
    readOnly      := entry.readOnly
    budget        := entry.budget
    memory        := entry.memory
    issueNumber   := entry.issueNumber
    prLabels      := entry.prLabels
    apiClient     := entry.apiClient
    notify        := entry.notify
    executionImage := entry.executionImage
    checkout      := entry.checkout
    resources     := entry.resources
    nodeSelector  := entry.nodeSelector
    -- The accounts it asked for, with its node: a retry pinned to one owner's node but run on the
    -- default account would spend another owner's subscription on that owner's work. As asked,
    -- not `resolvedAuthSource`: which account a run landed on is not a pin.
    authSource    := entry.authSource
    authSources   := entry.authSources
    authMode      := entry.authMode }

/-- Queue a restart resume (`resumeEntryFor`) for each entry recorded in `interruptedFile`, and
    answer how many were queued. The caller decides whether to call this at all: only with
    `queue.resume_after_restart` on and a backend that keeps workspaces, since anywhere else the
    tree the conversation is about is not guaranteed to be there.

    Decided from the database, not from what the sweep handed back, so that a daemon that died
    after its sweep and before this leaves nothing behind: the next start reads the same list and
    the same records. Running it twice is harmless — a resume already queued is a pending
    continuation, which `hasLiveContinuation` refuses a second of. The list is cleared once every
    id on it has been decided; one whose entry cannot be read is decided by being skipped.

    `execution` is the daemon's own (`ResumeFacts.sameExecution`), `now` the time in epoch
    seconds. Every decision is said with its reason on `say`, the daemon's standard output, and
    an entry whose decision threw is logged.

    `only` decides just those entries instead of the recorded list, and leaves the list alone: for
    a task the daemon tried to pick up after a restart and could not (`Daemon.run`), which is
    resumed on its own the moment that is known, without deciding anybody else's. -/
def resumeInterrupted [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadConfig m]
    [MonadIdGen m] [MonadLogger m] [MonadQueueStore m] [MonadTaskRead m]
    (say : String → m Unit) (execution : ExecutionConfig) (now : Int)
    (only : Option (Array String) := none) : m Nat := do
  let ids ← match only with
    | some ids => pure ids
    | none => loadInterrupted
  if ids.isEmpty then return 0
  let all ← loadAllEntries
  let mut queued := 0
  -- Ids whose decision threw — a database that was briefly locked, a record that could not be
  -- read — are kept for the next start rather than dropped with the rest: a skip is a decision,
  -- an error is not one.
  let mut undecided : Array String := #[]
  for entryId in ids.toList.eraseDups do
    try
      let some entry := all.find? (·.id == entryId) | continue
      let some tid := entry.taskId
        | say s!"  Not resuming entry {entryId}: it never started a run"
      let some record ← TaskStore.loadTask tid
        | say s!"  Not resuming entry {entryId}: its run {tid} has no record"
      let sameExecution ← match entry.configPath with
        | none    => pure true
        | some cp =>
          try
            let c ← loadConfigAt (System.FilePath.mk cp)
            pure (c.execution.backend == execution.backend && c.execution.options == execution.options)
          catch _ : IO.Error => pure false
      let facts : ResumeFacts := {
        hasSession := (← sessionFor tid).isSome
        continued  := hasLiveContinuation all tid
        run        := restartResumeRun (← chainPrompts tid)
        recent     := match Time.parseIso8601 record.createdAt with
          | some t => now - t ≤ resumeHorizonSeconds
          | none   => false
        sameExecution }
      match resumeEntryFor entry record facts (← freshId) (Time.secsToIso8601 (← epochSecs)) with
      | .ok e =>
        saveEntry e { actor := "daemon"
                      reason := some s!"resumes entry {entryId} (task {tid}), which a daemon restart interrupted" }
        queued := queued + 1
        say s!"  Resuming interrupted entry {entryId} (task {tid}) as {e.id}"
      | .error why =>
        say s!"  Not resuming entry {entryId} (task {tid}): {why}"
    catch e : IO.Error =>
      logLine s!"  Could not resume interrupted entry {entryId}, keeping it for the next start: {e}"
      undecided := undecided.push entryId
  if only.isSome then
    unless undecided.isEmpty do
      logLine s!"  Left unfinished, undecided: {String.intercalate ", " undecided.toList}"
  else if undecided.isEmpty then clearInterrupted
  else
    try writeInterruptedEntryIds undecided
    catch e : IO.Error => logLine s!"  Could not rewrite the list of interrupted entries: {e}"
  return queued

/-- Bring task records back in line with the entries that own them, and answer how many needed it.

    An entry that is not `running` is proof that no worker is on that task, which makes a
    `running` record beside it stale. One pass over that rule repairs both the entries this
    startup just swept and every record left behind by a daemon that died before any of this
    existed, which is why there is no separate backfill.

    Records no entry points at are deliberately left alone. Tasks also run outside the daemon —
    `orchestra run` calls `TaskRunner.runTask` directly and never touches the queue — and from
    here a live foreground run is indistinguishable from an abandoned one. Stamping those would
    be this repair inventing exactly the disagreement it exists to remove. -/
def reconcileStaleTaskRecords [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskStore m] :
    m Nat := do
  let entries ← loadAllEntries
  let mut repaired := 0
  for entry in entries do
    if entry.status != .running then
      if let some taskId := entry.taskId then
        if ← markTaskUnfinished taskId then
          repaired := repaired + 1
  return repaired

/-- On daemon startup, cancel any unfinished concert-linked entries.
    Their concert fibers died with the previous daemon and can never be resumed. -/
def cancelStaleConcertEntries [Monad m] [MonadLogger m] [MonadQueueStore m] : m Unit := do
  let all ← loadAllEntries
  for entry in all do
    if entry.status == .unfinished && entry.concertStepKey.isSome then
      saveEntry { entry with status := .cancelled }
        { actor := "daemon", reason := some "its concert run did not survive a daemon restart" }

/-- On daemon startup, fail every entry still waiting to run on a backend orchestra no longer has
    (`removedBackendError?`), with the reason on its history. Such an entry was queued before the
    backend was removed; nothing can queue one now, since every reader of a backend name refuses
    it. Left alone it would run on claude, where an unknown backend name falls. Returns each
    entry failed, with why. -/
def failRemovedBackendEntries [Monad m] [MonadLogger m] [MonadQueueStore m] :
    m (Array (String × String)) := do
  let mut failed := #[]
  for entry in ← loadAllEntries do
    if entry.status == .pending || entry.status == .unfinished then
      if let some e := entry.backend.bind removedBackendError? then
        saveEntry { entry with status := .failed } { actor := "daemon", reason := some e }
        failed := failed.push (entry.id, e)
  return failed

/-- Why `entry` cannot be retried, or `none` when it can: it names a backend orchestra no longer
    has. The startup sweep leaves finished entries alone, so a cancelled one can still carry such a
    name, and a retry copies it (`retryEntryFor`). Refused at the retry, so the operator hears it
    then rather than from a failed entry later. -/
def retryRefusal? (entry : QueueEntry) : Option String :=
  entry.backend.bind removedBackendError? |>.map fun e => s!"cannot retry entry {entry.id}: {e}"

/-- The backend a continuation of `prev` runs on: the one `prev` ran on, refused when orchestra no
    longer has it. Task records are history and are read unchecked, so `orchestra resume`,
    `queue add --resume` and `issue continue`, which copy it, check it here. -/
def continuationBackend (prev : TaskStore.TaskRecord) : Except String (Option String) :=
  match checkBackend? prev.backend with
  | .ok b    => .ok b
  | .error e => .error s!"cannot continue task {prev.id}: {e}"

-- Concert run persistence

def saveConcertRun [MonadQueueStore m] (run : ConcertRun) : m Unit :=
  saveConcertRunRow run.toRow

def loadConcertRun [Monad m] [MonadLogger m] [MonadQueueRead m] (id : String) :
    m (Option ConcertRun) := do
  let rows ← concertRunRowsWithId id
  return (← Store.keepConvertible "concert run" (·.id) ConcertRun.ofRow? rows)[0]?

/-- Load all concert runs, newest first.

    By `started_at` rather than id, for the reason `TaskStore.loadAllTasks` gives. -/
def loadAllConcertRuns [Monad m] [MonadLogger m] [MonadQueueRead m] : m (Array ConcertRun) := do
  let rows ← concertRunRows
  Store.keepConvertible "concert run" (·.id) ConcertRun.ofRow? rows

/-- How many concert runs are running: counted by the database, rather than read whole to be
    counted, which is what the overview did on every render. -/
def runningConcertCount [Monad m] [MonadQueueRead m] : m Nat :=
  concertRunCount (Store.enumColumn ConcertStatus.running)

/-- One page of the concert history, newest first, and how many runs the filter matched.

    As `entriesPage`, over `started_at` — which is the column a concert run is ordered by and the
    one the dashboard's `since` is meant to compare against. -/
def concertRunsPage [Monad m] [MonadLogger m] [MonadQueueRead m] (since? : Option Int)
    (skip take : Nat) : m (Array ConcertRun × Nat) := do
  let (rows, total) ← concertRunPage (Store.sinceBound since?) skip take
  return (← Store.keepConvertible "concert run" (·.id) ConcertRun.ofRow? rows, total)

/-- On daemon startup, mark any running concert runs as cancelled (the fibers died). -/
def cancelStaleRunningConcerts [Monad m] [MonadLogger m] [MonadQueueStore m] : m Unit := do
  let all ← loadAllConcertRuns
  for run in all do
    if run.status == .running then
      saveConcertRun { run with status := .cancelled }

end Orchestra.Queue
