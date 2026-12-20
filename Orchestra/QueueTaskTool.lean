import Lean.Data.Json
import Orchestra.Config
import Orchestra.Spawn
import Orchestra.Utils.Files

open Lean (Json FromJson ToJson)

namespace Orchestra.QueueTaskTool

/-! # The `queue_task` MCP tool

The one tool an agent holds that puts a whole task on orchestra's queue. What it may do is written
down in the task's `SpawnPolicy` and nothing else switches it on; see `Orchestra.Spawn` for the
rules and `docs/queue-task.md` for the operator's side. This module is the tool's definition, the
parser of its arguments and its evaluator, which `Orchestra.Server` plugs into `tools/list` and
`tools/call`. -/

private def strProp (desc : String) : Json :=
  Json.mkObj [("type", "string"), ("description", desc)]

private def strArrayProp (desc : String) : Json :=
  Json.mkObj
    [ ("type", "array")
    , ("description", desc)
    , ("items", Json.mkObj [("type", "string")]) ]

private def obj (props : List (String × Json)) (required : List String) : Json :=
  Json.mkObj
    [ ("type", "object")
    , ("properties", Json.mkObj props)
    , ("required", Json.arr (required.toArray.map Json.str)) ]

/-- Tool definition for `queue_task`, exposed separately because it is gated on the task having
    a `SpawnPolicy` rather than on a permission label — see `Orchestra.Spawn` for why the policy
    is the only switch.

    The schema deliberately says what each field defaults to rather than listing what is allowed:
    the allowed sets are per task, this definition is not, and a description that named them
    would be wrong for every task but the one it was written against. A refusal carries the
    actual list, which is the point at which the agent needs it. -/
def queueTaskToolDef : Json :=
  Json.mkObj
    [ ("name", "queue_task")
    , ("description",
        "Put a task on orchestra's queue for an agent to pick up. Use this to hand off work " ++
        "that is not yours to do — splitting a large job into pieces and queueing one task " ++
        "for each, queueing a second opinion on a change you cannot judge — rather than " ++
        "doing it yourself in this run.\n\n" ++
        "What you may choose is configured per task and is usually narrow. Everything you omit " ++
        "is inherited from this task: same backend, same model, same repository, same tools. " ++
        "Naming something you are not allowed to name is refused with the list you may pick " ++
        "from, so ask for what you want and read the refusal.\n\n" ++
        "The queued task cannot queue tasks of its own.")
    , ("inputSchema", obj
        [ ("prompt", strProp
            ("What the queued agent is to do. It starts with no memory of this run, so write " ++
             "it to stand on its own — the issue you bind is the only other context it gets."))
        , ("backend", strProp "Agent backend to run it on. Default: the same as this task's.")
        , ("model", strProp "Model to run it on. Default: the same as this task's.")
        , ("repo", strProp
            ("Repository to run it against, as owner/name. Default: the one this task is " ++
             "working on."))
        , ("tools", strArrayProp
            ("Tools to grant it, by the names a task's tools use (create_pr, comment, " ++
             "label_issue). Default: the ones this " ++
             "task holds. Pass an empty array for a task that needs none."))
        , ("budget", Json.mkObj
            [ ("type", "number")
            , ("description",
                "Maximum spend in USD. Default: the ceiling this task may queue at, or " ++
                "orchestra's own default when there is none.") ])
        , ("kleis_narrow", strArrayProp
            ("Only under kleis: narrowings of the queued task's access, one per service, in " ++
             "the form \"mail: only read, flag\". It always has at most the access this task " ++
             "has; this takes more away. Default: none beyond this task's own."))
        , ("execution_image", strProp
            ("The container image to run it in, where orchestra runs tasks in images — for " ++
             "work that needs tools only that image has. Default: the same as this task's, " ++
             "or else whatever its repository runs in."))
        , ("checkout", Json.mkObj
            [ ("type", "object")
            , ("description",
                "The commit of the queued task's repository to check its workspace out at, " ++
                "instead of the default branch: {\"commit\": <full sha>, \"fetch_ref\": " ++
                "\"refs/pull/<n>/head\" or \"refs/heads/<branch>\", \"isolate\": true to " ++
                "leave it with no other refs}. The commit must be reachable from fetch_ref, or " ++
                "from one of the repository's branches. Default: the default branch.") ])
        , ("node", strProp
            ("The cluster node to run it on, by name — for work that must run on one " ++
             "particular machine. Default: wherever orchestra's configuration puts it; not " ++
             "this task's node. Required if the spawn policy says so."))
        , ("auth_sources", strArrayProp
            ("The accounts to run it on, by auth source label, chosen between in the " ++
             "backend's default_auth_mode. Default: the backend's default account; not this " ++
             "task's. Required if the spawn policy says so."))
        , ("notify", Json.mkObj
            [ ("type", "boolean")
            , ("description",
                "For a resident: whether you are told, in your inbox, when the queued task " ++
                "ends — its status, pull requests and the end of its answer. Default: true. " ++
                "Pass false for work you will not follow up on.") ]) ]
        ["prompt"]) ]


private def optStrArg (args : Json) (field : String) : Except String (Option String) :=
  match args.getObjVal? field with
  | .error _  => .ok none
  | .ok .null => .ok none
  | .ok _     =>
    match args.getObjValAs? String field with
    | .ok s    => .ok (some s)
    | .error e => .error s!"{field} must be a string: {e}"

/-- Parse the arguments of a `queue_task` call. A call that still passes `issue_id` or `pre_claim`
    is refused with `projectsRemoved`: there are no issues to bind any more, and a call that
    silently dropped the binding would queue a task the agent believed was tied to one. -/
def parseArgs (args : Json) : Except String SpawnRequest := do
  let bound := ["issue_id", "pre_claim"].filter fun k => (args.getObjVal? k).toOption.isSome
  unless bound.isEmpty do
    throw (projectsRemoved s!"{", ".intercalate (bound.map (s!"'{·}'"))} from the queue_task call")
  let prompt ← args.getObjValAs? String "prompt"
  -- Optional, and mistyped is reported rather than read as absent: absent means "inherit
  -- mine", so a `backend: 5` swallowed here would silently queue the task onto this task's
  -- backend while the agent believed it had chosen another.
  let backend ← checkBackend? (← optStrArg args "backend")
  let model   ← optStrArg args "model"
  let repo ← match ← optStrArg args "repo" with
    | none   => pure none
    | some r => (Repository.parse r).map some
  -- `none` (inherit) and `[]` (grant nothing) are different answers, so this cannot go
  -- through a `getD []`.
  let tools ← match args.getObjVal? "tools" with
    | .error _  => pure none
    | .ok .null => pure none
    | .ok j     =>
      let ts ← (FromJson.fromJson? j : Except String (List String))
      checkNoProjectTools "the 'tools' of a queue_task call" ts
      pure (some ts)
  let budget ← match args.getObjVal? "budget" with
    | .error _  => pure none
    | .ok .null => pure none
    | .ok _     => (args.getObjValAs? Float "budget").map some
  -- Strict too: a narrowing dropped here hands the queued task more than the agent meant to.
  let kleisNarrow ← parseKleisNarrow? args
  -- Checked for being an image reference here, and against the policy's `images` later.
  let executionImage ← parseExecutionImage? args
  let checkout ← parseCheckout? args
  -- Strict, like the rest: a pin or an account read as absent runs the task on the default
  -- node and account, which may be exactly the ones it was asked to stay off.
  let node ← optStrArg args "node"
  let authSources ← match args.getObjVal? "auth_sources" with
    | .error _ | .ok .null => pure []
    | .ok j => (FromJson.fromJson? j : Except String (List String))
        |>.mapError fun _ => "'auth_sources' must be a list of auth source labels"
  let notify ← match args.getObjVal? "notify" with
    | .error _ | .ok .null => pure none
    | .ok (.bool b) => pure (some b)
    | .ok _ => .error "'notify' must be true or false"
  return { prompt, backend, model, tools, repo, budget,
                      kleisNarrow, executionImage, checkout, node, authSources, notify }

/-! ## Evaluation -/

/-- What the evaluator needs of the server's state. -/
structure Env where
  /-- What this task may put on the queue itself. `none` — the ordinary case — means the
      `queue_task` tool is neither offered nor answered. -/
  spawnPolicy : Option SpawnPolicy := none
  /-- The spawning task's own shape, which is what every field the agent omits inherits. -/
  spawnContext : SpawnContext := {}
  /-- Hook called to put the approved entry on the queue. Receives the resolved spawn and the id
      of the task queueing it; returns the new entry's id, or the reason it could not be queued.
      Set wherever a task actually runs (`TaskRunner.runIOTask`); `none` in the contexts that
      serve tools without running a queued task. -/
  enqueueTask : Option (ResolvedSpawn → String → IO (Except String (String × String))) := none
  /-- Current task ID, recorded as who queued it. -/
  taskId : Option String := none
  /-- Who queued it, when the caller is not a task (`Server.State.spawnerId`). -/
  spawnerId : Option String := none

private def content (text : String) (isError : Bool := false) : Json :=
  Json.mkObj
    [ ("content", .arr #[Json.mkObj [("type", "text"), ("text", .str text)]])
    , ("isError", isError) ]

/-- Locks serialising `queue_task` calls per spawning task, striped by the task id's hash.

    The ceiling (`SpawnPolicy.maxTasks`) is a count over the queue followed by an insert
    (`TaskRunner.enqueueTaskWith`). Two calls from one task at once — an agent may issue tool calls
    in parallel — would both count before either inserted, and both be let through. Every call of
    one task comes through this process's MCP server, so a lock here makes the count and the insert
    one step for it. Striped rather than one lock, so that tasks do not queue behind each other's
    GitHub lookups. -/
private initialize spawnLocks : Array Std.BaseMutex ←
  (List.range 64).toArray.mapM fun _ => Std.BaseMutex.new

/-- Run `act` holding the lock for `taskId` (`spawnLocks`). -/
def withSpawnLock (taskId : String) (act : IO α) : IO α := do
  let some lock := spawnLocks[(hash taskId).toNat % spawnLocks.size]? | act
  lock.lock
  try act finally lock.unlock

/-- Answer a `queue_task` call that parsed. No permission label: the policy is the switch, and a
    task without one is not offered the tool at all. Reaching here without one means the tool
    was called by name anyway. -/
def eval (env : Env) (request : Except String SpawnRequest) : IO Json := do
  let request ← match request with
    | .ok r => pure r
    | .error e => return content e (isError := true)
  let some policy := env.spawnPolicy
    | return content "this task may not queue tasks: it has no spawn policy" (isError := true)
  let some enqueue := env.enqueueTask
    | return content "queueing tasks is not available in this context" (isError := true)
  let some taskId := env.taskId <|> env.spawnerId
    | return content "no task id in context (a queued task has to record who queued it)"
        (isError := true)
  match policy.resolve env.spawnContext request with
  | .error e =>
    IO.println s!"  [mcp] queue_task: refused — {Utils.escapeForLog e}"
    return content e (isError := true)
  | .ok resolved =>
    IO.println s!"  [mcp] queue_task: backend={Utils.escapeForLog (resolved.backend.getD "(inherited)")} \
      repo={resolved.repo.map (·.toString) |>.getD "(none)"}"
    match ← withSpawnLock taskId (enqueue resolved taskId) with
    | .error e =>
      IO.println s!"  [mcp] queue_task: {Utils.escapeForLog e}"
      return content e (isError := true)
    | .ok (entryId, label) =>
      IO.println s!"  [mcp] queue_task: queued {label} ({entryId})"
      return content (Json.mkObj
        [ ("ok", true)
        , ("queue_entry_id", Json.str entryId)
        , ("queue_entry", Json.str label)
        , ("note", Json.str s!"queued as {label}") ]).compress

end Orchestra.QueueTaskTool
