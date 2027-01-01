import Lean.Data.Json
import Orchestra.Queue
import Orchestra.Interactive.Store
import Orchestra.RemovedProjects

open Lean (Json FromJson ToJson)

namespace Orchestra.DaemonRequest

/-- All valid messages a client can send to the queue daemon socket. -/
inductive DaemonRequest where
  /-- Persist a pre-built queue entry. `who?` is who queued it, when the sender says
      (`actor`/`reason` beside `entry`); otherwise the entry's own `submitter`. -/
  | addTask    (entry : Queue.QueueEntry) (who? : Option Queue.Transition := none)
  /-- Start a concert from a workflow YAML file. -/
  | addConcert (workflowFile : String)
               (vars         : Option Json   := none)
               (configPath   : Option String := none)
  /-- Cancel a running task by its queue-entry id, or every running task when no id is given.

      One inductive rather than two because the daemon does the same thing in both cases — it
      cancels tokens it holds — and because an absent `id` is what the wire format already meant
      before there was one: `orchestra queue cancel` sends `{"type": "cancel"}` and keeps
      working unchanged. -/
  | cancel     (id : Option String := none) (who? : Option Queue.Transition := none)
  /-- Withdraw a *pending* entry: mark it `cancelled` before any worker claims it.

      The daemon's because the claim is: done under the lock a claim takes, so an entry is either
      withdrawn or claimed, never claimed and then stamped `cancelled` under its running worker.
      `POST /api/v1/queue/{id}/cancel` sends it for an API client's pending entry. -/
  | withdraw   (id : String) (who? : Option Queue.Transition := none)
  /-- Shut down the daemon, optionally cancelling running tasks first (`force`), or handing them
      over to the next daemon rather than waiting for them (`handOff`, what a termination signal
      does; see `Exec.tryHandOff`). Neither: drain, as it always did. -/
  | shutdown   (force : Bool := false) (handOff : Bool := false)
  /-- Start an interactive session and answer with its id.

      Here rather than over HTTP for the same reason `cancel` is: a session is a live process
      with a clone slot and an MCP server behind it, and only the daemon can hold one. The API
      route forwards to this. -/
  | interactiveStart (spec : Interactive.SessionSpec)
  /-- Post a turn to a session. -/
  | interactiveMessage (id : String) (text : String)
  /-- Abandon the turn a session is working on, keeping the session. -/
  | interactiveInterrupt (id : String)
  /-- End a session and release everything it holds. -/
  | interactiveEnd (id : String)
  /-- A person's message to a resident: into its inbox, and handed over at once if it can be. -/
  | residentMessage (name : String) (text : String)
  /-- `pause`, `resume` or `reset` a resident. -/
  | residentControl (name : String) (action : String)
  /-- A resident's daily budget was changed in the store: lift the pause for a spent budget if
      there is something left of the new one. `PUT` and `DELETE /api/v1/residents/{name}/budget`
      send it. -/
  | residentBudgetChanged (name : String)
  /-- `watch` or `unwatch` for a resident, with the arguments its tool of that name takes. The
      daemon's because a watch is checked against the bot's live feed connection, which only the
      daemon holds. `POST /api/v1/residents/{name}/watches` and `…/unwatch` forward to it. -/
  | residentWatch (name : String) (action : String) (args : Json)
  /-- The fork a writable task for `upstream` pushes to (`GitHub.resolveFork`): the upstream itself
      when the GitHub App can push to it, a fork in the default organisation otherwise. The
      daemon's because it holds the App's key; the dashboard, which queues for API clients, does
      not, and should not. Answered as the fork's `owner/name`. -/
  | resolveFork (upstream : Repository)
  /-- What GitHub calls `upstream` now, a rename or a transfer followed
      (`GitHub.canonicalRepository`, with the PAT configured for it), answered as `owner/name`:
      what the dashboard checks an API client's `queue_policy.repos` against once more. The
      daemon's because it holds the PATs. -/
  | canonicalRepo (upstream : Repository)

/-- Who a request acts as, from its optional `actor` and `reason` fields: `none` without an
    `actor`. Whatever sends these is already trusted with the socket, which is the operator's. -/
def transitionOf (j : Json) : Option Queue.Transition :=
  (j.getObjValAs? String "actor").toOption.map fun actor =>
    { actor, reason := (j.getObjValAs? String "reason").toOption }

instance : FromJson DaemonRequest where
  fromJson? j := do
    let ty ← j.getObjValAs? String "type"
    match ty with
    | "add_task" =>
      let entryJson ← j.getObjVal? "entry"
      let entry ← (FromJson.fromJson? entryJson : Except String Queue.QueueEntry)
      -- A queue entry is read unchecked (it is also how stored entries are read back), so a new
      -- one is checked here, before it is queued.
      let _ ← checkBackend? entry.backend
      -- And for the removed projects subsystem: the entry reader skips those fields so that
      -- stored entries still load, which is exactly why a request must not slip them through.
      checkNoProjectFields "the queue entry" entryJson
      if let some ts := entry.tools then checkNoProjectTools "the entry's 'tools'" ts
      return .addTask entry (transitionOf j)
    | "add_concert" =>
      let wf    ← j.getObjValAs? String "workflow_file"
      let vars    := j.getObjVal?   "vars"        |>.toOption
      let cfgPath := j.getObjValAs? String "config_path" |>.toOption
      return .addConcert wf vars cfgPath
    | "cancel"   =>
      let id := j.getObjValAs? String "id" |>.toOption
      return .cancel id (transitionOf j)
    | "withdraw" =>
      return .withdraw (← j.getObjValAs? String "id") (transitionOf j)
    | "shutdown" =>
      let force := j.getObjValAs? Bool "force" |>.toOption |>.getD false
      let handOff := j.getObjValAs? Bool "hand_off" |>.toOption |>.getD false
      return .shutdown force handOff
    | "interactive_start" =>
      let specJson ← j.getObjVal? "spec"
      -- Both or neither: a session without a repository is one with no upstream and no fork.
      -- Present and unreadable is refused rather than read as absent, which would start a
      -- repository-less session somebody meant to have a repository.
      let repo (k : String) : Except String (Option Repository) :=
        match specJson.getObjVal? k with
        | .error _ | .ok Json.null => pure none
        | .ok v => some <$> FromJson.fromJson? v
      let upstream ← repo "upstream"
      let fork     ← repo "fork"
      let backend ← checkBackend? (specJson.getObjValAs? String "backend" |>.toOption)
      if let some ts := specJson.getObjValAs? (List String) "tools" |>.toOption then
        checkNoProjectTools "the session's 'tools'" ts
      return .interactiveStart {
        upstream, fork
        backend
        model        := specJson.getObjValAs? String "model"         |>.toOption
        budget       := specJson.getObjValAs? Float  "budget"        |>.toOption
        tools        := (specJson.getObjValAs? (List String) "tools" |>.toOption)
        systemPrompt := specJson.getObjValAs? String "systemPrompt"  |>.toOption
        resumeFrom   := specJson.getObjValAs? String "resumeFrom"    |>.toOption
        identity     := specJson.getObjValAs? String "identity"      |>.toOption
      }
    | "interactive_message" =>
      let id   ← j.getObjValAs? String "id"
      let text ← j.getObjValAs? String "text"
      return .interactiveMessage id text
    | "interactive_interrupt" =>
      return .interactiveInterrupt (← j.getObjValAs? String "id")
    | "interactive_end" =>
      return .interactiveEnd (← j.getObjValAs? String "id")
    | "resident_message" =>
      return .residentMessage (← j.getObjValAs? String "name") (← j.getObjValAs? String "text")
    | "resident_control" =>
      let action ← j.getObjValAs? String "action"
      unless ["pause", "resume", "reset"].contains action do
        throw s!"unknown resident action '{action}' (pause, resume or reset)"
      return .residentControl (← j.getObjValAs? String "name") action
    | "resident_budget_changed" =>
      return .residentBudgetChanged (← j.getObjValAs? String "name")
    | "resident_watch" =>
      let action ← j.getObjValAs? String "action"
      unless ["watch", "unwatch"].contains action do
        throw s!"unknown watch action '{action}' (watch or unwatch)"
      let args := (j.getObjVal? "args").toOption.getD (Json.mkObj [])
      return .residentWatch (← j.getObjValAs? String "name") action args
    | "resolve_fork" =>
      let s ← j.getObjValAs? String "upstream"
      let r ← Repository.parse s |>.mapError (fun _ => s!"invalid upstream '{s}', expected 'owner/repo'")
      return .resolveFork r
    | "canonical_repo" =>
      let s ← j.getObjValAs? String "upstream"
      let r ← Repository.parse s |>.mapError (fun _ => s!"invalid upstream '{s}', expected 'owner/repo'")
      return .canonicalRepo r
    | "claim_issue" => throw (projectsRemoved "the 'claim_issue' request")
    | t => throw s!"unknown request type: {t}"

/-- All valid responses the daemon can send back over the socket. -/
inductive DaemonResponse where
  /-- Successful operation with no notable return value. -/
  | ok
  /-- Successful operation that produced an ID. -/
  | withId  (id      : String)
  /-- The request failed. -/
  | error   (message : String)
  /-- A message went into a resident's inbox as `item` and could not be handed over yet, and why. -/
  | queued  (item : Nat) (why : String)
  /-- GitHub answered `status` (a `404` or a `403`) when asked what a repository is called: the
      PAT cannot see it (`CanonicalName.notVisible`). -/
  | notVisible (status : Nat)

instance : ToJson DaemonResponse where
  toJson
    | .ok         => Json.mkObj [("ok",    Json.bool true)]
    | .withId id  => Json.mkObj [("id",    Json.str  id)]
    | .error msg  => Json.mkObj [("error", Json.str  msg)]
    | .queued i w => Json.mkObj [("queued", Lean.toJson i), ("why", Json.str w)]
    | .notVisible s => Json.mkObj [("notVisible", Lean.toJson s)]

end Orchestra.DaemonRequest
