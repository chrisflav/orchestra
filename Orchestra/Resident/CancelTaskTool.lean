import Lean.Data.Json
import Orchestra.Effects.DaemonClient
import Orchestra.Queue
import Orchestra.Resident.Feed

open Lean (Json)

/-!
# The `cancel_task` MCP tool

For a resident with `cancel_any_task`: withdraws a pending entry and stops a running one, whoever
queued it, through the daemon's control socket as the dashboard does. The entry's history records
it as `resident:<name>`, with its reason on one line, labelled `cancelled by resident <name>: …` or
`withdrawn by resident <name>: …`: it reaches whoever queued the task in the notice of its end.
-/

namespace Orchestra.Resident.CancelTaskTool

/-- The longest `reason` a cancel may carry, as over the API (`Dashboard.maxCancelReason`). -/
def maxReason : Nat := 500

/-- Tool definition for `cancel_task`. -/
def toolDef : Json := Json.mkObj [
    ("name", "cancel_task"),
    ("description", "Withdraw a pending task or stop a running one, whoever queued it. A stopped \
task loses what it has not pushed. Your name and the reason are recorded on the task."),
    ("inputSchema", Json.mkObj [("type", "object"), ("properties", Json.mkObj [
      ("id", Json.mkObj [("type", "string"),
        ("description", "The queue entry: orchestra#1234.")]),
      ("reason", Json.mkObj [("type", "string"),
        ("description", "Why, for whoever queued it. At most 500 characters.")])]),
      ("required", .arr #["id", "reason"])])]

private def status (e : Queue.QueueEntry) : String := Store.enumColumn e.status

/-- A string argument, on one line: absent and `null` are `none`, and a blank one is too. -/
private def strArg (args : Json) (key : String) : Except String (Option String) :=
  match args.getObjVal? key with
  | .error _ | .ok .null => .ok none
  | .ok (.str s) => let s := (oneLine s).trimAscii.toString; .ok (if s.isEmpty then none else some s)
  | .ok _ => .error s!"'{key}' must be a string"

private def ended (e : Queue.QueueEntry) : String :=
  s!"{e.label} has already ended ({status e}), so there is nothing to cancel"

variable {m : Type → Type} [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m]
  [MonadDaemonClient m]

/-- Send the daemon one request about `e`, and read its answer. -/
private def ask (kind : String) (e : Queue.QueueEntry) (who : Queue.Transition) :
    m (Except String Unit) := do
  let request := Json.mkObj ([("type", .str kind), ("id", .str e.id), ("actor", .str who.actor)] ++
    (who.reason.map fun r => ("reason", Json.str r)).toList)
  match ← daemonRoundTrip request with
  | .error why => return .error s!"could not reach the queue daemon: {why}"
  | .ok line => match Json.parse line with
    | .error _ => return .error "the queue daemon answered with something that is not JSON"
    | .ok j => match j.getObjValAs? String "error" with
      | .ok msg => return .error msg
      | .error _ => return .ok ()

/-- Stop a running entry or withdraw a pending one. A pending entry is withdrawn by the daemon under
    the lock its claims take; one claimed in the meantime is stopped as a running one, and one that
    has ended in the meantime is reported as that. -/
def eval (resident : String) (args : Json) : m (Except String String) := do
  let parsed : Except String _ := do
    let some id ← strArg args "id" | .error "'id' names the queue entry, as in orchestra#1234"
    let some reason ← strArg args "reason"
      | .error "'reason' says why, for whoever queued the task"
    if reason.length > maxReason then .error s!"'reason' must be at most {maxReason} characters"
    return (id, reason)
  match parsed with
  | .error e => return .error e
  | .ok (id, reason) =>
    let some e ← Queue.findEntry id | return .error s!"no such entry on the queue: '{id}'"
    let who (did : String) : Queue.Transition :=
      { actor := s!"resident:{resident}", reason := some s!"{did} by resident {resident}: {reason}" }
    let stop : m (Except String String) := do
      return (← ask "cancel" e (who "cancelled")).map fun _ => s!"{e.label} was running and is being stopped."
    match e.status with
    | .running => stop
    | .pending =>
      match ← ask "withdraw" e (who "withdrawn") with
      | .ok () => return .ok s!"{e.label} was pending and has been withdrawn."
      | .error why =>
        unless (why.splitOn "is no longer pending").length > 1 do return .error why
        let now := (← Queue.findEntry e.id).getD e
        if now.status matches .pending | .running then stop else return .error (ended now)
    | _ => return .error (ended e)

end Orchestra.Resident.CancelTaskTool
