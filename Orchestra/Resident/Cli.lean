import Orchestra.Utils.Files
import Lean.Data.Json

/-!
# `orchestra resident …`

What the command line asks of a resident, parsed apart from `Main` so it can be tested. Everything
the commands do goes through the API, as `orchestra chat` does: the daemon holds the residents, and
the CLI may be on another machine.
-/

namespace Orchestra.Resident

/-- One `orchestra resident` invocation. -/
inductive Command where
  | list
  | show (name : String)
  | pause (name : String)
  | resume (name : String)
  | reset (name : String)
  | inbox (name : String)
  /-- Say something to it, through its inbox. -/
  | send (name : String) (text : String)
  /-- What it is watching on its feeds. -/
  | watches (name : String)
  /-- Watch a stream, or one topic in it (`watch` in `docs/design/resident-sessions.md` §6). -/
  | watch (name : String) (stream : String) (topic : Option String)
  /-- Stop watching a stream or topic. -/
  | unwatch (name : String) (stream : String) (topic : Option String)
  /-- Its scheduled wake-ups (`docs/design/resident-sessions.md` §16). -/
  | schedules (name : String)
  /-- Schedule a wake-up; when, and the prompt, come from flags (`--at`/`--cron`, `--prompt`). -/
  | schedule (name : String)
  /-- Remove a scheduled wake-up, by id. -/
  | unschedule (name : String) (id : Nat)
  /-- Mark a scheduled wake-up's deliveries trusted or untrusted (the operator's alone). -/
  | scheduleTrust (name : String) (id : Nat) (trusted : Bool)
  /-- Set its daily budget in USD, or with `none` go back to the configured one (the operator's
      alone). -/
  | budget (name : String) (usd : Option Lean.JsonNumber)
  /-- Set how many tasks it may queue a day, or with `none` go back to its spawn policy's
      `max_tasks` (the operator's alone). -/
  | maxTasks (name : String) (limit : Option Nat)
deriving Repr, BEq, DecidableEq

/-- The verbs, in the order the usage line names them. -/
def verbs : List String :=
  ["list", "show", "pause", "resume", "reset", "inbox", "send", "watches", "watch", "unwatch",
   "schedules", "schedule", "unschedule", "schedule-trust", "budget", "max-tasks"]

/-- A stream and, when words follow it, the topic they spell (a topic may have spaces in it). A
    leading `#` on the stream is dropped, as the tool drops it. -/
def watchTarget (stream : String) (topic : List String) : Except String (String × Option String) := do
  let stream := (if stream.startsWith "#" then (stream.drop 1).toString else stream).trimAscii.toString
  if stream.isEmpty then throw "the stream is empty"
  let topic := (" ".intercalate topic).trimAscii.toString
  pure (stream, if topic.isEmpty then none else some topic)

/-- Read `orchestra resident <verb> [<name>] [<text>…]`. -/
def parseCommand (args : List String) : Except String Command := do
  let usage := s!"usage: orchestra resident <{"|".intercalate verbs}> [name]"
  let named (verb : String) (rest : List String) (k : String → Command) : Except String Command :=
    match rest with
    | [name] => do Utils.checkConfigName "resident" name; pure (k name)
    | []     => throw s!"orchestra resident {verb} needs the resident's name"
    | _      => throw s!"orchestra resident {verb} takes one name, not {rest.length}"
  match args with
  | [] => throw usage
  | "list" :: [] => pure .list
  | "list" :: _ => throw "orchestra resident list takes no name"
  | "show" :: rest => named "show" rest .show
  | "pause" :: rest => named "pause" rest .pause
  | "resume" :: rest => named "resume" rest .resume
  | "reset" :: rest => named "reset" rest .reset
  | "inbox" :: rest => named "inbox" rest .inbox
  | "send" :: name :: words@(_ :: _) => do
    Utils.checkConfigName "resident" name
    let text := " ".intercalate words
    if text.trimAscii.isEmpty then throw "the message is empty"
    pure (.send name text)
  | "send" :: _ => throw "usage: orchestra resident send <name> <message…>"
  | "watches" :: rest => named "watches" rest .watches
  | "watch" :: name :: stream :: topic => do
    Utils.checkConfigName "resident" name
    let (stream, topic) ← watchTarget stream topic
    pure (.watch name stream topic)
  | "watch" :: _ => throw "usage: orchestra resident watch <name> <stream> [<topic…>]"
  | "unwatch" :: name :: stream :: topic => do
    Utils.checkConfigName "resident" name
    let (stream, topic) ← watchTarget stream topic
    pure (.unwatch name stream topic)
  | "unwatch" :: _ => throw "usage: orchestra resident unwatch <name> <stream> [<topic…>]"
  | "schedules" :: rest => named "schedules" rest .schedules
  | "schedule" :: rest => named "schedule" rest .schedule
  | "unschedule" :: [name, id] => do
    Utils.checkConfigName "resident" name
    match id.toNat? with
    | some i => pure (.unschedule name i)
    | none => throw s!"'{id}' is not a schedule id (orchestra resident schedules {name} lists them)"
  | "unschedule" :: _ => throw "usage: orchestra resident unschedule <name> <id>"
  | "schedule-trust" :: [name, id, trust] => do
    Utils.checkConfigName "resident" name
    let some i := id.toNat?
      | throw s!"'{id}' is not a schedule id (orchestra resident schedules {name} lists them)"
    match trust with
    | "trusted" => pure (.scheduleTrust name i true)
    | "untrusted" => pure (.scheduleTrust name i false)
    | other => throw s!"'{other}' is neither trusted nor untrusted"
  | "schedule-trust" :: _ =>
    throw "usage: orchestra resident schedule-trust <name> <id> trusted|untrusted"
  | "budget" :: [name, amount] => do
    Utils.checkConfigName "resident" name
    if amount == "configured" then return .budget name none
    -- JSON's own grammar for a number, which is what is sent: the API bounds it.
    match Lean.Json.parse amount >>= (·.getNum?) with
    | .ok usd => pure (.budget name (some usd))
    | .error _ => throw s!"'{amount}' is neither an amount in dollars, like 5 or 12.50, nor \
'configured'"
  | "budget" :: _ => throw "usage: orchestra resident budget <name> <usd>|configured"
  | "max-tasks" :: [name, limit] => do
    Utils.checkConfigName "resident" name
    if limit == "configured" then return .maxTasks name none
    match limit.toNat? with
    | some n => pure (.maxTasks name (some n))
    | none => throw s!"'{limit}' is neither a whole number of tasks nor 'configured'"
  | "max-tasks" :: _ => throw "usage: orchestra resident max-tasks <name> <number>|configured"
  | verb :: _ => throw s!"unknown resident command '{verb}'; {usage}"

/-- The API path a command reads or writes, and whether it is a write. -/
def Command.route : Command → String × Bool
  | .list       => ("/api/v1/residents", false)
  | .show n     => (s!"/api/v1/residents/{n}", false)
  | .inbox n    => (s!"/api/v1/residents/{n}/inbox", false)
  | .pause n    => (s!"/api/v1/residents/{n}/pause", true)
  | .resume n   => (s!"/api/v1/residents/{n}/resume", true)
  | .reset n    => (s!"/api/v1/residents/{n}/reset", true)
  | .send n _   => (s!"/api/v1/residents/{n}/messages", true)
  | .watches n  => (s!"/api/v1/residents/{n}/watches", false)
  | .watch n _ _   => (s!"/api/v1/residents/{n}/watches", true)
  | .unwatch n _ _ => (s!"/api/v1/residents/{n}/unwatch", true)
  | .schedules n   => (s!"/api/v1/residents/{n}/schedules", false)
  | .schedule n    => (s!"/api/v1/residents/{n}/schedules", true)
  | .unschedule n i => (s!"/api/v1/residents/{n}/schedules/{i}", true)
  | .scheduleTrust n i _ => (s!"/api/v1/residents/{n}/schedules/{i}/trust", true)
  | .budget n _    => (s!"/api/v1/residents/{n}/budget", true)
  | .maxTasks n _  => (s!"/api/v1/residents/{n}/max-tasks", true)

/-- The body of `orchestra resident schedule`: the `schedule` tool's arguments, from the flags.
    Exactly one of `at` and `cron`; the prompt from `--prompt`, or read from `--prompt-file` by the
    caller and passed as `prompt`. -/
def scheduleBody (at_ cron tz prompt missed : Option String) : Except String Lean.Json := do
  let (k, v) ← match at_, cron with
    | some a, none => pure ("at", a)
    | none, some c => pure ("cron", c)
    | some _, some _ => throw "give --at (once) or --cron (recurring), not both"
    | none, none => throw "usage: orchestra resident schedule <name> (--at <time> | --cron \"<expr>\") \
[--tz <zone>] (--prompt <text> | --prompt-file <file>) [--missed once|skip]"
  let some p := prompt.filter (!·.trimAscii.isEmpty)
    | throw "give the prompt it delivers: --prompt <text> or --prompt-file <file>"
  let opt (key : String) (v : Option String) : List (String × Lean.Json) :=
    (v.map fun x => [(key, Lean.Json.str x)]).getD []
  return Lean.Json.mkObj ([(k, Lean.Json.str v), ("prompt", Lean.Json.str p)] ++ opt "tz" tz ++
    opt "missed" missed)

end Orchestra.Resident
