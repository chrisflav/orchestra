import Orchestra.Utils.Files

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
deriving Repr, BEq, DecidableEq

/-- The verbs, in the order the usage line names them. -/
def verbs : List String :=
  ["list", "show", "pause", "resume", "reset", "inbox", "send", "watches", "watch", "unwatch"]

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

end Orchestra.Resident
