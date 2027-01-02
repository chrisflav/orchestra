import Orchestra.Interactive.Store
import Orchestra.Resident.Inbox
import Orchestra.Resident.Zulip

open Lean (Json ToJson FromJson)

/-!
# The automatic reply of a resident whose daily budget is spent

A resident paused for `budget:<day>` cannot answer. With `residents.budget_auto_reply` on, orchestra
answers for it, with a fixed text and no model: one reply to each Zulip direct message to it and
each mention of it, in the same conversation. Two things ask for replies (`request`): a feed, for
each new inbox item, and the session manager when it pauses a resident, for everything that is
waiting then. Whichever comes first has the reply: it is taken in the database before the send
(`claimAutoReplyRow`), so a message gets at most one, across replays, restarts and pauses. A send
that fails is logged and not tried again.

Nothing here runs on the thread that asks: each resident has at most one worker, which ends when
there is nothing left, and every request it makes has a time limit.

**No loops.** A person gets a reply to every message. A bot might answer one, so it gets at most
one in each conversation (`Place.key`) and pause (`Pause.id`), kept in `resident_auto_reply`, and
none to a message that is itself an automatic reply (`isAutoReply`, by the text's first line): two
paused residents exchange one and no more. A person who quotes that line is answered all the same.
A sender is a person only if the server's user list says it is not a bot (`Zulip.userKind`); one of
whom nothing is known is treated as a bot. The resident itself gets none.

The reply is sent by the resident's own bot, on a token derived from the resident's own key for the
batch, narrowed to sending and revoked after it. The feed's token stays read-only.

`replyWith` is the decision, over an `Ops`; `ioOps` is the real one.
-/

namespace Orchestra.Resident.AutoReply

/-- Where a reply goes. -/
inductive Place where
  /-- The direct conversation with these users, besides the bot. -/
  | direct (users : List Nat)
  /-- A stream — as Zulip's `to` takes it: its id, or its name as a JSON string — and a topic. -/
  | stream (to topic : String)
deriving Repr, DecidableEq, Inhabited

/-- What names the conversation: the same for a direct conversation whoever of it wrote, and for a
    topic however its name is capitalised, which is how Zulip tells topics apart. -/
def Place.key : Place → String
  | .direct users => s!"direct:{(users.mergeSort).map toString |> ",".intercalate}"
  | .stream to topic => s!"stream:{to}:{topic.toLower}"

/-- A pause for a spent budget. -/
structure Pause where
  /-- The budget day it is for. -/
  day : String
  /-- What tells it from another, on the same day too. -/
  id : String
deriving Repr, DecidableEq, Inhabited

/-- What became of a send. -/
inductive Outcome where
  | sent
  /-- This one failed. -/
  | failed (why : String)
  /-- kleis refused it: the key may not send, and the next would fare no better. -/
  | refused (why : String)
deriving Repr, Inhabited

/-- Something to send replies with, until it is closed. -/
structure Sender (n : Type → Type) where
  send : Place → String → n Outcome
  close : n Unit

/-- What replying needs of the world besides the inbox. -/
structure Ops (n : Type → Type) where
  /-- Whether the setting is on for a resident. -/
  enabled : String → n Bool
  /-- The pause a resident is in, if it is paused for its spent budget now. -/
  pausedFor : String → n (Option Pause)
  /-- The time zone of the budget day. -/
  timezone : String
  /-- What a user of the server `resident`'s feed `feed` reads is to it. -/
  userKind : (resident feed : String) → Nat → n Zulip.UserKind
  /-- A sender for `resident`'s feed `feed`. -/
  openSender : (resident feed : String) → n (Sender n)
  say : String → n Unit

/-- The day after `day` (`YYYY-MM-DD`). -/
def nextDay (day : String) : Option String := do
  let t ← Usage.parseIso8601 s!"{day}T00:00:00Z"
  return dayAt (t + 86400)

/-- The first line of every automatic reply, by which another orchestra knows it. Changing it makes
    residents of an older orchestra take the new text for an ordinary message. -/
def firstLine : String := "Automatic reply: no answer to this message is needed."

/-- Whether a message reads as an automatic reply. Anyone can write the line, so this counts only
    for a sender that may be a bot. The line elsewhere than at the start is a quotation. -/
def isAutoReply (content : String) : Bool :=
  content.trimAscii.toString.splitOn "\n" |>.head?.any (·.trimAscii.toString == firstLine)

/-- The reply, for a pause for budget day `day` in `timezone`. -/
def replyText (day timezone : String) : String :=
  let zone := if timezone.isEmpty then "UTC" else timezone
  let when_ := match nextDay day with
    | some d => s!"on {d} at 00:00 ({zone})"
    | none => s!"for the next midnight ({zone})"
  s!"{firstLine}\n\nThis agent has reached its daily limit and cannot answer right now. It will \
read your message when it continues, planned {when_}."

/-- Who sent an item, and where a reply to it goes: for a Zulip direct message to the resident, or
    a mention of it, and `none` for everything else. -/
def target (i : InboxItem) : Option (Nat × Place) := do
  guard i.isZulip
  let sender ← (i.payload.getObjVal? "sender" >>= (·.getObjValAs? Nat "id")).toOption
  guard (sender != 0)
  if (i.payload.getObjValAs? String "reason").toOption == some "dm" then
    let people ← (i.payload.getObjValAs? (Array Json) "participants").toOption
    let ids := people.toList.map fun p => (p.getObjValAs? Nat "id").toOption.getD 0
    -- All of them or nobody: a reply to some would open another conversation.
    guard (!ids.isEmpty && !ids.contains 0)
    return (sender, .direct ids)
  else
    guard ((i.payload.getObjValAs? Bool "mentioned").toOption == some true)
    let topic ← (i.payload.getObjValAs? String "topic").toOption
    let to ← match (i.payload.getObjValAs? Nat "stream_id").toOption with
      | some id => some (toString id)
      | none => (i.payload.getObjValAs? String "stream").toOption.map (Json.str · |>.compress)
    return (sender, .stream to topic)

/-- The feed an item came by: what follows `#` in its source (`zulipSource`). -/
def feedOf (i : InboxItem) : String := ((i.source.splitOn "#").getLast?).getD ""

/-- Reply to those of `resident`'s waiting items that are to be replied to: all of them, or the
    `only` named. Nothing when the setting is off or the resident is not paused for its budget,
    which is asked again before every send. Throws nothing a send, a lookup or a derive threw.
    Who gets one, and how often, is in the module comment. -/
def replyWith [Monad n] [MonadExceptOf IO.Error n] [MonadFinally n] [MonadResidentStore n] (ops : Ops n)
    (resident : String) (only : Option (List Nat) := none) : n Unit := do
  unless ← ops.enabled resident do return
  if (← ops.pausedFor resident).isNone then return
  let items := (← ready resident).filter fun i =>
    !i.autoReplied && (only.map (·.contains i.id)).getD true
  let mut todo : Array (InboxItem × Place × Option Nat) := #[]
  let mut known : List ((String × Nat) × Zulip.UserKind) := []
  for i in items do
    let some (sender, place) := target i | continue
    let kind ← match known.lookup (feedOf i, sender) with
      | some k => pure k
      | none =>
        try ops.userKind resident (feedOf i) sender
        catch e : IO.Error => do
          ops.say s!"  Resident {resident}: could not look up who sent item {i.id}: {e}"
          pure .unknown
    known := ((feedOf i, sender), kind) :: known
    match kind with
    | .self => pure ()
    | .person => todo := todo.push (i, place, none)
    | .bot | .unknown =>
      unless isAutoReply ((i.payload.getObjValAs? String "content").toOption.getD "") do
        todo := todo.push (i, place, some sender)
  for feed in (todo.map (feedOf ·.1)).toList.eraseDups do
    try
      let sender ← ops.openSender resident feed
      try
        for (i, place, limited) in todo.filter (feedOf ·.1 == feed) do
          let some pause ← ops.pausedFor resident | break
          let limit := limited.map fun bot => ({
            resident, site := i.site, sender := Int.ofNat bot, conversation := place.key
            pause := pause.id } : Store.ResidentAutoReplyRow)
          unless ← claimAutoReplyRow resident i.id s!"zulip:{i.site}#" i.eventId limit do continue
          match ← sender.send place (replyText pause.day ops.timezone) with
          | .sent => ops.say s!"  Resident {resident}: automatic reply to item {i.id} sent"
          | .failed why =>
            ops.say s!"  Resident {resident}: automatic reply to item {i.id} failed: {why}"
          | .refused why =>
            ops.say s!"  Resident {resident}: its key cannot send automatic replies: {why}"
            break
      finally sender.close
    catch e : IO.Error => ops.say s!"  Resident {resident}: no automatic reply: {e}"

/-! ## Asking for replies -/

/-- What is asked of a resident's worker: everything waiting, or these items. -/
structure Wanted where
  all : Bool := false
  ids : List Nat := []

/-- The residents with a worker, and what it has yet to look at. -/
initialize workers : IO.Ref (Std.HashMap String Wanted) ← IO.mkRef {}

private partial def work (ops : Ops IO) (resident : String) : IO Unit := do
  -- Nothing left to do and no longer a worker: one step, so nothing asked meanwhile is lost.
  let next ← workers.modifyGet fun m => match m.get? resident with
    | some w => if w.all || !w.ids.isEmpty then (some w, m.insert resident {})
                else (none, m.erase resident)
    | none => (none, m)
  let some w := next | return
  try replyWith ops resident (if w.all then none else some w.ids)
  catch e => try ops.say s!"  Resident {resident}: no automatic reply: {e}" catch _ => pure ()
  work ops resident

/-- Have `resident`'s waiting items replied to, or just `item`, on a thread of its own: answers at
    once. -/
def request (ops : Ops IO) (resident : String) (item : Option Nat) : IO Unit := do
  unless ← ops.enabled resident do return
  let start ← workers.modifyGet fun m =>
    let w := (m.get? resident).getD {}
    let w := match item with
      | some i => { w with ids := i :: w.ids }
      | none => { w with all := true }
    (!m.contains resident, m.insert resident w)
  if start then
    let _ ← IO.asTask (prio := .dedicated) (work ops resident)

/-! ## The real thing -/

/-- The narrowings of the token replies are sent with, and how long it lives. -/
def sendNarrowings : List String := ["zulip: only send", "services: zulip"]
def sendTokenTtl : String := "10m"

/-- The seconds one send may take. -/
def sendSeconds : Nat := 20

def sendTaskId (resident feed : String) : String := s!"resident:{resident}/auto-reply:{feed}"

/-- The form of a `POST /messages` for `text` at `place`. -/
def sendParams (place : Place) (text : String) : List (String × String) :=
  match place with
  | .direct users => [("type", "private"), ("to", (ToJson.toJson users).compress), ("content", text)]
  | .stream to topic => [("type", "stream"), ("to", to), ("topic", topic), ("content", text)]

/-- Send one reply on `c`. What went wrong is answered without the token, whoever wrote it. -/
def sendOn (c : Zulip.Conn) (place : Place) (text : String) : IO Outcome := do
  let clean (s : String) := oneLine (s.replace c.token "[token]")
  try
    let (_, j) ← Zulip.request c "POST" "messages" (sendParams place text) (maxTime := sendSeconds)
    match Zulip.errorCode j with
    | some code => return .failed (clean s!"{code}: {Zulip.errorMsg j}")
    | none => return .sent
  catch e =>
    let why := clean (toString e)
    -- `Zulip.request` throws for an answer that is not Zulip's own.
    let refused := ["answered 401", "answered 403", "answered 407"].any fun s =>
      (why.splitOn s).length > 1
    return if refused then .refused why else .failed why

/-- A sender on a token of its own, derived from the resident's own key and revoked at the end. Its
    revocation id is on the feed's state row meanwhile, for the next daemon should this one die. -/
def openSenderIO (identities : Identity.Dir) (resident feed : String) : IO (Sender IO) := do
  let some h ← Zulip.handleOf resident feed
    | throw (.userError s!"feed '{feed}' is not running")
  let some c ← h.conn.get | throw (.userError s!"feed '{feed}' is not connected")
  let minted ← withKleis c.kleis <| withIdentityDir identities <|
    Zulip.deriveNarrowedWith h.listener resident (sendTaskId resident feed) sendNarrowings
      sendTokenTtl (readOnly := false)
  return { send := sendOn { c with token := minted.token }
           close := Zulip.revokeToken c.kleis h.listener minted }

/-- The pause a resident whose session is `r` is in for budget day `today`: yesterday's is about to
    be lifted, and the resident to read what it holds. One that began before pauses had ids goes by
    its day. -/
def budgetPause (r : Interactive.SessionRecord) (today : String) : Option Pause :=
  if r.status == .paused && r.pausedReason == some s!"budget:{today}" then
    some { day := today, id := r.pauseId.getD today }
  else none

def ioOps (enabled : String → IO Bool) (timezone : String) (identities : Identity.Dir := {}) :
    Ops IO where
  enabled := enabled
  pausedFor name := do
    let some r ← Interactive.loadResidentSession name | return none
    return budgetPause r (← today timezone)
  timezone := timezone
  userKind := Zulip.userKind
  openSender := openSenderIO identities
  say line := IO.eprintln line

end Orchestra.Resident.AutoReply
