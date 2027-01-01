import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Lean (Json)
open Orchestra
open Orchestra.Resident

/-!
# The automatic reply of a resident paused for its spent budget

`Resident.AutoReply` with a fake sender and no network: in `Fake.M`, messages go through the feed's
own `deliverWith`, and what is sent is what the fake world's log holds. The last two tests run the
marker and a delivery that finds the budget spent against PostgreSQL.
-/

namespace OrchestraTest.AutoReply

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def feed : ZulipFeed :=
  { site := "zulip.example.org", allowSenders := ["id:8", "id:9"], notifySenders := ["id:30"] }

private def castor : Bot := { id := 21, fullName := "Castor" }

/-- User 30 is a bot, 8, 9 and 10 are people, and of anyone else nothing is known. -/
private def kindOf (user : Nat) : Option Bool :=
  if user == 30 then some true else if [8, 9, 10].contains user then some false else none

private def dm (id sender : Nat) (others : List Nat := []) : ZulipMessage :=
  { id, type := "private", sender := { id := sender, email := s!"u{sender}@z", name := "@**all**" }
    content := "secret plans", timestamp := 1791672496
    recipients := (sender :: 21 :: others).map fun u => (u, s!"u{u}@z", "x") }

private def post (id sender : Nat) (content : String) (flags : List String := []) : ZulipMessage :=
  { id, type := "stream", sender := { id := sender, email := s!"u{sender}@z", name := "x" }
    content, stream := some "ops", streamId := some 5, topic := "deploys", flags }

/-- A world in which the setting is `on`, the resident is paused for `paused`, and each send comes
    to `outcome`. What is opened, sent and closed is in the log. -/
private def ops (on : Bool := true) (paused : Option String := some "2030-01-31")
    (outcome : AutoReply.Outcome := .sent) : AutoReply.Ops Fake.M where
  enabled _ := pure on
  pausedFor _ := pure paused
  timezone := "Europe/Berlin"
  isBot _ _ user := if user == 10 then throw (.userError "users timed out") else pure (kindOf user)
  openSender r f := do
    modify fun w => { w with log := w.log.push s!"open {r} {f}" }
    return { send := fun place _ => do
               modify fun w => { w with log := w.log.push s!"send {repr place}" }
               return outcome
             close := modify fun w => { w with log := w.log.push "close" } }
  say _ := pure ()

/-- A message from the feed: into the inbox, and then what the daemon does with a new item. -/
private def arrive (o : AutoReply.Ops Fake.M) (m : ZulipMessage) (f : ZulipFeed := feed) :
    Fake.M Unit := do
  let _ ← Zulip.deliverWith (fun _ => pure ()) "l" "castor" f castor
    [{ stream := "ops", topic := some "deploys" }] {} m
    (fun item => AutoReply.replyWith o "castor" (some [item]))

private def sends (w : Fake.World) : List String :=
  w.log.toList.filter (·.startsWith "send ")

private def toPlaces (ps : List AutoReply.Place) : List String := ps.map fun p => s!"send {repr p}"

private def runFake (x : Fake.M α) : TestM (Option α × Fake.World) := do
  match Fake.run x { epoch := 1900000000 } with
  | (.ok a, w) => return (some a, w)
  | (.error e, w) => TestM.fail s!"the fake run threw: {e}"; return (none, w)

@[test]
def autoReply_eachContactIsAnsweredWhereItWrote : Test := do
  let (_, w) ← runFake do
    arrive ops (dm 1 8)
    arrive ops (dm 2 9 [8])
    arrive ops (post 3 8 "@**Castor** hello?")
    arrive ops (dm 4 8)
  TestM.assertEqual (sends w) (toPlaces
    [.direct [8], .direct [9, 8], .stream "5" "deploys", .direct [8]])
    (msg := "one each, and again for a second message of the same person")
  TestM.assertEqual (w.log.toList.filter (· == "close")).length 4 (msg := "every sender is closed")

@[test]
def autoReply_aReplayGetsNone : Test := do
  let (_, w) ← runFake do
    arrive ops (dm 1 8)
    arrive ops (dm 1 8)
    -- Another feed of the resident on the same site hands it the same message.
    arrive ops (dm 1 8) { feed with name := "second" }
    -- And the resident is paused again with the message still waiting.
    AutoReply.replyWith ops "castor"
  TestM.assertEqual (sends w).length 1

@[test]
def autoReply_noBotAndNobodyUnknownIsAnswered : Test := do
  let open_ := { feed with allowSenders := ["*"] }
  let (r, w) ← runFake do
    arrive ops (dm 1 30)
    arrive ops (post 2 30 "@**Castor** automatic reply")
    arrive ops (dm 3 77) open_
    -- The lookup fails.
    arrive ops (dm 4 10) open_
    -- The resident's own.
    arrive ops (dm 5 21) open_
    return (← ready "castor").size
  TestM.assertEqual (sends w) []
  TestM.assertEqual r (some 4) (msg := "what the feed admits is in the inbox all the same")

@[test]
def autoReply_aWatchedTopicIsAnsweredOnlyWhereItMentions : Test := do
  let (r, w) ← runFake do
    arrive ops (post 1 8 "deploying now")
    arrive ops (post 2 8 "@**all** deploying now" ["wildcard_mentioned"])
    let _ ← insert "castor" "human" "h" true (Json.mkObj [("text", "hi"), ("reason", "dm")])
    AutoReply.replyWith ops "castor"
    let before ← ready "castor"
    -- Let in by the watch alone — 9 may not wake the resident on this feed — but a mention.
    arrive ops (post 3 9 "@**Castor** look") { feed with allowSenders := ["id:8"] }
    return before.size
  TestM.assertEqual r (some 3)
  TestM.assertEqual (sends w) (toPlaces [.stream "5" "deploys"])

@[test]
def autoReply_nothingWithoutThePauseOrTheSetting : Test := do
  let (_, w) ← runFake do
    arrive (ops (paused := none)) (dm 1 8)
    arrive (ops (on := false)) (dm 2 8)
  TestM.assertEqual w.log.toList.length 0 (msg := "no token is asked for either")

@[test]
def autoReply_whatWaitsAtThePauseIsAnsweredOnce : Test := do
  let (_, w) ← runFake do
    let awake := ops (paused := none)
    arrive awake (dm 1 8)
    -- Answered by a turn.
    markSent [1] 1 3
    let _ ← confirm "castor" 1
    arrive awake (dm 2 9)
    arrive awake (post 3 8 "@**Castor** hm")
    -- The pause begins, and the feed's own request for item 3 comes late.
    AutoReply.replyWith ops "castor"
    AutoReply.replyWith ops "castor" (some [3])
  TestM.assertEqual (sends w) (toPlaces [.direct [9], .stream "5" "deploys"])
  TestM.assertEqual (w.log.toList.filter (·.startsWith "open ")) ["open castor zulip"]
    (msg := "one token for the batch")

@[test]
def autoReply_aFailingSendLeavesTheInboxIntact : Test := do
  for (outcome, tried) in [(AutoReply.Outcome.failed "timeout", 2), (.refused "403", 1)] do
    let (r, w) ← runFake do
      arrive (ops (paused := none)) (dm 1 8)
      arrive (ops (paused := none)) (dm 2 9)
      AutoReply.replyWith (ops (outcome := outcome)) "castor"
      -- No token to be had.
      let broken := { ops with openSender := fun _ _ => throw (.userError "no") }
      arrive broken (dm 3 8)
      return (← ready "castor").map (·.eventId)
    TestM.assertEqual (r.map (·.toList)) (some ["1", "2", "3"]) (msg := "all still to be read")
    TestM.assertEqual (sends w).length tried (msg := "a key that may not send is not tried again")
    TestM.assertEqual (w.log.back?) (some "close")

@[test]
def autoReply_theTextSaysWhenAndNothingOfTheMessage : Test := do
  let t := AutoReply.replyText "2030-01-31" "Europe/Berlin"
  TestM.assert (mentions t "2030-02-01 at 00:00 (Europe/Berlin)") (msg := t)
  TestM.assert (!mentions t "$" && !mentions t "@") (msg := t)
  TestM.assert (mentions (AutoReply.replyText "2030-12-31" "") "2031-01-01 at 00:00 (UTC)")
  TestM.assertEqual (AutoReply.sendParams (.direct [9, 8]) "t")
    [("type", "private"), ("to", "[9,8]"), ("content", "t")]
  TestM.assertEqual (AutoReply.sendParams (.stream "5" "a b") "t")
    [("type", "stream"), ("to", "5"), ("topic", "a b"), ("content", "t")]
  TestM.assertEqual AutoReply.sendNarrowings ["zulip: only send", "services: zulip"]

@[test]
def autoReply_whoIsABotIsReadOnlyWhereTheServerSaysSo : Test := do
  let j := Json.parse "{\"result\": \"success\", \"members\": [{\"user_id\": 8, \"is_bot\": false}, \
{\"user_id\": 30, \"is_bot\": true}, {\"user_id\": 31}]}"
  let kinds := Zulip.parseBotKinds (j.toOption.getD .null)
  TestM.assertEqual ([8, 30, 31, 32].map (kinds.get? ·)) [some false, some true, none, none]

@[test]
def autoReply_theSettingIsOffUnlessWrittenAndAResidentOverridesIt : Test := do
  let spec (s : String) := Json.parse s >>= Identity.parseResidentSpec "castor"
  let on : ResidentsConfig := { budgetAutoReply := true }
  for (block, cfg, expected) in [("{}", ({} : ResidentsConfig), false), ("{}", on, true),
      ("{\"budget_auto_reply\": true}", {}, true), ("{\"budget_auto_reply\": false}", on, false)] do
    match spec block with
    | .ok s => TestM.assertEqual (s.settings cfg).budgetAutoReply expected (msg := block)
    | .error e => TestM.fail e
  TestM.assert (spec "{\"budget_auto_reply\": \"yes\"}" matches .error _)

/-! ## Against PostgreSQL -/

@[test]
def autoReply_db_aReplyIsTakenOnce : Test := do
  let got ← withTempData "auto-reply-claim" do
    let p := payloadOf "z" castor .dm (dm 1 8)
    let some a ← insert "castor" "zulip:z#a" "1" true p | throw (.userError "not inserted")
    let some b ← insert "castor" "zulip:z#b" "1" true p | throw (.userError "not inserted")
    let some c ← insert "castor" "zulip:z#a" "2" true p | throw (.userError "not inserted")
    markSent [c] 1 1
    let _ ← confirm "castor" 1
    let claim (i : Nat) (e : String) := claimAutoReplyRow "castor" i "zulip:z#" e
    pure ([← claim a "1", ← claim a "1", ← claim b "1", ← claim c "2"],
      (← ready "castor").map (·.autoReplied))
  TestM.assertEqual got.1 [true, false, false, false]
  TestM.assertEqual got.2.toList [true, false]

@[test]
def autoReply_db_theMessageWhoseDeliveryFindsTheBudgetSpentIsAnswered : Test := do
  let mgr ← Interactive.Manager.new {} (fun _ => pure (some 0)) (fun _ _ => pure ())
  let s := { ({} : Identity.ResidentSpec).settings {} with budgetPerDay := 1.0 }
  let sent ← IO.mkRef (#[] : Array AutoReply.Place)
  let real := AutoReply.ioOps (fun _ => pure true) "UTC"
  let o : AutoReply.Ops IO := { real with
    isBot := fun _ _ u => pure (kindOf u)
    openSender := fun _ _ => pure
      { send := fun p _ => do sent.modify (·.push p); return .sent, close := pure () } }
  let settle : IO Unit := do
    for _ in [0:100] do
      if (← AutoReply.workers.get).isEmpty then return
      IO.sleep 50
  let (first, second) ← withTempData "auto-reply-deliver" do
    let _ ← Interactive.ensureResidentSession "castor" s
    mgr.setConfigured #[("castor", s)]
    mgr.setOnBudgetPause fun name => AutoReply.request o name none
    addSpend "castor" (← today "UTC") 1.0
    let arrive (m : ZulipMessage) := Zulip.deliverWith (fun _ => pure ()) "l" "castor" feed castor
      [] {} m (fun item => AutoReply.request o "castor" (some item))
    let _ ← arrive (dm 1 8)
    settle
    let before ← sent.get
    let _ ← mgr.deliver { appId := 0, privateKeyPath := "" } "castor" (urgent := true)
    settle
    let first := (before, ← sent.get)
    let _ ← arrive (dm 2 9)
    let _ ← arrive (dm 2 9)
    settle
    pure (first, ← sent.get)
  TestM.assertEqual first (#[], #[.direct [8]]) (msg := "not while awake; once at the pause")
  TestM.assertEqual second #[.direct [8], .direct [9]] (msg := "and a new one during it")

end OrchestraTest.AutoReply
