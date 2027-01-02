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
private def pollux : Bot := { id := 22, fullName := "Pollux" }

/-- 30 and the residents Castor (21) and Pollux (22) are bots, 8 and 9 are people, and of anyone
    else nothing is known. -/
private def kindOf (resident : String) (user : Nat) : Zulip.UserKind :=
  if user == (if resident == "pollux" then pollux.id else castor.id) then .self
  else if [21, 22, 30].contains user then .bot
  else if [8, 9].contains user then .person else .unknown

private def theText : String := AutoReply.replyText "2030-01-31" "Europe/Berlin"

/-- A direct message to the bot `to`. -/
private def dm (id sender : Nat) (others : List Nat := []) (content : String := "secret plans")
    (to : Nat := 21) : ZulipMessage :=
  { id, type := "private", sender := { id := sender, email := s!"u{sender}@z", name := "@**all**" }
    content, timestamp := 1791672496
    recipients := (sender :: to :: others).map fun u => (u, s!"u{u}@z", "x") }

private def post (id sender : Nat) (content : String) (flags : List String := [])
    (topic : String := "deploys") : ZulipMessage :=
  { id, type := "stream", sender := { id := sender, email := s!"u{sender}@z", name := "x" }
    content, stream := some "ops", streamId := some 5, topic, flags }

/-- A world in which the setting is `on`, the resident is in the pause `pause` for day `paused`, and each
    send comes to `outcome`. What is opened, sent and closed is in the log. -/
private def ops (on : Bool := true) (paused : Option String := some "2030-01-31")
    (outcome : AutoReply.Outcome := .sent) (pause : String := "p1") : AutoReply.Ops Fake.M where
  enabled _ := pure on
  pausedFor _ := pure (paused.map ({ day := ·, id := pause }))
  timezone := "Europe/Berlin"
  userKind r _ user :=
    if user == 10 then throw (.userError "users timed out") else pure (kindOf r user)
  openSender r f := do
    modify fun w => { w with log := w.log.push s!"open {r} {f}" }
    return { send := fun place _ => do
               modify fun w => { w with log := w.log.push s!"send {repr place}" }
               return outcome
             close := modify fun w => { w with log := w.log.push "close" } }
  say _ := pure ()

/-- A message from the feed: into the inbox, and then what the daemon does with a new item. -/
private def arrive (o : AutoReply.Ops Fake.M) (m : ZulipMessage) (f : ZulipFeed := feed)
    (to : String := "castor") : Fake.M Unit := do
  let _ ← Zulip.deliverWith (fun _ => pure ()) "l" to f (if to == "pollux" then pollux else castor)
    [{ stream := "ops", topic := some "deploys" }] {} m
    (fun item => AutoReply.replyWith o to (some [item]))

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
def autoReply_aBotGetsOnePerConversationAndPause : Test := do
  let (r, w) ← runFake do
    arrive ops (dm 1 30)
    arrive ops (dm 2 30)
    arrive ops (dm 3 30 [8])
    arrive ops (post 4 30 "@**Castor** look")
    arrive ops (post 5 30 "@**Castor** look again")
    arrive ops (post 6 30 "@**Castor** look" (topic := "Deploys"))
    arrive ops (post 7 30 "@**Castor** look" (topic := "other"))
    -- Another bot has a count of its own.
    arrive ops (dm 8 22) { feed with allowSenders := ["*"] }
    let first := (← get).log
    -- Paused again on the same day. What was held back before is not taken up now.
    let later := ops (pause := "p2")
    AutoReply.replyWith later "castor"
    arrive later (dm 9 30)
    arrive later (dm 10 30)
    return (first, (← ready "castor").size)
  let before := [AutoReply.Place.direct [30], .direct [30, 8], .stream "5" "deploys",
    .stream "5" "other", .direct [22]]
  TestM.assertEqual (r.map fun (l, _) => l.toList.filter (·.startsWith "send "))
    (some (toPlaces before))
  TestM.assertEqual (sends w) (toPlaces (before ++ [.direct [30]])) (msg := "one again")
  TestM.assertEqual (r.map (·.2)) (some 10) (msg := "all of it is still to be read")

@[test]
def autoReply_whoeverIsNotKnownIsLimitedAsABot : Test := do
  let open_ := { feed with allowSenders := ["*"] }
  let (_, w) ← runFake do
    for (id, sender) in [(1, 77), (2, 77), (3, 10), (4, 10)] do
      arrive ops (dm id sender) open_
    arrive ops (dm 5 78 (content := theText)) open_
  TestM.assertEqual (sends w) (toPlaces [.direct [77], .direct [10]])
    (msg := "one each, also where the lookup fails; none to an automatic reply")

@[test]
def autoReply_theResidentItselfGetsNone : Test := do
  let (r, w) ← runFake do
    arrive ops (dm 1 21) { feed with allowSenders := ["*"] }
    -- Nor if one of its own were in the inbox.
    for m in [dm 2 21 [8], post 3 21 "@**Castor** note to myself"] do
      let _ ← insert "castor" (zulipSource feed.site "zulip") (toString m.id) true
        (payloadOf feed.site castor .mention m)
    AutoReply.replyWith ops "castor"
    return (← ready "castor").size
  TestM.assertEqual (r, sends w) (some 2, [])

@[test]
def autoReply_onlyABotsAutomaticReplyIsNotAnswered : Test := do
  let quoted := s!"{AutoReply.firstLine}\n\nwhat does this mean?"
  let (_, w) ← runFake do
    arrive ops (dm 1 30 (content := theText))
    arrive ops (post 2 30 s!"{theText} @**Castor**")
    arrive ops (dm 3 8 (content := theText))
    arrive ops (dm 4 8 (content := quoted))
    -- Further down it is a quotation, from a bot too.
    arrive ops (dm 5 30 (content := s!"```quote\n{theText}\n```\nwhat is this?"))
  TestM.assertEqual (sends w) (toPlaces [.direct [8], .direct [8], .direct [30]])
  TestM.assert (AutoReply.isAutoReply theText)
  TestM.assert (AutoReply.isAutoReply (theText.replace "\n" "\r\n")) (msg := "other line ends")
  TestM.assert (!AutoReply.isAutoReply "" && !AutoReply.isAutoReply s!"> {theText}")

/-- Castor wrote to Pollux, and both are paused: what either sends is handed to the other, for as
    long as there is anything. -/
@[test]
def autoReply_twoPausedResidentsExchangeOne : Test := do
  let open_ := { feed with allowSenders := ["*"] }
  let (r, w) ← runFake do
    let mut rounds := 0
    let mut mail := some ("pollux", dm 1 21 (to := 22))
    while mail.isSome && rounds < 10 do
      rounds := rounds + 1
      let some (to, m) := mail | break
      let before := (sends (← get)).length
      arrive ops m open_ to
      mail := if (sends (← get)).length == before then none
        else if to == "pollux" then
          some ("castor", dm (rounds + 1) 22 (to := 21) (content := theText))
        else some ("pollux", dm (rounds + 1) 21 (to := 22) (content := theText))
    return rounds
  TestM.assertEqual r (some 2) (msg := "the message, and the reply to it")
  TestM.assertEqual (sends w) (toPlaces [.direct [21]])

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
  let t := theText
  TestM.assert (t.startsWith s!"{AutoReply.firstLine}\n") (msg := t)
  TestM.assert (mentions AutoReply.firstLine "no answer to this message is needed")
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
    let claim (i : Nat) (e : String) := claimAutoReplyRow "castor" i "zulip:z#" e none
    pure ([← claim a "1", ← claim a "1", ← claim b "1", ← claim c "2"],
      (← ready "castor").map (·.autoReplied))
  TestM.assertEqual got.1 [true, false, false, false]
  TestM.assertEqual got.2.toList [true, false]

/-- Two connections at once, and the row is one's alone. -/
@[test]
def autoReply_db_ofABotsMessagesAtOnceOneIsAnswered : Test := do
  let limit (sender : Int) (conversation pause : String) : Store.ResidentAutoReplyRow :=
    { resident := "castor", site := "z", sender, conversation, pause }
  let (won, again, others, left) ← withTempData "auto-reply-limit" do
    let add (e : String) : IO Nat := do
      let some i ← insert "castor" "zulip:z#a" e true (payloadOf "z" castor .dm (dm 1 30))
        | throw (.userError "not inserted")
      return i
    let claim (e : String) (l : Store.ResidentAutoReplyRow) : IO Bool := do
      claimAutoReplyRow "castor" (← add e) "zulip:z#" e (some l)
    let ids ← (List.range 6).mapM fun e => return (← add s!"{e}", s!"{e}")
    let tasks ← ids.mapM fun (i, e) => IO.asTask (prio := .dedicated) <|
      claimAutoReplyRow "castor" i "zulip:z#" e (some (limit 30 "c" "p1"))
    let won ← tasks.mapM fun t => IO.ofExcept t.get
    let again ← claim "10" (limit 30 "c" "p1")
    let others := [← claim "11" (limit 30 "d" "p1"), ← claim "12" (limit 31 "c" "p1"),
      ← claim "13" (limit 30 "c" "p2"), ← claim "14" (limit 30 "c" "p2")]
    pure (won, again, others, (← ready "castor").filter (!·.autoReplied) |>.size)
  TestM.assertEqual (won.filter id).length 1 (msg := s!"{won}")
  TestM.assertEqual again false
  TestM.assertEqual others [true, true, true, false] (msg := "conversation, bot and pause count")
  TestM.assertEqual left 0 (msg := "one held back is not taken up by a later pause")

/-- What the feed knows decides what a user is, without asking the server. -/
@[test]
def autoReply_whatAUserIsToAResident : Test := do
  let handle (listener resident : String) (self : Option Bot) : IO Zulip.Handle := do
    return { listener, resident, feed, conn := ← IO.mkRef none, minted := ← IO.mkRef none
             queue := ← IO.mkRef none, status := ← IO.mkRef "connected", lastPoll := ← IO.mkRef 0
             self := ← IO.mkRef self
             kinds := ← IO.mkRef (.ofList [(8, false), (30, true), (22, false)]) }
  let before ← Zulip.registry.get
  Zulip.registry.set (.ofList [("a", ← handle "a" "castor" (some castor)),
    ("b", ← handle "b" "pollux" (some pollux))])
  let look : IO (List Zulip.UserKind) := do
    return (← [21, 22, 8, 30, 77].mapM (Zulip.userKind "castor" feed.name)) ++
      [← Zulip.userKind "nobody" feed.name 8]
  let kinds ← try look finally Zulip.registry.set before
  TestM.assertEqual kinds
    ([.self, .bot, .person, .bot, .unknown, .unknown] : List Zulip.UserKind)

@[test]
def autoReply_db_theMessageWhoseDeliveryFindsTheBudgetSpentIsAnswered : Test := do
  let mgr ← Interactive.Manager.new {} (fun _ => pure (some 0)) (fun _ _ => pure ())
  let s := { ({} : Identity.ResidentSpec).settings {} with budgetPerDay := 1.0 }
  let sent ← IO.mkRef (#[] : Array AutoReply.Place)
  let real := AutoReply.ioOps (fun _ => pure true) "UTC"
  let o : AutoReply.Ops IO := { real with
    userKind := fun r _ u => pure (kindOf r u)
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

/-- The limit is in the database, so a daemon that starts during the pause keeps it, and a pause is
    known by itself and not by its day. -/
@[test]
def autoReply_db_aBotsLimitOutlivesARestartAndEndsWithThePause : Test := do
  let s := { ({} : Identity.ResidentSpec).settings {} with budgetPerDay := 1.0 }
  let sent ← IO.mkRef 0
  let o : AutoReply.Ops IO := { AutoReply.ioOps (fun _ => pure true) "UTC" with
    userKind := fun r _ u => pure (kindOf r u)
    openSender := fun _ _ => pure
      { send := fun _ _ => do sent.modify (· + 1); return .sent, close := pure () } }
  let app : AppConfig := { appId := 0, privateKeyPath := "" }
  let counts ← withTempData "auto-reply-restart" do
    let start : IO Interactive.Manager := do
      let mgr ← Interactive.Manager.new {} (fun _ => pure (some 0)) (fun _ _ => pure ())
      let _ ← Interactive.ensureResidentSession "castor" s
      mgr.setConfigured #[("castor", s)]
      return mgr
    let arrive (id sender : Nat) : IO Nat := do
      let _ ← Zulip.deliverWith (fun _ => pure ()) "l" "castor" feed castor [] {} (dm id sender)
        (fun item => AutoReply.replyWith o "castor" (some [item]))
      sent.get
    let mgr ← start
    addSpend "castor" (← today "UTC") 1.0
    let awake ← arrive 1 30
    let _ ← mgr.deliver app "castor" (urgent := true)
    AutoReply.replyWith o "castor"
    let first ← sent.get
    let second ← arrive 2 30
    Interactive.reconcile
    let mgr ← start
    let restarted ← arrive 3 30
    let person ← arrive 4 8
    -- The operator raises the budget, and takes it back: another pause, on the same day.
    setDailyBudget "castor" 5.0
    let _ ← mgr.residentBudgetChanged "castor"
    let lifted ← arrive 5 30
    setDailyBudget "castor" 1.0
    let _ ← mgr.deliver app "castor" (urgent := true)
    AutoReply.replyWith o "castor"
    pure [awake, first, second, restarted, person, lifted, ← sent.get, ← arrive 6 30]
  TestM.assertEqual counts [0, 1, 1, 1, 2, 2, 3, 3]

end OrchestraTest.AutoReply
