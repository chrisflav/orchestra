import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson)
open Orchestra
open Orchestra.Interactive

/-!
# An idle resident's conversation is closed, and the next turn starts a new one

`residents.conversation_idle_seconds`: when it is due, what the resident is asked before its
conversation goes, and that the conversation goes only when the notes were written and nothing came
in between. The sequence runs on the real reaper and the real event pump, with a shell script for an
agent.
-/

namespace OrchestraTest.ResidentConversation

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def parseApp (extra : String) : Except String AppConfig :=
  Json.parse s!"\{\"github_app\": \{\"app_id\": 1, \"private_key_path\": \"/k\"}{extra}}" >>=
    FromJson.fromJson?

/-! ## The settings -/

@[test]
def anIdleConversationIsKeptUnlessConfigured : Test := do
  match parseApp "" with
  | .error e => TestM.fail e
  | .ok cfg =>
    TestM.assertEqual cfg.residents.conversationIdleSeconds 0 (msg := "never, by default")
    TestM.assertEqual cfg.residents.conversationMinTokens 50000
  match parseApp ", \"residents\": {\"conversation_idle_seconds\": \"50m\", \"conversation_min_tokens\": 10}" with
  | .error e => TestM.fail e
  | .ok cfg =>
    TestM.assertEqual cfg.residents.conversationIdleSeconds 3000
    TestM.assertEqual cfg.residents.conversationMinTokens 10
  match parseApp ", \"residents\": {\"conversation_idle_seconds\": \"soon\"}" with
  | .ok _ => TestM.fail "what is not a span must not read as never"
  | .error e => TestM.assert (mentions e "conversation_idle_seconds") (msg := s!"names it: {e}")

@[test]
def theProcessIsKeptUntilTheConversationIsDue : Test := do
  let block := Json.parse "{\"conversation_idle_seconds\": 3000, \"process_idle_seconds\": 60}"
  match block >>= Identity.parseResidentSpec "identity 'pm'" with
  | .error e => TestM.fail e
  | .ok spec =>
    let s := spec.settings { podIdleSeconds := 30 }
    TestM.assertEqual s.conversationIdleSeconds 3000
    TestM.assertEqual s.processIdleSeconds 3000 (msg := "the notes need the process")
    TestM.assertEqual s.podIdleSeconds 3000 (msg := "and the process needs the pod")
  match Json.parse "{\"conversation_idle_seconds\": 0}" >>= Identity.parseResidentSpec "i" with
  | .error e => TestM.fail e
  | .ok spec =>
    let s := spec.settings { conversationIdleSeconds := 3000 }
    TestM.assertEqual s.conversationIdleSeconds 0 (msg := "a resident may opt out")
    TestM.assertEqual s.processIdleSeconds 1800

/-! ## When -/

@[test]
def onlyAnIdleAndLargeConversationIsClosed : Test := do
  TestM.assert (Resident.wrapUpDue 3000 3000 60000 50000 false) "idle long enough, and large"
  TestM.assert (!Resident.wrapUpDue 2999 3000 60000 50000 false) "not idle long enough"
  TestM.assert (!Resident.wrapUpDue 3000 3000 49999 50000 false) "too small to be worth it"
  TestM.assert (!Resident.wrapUpDue 99999 0 60000 50000 false) "0 is never"
  TestM.assert (!Resident.wrapUpDue 3000 3000 60000 50000 true) "asked once, not on every pass"

@[test]
def theSizeOfAConversationIsReadFromItsOwnMessages : Test := do
  let usage := "\"usage\":{\"input_tokens\":5,\"cache_read_input_tokens\":1000,\"cache_creation_input_tokens\":200,\"output_tokens\":30}"
  let line (extra : String) :=
    s!"\{\"type\":\"assistant\"{extra},\"message\":\{\"content\":[],{usage}}}"
  TestM.assertEqual (StreamFormat.contextTokens (line "")) (some 1235)
  TestM.assertEqual (StreamFormat.contextTokens (line ",\"parent_tool_use_id\":null")) (some 1235)
  TestM.assertEqual (StreamFormat.contextTokens (line ",\"parent_tool_use_id\":\"toolu_1\"")) none
    (msg := "a subagent's conversation is its own")
  TestM.assertEqual (StreamFormat.contextTokens "{\"type\":\"result\"}") none
  TestM.assertEqual (StreamFormat.contextTokens "not json") none
  TestM.assert (Wire.isNoise (.contextSize 5)) "and it is not part of the transcript"

private def entry (id : String) (status : Queue.QueueStatus) (spawnedBy : String)
    (notify : Option Bool := none) : Queue.QueueEntry :=
  { id, createdAt := "2027-01-01T10:00:00Z", status, repo := none, prompt := "p"
    spawnedBy := some spawnedBy, notify }

@[test]
def aResidentAwaitsOnlyItsOwnUnfinishedTasks : Test := do
  let noClient := fun (_ : String) => (pure none : IO (Option ApiClient.ApiClient))
  let (none_, pending, other) ← Orchestra.withTempData "conv-awaits" do
    Queue.saveEntry (entry "a" .done "resident-pm@2027-01-01")
    Queue.saveEntry (entry "b" .running "resident-pm@2027-01-01" (notify := some false))
    Queue.saveEntry (entry "c" .running "resident-ops@2027-01-01")
    let none_ ← QueueNotify.awaits noClient "pm"
    Queue.saveEntry (entry "d" .pending "resident-pm@2027-01-01")
    pure (none_, ← QueueNotify.awaits noClient "pm", ← QueueNotify.awaits noClient "gh")
  TestM.assert (!none_) "one that is over, one it is not told of, and another resident's"
  TestM.assert pending "one still to run"
  TestM.assert (!other) "which is nobody else's"

/-! ## The sequence -/

/-- An agent that answers every turn: its context is 60000 tokens large, and the turn ends as
    `$1` says. -/
private def agentScript : String :=
  "while read -r line; do\n" ++
  "echo '{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"noted\"}],\"usage\":{\"input_tokens\":1,\"cache_read_input_tokens\":59999}}}'\n" ++
  "echo \"{\\\"type\\\":\\\"result\\\",\\\"subtype\\\":\\\"$1\\\",\\\"is_error\\\":false,\\\"result\\\":\\\"noted\\\",\\\"total_cost_usd\\\":0.01}\"\n" ++
  "done\n"

private def agent (ending : String) : AgentDef := { AgentDef.claude with
  command := "bash"
  setupMcp := fun _ _ _ _ => pure ("", #[], #[])
  cleanup := fun _ => pure ()
  buildStreamArgs := fun _ => some #["-c", agentScript, "agent", ending] }

private def settings : Identity.ResidentSettings :=
  ({} : Identity.ResidentSpec).settings { conversationIdleSeconds := 3000 }

/-- Give `s` an agent process, one that ends its turns as `ending`. -/
private def startAgent (mgr : Manager) (s : LiveSession) (dir : System.FilePath)
    (ending : String) : IO Unit := do
  let some stream ← Sandbox.launchStreaming (agent ending) dir 4000 "" { mcpContext := "" }
      (onAgentEvent mgr s) (session := s.exec)
    | throw (.userError "the agent has no streaming mode")
  s.stream.set (some stream)

/-- A live, idle resident `pm` in its third turn, whose agent ends its turns as `ending`. -/
private def resident (mgr : Manager) (dir : System.FilePath) (ending : String := "success") :
    IO LiveSession := do
  let _ ← ensureResidentSession "pm" settings
  mgr.setConfigured #[("pm", settings)]
  let some r ← loadResidentSession "pm" | throw (.userError "no session")
  let exec ← Exec.Local.newSession
  let s : LiveSession := {
    id := r.id, fork := none, slot := 0
    record := ← IO.mkRef { r with status := .idle, turnCount := 3, agentStarted := true }
    lock := ← Std.BaseMutex.new, stream := ← IO.mkRef none, exec
    processCost := ← IO.mkRef (.start 0.0), shutdownMcp := pure (), authLabel := ← IO.mkRef none
    backend := "claude", launch := fun _ _ => pure (.error "not in this test")
    resident := some ("pm", settings)
    budgetDay := ← IO.mkRef (← Resident.today "UTC"), dailyBudget := ← IO.mkRef settings.budgetPerDay
    notes := ← IO.mkRef [], creds := ← IO.mkRef {}
    torn := ← IO.mkRef false, turnStartedAt := ← IO.mkRef 0, abandoned := ← IO.mkRef false
    turnTrusted := ← IO.mkRef true
    contextTokens := ← IO.mkRef 60000, wrapUp := ← IO.mkRef .none
    memorySyncedAt := ← IO.mkRef (← Usage.nowEpoch), memorySyncFailures := ← IO.mkRef 0
    memorySyncTriedAt := ← IO.mkRef 0 }
  startAgent mgr s dir ending
  return s

/-- One pass of the reaper, at which the resident has been idle for `idleFor` seconds. -/
private def reap (mgr : Manager) (s : LiveSession) (idleFor : Nat) : IO Unit :=
  mgr.reapResident s "pm" settings fun _ => pure idleFor

/-- Wait, ten seconds at most, for the turn in flight to end. -/
private def turnEnds (s : LiveSession) : IO Unit := do
  for _ in [0:200] do
    if (← s.record.get).status != .running then return
    IO.sleep 50
  throw (.userError "the turn did not end")

private def withResident (label : String) (ending : String)
    (act : Manager → LiveSession → IO α) : IO α :=
  Orchestra.withTempData label do
    let mgr ← Manager.new {} (fun _ => pure (some 0)) (fun _ _ => pure ())
    let dir := System.FilePath.mk "/tmp" / s!"orchestra-{label}-{← IO.monoNanosNow}"
    IO.FS.createDirAll dir
    try
      let s ← resident mgr dir ending
      try act mgr s
      finally if let some st ← s.stream.get then st.shutdown
    finally try Utils.removeTree dir catch _ => pure ()

private def message (id text : String) : IO Unit := do
  let _ ← Resident.insert "pm" "human" id true (Json.mkObj [("text", .str text)])

/-- Hand the resident its inbox, as the delivery loop does once it is due, and wait for the turn. -/
private def handOver (mgr : Manager) (s : LiveSession) : IO Unit := do
  match ← mgr.handTurn "pm" s (← Resident.ready "pm") with
  | .sent .. => turnEnds s
  | _ => throw (.userError "the turn was not handed over")

/-- The text of the transcript's events of `kind`. -/
private def said (s : LiveSession) (kind : String) : IO (List String) := do
  let (events, _) ← readEvents s.id
  return events.toList.filterMap fun e =>
    if (e.getObjValAs? String "kind").toOption == some kind then some e.compress else none

@[test]
def anIdleResidentWritesItsNotesAndStartsOver : Test := do
  let (early, asked, before, after, notes, wrapUp, live, text) ←
      withResident "conv-over" "success" fun mgr s => do
    let before ← s.record.get
    reap mgr s 2999
    let early := (← s.record.get).turnCount
    reap mgr s 3000
    let asked := (← s.record.get).turnCount
    turnEnds s
    -- The answer makes it active again, which must not put the rest off by another 3000 s.
    reap mgr s 0
    let (events, _) ← readEvents s.id
    let text := events.toList.filter fun e => (e.getObjValAs? String "kind").toOption == some "user"
    pure (early, asked, before, ← s.record.get, ← s.notes.get, ← s.wrapUp.get,
      (← s.stream.get).isSome, text)
  TestM.assertEqual early 3 (msg := "not before its time")
  TestM.assertEqual asked 4 (msg := "then one turn of its own")
  TestM.assertEqual text.length 1
  TestM.assert (text.all fun t => mentions t.compress "memory directory") (msg := "asking for its notes")
  TestM.assert (after.agentSessionId != before.agentSessionId) "a new conversation"
  TestM.assert (!after.agentStarted) "which nothing is to be resumed from"
  TestM.assert (after.status == .warm) "asleep, with its environment"
  TestM.assert (!live) "and no process"
  TestM.assertEqual notes [Resident.newConversationNote] (msg := "and the next turn says so")
  TestM.assert (wrapUp == .none) "ready for the next time"

@[test]
def aConversationWhoseNotesFailedIsKept : Test := do
  let (before, after, failures, notices) ←
      withResident "conv-failed" "error_during_execution" fun mgr s => do
    let before ← s.record.get
    reap mgr s 3000
    turnEnds s
    reap mgr s 10
    let kept ← s.record.get
    -- Not asked again at the next pass, and put to sleep as any idle resident is.
    reap mgr s 3000
    pure (before, (kept, ← s.record.get), (← Resident.loadRuntime "pm").failures,
      ← said s "notice")
  TestM.assertEqual failures 0 (msg := "no failure to back off from: it carried nothing")
  TestM.assert (notices.any (mentions · "this conversation is kept")) "and it says what follows"
  TestM.assert (!notices.any (mentions · "stay in the inbox")) "not that items were left"
  TestM.assertEqual after.1.agentSessionId before.agentSessionId (msg := "nothing was lost")
  TestM.assertEqual after.2.agentSessionId before.agentSessionId
  TestM.assertEqual after.2.turnCount 4 (msg := "asked once")
  TestM.assert (after.2.status == .warm) "and asleep, to be resumed"

@[test]
def aTurnHandedOverAfterTheNotesKeepsTheConversation : Test := do
  let (before, after, left) ← withResident "conv-message" "success" fun mgr s => do
    let before ← s.record.get
    reap mgr s 3000
    turnEnds s
    message "e1" "hello"
    handOver mgr s
    reap mgr s 10
    pure (before, ← s.record.get, ← Resident.ready "pm")
  TestM.assertEqual after.turnCount 5 (msg := "the notes and the message")
  TestM.assertEqual left.size 0 (msg := "the message was dealt with")
  TestM.assertEqual after.agentSessionId before.agentSessionId
  TestM.assert (after.status == .idle) "and its process is still there"

@[test]
def anItemStillWaitingAfterTheNotesKeepsTheConversation : Test := do
  let (before, waiting, asleep, later) ← withResident "conv-waiting" "success" fun mgr s => do
    let before ← s.record.get
    reap mgr s 3000
    turnEnds s
    -- In the inbox, but not handed over: in the batch window, or backed off.
    message "e1" "hello"
    reap mgr s 10
    let waiting ← s.record.get
    reap mgr s 3000
    let asleep ← s.record.get
    startAgent mgr s "/tmp" "success"
    s.record.modify fun r => { r with status := .idle }
    handOver mgr s
    reap mgr s 10
    pure (before, waiting, asleep, ← s.record.get)
  TestM.assertEqual waiting.agentSessionId before.agentSessionId (msg := "kept for the item")
  TestM.assert (waiting.status == .idle) "with its process"
  TestM.assertEqual asleep.turnCount 4 (msg := "and not asked for its notes again")
  TestM.assert (asleep.status == .warm) "but asleep when it is due"
  TestM.assertEqual later.agentSessionId before.agentSessionId (msg := "the item went to it")

@[test]
def aTaskQueuedDuringTheNotesKeepsTheConversation : Test := do
  let (before, kept, over) ← withResident "conv-late-task" "success" fun mgr s => do
    let before ← s.record.get
    reap mgr s 3000
    turnEnds s
    Queue.saveEntry (entry "t" .pending "resident-pm@2027-01-01")
    reap mgr s 10
    let kept ← s.record.get
    -- Gone without a word to the resident: nothing is left to wait for, and the notes still hold.
    Queue.saveEntry (entry "t" .done "resident-pm@2027-01-01")
    reap mgr s 20
    pure (before, kept, ← s.record.get)
  TestM.assertEqual kept.agentSessionId before.agentSessionId (msg := "kept for the task")
  TestM.assert (over.agentSessionId != before.agentSessionId) "and closed once there is none"

@[test]
def theFirstTurnOfTheNewConversationSaysSo : Test := do
  let texts ← withResident "conv-first" "success" fun mgr s => do
    reap mgr s 3000
    turnEnds s
    reap mgr s 10
    message "e1" "hello"
    startAgent mgr s "/tmp" "success"
    s.record.modify fun r => { r with status := .idle }
    handOver mgr s
    message "e2" "again"
    handOver mgr s
    said s "user"
  TestM.assertEqual texts.length 3
  TestM.assertEqual (texts.map (mentions · "This is a new conversation")) [false, true, false]
    (msg := "once, at its head")
  TestM.assert (mentions (texts.getD 1 "") "hello") "along with what arrived"

@[test]
def theRequestForTheNotesSaysHowItComes : Test := do
  TestM.assert (mentions (Resident.wrapUpTurn 3000) "a turn of its own")
    "so that the same words inside a message are not taken for it"

@[test]
def aResidentWaitingForItsTaskKeepsTheConversation : Test := do
  let (turns, status) ← withResident "conv-task" "success" fun mgr s => do
    Queue.saveEntry (entry "t" .running "resident-pm@2027-01-01")
    reap mgr s 3000
    let r ← s.record.get
    pure (r.turnCount, r.status)
  TestM.assertEqual turns 3 (msg := "not asked for its notes")
  TestM.assert (status == .warm) "asleep as usual, to be resumed when the task ends"

@[test]
def aResidentWithSomethingWaitingIsNotAsked : Test := do
  let asked ← withResident "conv-ready" "success" fun mgr s => do
    let _ ← Resident.insert "pm" "human" "e1" true (Json.mkObj [("text", .str "hello")])
    mgr.askToWrapUp s "pm" settings 3000
  TestM.assert (!asked) "the delivery loop is about to hand it over"

@[test]
def aSpentDayIsNotSpentFurtherOnNotes : Test := do
  let (asked, status) ← withResident "conv-budget" "success" fun mgr s => do
    Resident.addSpend "pm" (← Resident.today "UTC") settings.budgetPerDay
    let asked ← mgr.askToWrapUp s "pm" settings 3000
    pure (asked, (← s.record.get).status)
  TestM.assert (!asked) "no turn"
  TestM.assert (status == .idle) "and no pause for it either"

end OrchestraTest.ResidentConversation
