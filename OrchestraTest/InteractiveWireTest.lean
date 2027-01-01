import OrchestraTest.TestM
import Orchestra

open Lean (Json)
open Orchestra
open Orchestra.StreamFormat
open Orchestra.Interactive

/-!
# The wire between a session and its agent

These assert against the shapes Claude Code's own streaming-input parser accepts. It admits two
message types and rejects everything else, requires `message.role` to be `"user"` on a user
turn, and requires a `request` object on a control request. A turn that fails any of those does
not produce a bad answer — the CLI writes a parse error and exits, taking the session with it.
-/

private def field (line key : String) : Option Json :=
  (Json.parse line).toOption |>.bind (·.getObjVal? key |>.toOption)

private def str (line key : String) : String :=
  match field line key with
  | some (.str s) => s
  | _             => ""

@[test]
def aTurnIsAUserMessageTheParserAccepts : Test := do
  let line := Wire.userTurn "add a test for the retry path"
  TestM.assertEqual (str line "type") "user"
    (msg := "the parser admits only 'user' and 'control_request'")
  match field line "message" with
  | some msg => do
    TestM.assertEqual (msg.getObjValAs? String "role" |>.toOption |>.getD "") "user"
      (msg := "the parser requires role 'user' on a user message")
    TestM.assertEqual (msg.getObjValAs? String "content" |>.toOption |>.getD "")
      "add a test for the retry path" (msg := "the text rides as the content")
  | none => TestM.fail "a user turn must carry a message"

@[test]
def aTurnIsOneLine : Test := do
  -- The agent reads its input a line at a time. A turn carrying a newline of its own would be
  -- read as two, the second of them not JSON, which the CLI answers by exiting.
  let line := Wire.userTurn "first line\nsecond line\n\nand a paragraph"
  TestM.assertEqual (line.splitOn "\n").length 1
    (msg := s!"a multi-line turn is still one line on the wire; got {line}")
  match field line "message" with
  | some msg =>
    TestM.assertEqual (msg.getObjValAs? String "content" |>.toOption |>.getD "")
      "first line\nsecond line\n\nand a paragraph"
      (msg := "and the newlines survive the round trip")
  | none => TestM.fail "a user turn must carry a message"

@[test]
def interruptIsAControlRequestCarryingItsId : Test := do
  let line := Wire.interrupt "req-1"
  TestM.assertEqual (str line "type") "control_request" (msg := "the second admitted type")
  TestM.assertEqual (str line "request_id") "req-1"
    (msg := "the id the control response is correlated by")
  match field line "request" with
  | some r =>
    -- The parser rejects a control request with no `request` object, and the message loop
    -- dispatches on this subtype to abort the turn in flight.
    TestM.assertEqual (r.getObjValAs? String "subtype" |>.toOption |>.getD "") "interrupt"
      (msg := "the subtype the message loop aborts on")
  | none => TestM.fail "the parser requires a request object"

@[test]
def theCarriedOverCostIsAskedForAndRead : Test := do
  let line := Wire.sessionCost "req-2"
  TestM.assertEqual (str line "type") "control_request"
  TestM.assertEqual ((field line "request").bind
    (·.getObjValAs? String "subtype" |>.toOption)) (some "get_session_cost")
  let answer (text : String) : Option Event := StreamFormat.parseEvent <| Json.compress <|
    Json.mkObj [("type", "control_response"), ("response", Json.mkObj [
      ("subtype", "success"), ("request_id", "req-2"),
      ("response", Json.mkObj [("text", .str text)])])]
  let cost (e : Option Event) : Option Float := match e with
    | some (.sessionCost "req-2" usd) => some usd
    | _ => none
  TestM.assert (cost (answer "Estimated cost:        $3.42\nTotal duration (API):  0s\n\
Usage by model:\n     claude-opus-5-5:  1 input, 1 output ($3.40)") == some 3.42)
    (msg := "the total, not a model's share of it")
  TestM.assert (cost (answer "Estimated cost:        $0.0000\nTotal duration (API):  0s") == some 0.0)
    (msg := "a process that carried nothing over says so")
  TestM.assert (cost (answer "Estimated cost:        $1,234.56") == some 1234.56)
    (msg := "a thousands separator is not the end of the number")
  -- An older CLI refuses the request, and an interrupt is acknowledged with no cost in it.
  for other in [r#"{"type":"control_response","response":{"subtype":"error","request_id":"r","error":"x"}}"#,
                r#"{"type":"control_response","response":{"subtype":"success","request_id":"r"}}"#] do
    match StreamFormat.parseEvent other with
    | some (.unknown t) => TestM.assertEqual t "control_response"
    | _ => TestM.fail "any other answer stays what it was"
  TestM.assert (Wire.isNoise (.sessionCost "req-2" 3.42)) (msg := "and it is not part of the conversation")

private def near (a b : Float) : Bool := (a - b).abs < 0.0001

@[test]
def aResumedProcessIsNotChargedForWhatItCarriedOver : Test := do
  -- $5 recorded; the process resumes from a saved $3.42 and spends 10 cents, then 20.
  let some c := ((ProcessCost.start 5.0).asked "r").answered "r" 3.42
    | TestM.fail "the answer awaited is taken"
  let first := c.spentAfter 5.0 (some 3.52)
  TestM.assert (near first 5.10) s!"the first turn costs what it spent, got {first}"
  let second := c.settled.spentAfter first (some 3.72)
  TestM.assert (near second 5.30) s!"and so does the second, got {second}"
  TestM.assert (near ((ProcessCost.start 5.0).spentAfter 5.0 (some 0.1)) 5.10)
    "a process that starts from zero"
  TestM.assert (c.spentAfter 5.0 (some 3.4165) == 5.0) "rounding never makes a turn negative"
  TestM.assert (c.spentAfter 5.0 none == 5.0) "a result with no total adds nothing"

@[test]
def onlyTheAwaitedAnswerCountsAndOnlyOnce : Test := do
  let cost ← IO.mkRef (ProcessCost.start 5.0)
  let answer (id : String) (usd : Float) : IO Float := do
    noteCarriedOver "i-1" cost (.sessionCost id usd)
    return (← cost.get).base
  TestM.assert ((← answer "r" 1.0) == 5.0) "nothing was asked yet"
  cost.modify (·.asked "r")
  TestM.assert ((← answer "other" 1.0) == 5.0) "the answer to another request changes nothing"
  TestM.assert ((← answer "" 1.0) == 5.0) "nor does one that names no request"
  TestM.assert ((← answer "r" 2.0) == 3.0) "the awaited one is taken, after those too"
  TestM.assert ((← answer "r" 2.0) == 3.0) "a second copy of it changes nothing"
  cost.set ((ProcessCost.start 5.0).asked "late" |>.settled)
  TestM.assert ((← answer "late" 2.0) == 5.0) "and after the first result it is too late"

@[test]
def aResultEndsTheTurnWhateverTheOutcome : Test := do
  -- Every result ends the turn. Which *kind* of ending it was is the subtype's business, read
  -- by the session manager; a turn that ended badly is still a turn that ended.
  TestM.assert (Wire.endsTurn (.result .success none none none ""))
    (msg := "success ends it")
  TestM.assert (Wire.endsTurn (.result .errorMaxBudgetUsd none none none ""))
    (msg := "an exhausted budget ends it too")
  TestM.assert (Wire.endsTurn (.result (.error "boom") none none none ""))
    (msg := "and so does an error")
  TestM.assert (!Wire.endsTurn (.assistant (.text "still working")))
    (msg := "but nothing the agent says mid-turn does")

@[test]
def bookkeepingStaysOutOfTheTranscript : Test := do
  -- These would otherwise land in the conversation as an unknown event with no content.
  TestM.assert (Wire.isNoise (.unknown "keep_alive"))
    (msg := "the stream saying it is still there")
  TestM.assert (Wire.isNoise (.unknown "control_response"))
    (msg := "the answer to something the daemon asked")
  TestM.assert (!Wire.isNoise (.unknown "some_new_event_type"))
    (msg := "an event type we do not know is not noise — it is news, and it is kept")
  TestM.assert (!Wire.isNoise (.assistant (.text "hello")))
    (msg := "and nothing the agent actually said is noise")
