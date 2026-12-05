import OrchestraTest.TestM
import Orchestra

open Lean (Json ToJson)
open Orchestra
open Orchestra.StreamFormat

deriving instance DecidableEq for ResultSubtype

@[test]
def resultSubtypeSuccess : Test := do
  let line := "{\"type\":\"result\",\"subtype\":\"success\"," ++
    "\"result\":\"all done\",\"num_turns\":5," ++
    "\"duration_ms\":3000,\"total_cost_usd\":0.01}"
  match parseEvent line with
  | some (.result sub _ _ _ _) =>
    TestM.assertEqual sub ResultSubtype.success (msg := "success subtype")
  | _ => TestM.fail "expected result event"

@[test]
def resultSubtypeErrorMaxBudget : Test := do
  let line :=
    r#"{"type":"result","subtype":"error_max_budget_usd","result":""}"#
  match parseEvent line with
  | some (.result sub _ _ _ _) =>
    TestM.assertEqual sub ResultSubtype.errorMaxBudgetUsd
      (msg := "error_max_budget_usd subtype")
  | _ => TestM.fail "expected result event"

@[test]
def resultSubtypeIsError : Test := do
  let line :=
    r#"{"type":"result","subtype":"success","is_error":true,"result":"API Error: permission denied"}"#
  match parseEvent line with
  | some (.result sub _ _ _ _) =>
    TestM.assertEqual sub (ResultSubtype.error "API Error: permission denied")
      (msg := "is_error=true should produce error subtype with message")
  | _ => TestM.fail "expected result event"

@[test]
def resultSubtypeUnknown : Test := do
  let line :=
    r#"{"type":"result","subtype":"some_new_error","result":""}"#
  match parseEvent line with
  | some (.result sub _ _ _ _) =>
    TestM.assertEqual sub (ResultSubtype.unknown "some_new_error")
      (msg := "unknown subtype")
  | _ => TestM.fail "expected result event"

@[test]
def resultSubtypeToJson : Test := do
  let toJsonStr (sub : ResultSubtype) : String :=
    Json.compress (ToJson.toJson sub)
  TestM.assertEqual (toJsonStr ResultSubtype.success) "\"success\""
    (msg := "toJson success")
  TestM.assertEqual (toJsonStr ResultSubtype.errorMaxBudgetUsd)
    "\"error_max_budget_usd\"" (msg := "toJson errorMaxBudgetUsd")
  TestM.assertEqual (toJsonStr (ResultSubtype.error "some message"))
    "\"error\"" (msg := "toJson error")
  TestM.assertEqual (toJsonStr (ResultSubtype.unknown "my_error"))
    "\"my_error\"" (msg := "toJson unknown")

@[test]
def resultEventRoundTrip : Test := do
  let ev : Event := .result .success (some 3) (some 1000) none "done"
  let j := ToJson.toJson ev
  match parseEvent (Json.compress j) with
  | some (.result sub _ _ _ _) =>
    TestM.assertEqual sub ResultSubtype.success
      (msg := "round-trip success")
  | _ => TestM.fail "expected result event"

/-! ## One line, several events

A turn that thinks, says what it is about to do, and then calls a tool arrives as one assistant
message with three content items. Every one of them is part of the conversation. -/

@[test]
def assistantMessageKeepsEveryContentItem : Test := do
  let line := r#"{"type":"assistant","message":{"content":[
    {"type":"thinking","thinking":"the retry loop resumes the same session"},
    {"type":"text","text":"Let me look at TaskRunner."},
    {"type":"tool_use","name":"Read","id":"toolu_01","input":{"file_path":"TaskRunner.lean"}}]}}"#
  let events : Array Event := parseEvents line
  TestM.assertEqual events.size 3 (msg := "all three content items survive")
  match events.toList with
  | [Event.assistant (.thinking t), Event.assistant (.text txt),
     Event.assistant (.toolUse name _ id)] => do
    TestM.assertEqual t "the retry loop resumes the same session" (msg := "thinking first")
    TestM.assertEqual txt "Let me look at TaskRunner." (msg := "text second")
    TestM.assertEqual name "Read" (msg := "tool call third")
    TestM.assertEqual id (some "toolu_01") (msg := "the call carries its id")
  | _ => TestM.fail "expected thinking, text and tool_use in that order"

@[test]
def emptyContentItemsAreDroppedButTheRestSurvive : Test := do
  let line := r#"{"type":"assistant","message":{"content":[
    {"type":"text","text":""},
    {"type":"text","text":"done"}]}}"#
  let events := parseEvents line
  TestM.assertEqual events.size 1 (msg := "the empty text is dropped, the real one is not")

@[test]
def anAssistantMessageWithNothingToShowIsEmpty : Test := do
  TestM.assertEqual (parseEvents r#"{"type":"assistant","message":{"content":[]}}"#).size 0
    (msg := "no content items, no events")
  TestM.assertEqual (parseEvents "not json at all").size 0
    (msg := "a line that does not parse carries nothing")

/-! ## A tool result with no output is still a result

Dropped, a tool call reads as one that never returned. -/

/-- The shape Claude Code actually emits for a tool result: the id and the payload live in the
    `tool_result` content block, and `tool_use_result` carries the raw tool return — which has
    `stdout`/`stderr` only for Bash. -/
private def bashResultLine : String :=
  r#"{"type":"user","message":{"role":"user","content":[
       {"type":"tool_result","tool_use_id":"toolu_01","content":"hi"}]},
      "tool_use_result":{"stdout":"","stderr":""}}"#

@[test]
def toolResultWithNoOutputIsKept : Test := do
  match parseEvent bashResultLine with
  | some (.toolResult _ err id) => do
    TestM.assertEqual err "" (msg := "empty stderr")
    -- The id is read from `message.content[i].tool_use_id`, which is where the CLI puts it —
    -- not from the top level and not from inside `tool_use_result`, neither of which has it.
    TestM.assertEqual id (some "toolu_01") (msg := "paired with the call that made it")
  | _ => TestM.fail "expected the empty tool result to be kept"

@[test]
def aUserMessageThatIsNotAToolResultIsNotAnEvent : Test := do
  -- The CLI emits these constantly: feedback from a `Stop` hook (which is what `goalArgs`
  -- installs), "continue from where you left off", and other synthetic injections. Read as a
  -- tool result they put an answer in the log for a call that never happened.
  let line := r#"{"type":"user","message":{"role":"user","content":[
      {"type":"text","text":"The goal is not met because there are no tests."}]},
     "isSynthetic":true,"parent_tool_use_id":null}"#
  TestM.assertEqual (parseEvents line).size 0
    (msg := "a user line with no tool_use_result is an ordinary message, not a tool result")

@[test]
def aNonBashToolResultCarriesItsContent : Test := do
  -- Only Bash reports stdout/stderr. Everything else answers in the content block, and reading
  -- only the two streams rendered every Read and Edit as an empty `[output]`.
  let line := r#"{"type":"user","message":{"role":"user","content":[
      {"type":"tool_result","tool_use_id":"toolu_02","content":[
        {"type":"text","text":"the file contents"}]}]},
     "tool_use_result":{"type":"text","file":{"filePath":"a.lean"}}}"#
  match parseEvent line with
  | some (.toolResult out _ id) => do
    TestM.assertEqual out "the file contents"
      (msg := "the content block is the payload when there are no streams")
    TestM.assertEqual id (some "toolu_02") (msg := "and it still pairs with its call")
  | _ => TestM.fail "expected a tool result carrying its content"

@[test]
def toolUseIdRoundTripsThroughJson : Test := do
  let ev : Event := .toolResult "ok" "" (some "toolu_42")
  let j := Json.compress (ToJson.toJson ev)
  TestM.assert ((j.splitOn "toolu_42").length == 2)
    (msg := s!"the id survives serialisation; got {j}")
  let noId : Event := .toolResult "ok" "" none
  let j2 := Json.compress (ToJson.toJson noId)
  TestM.assert ((j2.splitOn "\"tool_use_id\":null").length == 2)
    (msg := s!"an absent id is null, not an omitted key; got {j2}")

/-! ## Thinking, system noise and the echoed result

The lines below are recorded from Claude Code 2.1.302 running `--print --output-format
stream-json --verbose`, shortened only in their ids and signatures. -/

/-- A thinking block as the API sends it when the display is `omitted` — the default for the
    models current Claude Code runs headless — followed by the call it led to. -/
private def omittedThinkingLine : String :=
  r#"{"type":"assistant","message":{"model":"claude-opus-5-5","id":"msg_01","type":"message","role":"assistant","content":[{"type":"thinking","thinking":"","signature":"CAQS/QQKEAgUGAI4AUIIdGhpbmtpbmcSDKEK"},{"type":"tool_use","id":"toolu_01","name":"Bash","input":{"command":"git status","description":"Show working tree status"}}],"stop_reason":null},"parent_tool_use_id":null,"session_id":"5e1f","uuid":"a1"}"#

/-- The same turn with `--thinking-display summarized`. -/
private def summarizedThinkingLine : String :=
  r#"{"type":"assistant","message":{"model":"claude-opus-5-5","id":"msg_02","type":"message","role":"assistant","content":[{"type":"thinking","thinking":"The tree should be clean before branching, so check it first.","signature":"CAQS+ggKEAgUGAI4"},{"type":"tool_use","id":"toolu_02","name":"Bash","input":{"command":"git status"}}],"stop_reason":null},"parent_tool_use_id":null,"session_id":"5e1f","uuid":"a2"}"#

private def thinkingTokensLine : String :=
  r#"{"type":"system","subtype":"thinking_tokens","estimated_tokens":412,"estimated_tokens_delta":38,"uuid":"b1","session_id":"5e1f"}"#

private def hookStartedLine : String :=
  r#"{"type":"system","subtype":"hook_started","hook_id":"h1","hook_name":"SessionStart:startup","hook_event":"SessionStart","uuid":"b2","session_id":"5e1f"}"#

private def apiRetryLine : String :=
  r#"{"type":"system","subtype":"api_retry","attempt":1,"max_retries":10,"retry_delay_ms":512,"error_status":529,"error":"overloaded","uuid":"b3","session_id":"5e1f"}"#

private def finalTextLine : String :=
  r#"{"type":"assistant","message":{"model":"claude-opus-5-5","id":"msg_03","type":"message","role":"assistant","content":[{"type":"text","text":"Opened **#231**: the trace now shows thinking.\n"}],"stop_reason":"end_turn"},"parent_tool_use_id":null,"session_id":"5e1f","uuid":"a3"}"#

private def finalResultLine : String :=
  r#"{"type":"result","subtype":"success","is_error":false,"duration_ms":81234,"num_turns":12,"result":"Opened **#231**: the trace now shows thinking.","session_id":"5e1f","total_cost_usd":0.4211}"#

@[test]
def anOmittedThinkingBlockIsNotAnEvent : Test := do
  match parseEvents omittedThinkingLine with
  | #[Event.assistant (.toolUse name _ id)] => do
    TestM.assertEqual name "Bash" (msg := "the call survives")
    TestM.assertEqual id (some "toolu_01") (msg := "with its id")
  | evs => TestM.fail s!"expected the tool call alone, got {evs.size} events"

@[test]
def aSummarizedThinkingBlockIsKept : Test := do
  match parseEvents summarizedThinkingLine with
  | #[Event.assistant (.thinking t), Event.assistant (.toolUse ..)] =>
    TestM.assertEqual t "The tree should be clean before branching, so check it first."
      (msg := "the summary is the thinking event's text")
  | evs => TestM.fail s!"expected thinking then the call, got {evs.size} events"

@[test]
def aThinkingTokenEstimateIsNotAnEvent : Test := do
  TestM.assertEqual (parseEvents thinkingTokensLine).size 0
    (msg := "a progress estimate is not part of the trace")

@[test]
def systemBookkeepingIsNoiseAndTroubleIsNot : Test := do
  match parseEvent hookStartedLine, parseEvent apiRetryLine with
  | some hook, some retry => do
    TestM.assert (isSystemNoise hook) (msg := "a hook starting is bookkeeping")
    TestM.assert (!isSystemNoise retry) (msg := "a retried request is news")
  | _, _ => TestM.fail "both system lines should parse"
  match parseEvent r#"{"type":"system","subtype":"init","session_id":"5e1f","model":"m"}"# with
  | some e => TestM.assert (!isSystemNoise e) (msg := "init is its own event, not noise")
  | none   => TestM.fail "init should parse"

@[test]
def theResultDoesNotRepeatTheFinalMessage : Test := do
  let last := (parseEvent finalTextLine).bind (spokenAfter none)
  TestM.assertEqual last (some "Opened **#231**: the trace now shows thinking.\n")
    (msg := "the final message is what was last said")
  match parseEvent finalResultLine with
  | some e =>
    match withoutEchoedResult last e with
    | .result sub turns _ _ res => do
      TestM.assertEqual res "" (msg := "an echo of the last message is dropped")
      TestM.assertEqual sub ResultSubtype.success (msg := "the rest of the result is kept")
      TestM.assertEqual turns (some 12) (msg := "turns are kept")
      TestM.assertEqual (format (withoutEchoedResult last e)) "[done] success | 12 turns | 81s | $0.4211"
        (msg := "the done line prints without the answer under it")
    | _ => TestM.fail "still a result"
  | none => TestM.fail "the result should parse"

@[test]
def aResultThatSaysSomethingNewKeepsIt : Test := do
  let e : Event := .result .success none none none "a different summary"
  match withoutEchoedResult (some "the last message") e with
  | .result _ _ _ _ res => TestM.assertEqual res "a different summary" (msg := "not an echo")
  | _ => TestM.fail "still a result"
  match withoutEchoedResult none e with
  | .result _ _ _ _ res => TestM.assertEqual res "a different summary" (msg := "nothing said yet")
  | _ => TestM.fail "still a result"

@[test]
def anErrorKeepsItsMessageEvenWhenRepeated : Test := do
  let e : Event := .result (.error "API Error: overloaded") none none none "API Error: overloaded"
  match withoutEchoedResult (some "API Error: overloaded") e with
  | .result _ _ _ _ res => TestM.assertEqual res "API Error: overloaded" (msg := "a failure stays")
  | _ => TestM.fail "still a result"

@[test]
def aResultRepeatingSeveralBlocksIsAnEcho : Test := do
  -- One final message of two text blocks, with a thinking block between them: `result` repeats
  -- all of it, not just the last block.
  let line := r#"{"type":"assistant","message":{"role":"assistant","content":[{"type":"text","text":"First part."},{"type":"thinking","thinking":"and then"},{"type":"text","text":"Second part."}]},"session_id":"5e1f"}"#
  let said := (parseEvents line).foldl spokenAfter (some "an earlier message")
  TestM.assertEqual said (some "an earlier message\n\nFirst part.\n\nSecond part.")
    (msg := "consecutive text blocks accumulate")
  let tool : Event := .toolResult "ok" "" none
  let said := (parseEvents line).foldl spokenAfter (spokenAfter (some "an earlier message") tool)
  TestM.assertEqual said (some "First part.\n\nSecond part.")
    (msg := "anything the agent does starts it over")
  let e : Event := .result .success none none none "First part.\nSecond part."
  match withoutEchoedResult said e with
  | .result _ _ _ _ res => TestM.assertEqual res "" (msg := "the joined echo is dropped")
  | _ => TestM.fail "still a result"
  let e : Event := .result .success none none none "Second part."
  match withoutEchoedResult said e with
  | .result _ _ _ _ res => TestM.assertEqual res "" (msg := "nor is the last block alone")
  | _ => TestM.fail "still a result"
  let e : Event := .result .success none none none "First part."
  match withoutEchoedResult said e with
  | .result _ _ _ _ res => TestM.assertEqual res "First part." (msg := "but not any other part")
  | _ => TestM.fail "still a result"
