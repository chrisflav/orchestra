import OrchestraTest.TestM
import Orchestra

open Lean (Json)
open Orchestra
open Orchestra.StreamFormat

/-!
# The agy (Google Antigravity) backend

The sample lines are real output of `agy` 1.5.28 (`agy --print … --output-format stream-json
--dangerously-skip-permissions --settings '{"modelProvider":"gemini"}'`), recorded on 2026-12-10.
The model it talked to was a local stand-in for the Gemini API (`GOOGLE_GEMINI_BASE_URL`), so the
model's *replies* are made up — the text "Let me check.", the `run_command` call, and in the quota
sample the API's 429 body. Everything agy made of them — the event shapes, the step types and
states, the tool output, the error strings, the `AGY_ERROR` line — is agy's own. Where a line is
fabricated outright, its comment says so.
-/

private def convo : String := "a972b12d-1b6e-4d26-b447-9333a8910189"

/-- Real; the `tools` array is cut to two of its sixty-odd entries. -/
private def initLine : String :=
  r#"{"event":"init","conversation_id":"a972b12d-1b6e-4d26-b447-9333a8910189","init":{"model":"gemini-3.8-flash-high","cwd":"/tmp/agyws","tools":["run_command","view_file"],"permission_mode":"always-proceed"}}"#

private def userInputLine : String :=
  r#"{"event":"step_update","step_update":{"conversation_id":"a972b12d-1b6e-4d26-b447-9333a8910189","step_index":0,"state":"DONE","step_type":"user_input"}}"#

private def textActiveLine : String :=
  r#"{"event":"step_update","step_update":{"conversation_id":"a972b12d-1b6e-4d26-b447-9333a8910189","step_index":1,"state":"ACTIVE","step_type":"agent_response","text_delta":"Let me check."}}"#

private def textDoneLine : String :=
  r#"{"event":"step_update","step_update":{"conversation_id":"a972b12d-1b6e-4d26-b447-9333a8910189","step_index":1,"state":"DONE","step_type":"agent_response","text_delta":"\n","duration_seconds":0.011923249,"usage":{"input_tokens":10,"output_tokens":5,"thinking_tokens":0,"cache_read_tokens":0,"total_tokens":15}}}"#

private def toolActiveLine : String :=
  r#"{"event":"step_update","step_update":{"conversation_id":"a972b12d-1b6e-4d26-b447-9333a8910189","step_index":2,"state":"ACTIVE","step_type":"tool","tool_name":"run_command","tool_info":{"name":"run_command","parameters":{"CommandLine":"echo hello-from-tool"}}}}"#

private def toolDoneLine : String :=
  r#"{"event":"step_update","step_update":{"conversation_id":"a972b12d-1b6e-4d26-b447-9333a8910189","step_index":2,"state":"DONE","step_type":"tool","tool_name":"run_command","duration_seconds":0.284375389,"tool_info":{"name":"run_command","parameters":{"CommandLine":"echo hello-from-tool"},"output":"Command exited with code 0.\n\nCommand output:\nhello-from-tool\r\n"}}}"#

/-- Real: the call the stand-in model made carried arguments `run_command` does not take. -/
private def toolErrorLine : String :=
  r#"{"event":"step_update","step_update":{"conversation_id":"e0151021-bd7a-41c3-b500-aed7f2fac3c8","step_index":2,"state":"ERROR","step_type":"tool","tool_name":"run_command","duration_seconds":0.013310946,"tool_info":{"name":"run_command","parameters":{"CommandLine":"echo hello-from-tool"},"error":{"type":"TOOL_ERROR","message":"invalid arguments:\n- additional properties 'SafeToAutoRun', 'toolAction', 'Cwd' not allowed"}}}}"#

private def errorStepLine : String :=
  r#"{"event":"step_update","step_update":{"conversation_id":"0bb8be72-753e-452b-ae36-14a9617bca5b","step_index":1,"state":"DONE","step_type":"error_message","duration_seconds":0}}"#

private def successLine : String :=
  r#"{"event":"result","result":{"conversation_id":"a972b12d-1b6e-4d26-b447-9333a8910189","status":"SUCCESS","response":"Let me check.\nAll done: hello.\n","duration_seconds":0.556284611,"num_turns":1,"usage":{"input_tokens":20,"output_tokens":10,"thinking_tokens":0,"cache_read_tokens":0,"total_tokens":30}}}"#

/-- Real: no sign-in, no API key, and no terminal to sign in at. agy exits 1. -/
private def unauthenticatedLine : String :=
  r#"{"event":"result","result":{"conversation_id":"","status":"ERROR","response":"","error":"authentication failed or timed out","duration_seconds":0,"num_turns":0,"usage":{"input_tokens":0,"output_tokens":0,"thinking_tokens":0,"cache_read_tokens":0,"total_tokens":0},"finished_reason":"error"}}"#

/-- Real, from a stand-in API answering every request with the Gemini API's 429. agy retried
    for two minutes, then wrote this and exited 3. -/
private def quotaLine : String :=
  r#"{"event":"result","result":{"conversation_id":"0bb8be72-753e-452b-ae36-14a9617bca5b","status":"ERROR","response":"","error":"agent executor error: generating and executing: Error 429, Message: You exceeded your current quota, please check your plan and billing details., Status: RESOURCE_EXHAUSTED, Details: []","duration_seconds":125.393293265,"num_turns":1,"usage":{"input_tokens":0,"output_tokens":0,"thinking_tokens":0,"cache_read_tokens":0,"total_tokens":0},"finished_reason":"error"}}"#

/-- Real stderr of the same run. -/
private def quotaStderr : String :=
  "error: agent executor error: generating and executing: Error 429, Message: You exceeded your current quota, please check your plan and billing details., Status: RESOURCE_EXHAUSTED, Details: []\n" ++
  r#"AGY_ERROR: {"short_error":"agent executor error: generating and executing: Error 429, Message: You exceeded your current quota, please check your plan and billing details., Status: RESOURCE_EXHAUSTED, Details: []","status":"RESOURCE_EXHAUSTED","error_code":429,"code_kind":"http","retryable":true,"error_id":"0c29f0d2-0ccd-4cba-b59d-b466e2b52535-9"}"#

/-- Real stderr of a run with an API key the API refused; agy exited 3. -/
private def invalidKeyStderr : String :=
  r#"AGY_ERROR: {"short_error":"agent executor error: generating and executing: Error 400, Message: API key not valid. Please pass a valid API key., Status: INVALID_ARGUMENT","status":"INVALID_ARGUMENT","error_code":400,"code_kind":"http","retryable":false,"error_id":"2c82881e-181f-4a59-aaef-7af47ac49fbd-1"}"#

private def parse (line : String) : Option Event :=
  (AgentDef.agy.parseOutputLine line)[0]?

/-! ## The command line -/

private def adjacent (args : Array String) (a b : String) : Bool :=
  (List.range args.size).any fun i => args[i]? == some a && args[i + 1]? == some b

@[test]
def agyRunsHeadlessWithTheStreamAndNoPrompts : Test := do
  let args := AgentDef.agy.buildArgs "" #[] none none none none 4.0 "fix the bug"
  TestM.assert (adjacent args "--print" "fix the bug") s!"the prompt is --print's value; got {args}"
  TestM.assert (adjacent args "--output-format" "stream-json") "the event stream"
  TestM.assert (args.contains "--dangerously-skip-permissions")
    "nobody is there to approve a tool call"
  TestM.assert (args.contains "--disable-slash-commands")
    "a prompt starting with / is text, not a command"
  TestM.assert (!args.contains "--model" && !args.contains "--agent" &&
    !args.contains "--conversation") "nothing the task did not ask for"

@[test]
def agyPassesModelAgentAndConversation : Test := do
  let args := AgentDef.agy.buildArgs "" #[] (some "reviewer") (some "gemini-3.8-flash-high")
    none (some "c3d39fe4") 4.0 "go"
  TestM.assert (adjacent args "--model" "gemini-3.8-flash-high") "the model"
  TestM.assert (adjacent args "--agent" "reviewer") "the sub-agent"
  TestM.assert (adjacent args "--conversation" "c3d39fe4") "the conversation to resume"

@[test]
def agyKeepsAPromptThatLooksLikeAFlag : Test := do
  -- `--print` takes a value (checked against agy 1.5.28: `-p "-dash prompt"` sent the prompt
  -- as written), so a prompt that starts with `-` is never read as an option.
  let args := AgentDef.agy.buildArgs "" #[] none none none none 4.0 "--help me"
  TestM.assert (adjacent args "--print" "--help me") s!"got {args}"

@[test]
def agyPutsTheSystemPromptAheadOfThePrompt : Test := do
  let args := AgentDef.agy.buildArgs "" #[] none none (some "You are careful.") none 4.0 "go"
  match args.findIdx? (· == "--print") with
  | some i =>
    let prompt := args[i + 1]?.getD ""
    TestM.assert (prompt.startsWith "You are careful.") s!"the system prompt first; got {prompt}"
    TestM.assert (prompt.endsWith "go") "and the prompt after it"
  | none => TestM.fail "no --print"

@[test]
def agyInteractiveHasNoPrintMode : Test := do
  let args := AgentDef.agy.buildInteractiveArgs "" #[] none (some "m") none none 4.0
  TestM.assert (!args.contains "--print" && !args.contains "--output-format") s!"got {args}"
  TestM.assert (adjacent args "--model" "m") "the model still applies"

@[test]
def agyHasNoGoalStreamingOrThinkingOption : Test := do
  TestM.assert (AgentDef.agy.goalArgs "done").isNone "no goal mechanism"
  TestM.assert (AgentDef.agy.buildStreamArgs { mcpContext := "" }).isNone
    "no bidirectional session wired up"
  TestM.assert (AgentDef.agy.thinkingDisplayArgs "summarized").isNone "no thinking display"

/-! ## Reading the stream -/

@[test]
def agyInitCarriesTheConversationAndModel : Test := do
  match parse initLine with
  | some (.init sid model) =>
    TestM.assertEqual sid convo (msg := "the conversation id is the session id")
    TestM.assertEqual model "gemini-3.8-flash-high" (msg := "the model")
  | _ => TestM.fail "expected init"

@[test]
def agyEchoedPromptIsNotAnEvent : Test := do
  TestM.assert (parse userInputLine).isNone "the user's own prompt is not repeated"

@[test]
def agyTextDeltasAreText : Test := do
  match parse textActiveLine, parse textDoneLine with
  | some (.assistant (.text a)), some (.assistant (.text b)) =>
    TestM.assertEqual (a ++ b) "Let me check.\n" (msg := "both halves of the message")
  | _, _ => TestM.fail "expected two text events"

@[test]
def agyPairsAToolCallWithItsResult : Test := do
  match parse toolActiveLine, parse toolDoneLine with
  | some (.assistant (.toolUse name input (some useId))), some (.toolResult out err (some resId)) =>
    TestM.assertEqual name "run_command" (msg := "the tool")
    TestM.assertEqual (input.getObjValAs? String "CommandLine" |>.toOption)
      (some "echo hello-from-tool") (msg := "its parameters")
    TestM.assertEqual useId resId (msg := "the call and its result share an id")
    TestM.assertEqual useId s!"{convo}:2" (msg := "the step that it is")
    TestM.assert (AgentDef.containsCI out "hello-from-tool") "the output"
    TestM.assertEqual err "" (msg := "no error")
  | _, _ => TestM.fail "expected a tool call with an id and a result with an id"

@[test]
def agyAFailedToolCallIsAnErrorResult : Test := do
  match parse toolErrorLine with
  | some (.toolResult out err (some id)) =>
    TestM.assertEqual out "" (msg := "no output")
    TestM.assert (AgentDef.containsCI err "invalid arguments") s!"the reason; got {err}"
    TestM.assertEqual id "e0151021-bd7a-41c3-b500-aed7f2fac3c8:2" (msg := "same step id")
  | _ => TestM.fail "expected a tool result"

@[test]
def agyErrorStepIsNoteworthy : Test := do
  match parse errorStepLine with
  | some e@(.system _) => TestM.assert (!isSystemNoise e) "a failed request is shown"
  | _ => TestM.fail "expected a system event"

@[test]
def agySuccessIsASuccess : Test := do
  match parse successLine with
  | some (.result sub turns ms _ res) =>
    TestM.assert (sub == .success) "success"
    TestM.assertEqual turns (some 1) (msg := "num_turns")
    TestM.assertEqual ms (some 556) (msg := "duration_seconds in ms")
    TestM.assertEqual res "Let me check.\nAll done: hello.\n" (msg := "the response")
  | _ => TestM.fail "expected result"

@[test]
def agyErrorsCarryTheirMessage : Test := do
  match parse unauthenticatedLine with
  | some (.result (.error msg) _ _ _ res) =>
    TestM.assertEqual msg "authentication failed or timed out" (msg := "the error")
    TestM.assertEqual res msg (msg := "and as the result text, where the usage check reads it")
  | _ => TestM.fail "expected an error result"
  match parse quotaLine with
  | some (.result (.error msg) _ _ _ _) =>
    TestM.assert (AgentDef.containsCI msg "RESOURCE_EXHAUSTED") "the quota error"
  | _ => TestM.fail "expected an error result"

@[test]
def agyACutShortAnswerIsNotASuccess : Test := do
  -- Fabricated: the shape agy's changelog describes for a run `--print-timeout` stopped (a
  -- `finished_reason` beside a partial response); not recorded from a real run.
  let line := r#"{"event":"result","result":{"conversation_id":"x","status":"SUCCESS","response":"Half an ans","duration_seconds":900,"num_turns":1,"finished_reason":"print_timeout"}}"#
  match parse line with
  | some (.result (.error msg) _ _ _ _) =>
    TestM.assert (AgentDef.containsCI msg "print_timeout") s!"says why; got {msg}"
  | _ => TestM.fail "expected an error result"

@[test]
def agyUnknownLinesAreKeptOrSkipped : Test := do
  TestM.assert (parse "not json").isNone "a line that is not JSON is nothing"
  match parse r#"{"event":"something_new","something_new":{}}"# with
  | some (.unknown _) => TestM.assert true
  | _ => TestM.fail "a new event is kept as unknown"

/-! ## Usage limits -/

@[test]
def agyRecognisesAQuotaHit : Test := do
  let parsedText := match parse quotaLine with
    | some (.result _ _ _ _ res) => res
    | _ => ""
  TestM.assert (AgentDef.agy.isUsageLimitError 3 (quotaStderr ++ "\n" ++ parsedText))
    "a 429 RESOURCE_EXHAUSTED is a usage limit"
  TestM.assert (AgentDef.agy.isUsageLimitError 3 "\nRESOURCE_EXHAUSTED")
    "from the result text alone"
  -- Fabricated: the message agy's changelog quotes for a signed-in account out of quota.
  TestM.assert (AgentDef.agy.isUsageLimitError 3 "You have exhausted your quota on this model.")
    "a signed-in account out of quota"
  TestM.assert (!AgentDef.agy.isUsageLimitError 3 invalidKeyStderr) "a bad key is not a quota"
  TestM.assert (!AgentDef.agy.isUsageLimitError 1 "authentication failed or timed out")
    "nor is a missing sign-in"
  TestM.assert (!AgentDef.agy.isUsageLimitError 0 quotaStderr) "nor is a run that succeeded"

/-! ## MCP configuration and authentication -/

@[test]
def agyAddsItsServerBesideTheUsersOwn : Test := do
  let mcp : Exec.McpEndpoint := { host := "127.0.0.1", port := 4711 }
  let mine := r#"{"mcpServers":{"sqlite":{"command":"sqlite-mcp"}},"other":1}"#
  let merged := AgentDef.agyMcpConfig mcp mine
  let servers := merged.getObjValD "mcpServers"
  TestM.assert (servers.getObjVal? "sqlite" |>.toOption).isSome "the user's server stays"
  TestM.assert (servers.getObjVal? "agent" |>.toOption).isSome "orchestra's is added"
  TestM.assert (merged.getObjVal? "other" |>.toOption).isSome "so does anything else in it"
  TestM.assert (AgentDef.containsCI merged.compress "4711") "with the port"
  for broken in ["", "// a comment\n{}", "[1,2]"] do
    let fresh := AgentDef.agyMcpConfig mcp broken
    TestM.assert ((fresh.getObjValD "mcpServers").getObjVal? "agent" |>.toOption).isSome
      s!"an unreadable file ({broken}) still gets the server"

@[test]
def agyIsExclusiveAndSelectable : Test := do
  TestM.assertEqual (TaskRunner.backendIsParallelSafe (some "agy")) false
    (msg := "agy shares ~/.gemini/config/mcp_config.json between runs")
  TestM.assertEqual (TaskRunner.agentDefOfBackend (some "agy")).command "agy"
    (msg := "the backend name selects it")

@[test]
def agyTakesAGeminiApiKey : Test := do
  let src (kind : AuthKind) : AuthSource := { label := "x", kind }
  TestM.assertEqual (AgentDef.agy.envVarsOfAuthSource (src (.apiKey "AIza1" none)))
    #[("GEMINI_API_KEY", "AIza1")] (msg := "the key")
  TestM.assertEqual (AgentDef.agy.envVarsOfAuthSource (src (.apiKey "AIza1" (some "http://h"))))
    #[("GEMINI_API_KEY", "AIza1"), ("GOOGLE_GEMINI_BASE_URL", "http://h")]
    (msg := "and an endpoint")
  TestM.assertEqual (AgentDef.agy.envVarsOfAuthSource (src (.oauthToken "t"))) #[]
    (msg := "a sign-in has no variable")

@[test]
def agyCannotWriteTheMcpConfigLaterRunsRead : Test := do
  let g := AgentDef.agy.sandboxPaths
  TestM.assert (g.homeRox.contains ".gemini/config") "read"
  TestM.assert (!(g.homeRw ++ g.homeRwx).any (fun p => p == ".gemini" || p == ".gemini/config"))
    "never written"
  TestM.assert (g.rw.contains "/dev/ptmx") "run_command needs a pseudo-terminal"
