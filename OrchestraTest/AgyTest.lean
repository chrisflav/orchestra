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
def agyIsParallelSafeAndSelectable : Test := do
  TestM.assertEqual (TaskRunner.backendIsParallelSafe (some "agy")) true
    (msg := "each agy run reads an MCP configuration of its own")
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

/-! ## A run's own MCP configuration, the prompt argument, terminals, tool states -/

private def modeOf (p : System.FilePath) : IO String := do
  return (← IO.Process.output { cmd := "stat", args := #["-c", "%a", p.toString] }).stdout.trimAscii.toString

/-- A home as agy leaves it after a sign-in: the user's MCP servers, a conversation, and git's
    configuration beside it. -/
private def userHome (mine : String) : IO System.FilePath := do
  let home ← IO.FS.createTempDir
  IO.FS.createDirAll (home / ".gemini/config")
  IO.FS.createDirAll (home / ".gemini/antigravity-cli/conversations")
  IO.FS.writeFile (home / ".gemini/config/mcp_config.json") mine
  IO.FS.writeFile (home / ".gemini/config/config.json") "{}"
  IO.FS.writeFile (home / ".gemini/antigravity-cli/conversations/c1.db") "conversation"
  IO.FS.writeFile (home / ".gitconfig") "[user]\n"
  return home

private def envHome (env : Array (String × Option String)) : Option String :=
  env.findSome? fun (k, v) => if k == "HOME" then v else none

private def isLink (p : System.FilePath) : IO Bool := do
  return (← p.symlinkMetadata).type == .symlink

@[test]
def twoAgyRunsReadMcpConfigsOfTheirOwn : Test := do
  let mine := "{\"mcpServers\":{\"sqlite\":{\"command\":\"sqlite-mcp\"}}}\n"
  let home ← userHome mine
  let (ctx1, env1, files1) ← AgentDef.agySetupMcp home none
    { host := "127.0.0.1", port := 1111, token := some "token-one" }
  let (ctx2, env2, files2) ← AgentDef.agySetupMcp home none { host := "127.0.0.1", port := 2222 }
  let (some h1, some h2) := (envHome env1, envHome env2)
    | TestM.fail "each run is given a HOME"
  TestM.assert (h1 != h2 && ctx1 != ctx2) "two runs, two homes"
  let cfg1 ← IO.FS.readFile (System.FilePath.mk h1 / ".gemini/config/mcp_config.json")
  let cfg2 ← IO.FS.readFile (System.FilePath.mk h2 / ".gemini/config/mcp_config.json")
  TestM.assert (AgentDef.containsCI cfg1 "1111" && !AgentDef.containsCI cfg1 "2222")
    s!"the first run's file has its own server only: {cfg1}"
  TestM.assert (AgentDef.containsCI cfg2 "2222" && !AgentDef.containsCI cfg2 "token-one")
    s!"and the second's its own: {cfg2}"
  TestM.assert (AgentDef.containsCI cfg1 "sqlite-mcp") "the user's servers are in both"
  TestM.assertEqual (← modeOf (System.FilePath.mk h1 / ".gemini/config/mcp_config.json")) "600"
    (msg := "a file holding a relay token is private")
  TestM.assertEqual (← IO.FS.readFile (home / ".gemini/config/mcp_config.json")) mine
    (msg := "the user's own file is not written")
  TestM.assertEqual ((← (home / ".gemini/config").readDir).map (·.fileName) |>.qsort (· < ·)).toList
    ["config.json", "mcp_config.json"] (msg := "and nothing is put beside it")
  -- Everything else is the user's own, through links: the conversations a resumed run reads,
  -- agy's other configuration, git's.
  for rel in [".gemini/antigravity-cli/conversations", ".gemini/config/config.json", ".gitconfig"] do
    TestM.assert (← isLink (System.FilePath.mk h1 / rel)) s!"{rel} is a link"
  TestM.assertEqual (← IO.FS.readFile (System.FilePath.mk h2 /
      ".gemini/antigravity-cli/conversations/c1.db")) "conversation"
    (msg := "a conversation another run wrote can be resumed")
  TestM.assert (!(← isLink (System.FilePath.mk h1 / ".gemini/config/mcp_config.json")))
    "only the MCP configuration is the run's own"
  TestM.assert (files1.any fun g => g.path == h1 && g.access == .ro && g.from_ == .orchestra)
    "the run's home is granted, read-only"
  TestM.assert (files2.all (·.hostPath.isNone)) "and there is nothing to carry"
  -- Granted to the run even when its `/tmp` is not: a task with a scratch directory of its own.
  let spec := Sandbox.specFor AgentDef.agy "/work" { host := "127.0.0.1", port := 1111 } ""
    #[] #[] #[] #[] false #[] {} none "/scratch" files1
  TestM.assert (spec.grants.any (·.path == h1)) "the sandbox lets the run read its home"
  -- Cleaning up removes the run's home and nothing the links lead to.
  AgentDef.agy.cleanup ctx1
  AgentDef.agy.cleanup ctx2
  TestM.assert (!(← System.FilePath.pathExists ctx1) && !(← System.FilePath.pathExists ctx2))
    "the runs' directories are gone"
  TestM.assertEqual (← IO.FS.readFile (home / ".gemini/antigravity-cli/conversations/c1.db"))
    "conversation" (msg := "the user's conversations are not")
  TestM.assert (← (home / ".gitconfig").pathExists) "nor anything else of theirs"
  IO.FS.removeDirAll home

@[test]
def anAgyRunInAHomeOfItsOwnIsHandedItsFile : Test := do
  -- A pod's home is the run's own already: the file is carried there, from the run's directory.
  let mine := "{\"mcpServers\":{}}"
  let home ← userHome mine
  let (ctx, env, files) ← AgentDef.agySetupMcp home (some "/work/home")
    { host := "orchestra.internal", port := 4711 }
  TestM.assert (envHome env).isNone "HOME is the pod's"
  match files with
  | #[g] =>
    TestM.assertEqual (g.path, g.scope) (".gemini/config/mcp_config.json", Exec.Scope.home)
      (msg := "where agy reads it, in the run's home")
    match g.hostPath with
    | some src =>
      TestM.assert (src.startsWith ctx) "from the run's own directory"
      TestM.assert (AgentDef.containsCI (← IO.FS.readFile src) "orchestra.internal")
        "with the address the pod reaches"
    | none => TestM.fail "not from the daemon's home"
  | _ => TestM.fail s!"one file, got {files.size}"
  TestM.assertEqual (← IO.FS.readFile (home / ".gemini/config/mcp_config.json")) mine
    (msg := "the daemon's own file is not written")
  AgentDef.agy.cleanup ctx
  TestM.assert (!(← System.FilePath.pathExists ctx)) "and the run's directory goes"
  IO.FS.removeDirAll home

@[test]
def anOldDaemonsEditIsUndone : Test := do
  -- A daemon before runs had homes of their own merged its server into the user's file and kept
  -- the original beside it; one stopped before it put it back left both behind.
  let mine := "{\"mcpServers\":{\"sqlite\":{\"command\":\"sqlite-mcp\"}}}"
  let home ← userHome "{\"mcpServers\":{\"agent\":{\"command\":\"dead-relay\"}}}"
  IO.FS.writeFile (home / ".gemini/config/mcp_config.json.orchestra-backup") mine
  let (ctx, env, _) ← AgentDef.agySetupMcp home none { host := "127.0.0.1", port := 2222 }
  TestM.assertEqual (← IO.FS.readFile (home / ".gemini/config/mcp_config.json")) mine
    (msg := "the user's own file is back")
  TestM.assert (!(← (home / ".gemini/config/mcp_config.json.orchestra-backup").pathExists))
    "and the backup is gone"
  let run := (envHome env).getD ""
  let cfg ← IO.FS.readFile (System.FilePath.mk run / ".gemini/config/mcp_config.json")
  TestM.assert (!AgentDef.containsCI cfg "dead-relay" && AgentDef.containsCI cfg "2222")
    s!"the run is built on the user's file, not the dead run's: {cfg}"
  AgentDef.agy.cleanup ctx
  -- No file before the old run: its file and the mark are removed.
  IO.FS.writeFile (home / ".gemini/config/mcp_config.json.orchestra-absent") ""
  AgentDef.agyRestoreMcpConfig home
  TestM.assert (!(← (home / ".gemini/config/mcp_config.json").pathExists)) "no file, as before"
  TestM.assert (!(← (home / ".gemini/config/mcp_config.json.orchestra-absent").pathExists))
    "nor the mark"
  -- Nothing left: nothing to do.
  AgentDef.agyRestoreMcpConfig home
  IO.FS.removeDirAll home

@[test]
def agyHoldsTheJoinedPromptToOneArgument : Test := do
  let sp := String.ofList (List.replicate 100000 'S')
  let prompt := String.ofList (List.replicate 100000 'P')
  let args := AgentDef.agy.buildArgs "" #[] none none (some sp) none 4.0 prompt
  match args.findIdx? (· == "--print") with
  | some i =>
    let arg := args[i + 1]?.getD ""
    TestM.assert (arg.utf8ByteSize ≤ Sandbox.maxPromptBytes)
      s!"under MAX_ARG_STRLEN with room to spare; got {arg.utf8ByteSize} bytes"
    TestM.assert (arg.endsWith prompt) "the prompt is whole: the system prompt gave way"
    TestM.assert (AgentDef.containsCI arg "Truncated by orchestra") "and the agent is told"
  | none => TestM.fail "no --print"
  -- A prompt that fills the argument alone leaves no room for the system prompt.
  let full := String.ofList (List.replicate Sandbox.maxPromptBytes 'P')
  let arg := AgentDef.agyPromptArg (some sp) full
  TestM.assert (arg.utf8ByteSize ≤ Sandbox.maxPromptBytes) s!"got {arg.utf8ByteSize}"
  TestM.assertEqual (AgentDef.agyPromptArg (some "a") "b") "a\n\n---\n\nb" (msg := "short ones joined")

@[test]
def agyInteractiveStartsWithTheSystemPrompt : Test := do
  let args := AgentDef.agy.buildInteractiveArgs "" #[] none none (some "Be careful.") none 4.0
  TestM.assert (adjacent args "--prompt-interactive" "Be careful.") s!"got {args}"
  let resumed := AgentDef.agy.buildInteractiveArgs "" #[] none none (some "Be careful.")
    (some "c1") 4.0
  TestM.assert (!resumed.contains "--prompt-interactive") "not again on a resumed conversation"

@[test]
def agyEmptyConversationIdIsNoSession : Test := do
  TestM.assert (parse r#"{"event":"init","conversation_id":"","init":{"cwd":"/w"}}"#).isNone
    "nothing a later run could resume with --conversation \"\""

private def toolStep (state : String) : String :=
  s!"\{\"event\":\"step_update\",\"step_update\":\{\"conversation_id\":\"c\",\"step_index\":4,\"state\":\"{state}\",\"step_type\":\"tool\",\"tool_name\":\"run_command\",\"tool_info\":\{\"name\":\"run_command\"}}}"

@[test]
def agyOnlyATerminalToolStateAnswersTheCall : Test := do
  for st in ["DONE", "ERROR", "CANCELED"] do
    match parse (toolStep st) with
    | some (.toolResult _ _ (some id)) => TestM.assertEqual id "c:4" (msg := st)
    | _ => TestM.fail s!"{st} answers the call"
  match parse (toolStep "CANCELED") with
  | some (.toolResult _ err _) => TestM.assert (!err.isEmpty) "a cancelled call is not a success"
  | _ => TestM.fail "expected a result"
  match parse (toolStep "WAITING") with
  | some (.unknown _) => TestM.assert true
  | _ => TestM.fail "a state agy did not produce here is unknown, not a result"

@[test]
def agyIsTheOnlyBackendWithTerminals : Test := do
  let backends := [("claude", AgentDef.claude), ("pi", AgentDef.pi), ("vibe", AgentDef.vibe),
                   ("agy", AgentDef.agy)]
  for (name, d) in backends do
    let p := d.sandboxPaths
    let terminal (path : String) := Exec.Landrun.pathWithin path "/dev/pts" ||
      Exec.Landrun.normalizeLexical path == "/dev/ptmx"
    let has := (p.rox ++ p.ro ++ p.rw).any terminal
    TestM.assertEqual has (name == "agy") (msg := s!"{name}: a /dev/pts or /dev/ptmx grant")

@[test]
def landrunRefusesTerminalsWhereTiocstiWorks : Test := do
  let spec (grants : Array Exec.PathGrant) : Exec.RunSpec :=
    { command := "agy", workdir := "/w", grants }
  let pts := spec #[{ path := "/dev/pts", access := .rw }]
  TestM.assert (Exec.Landrun.terminalGrantError? pts true).isSome "refused with TIOCSTI"
  TestM.assert (Exec.Landrun.terminalGrantError? pts false).isNone "run without it"
  TestM.assert (Exec.Landrun.terminalGrantError?
    (spec #[{ path := "/dev", access := .ro }, { path := "/dev/ptmx", access := .rw }]) true).isNone
    "a read-only /dev and the multiplexer alone reach no terminal"

@[test]
def agyCannotPlantWhatTheOperatorsAgyRuns : Test := do
  let g := AgentDef.agy.sandboxPaths
  let writable := g.homeRw ++ g.homeRwx
  TestM.assert (!writable.any fun p => p == ".gemini/antigravity-cli" ||
    p.startsWith ".gemini/antigravity-cli/bin" || p.startsWith ".gemini/antigravity-cli/builtin")
    "bin is on the PATH of the operator's agy, and builtin holds the skills it reads"
  TestM.assert (g.homeRox.contains ".gemini/antigravity-cli") "read, and bin/agentapi run"
