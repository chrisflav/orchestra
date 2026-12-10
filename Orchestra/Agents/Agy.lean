import Orchestra.AgentDef
import Orchestra.StreamFormat
import Lean.Data.Json

open Lean (Json)
open Orchestra.StreamFormat

namespace Orchestra.AgentDef

private def agyJStr (j : Json) (key : String) : String :=
  j.getObjValAs? String key |>.toOption |>.getD ""

private def agyJVal (j : Json) (key : String) : Option Json :=
  j.getObjVal? key |>.toOption

/-- The id a tool call is paired with its result by: the step it is, in the conversation it is in.

    agy reports a tool call as one `step_update` with `state: "ACTIVE"` carrying its parameters,
    and later another for the *same* `step_index` carrying its output. That index is agy's own
    name for the call, not one made up here. The conversation is part of it because a delegated
    subagent runs in a conversation of its own, with its own step indices. -/
def agyToolUseId (conversationId : String) (stepIndex : Nat) : String :=
  s!"{conversationId}:{stepIndex}"

/-- One `step_update` payload as an event.

    The step types seen from agy 1.5.28: `user_input` (the prompt, echoed back), `agent_response`
    (the model's text, streamed as `text_delta`s, the last of them on the `DONE` update),
    `tool`, `checkpoint`, `system_message` and `error_message`. Neither of the last two carries
    its text in the stream; the error itself arrives in the `result`. agy does not put the
    model's thinking in the stream at all, only its token count. -/
private def agyStepEvent (u : Json) : Option Event :=
  let state := agyJStr u "state"
  match agyJStr u "step_type" with
  | "agent_response" =>
    let delta := agyJStr u "text_delta"
    if delta.isEmpty then none else some (.assistant (.text delta))
  | "tool" =>
    let info := agyJVal u "tool_info" |>.getD (Json.mkObj [])
    let name := match agyJStr info "name" with
      | "" => agyJStr u "tool_name"
      | n  => n
    let stepIndex := u.getObjValAs? Nat "step_index" |>.toOption
    let id := stepIndex.map (agyToolUseId (agyJStr u "conversation_id"))
    let error := agyJVal info "error" |>.map (agyJStr · "message") |>.getD ""
    match state with
    | "ACTIVE" =>
      some (.assistant (.toolUse name (agyJVal info "parameters" |>.getD (Json.mkObj [])) id))
    | "DONE" =>
      some (.toolResult (agyJStr info "output") error id)
    | other =>
      -- `ERROR`, with the reason in `tool_info.error`; anything else is a state this version did
      -- not produce, said as itself so the call still gets an answer.
      some (.toolResult (agyJStr info "output")
        (if error.isEmpty then s!"tool step ended {other}" else error) id)
  | "user_input" | "checkpoint" | "system_message" => none
  | "error_message" => some (.system "api_error")
  | other => some (.unknown s!"agy step_type={other} state={state}")

/-- The final `result` payload as an event.

    `status` is `SUCCESS` for a turn that finished, and one of `ERROR`, `CANCELED`,
    `INTERRUPTED`, `INVALID`, `WAITING`, `RUNNING` otherwise. `finished_reason` is present only
    when the turn ended early (`print_timeout`, `interrupted`, `error`), so a `SUCCESS` that
    carries one is a partial answer and not a success. -/
private def agyResultEvent (r : Json) : Event :=
  let status := agyJStr r "status"
  let finished := agyJStr r "finished_reason"
  let response := agyJStr r "response"
  let numTurns := r.getObjValAs? Nat "num_turns" |>.toOption
  let durationMs := (r.getObjValAs? Float "duration_seconds" |>.toOption).map
    fun s => (s * 1000).round.toUInt64.toNat
  if status == "SUCCESS" && finished.isEmpty then
    .result .success numTurns durationMs none response
  else
    let msg := match agyJStr r "error" with
      | "" => s!"agy finished with status {status}" ++
                (if finished.isEmpty then "" else s!" ({finished})")
      | e  => e
    .result (.error msg) numTurns durationMs none msg

/-- Parse one line of `agy --print … --output-format stream-json`.

    Every line is `{"event": <name>, <name>: {…}}`: an `init`, then `step_update`s, then one
    `result`. `init` also carries the `conversation_id` beside its payload, which is the id
    `--conversation` resumes. -/
def parseAgyOutput (line : String) : Option Event := do
  let json ← (Json.parse line.trimAscii.toString).toOption
  match agyJStr json "event" with
  | "init" =>
    let init := agyJVal json "init" |>.getD (Json.mkObj [])
    some (.init (agyJStr json "conversation_id") (agyJStr init "model"))
  | "step_update" => agyStepEvent (← agyJVal json "step_update")
  | "result" => some (agyResultEvent (← agyJVal json "result"))
  | other => some (.unknown s!"agy event={other}")

/-- Where agy looks for MCP servers: one file per user, with no per-run override. -/
private def agyMcpConfigRel : String := ".gemini/config/mcp_config.json"

/-- `existing` — the user's own `mcp_config.json` — with orchestra's server added as `agent`,
    the name the other backends give it.

    The user's other servers are kept: the file is theirs, and the run sees what they configured
    plus orchestra. A file that does not parse (agy accepts comments and trailing commas, which
    `Json.parse` does not) is replaced for the run rather than refused; `cleanup` puts it back
    either way. -/
def agyMcpConfig (mcp : Exec.McpEndpoint) (existing : String) : Json :=
  let (cmd, cmdArgs) := mcp.stdioCommand
  let server := Json.mkObj [("command", .str cmd), ("args", .arr (cmdArgs.map Json.str))]
  let base := match Json.parse existing with
    | .ok j@(.obj _) => j
    | _ => Json.mkObj []
  let servers := match base.getObjVal? "mcpServers" with
    | .ok s@(.obj _) => s
    | _ => Json.mkObj []
  base.setObjVal! "mcpServers" (servers.setObjVal! "agent" server)

/-- The flags a headless run and an interactive one share. -/
private def agyCommonArgs (subAgent model resume : Option String) : Array String := Id.run do
  let mut args : Array String := #[]
  if let some m := model then
    args := args.push "--model" |>.push m
  if let some a := subAgent then
    args := args.push "--agent" |>.push a
  if let some sid := resume then
    args := args.push "--conversation" |>.push sid
  return args

/-- Whether an agy run stopped on a quota.

    The shared phrases first (`stdUsageLimitError`): the Gemini API's 429 says "You exceeded your
    current quota". Then what agy itself writes. Its `AGY_ERROR` line on stderr, and the `error`
    of its result, name the gRPC status, and `RESOURCE_EXHAUSTED` is the one for a spent quota. A
    temporary capacity shortage is `MODEL_CAPACITY_EXHAUSTED` instead, which agy retries itself,
    and is not matched. A signed-in account out of quota is told "You have exhausted your quota on
    this model", and an enterprise one with an empty wallet that its "prepaid balance is
    insufficient". -/
def agyUsageLimitError (exitCode : UInt32) (output : String) : Bool :=
  stdUsageLimitError exitCode output ||
    (exitCode != 0 && (
      containsCI output "RESOURCE_EXHAUSTED" ||
      containsCI output "exhausted your quota" ||
      containsCI output "prepaid balance is insufficient"))

/-- The Google Antigravity CLI backend (`agy`, https://antigravity.google/docs/cli). -/
def agy : AgentDef where
  command := "agy"
  sandboxPaths := {
    rox     := ["/usr", "/lib", "/lib64", "/bin", "/sbin", "/nix"]
    ro      := ["/etc", "/run", "/dev", "/proc", "/sys"]
    -- agy's `run_command` runs every command on a pseudo-terminal, and fails each one with
    -- "failed to create PTY" without these.
    rw      := ["/dev/null", "/dev/ptmx", "/dev/pts"]
    -- `~/.local/bin/agy` is where the installer puts the CLI, a single binary. Never `.local`
    -- whole, which holds orchestra's own data directory by default.
    -- `~/.gemini/config` is read, not written: it holds `mcp_config.json`, whose servers every
    -- later run starts, inside whichever task runs next. agy writes there only on its first
    -- start, which is the interactive sign-in, outside the sandbox.
    -- `~/.gemini/antigravity-cli` is agy's own state: settings, conversations, logs, and the
    -- sign-in when no OS keyring is reachable, which inside the sandbox none is.
    -- Git's global configuration is read, never written: the daemon runs `git` as the same user,
    -- outside the sandbox, so an agent that could set `core.hooksPath` or a `url.*.insteadOf`
    -- there would run code, or redirect a fetch, on the daemon's next clone or checkout. And no
    -- `~/.config/gh`: its `hosts.yml` is the operator's own GitHub login, and the agent's `gh`
    -- authenticates with the `GH_TOKEN` orchestra gives it.
    homeRox := [".local/bin", ".gemini/config", ".gitconfig", ".config/git"]
    homeRw  := [".gemini/antigravity-cli"]
    homeRwx := [".elan", ".cache"]
  }
  -- agy reads MCP servers from `~/.gemini/config/mcp_config.json` and nowhere a run could name
  -- instead, so orchestra's server is merged into it here and the user's file put back by
  -- `cleanup`. The context string is the file as it was, or empty when there was none.
  setupMcp mcp _model _systemPrompt := do
    -- The binary replaces itself in `~/.local/bin` when it finds a newer release. The sandbox
    -- grants that directory read-only, and a CLI that changes under a running daemon is not one
    -- anybody chose.
    let env : Array (String × Option String) := #[
      ("AGY_CLI_DISABLE_AUTO_UPDATE", some "true"),
      ("GEMINI_API_KEY", ← IO.getEnv "GEMINI_API_KEY")]
    match ← IO.getEnv "HOME" with
    | none => return ("", env, #[])
    | some home =>
      let path := System.FilePath.mk home / agyMcpConfigRel
      let existing ← if ← path.pathExists then IO.FS.readFile path else pure ""
      if let some dir := path.parent then IO.FS.createDirAll dir
      IO.FS.writeFile path (agyMcpConfig mcp existing).compress
      -- Home-scoped: written under the daemon's `$HOME`, read from the agent's.
      return (existing, env,
        #[{ path := agyMcpConfigRel, access := .ro, scope := .home, from_ := .orchestra }])
  -- agy has no flag for a system prompt, so it goes ahead of the prompt, marked off from it.
  -- `--disable-slash-commands`, because a task prompt is text: one that happens to start with `/`
  -- would otherwise run a command or a skill.
  buildArgs _ctx _pluginDirs subAgent model systemPrompt resume _budget prompt :=
    let prompt := match systemPrompt with
      | some sp => sp ++ "\n\n---\n\n" ++ prompt
      | none    => prompt
    #["--print", prompt, "--output-format", "stream-json",
      "--dangerously-skip-permissions", "--disable-slash-commands"]
      ++ agyCommonArgs subAgent model resume
  buildInteractiveArgs _ctx _pluginDirs subAgent model _systemPrompt resume _budget :=
    #["--dangerously-skip-permissions"] ++ agyCommonArgs subAgent model resume
  -- `setupMcp` rewrites the one `~/.gemini/config/mcp_config.json` and `cleanup` restores it: a
  -- second concurrent run would put its own MCP port in the file both agents read, and the first
  -- to finish would restore it underneath the other.
  parallelSafe := false
  parseOutputLine := fun line => StreamFormat.one (parseAgyOutput line)
  -- The conversation id is the `init` line's, read from the stream.
  extractSessionId _ := pure none
  cleanup existing := do
    match ← IO.getEnv "HOME" with
    | none => pure ()
    | some home =>
      let path := System.FilePath.mk home / agyMcpConfigRel
      if existing.isEmpty then
        try IO.FS.removeFile path catch _ => pure ()
      else
        IO.FS.writeFile path existing
  isUsageLimitError := agyUsageLimitError
  -- An API key is the Gemini API's. agy uses it only with `"modelProvider": "gemini"` in its
  -- `settings.json`, which is the user's to set; a sign-in has no variable to carry it.
  envVarsOfAuthSource src := match src.kind with
    | .apiKey key baseUrl =>
      let vars := #[("GEMINI_API_KEY", key)]
      match baseUrl with
      | some url => vars.push ("GOOGLE_GEMINI_BASE_URL", url)
      | none => vars
    | _ => #[]

end Orchestra.AgentDef
