import Orchestra.AgentDef
import Orchestra.StreamFormat
import Orchestra.Exec.Backend
import Lean.Data.Json

open Lean (Json)
open Orchestra.StreamFormat

namespace Orchestra.AgentDef

private def piJStr (j : Json) (key : String) : String :=
  j.getObjValAs? String key |>.toOption |>.getD ""

private def piJVal (j : Json) (key : String) : Option Json :=
  j.getObjVal? key |>.toOption

/-- Extract plain text from a pi tool result value.
    Tool results are `{ content: [{ type: "text", text: "..." }], details: ... }`.
    Falls back to raw JSON compression if no text content is found. -/
private def piToolResultText (result : Json) : String :=
  match result.getObjVal? "content" with
  | .ok (.arr items) =>
    let texts := items.filterMap fun item =>
      match item.getObjVal? "text" with
      | .ok (.str t) => some t
      | _ => none
    let joined := String.intercalate "\n" texts.toList
    if joined.isEmpty then result.compress else joined
  | _ =>
    match result with
    | .str s => s
    | _ => result.compress

/-- Parse one line of pi's `--mode json` output (newline-delimited JSON) into a
    `StreamFormat.Event`. Returns `none` for events that should be suppressed. -/
private def piParseOutputLine (line : String) : Option Event :=
  match (Json.parse line.trimAscii.toString).toOption with
  | none => none
  | some json =>
    match piJStr json "type" with
    | "session" =>
      -- First line: {"type":"session","version":3,"id":"uuid","cwd":"..."}
      some (.init (piJStr json "id") "")
    -- Lifecycle events surfaced for debug visibility
    | "agent_start" => some (.unknown "agent_start")
    | "turn_start"  => some (.unknown "turn_start")
    | "turn_end"    => some (.unknown "turn_end")
    | "message_start" | "message_end" =>
      -- Extract provider, api, model, and errorMessage for visibility
      let evType := piJStr json "type"
      let msg  := piJVal json "message" |>.getD (Json.mkObj [])
      let api      := piJStr msg "api"
      let provider := piJStr msg "provider"
      let model    := piJStr msg "model"
      let errMsg   := piJStr msg "errorMessage"
      let info := String.intercalate " " ([s!"api={api}", s!"provider={provider}", s!"model={model}"]
        ++ if errMsg.isEmpty then [] else [s!"error={errMsg}"])
      some (.unknown s!"{evType} {info}")
    | "message_update" =>
      -- Streaming assistant content deltas
      let ame := piJVal json "assistantMessageEvent" |>.getD (Json.mkObj [])
      match piJStr ame "type" with
      | "text_delta" =>
        let delta := piJStr ame "delta"
        if delta.isEmpty then
          some (.unknown s!"message_update text_delta (empty delta) ame={ame.compress}")
        else some (.assistant (.text delta))
      | "thinking_delta" =>
        let delta := piJStr ame "delta"
        if delta.isEmpty then
          some (.unknown s!"message_update thinking_delta (empty delta)")
        else some (.assistant (.thinking delta))
      | other =>
        some (.unknown s!"message_update ame.type={other} ame={ame.compress}")
    | "tool_execution_start" =>
      let toolName := piJStr json "toolName"
      let args := piJVal json "args" |>.getD (Json.mkObj [])
      -- No call id: pi's event carries no field this can be read from.
      some (.assistant (.toolUse toolName args none))
    | "tool_execution_end" =>
      let result := piJVal json "result" |>.getD (Json.mkObj [])
      let isError := json.getObjValAs? Bool "isError" |>.toOption |>.getD false
      let text := piToolResultText result
      if isError then
        some (.toolResult "" text none)
      else if text.isEmpty then
        some (.unknown s!"tool_execution_end (empty result) raw={result.compress}")
      else
        some (.toolResult text "" none)
    | "agent_end" =>
      -- Use the number of messages in the transcript as a proxy for numTurns
      let msgCount := match json.getObjVal? "messages" with
        | .ok (.arr a) => some a.size
        | _ => none
      some (.result .success msgCount none none "")
    | "auto_retry_start" =>
      let attempt := json.getObjValAs? Nat "attempt" |>.toOption |>.getD 0
      let msg     := piJStr json "errorMessage"
      some (.unknown s!"auto_retry attempt={attempt} reason={msg}")
    | "compaction_start" =>
      let reason := piJStr json "reason"
      some (.unknown s!"compaction_start reason={reason}")
    | "compaction_end" =>
      let aborted := json.getObjValAs? Bool "aborted" |>.toOption |>.getD false
      let reason  := piJStr json "reason"
      some (.unknown s!"compaction_end aborted={aborted} reason={reason}")
    | other => some (.unknown s!"pi_event type={other} raw={line.trimAscii.toString}")

/-- Where pi discovers its MCP configuration, relative to the home. -/
def piMcpConfigRel : String := ".pi/agent/mcp.json"

/-- Whether `path` is there and is a symbolic link. -/
private def isSymlink (path : System.FilePath) : IO Bool := do
  match ← path.symlinkMetadata.toBaseIO with
  | .ok md => return md.type == .symlink
  | .error _ => return false

/-- Whether `~/.pi` or `~/.pi/agent` under `home` is a symbolic link. The agent can write both, so
    either may point anywhere; the daemon reads and writes below them only when neither does. -/
private def piDirLinked (home : System.FilePath) : IO Bool := do
  return (← isSymlink (home / ".pi")) || (← isSymlink (home / ".pi" / "agent"))

/-- Put `content` at pi's MCP configuration under `home`, and return what was there before: the
    text of a regular file, `none` for anything else. Nothing is read or written through a
    symbolic link, since the agent can write `~/.pi` and everything below it. -/
def piInstallMcpConfig (home : System.FilePath) (content : String) : IO (Option String) := do
  let path := home / piMcpConfigRel
  let backup ← if ← piDirLinked home then pure none else
    match ← path.symlinkMetadata.toBaseIO with
    | .ok md => if md.type == .file then some <$> IO.FS.readFile path else pure none
    | .error _ => pure none
  Exec.writeUnderHome home piMcpConfigRel 0o600 content
  return backup

/-- Undo `piInstallMcpConfig`: put `backup` back, or remove the file when there was none. Like the
    install, it refuses to go through a symbolic link below `home`. -/
def piRestoreMcpConfig (home : System.FilePath) (backup : String) : IO Unit := do
  if backup.isEmpty then
    unless ← piDirLinked home do
      -- `removeFile` unlinks a link itself rather than its target.
      try IO.FS.removeFile (home / piMcpConfigRel) catch _ => pure ()
  else
    Exec.writeUnderHome home piMcpConfigRel 0o600 backup

/-- The pi coding agent backend (https://github.com/badlogic/pi-mono). -/
def pi : AgentDef where
  command := "pi"
  sandboxPaths := {
    rox        := ["/usr", "/lib", "/lib64", "/bin", "/sbin", "/nix"]
    ro         := ["/etc", "/run", "/dev", "/proc", "/sys"]
    rw         := ["/dev/null"]
    -- `~/.local/bin` and `~/.local/lib`, where an npm prefix of `~/.local` puts the CLI and its
    -- modules. Never `.local` whole, which holds orchestra's own data directory by default.
    -- Git's global configuration is read, never written: the daemon runs `git` as the same user,
    -- outside the sandbox, so an agent that could set `core.hooksPath` or a `url.*.insteadOf`
    -- there would run code, or redirect a fetch, on the daemon's next clone or checkout. And no
    -- `~/.config/gh`: its `hosts.yml` is the operator's own GitHub login, and the agent's `gh`
    -- authenticates with the `GH_TOKEN` orchestra gives it.
    homeRox    := [".local/bin", ".local/lib", ".gitconfig", ".config/git"]
    homeRw     := [".pi"]
    homeRwx    := [".elan", ".cache"]
    extraPorts := [8080]   -- llama.cpp
  }
  -- Configure MCP connectivity via pi-mcp-adapter.  Writes ~/.pi/agent/mcp.json
  -- with a stdio MCP server pointing at the Orchestra MCP server on the given port.
  -- Saves any existing mcp.json so cleanup can restore it.
  setupMcp _agentHome mcp _model _systemPrompt := do
    let (cmd, cmdArgs) := mcp.stdioCommand
    let mcpConfig := Json.mkObj [("mcpServers", Json.mkObj [
      ("orchestra", Json.mkObj [
        ("transport", .str "stdio"),
        ("command", .str cmd),
        ("args", .arr (cmdArgs.map Json.str))
      ])
    ])]
    match ← IO.getEnv "HOME" with
    | none => return ("", #[("PI_SKIP_VERSION_CHECK", some "1")], #[])
    | some home => do
      let backup ← piInstallMcpConfig ⟨home⟩ mcpConfig.compress
      -- Home-scoped: written under the daemon's `$HOME`, read from the agent's, which is only the
      -- same directory when the agent runs here.
      return (backup.getD "", #[("PI_SKIP_VERSION_CHECK", some "1")],
        #[{ path := ".pi/agent/mcp.json", access := .rw, scope := .home, from_ := .orchestra }])
  buildArgs _ctx _pluginDirs _subAgent model systemPrompt resume _budget prompt := Id.run do
    -- --print makes pi non-interactive (process prompt and exit);
    -- --mode json outputs all session events as JSON lines to stdout.
    let mut args : Array String := #["--print", "--mode", "json"]
    if let some m := model then
      args := args.push "--model" |>.push m
    if let some content := systemPrompt then
      args := args.push "--append-system-prompt" |>.push content
    if let some sid := resume then
      args := args.push "--session" |>.push sid
    return args.push prompt
  buildInteractiveArgs _ctx _pluginDirs _subAgent model systemPrompt resume _budget := Id.run do
    let mut args : Array String := #[]
    if let some m := model then
      args := args.push "--model" |>.push m
    if let some content := systemPrompt then
      args := args.push "--append-system-prompt" |>.push content
    if let some sid := resume then
      args := args.push "--session" |>.push sid
    return args
  -- `setupMcp` overwrites the fixed path `~/.pi/agent/mcp.json` (pi discovers it there and
  -- offers no per-run override) and `cleanup` restores the saved copy. Two concurrent runs
  -- would leave the second task's port in the file for both agents, and the first to finish
  -- would delete or revert the config underneath the other.
  parallelSafe := false
  parseOutputLine := fun line => StreamFormat.one (piParseOutputLine line)
  -- The session UUID is captured from the "session" header line emitted to stdout,
  -- so there is nothing left to extract after the run.
  extractSessionId _ := pure none
  -- Restore the previous mcp.json (or remove it if it did not exist before).
  cleanup backup := do
    match ← IO.getEnv "HOME" with
    | none => pure ()
    | some home => do
      piRestoreMcpConfig ⟨home⟩ backup
  isUsageLimitError := stdUsageLimitError
  -- Map an API key auth source to ANTHROPIC_API_KEY (pi's most common provider).
  -- Users relying on other providers should set the appropriate env var directly.
  envVarsOfAuthSource src := match src.kind with
    | .apiKey key baseUrl =>
      let vars := #[("ANTHROPIC_API_KEY", key)]
      match baseUrl with
      | some url => vars.push ("ANTHROPIC_BASE_URL", url)
      | none => vars
    | _ => #[]

end Orchestra.AgentDef
