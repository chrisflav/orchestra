import Orchestra.AgentDef
import Orchestra.StreamFormat
import Orchestra.PromptArg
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
    model's thinking in the stream at all, only its token count.

    A tool step is one `ACTIVE` update and then one terminal update, `DONE`, `ERROR` or
    `CANCELED`, for the same `step_index`. That held for a command that finished at once and for
    one that outlived `WaitMsBeforeAsync` and ran on in the background: agy 1.5.28 did not repeat
    `ACTIVE` for either, so a call is announced once without having to remember which steps
    were. A state other than those four is not guessed at: it is kept as `unknown`, and does
    not answer the call. -/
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
    | "ERROR" | "CANCELED" =>
      -- The reason is in `tool_info.error` when agy gives one.
      some (.toolResult (agyJStr info "output")
        (if error.isEmpty then s!"tool step ended {state}" else error) id)
    | other => some (.unknown s!"agy step_type=tool state={other}")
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
    -- Without an id there is nothing to resume, and an empty one recorded as the session would
    -- have the next attempt run `--conversation ""`.
    let id := agyJStr json "conversation_id"
    if id.isEmpty then none else
    let init := agyJVal json "init" |>.getD (Json.mkObj [])
    some (.init id (agyJStr init "model"))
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

/-- Where `agySetupMcp` keeps the user's own `mcp_config.json` while a run has orchestra's in
    its place, and `agyAbsentMarkerRel` the mark that there was none. -/
private def agyMcpBackupRel : String := ".gemini/config/mcp_config.json.orchestra-backup"
private def agyAbsentMarkerRel : String := ".gemini/config/mcp_config.json.orchestra-absent"

/-- `content` at `path`, readable by its owner only from the moment it exists, written beside it
    and renamed over it so that a crash half way leaves the old file or the new one, never a
    torn one. -/
private def agyWritePrivate (path : System.FilePath) (content : String) : IO Unit := do
  let tmp := path.toString ++ s!".tmp-{← IO.monoNanosNow}"
  IO.FS.writeFile tmp ""
  IO.Prim.setAccessRights tmp 0o600
  IO.FS.writeFile tmp content
  IO.FS.rename tmp path

/-- Put the user's `mcp_config.json` back as it was before orchestra's run, if a run left one to
    put back; nothing otherwise.

    The backup is what makes this survive a run that never got to `cleanup` — the daemon
    SIGKILLed, a crash, a restart that set up the next run straight away. Without it, the next
    `setupMcp` would read orchestra's file as the user's own and save *that*, and the user's
    unsandboxed `agy` would go on starting orchestra's `agent` server for good: a relay to a port
    that is dead or someone else's by then, or one carrying a task's token. So the backup is
    written before orchestra's file, and removed only after the user's is back; and
    `agySetupMcp` calls this first, which is where a run that died is noticed. -/
def agyRestoreMcpConfig (home : System.FilePath) : IO Unit := do
  let path := home / agyMcpConfigRel
  let backup := home / agyMcpBackupRel
  let absent := home / agyAbsentMarkerRel
  if ← backup.pathExists then
    -- Written in place, not renamed over: a user's file may be a link into their dotfiles.
    IO.FS.writeFile path (← IO.FS.readFile backup)
    IO.FS.removeFile backup
    if ← absent.pathExists then IO.FS.removeFile absent
  else if ← absent.pathExists then
    if ← path.pathExists then IO.FS.removeFile path
    IO.FS.removeFile absent

/-- Merge orchestra's server into `mcp_config.json` under `home`, keeping what was there to be put
    back by `agyRestoreMcpConfig`. A file this creates is the owner's alone: with a relay token in
    the command, it is a credential. -/
def agySetupMcp (home : System.FilePath) (mcp : Exec.McpEndpoint) : IO Unit := do
  agyRestoreMcpConfig home
  let path := home / agyMcpConfigRel
  if let some dir := path.parent then IO.FS.createDirAll dir
  if ← path.pathExists then
    -- Read as it is, empty or not: an empty file is put back empty, not deleted.
    let existing ← IO.FS.readFile path
    agyWritePrivate (home / agyMcpBackupRel) existing
    IO.FS.writeFile path (agyMcpConfig mcp existing).compress
  else
    agyWritePrivate (home / agyAbsentMarkerRel) ""
    agyWritePrivate path (agyMcpConfig mcp "").compress

/-- The one argument a headless run's prompt travels in: the system prompt, a rule, the prompt.

    Each of the two is held to `Sandbox.maxPromptBytes` on its own before it gets here; together
    they can come to twice that, past `execve`'s limit for one argument. So the whole is held to
    it as well. The system prompt gives way first — the prompt is the task, and the system prompt
    is what orchestra puts around it — and only a prompt that alone fills the argument is cut. -/
def agyPromptArg (systemPrompt : Option String) (prompt : String) : String :=
  match systemPrompt with
  | none => Sandbox.truncatePrompt prompt
  | some sp =>
    let rule := "\n\n---\n\n"
    let room := Sandbox.maxPromptBytes - rule.utf8ByteSize - prompt.utf8ByteSize
    let sp := Sandbox.truncatePrompt sp room
    Sandbox.truncatePrompt (if sp.isEmpty then prompt else sp ++ rule ++ prompt)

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
    -- "failed to create PTY" without these. No other backend has them, and `/dev/pts` is wider
    -- than agy's own terminals: it is every pseudo-terminal of the daemon's user, the operator's
    -- shells and tmux panes among them. An agent can write to those — output that was never
    -- there — and, where the kernel still allows `TIOCSTI`, type into them. Nothing narrower
    -- works under Landlock: `/dev/ptmx` alone hands out a terminal whose other end agy then
    -- opens as `/dev/pts/<n>`, by path ("open /dev/pts/0: permission denied" without the
    -- grant), and the number is not known before the run, so it cannot be granted alone; a
    -- devpts instance of the run's own needs a mount namespace, which landrun does not make.
    -- So landrun refuses this grant on a host that allows `TIOCSTI`
    -- (`Exec.Landrun.terminalGrantError?`), and the README points at the Kubernetes backend,
    -- where the terminals are the pod's own.
    rw      := ["/dev/null", "/dev/ptmx", "/dev/pts"]
    -- `~/.local/bin/agy` is where the installer puts the CLI, a single binary. Never `.local`
    -- whole, which holds orchestra's own data directory by default.
    -- `~/.gemini/config` is read, not written: it holds `mcp_config.json`, whose servers every
    -- later run starts, inside whichever task runs next. agy writes there only on its first
    -- start, which is the interactive sign-in, outside the sandbox.
    -- `~/.gemini/antigravity-cli` is agy's own state, read and run but written only where agy
    -- keeps what a run produces. The rest of it is what the operator's own, unsandboxed `agy`
    -- trusts: `bin`, which agy puts first on the `PATH` of every command it runs (a `git`
    -- planted there would be run by the operator's next session), and `builtin`, the skills it
    -- unpacks once and then reads as instructions. agy 1.5.28 runs and resumes a conversation
    -- with only the directories below writable; what it cannot write is the summary index
    -- of conversations and the `cli.log` link, which it reports in its log and carries on.
    -- Git's global configuration is read, never written: the daemon runs `git` as the same user,
    -- outside the sandbox, so an agent that could set `core.hooksPath` or a `url.*.insteadOf`
    -- there would run code, or redirect a fetch, on the daemon's next clone or checkout. And no
    -- `~/.config/gh`: its `hosts.yml` is the operator's own GitHub login, and the agent's `gh`
    -- authenticates with the `GH_TOKEN` orchestra gives it.
    homeRox := [".local/bin", ".gemini/config", ".gemini/antigravity-cli", ".gitconfig",
                ".config/git"]
    homeRw  := [".gemini/antigravity-cli/brain", ".gemini/antigravity-cli/conversations",
                ".gemini/antigravity-cli/cache", ".gemini/antigravity-cli/log",
                ".gemini/antigravity-cli/crashes", ".gemini/antigravity-cli/presence",
                ".gemini/antigravity-cli/implicit",
                ".gemini/antigravity-cli/conversation_summaries.db"]
    homeRwx := [".elan", ".cache"]
  }
  -- agy reads MCP servers from `~/.gemini/config/mcp_config.json` and nowhere a run could name
  -- instead, so orchestra's server is merged into it here and the user's file put back by
  -- `cleanup` (`agySetupMcp`). The user's file is kept beside it until it is back, so a run that
  -- died before `cleanup` is undone by the next one; the context string is unused.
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
      agySetupMcp home mcp
      -- Home-scoped: written under the daemon's `$HOME`, read from the agent's.
      return ("", env,
        #[{ path := agyMcpConfigRel, access := .ro, scope := .home, from_ := .orchestra }])
  -- agy has no flag for a system prompt, so it goes ahead of the prompt, marked off from it.
  -- `--disable-slash-commands`, because a task prompt is text: one that happens to start with `/`
  -- would otherwise run a command or a skill.
  buildArgs _ctx _pluginDirs subAgent model systemPrompt resume _budget prompt :=
    #["--print", agyPromptArg systemPrompt prompt, "--output-format", "stream-json",
      "--dangerously-skip-permissions", "--disable-slash-commands"]
      ++ agyCommonArgs subAgent model resume
  -- The system prompt as the session's first turn (`--prompt-interactive`), since there is no
  -- task prompt to put it ahead of; the person at the terminal goes on from there. Not again on a
  -- resumed conversation, which had it as its first turn already.
  buildInteractiveArgs _ctx _pluginDirs subAgent model systemPrompt resume _budget :=
    #["--dangerously-skip-permissions"] ++ agyCommonArgs subAgent model resume
      ++ (match systemPrompt, resume with
        | some sp, none => #["--prompt-interactive", Sandbox.truncatePrompt sp]
        | _, _ => #[])
  -- `setupMcp` rewrites the one `~/.gemini/config/mcp_config.json` and `cleanup` restores it: a
  -- second concurrent run would put its own MCP port in the file both agents read, and the first
  -- to finish would restore it underneath the other.
  parallelSafe := false
  parseOutputLine := fun line => StreamFormat.one (parseAgyOutput line)
  -- The conversation id is the `init` line's, read from the stream.
  extractSessionId _ := pure none
  cleanup _ := do
    if let some home ← IO.getEnv "HOME" then agyRestoreMcpConfig home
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
