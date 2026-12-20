import Orchestra.AgentDef
import Orchestra.StreamFormat
import Orchestra.PromptArg
import Orchestra.Agents.AgyVault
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

/-- Where agy looks for MCP servers, relative to its home: one file, with no flag, variable or
    setting that names another (checked against agy 1.5.28 and 1.6.1). agy finds its home through
    `$HOME`, so a run is given a home of its own instead (`agyRunHome`). -/
def agyMcpConfigRel : String := ".gemini/config/mcp_config.json"

/-- `existing` — the user's own `mcp_config.json` — with orchestra's server added as `agent`,
    the name the other backends give it.

    The user's other servers are kept: the run sees what they configured plus orchestra. A file
    that does not parse (agy accepts comments and trailing commas, which `Json.parse` does not) is
    replaced for the run rather than refused. Either way only the run's copy is written; the
    user's file is read and nothing else. -/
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

/-- `content` at `path`, readable by its owner only from the moment it exists: with a relay token
    in the command, the file is a credential. -/
private def agyWritePrivate (path : System.FilePath) (content : String) : IO Unit := do
  IO.FS.writeFile path ""
  IO.Prim.setAccessRights path 0o600
  IO.FS.writeFile path content

/-- What the run's `mcp_config.json` says: the user's own under `home`, if any, with orchestra's
    server added. -/
private def agyRunMcpConfig (home : System.FilePath) (mcp : Exec.McpEndpoint) : IO String := do
  let path := home / agyMcpConfigRel
  let existing ← if ← path.pathExists then IO.FS.readFile path else pure ""
  return (agyMcpConfig mcp existing).compress

/-- Link each entry of `src` into the directory `dst` under its own name, by its absolute path,
    except the one named `skip`. Nothing when `src` is not a directory. One `ln` for all of them:
    Lean has no call that makes a symbolic link. -/
private def agyLinkEntries (src dst : System.FilePath) (skip : String) : IO Unit := do
  unless ← src.isDir do return
  let targets := (← src.readDir).filter (·.fileName != skip) |>.map (·.path.toString)
  if targets.isEmpty then return
  let out ← IO.Process.output { cmd := "ln", args := #["-s", "--"] ++ targets ++ #[dst.toString] }
  if out.exitCode != 0 then
    throw (IO.userError s!"agy: could not link {src} into {dst}: {out.stderr.trimAscii}")

/-- Remove `dir` and everything in it without following a symbolic link: a run's home links to the
    user's own files, and `IO.FS.removeDirAll` would go through a link to a directory and empty
    it. A link is removed as a link. -/
partial def agyRemoveTree (dir : System.FilePath) : IO Unit := do
  for e in ← dir.readDir do
    if (← e.path.symlinkMetadata).type == .dir then agyRemoveTree e.path
    else IO.FS.removeFile e.path
  IO.FS.removeDir dir

/-- Make `run` the home of one agy run, standing in for `home`, the one every run shares: every
    entry of `home` is there as a link to itself, except `.gemini/config/mcp_config.json`, which
    is a file of the run's own with orchestra's server in it.

    Three levels, because the file is three levels down: `run` links everything in `home` but
    `.gemini`, `run/.gemini` everything in `.gemini` but `config`, and `run/.gemini/config`
    everything in `config` but `mcp_config.json`. `run/.gemini/antigravity-cli` is a directory
    of links to everything in the shared one, where a per-run token file can go. So agy, and every command it runs, finds what
    it would find in `home` — its sign-in, its settings, its conversations, git's configuration,
    the toolchains — at the same names, and the sandbox decides what of it may be read or written
    exactly as before: Landlock checks the path a link leads to, which is the user's own. A
    conversation is written to the user's `antigravity-cli/conversations`, where the next run, in
    a home of its own, resumes it. Only the MCP configuration differs between two runs, and the
    user's own file is read, never written. -/
def agyRunHome (home run : System.FilePath) (mcp : Exec.McpEndpoint) : IO Unit := do
  let gemini := home / ".gemini"
  let config := gemini / "config"
  let config' := run / ".gemini" / "config"
  let state := gemini / "antigravity-cli"
  let state' := run / ".gemini" / "antigravity-cli"
  agyLinkEntries home run ".gemini"
  IO.FS.createDirAll config'
  agyLinkEntries gemini (run / ".gemini") "config"
  agyLinkEntries config config' "mcp_config.json"
  agyWritePrivate (run / agyMcpConfigRel) (← agyRunMcpConfig home mcp)
  -- `antigravity-cli` as a directory of the run's own too, of links to every entry of the shared
  -- one, so that a run on a Google sign-in can be given its token file there (`agyInstallToken`).
  -- Only when the shared one exists: linking it is what was here before, and agy's first start
  -- creates it.
  if ← state.isDir then
    IO.FS.removeFile state'
    IO.FS.createDir state'
    agyLinkEntries state state' ""

/-- Where a daemon before this release kept the user's own `mcp_config.json` while a run had
    orchestra's in its place, and the mark that there was none. -/
private def agyMcpBackupRel : String := ".gemini/config/mcp_config.json.orchestra-backup"
private def agyAbsentMarkerRel : String := ".gemini/config/mcp_config.json.orchestra-absent"

/-- Put the user's `mcp_config.json` back as it was, if a daemon before this release edited it for
    a run and was stopped before it could undo that; nothing otherwise.

    That daemon merged orchestra's server into the user's file for each run and restored it
    afterwards, keeping the original beside it until then. Left behind, its file would have the
    user's own, unsandboxed `agy` start orchestra's `agent` server for good — a relay to a port
    that is dead or someone else's, or one carrying a task's token. This release never writes
    there, so this only has to clean up after the old one; it can go in the next.

    Several runs can start at once and each calls this: one that finds the work already done by
    another does nothing. -/
def agyRestoreMcpConfig (home : System.FilePath) : IO Unit := do
  let path := home / agyMcpConfigRel
  let backup := home / agyMcpBackupRel
  let absent := home / agyAbsentMarkerRel
  let quietly (x : IO Unit) : IO Unit := try x catch _ => pure ()
  if ← backup.pathExists then
    -- Written in place, not renamed over: a user's file may be a link into their dotfiles.
    let saved ← try some <$> IO.FS.readFile backup catch _ => pure none
    if let some saved := saved then
      IO.FS.writeFile path saved
      quietly (IO.FS.removeFile backup)
    quietly (IO.FS.removeFile absent)
  else if ← absent.pathExists then
    quietly (IO.FS.removeFile path)
    quietly (IO.FS.removeFile absent)

/-- Where the runs' own directories are made: `agy/runs` in orchestra's data directory, readable by
    the daemon's user alone. Not `/tmp`: a run's directory holds its `mcp_config.json`, with a
    relay token in it, and its Google token, and every sandbox may write `/tmp`, so an agent of
    another task could read them, or swap the links a run is about to follow. The data directory
    is one no sandbox is granted (`Landrun.guardedDirs`); each run is granted its own directory
    under it, and nothing else of it. -/
def agyRunsDir : IO System.FilePath := do
  let base := (← Dirs.dataBase) / "agy"
  let runs := base / "runs"
  IO.FS.createDirAll runs
  IO.Prim.setAccessRights base 0o700
  IO.Prim.setAccessRights runs 0o700
  return runs

/-- A new directory of one run's own, under `agyRunsDir`. -/
def agyRunDir : IO System.FilePath := do
  let runs ← agyRunsDir
  let mut attempt := 0
  repeat
    let bytes ← IO.getRandomBytes 8
    let name := "run-" ++ String.join (bytes.toList.map fun b =>
      let h := (Nat.toDigits 16 b.toNat)
      String.ofList (if h.length < 2 then '0' :: h else h))
    let dir := runs / name
    try
      IO.FS.createDir dir
      IO.Prim.setAccessRights dir 0o700
      return dir
    catch e =>
      attempt := attempt + 1
      if attempt ≥ 5 then throw e
  throw (IO.userError "agy: could not make a run directory")

/-- The MCP setup of one agy run (`AgentDef.setupMcp`), with this machine's `$HOME` as `home`: the
    run's context (a directory of its own, removed by `cleanup`), its environment, and what it
    wrote, to grant and carry.

    Where every run shares `home` (`agentHome = none`), the run gets a home of its own
    (`agyRunHome`) and `HOME` names it. Where the run has a home of its own already — a pod's —
    nothing of `home` is touched either: the configuration is written here, in the run's
    directory, and carried to `.gemini/config/mcp_config.json` in that home
    (`PathGrant.hostPath`). -/
def agySetupMcp (home : System.FilePath) (agentHome : Option System.FilePath)
    (mcp : Exec.McpEndpoint) : IO (String × Array (String × Option String) × Array Exec.PathGrant) := do
  agyRestoreMcpConfig home
  let dir ← agyRunDir
  try
    match agentHome with
    | none =>
      let run := dir / "home"
      IO.FS.createDir run
      agyRunHome home run mcp
      -- Read, never written: what agy writes goes through the links, to where it always went.
      return (dir.toString, #[("HOME", some run.toString)],
        #[{ path := run.toString, access := .ro, from_ := .orchestra }])
    | some _ =>
      let file := dir / "mcp_config.json"
      agyWritePrivate file (← agyRunMcpConfig home mcp)
      return (dir.toString, #[],
        #[{ path := agyMcpConfigRel, access := .ro, scope := .home, from_ := .orchestra
            hostPath := some file.toString }])
  catch e =>
    try agyRemoveTree dir catch _ => pure ()
    throw e

/-- Why `vault` cannot hold agy's Google sign-in, if it cannot: it has to be a directory no
    sandbox is ever given. Not one every sandbox may write (`/tmp`), and not `home`, the home every
    local run shares, nor anything in it that agy's sandbox grants (`.gemini`). A path elsewhere
    is the operator's to keep private; orchestra's data directory (`agy/vault` in it) is one no
    sandbox reaches (`Landrun.guardedDirs`). -/
def agyVaultProblem? (vault : String) (home : Option String) : Option String :=
  let norm (p : String) : String := if p.endsWith "/" && p.length > 1 then (p.dropEnd 1).toString else p
  let v := norm vault
  let within (dir : String) : Bool := v == norm dir || v.startsWith (norm dir ++ "/")
  let shared := ["/tmp", "/var/tmp", "/dev/shm"]
  if !(System.FilePath.mk v).isAbsolute then some s!"the agy vault {vault} is not an absolute path"
  else if let some d := shared.find? within then
    some s!"the agy vault {vault} is in {d}, which every sandbox may read"
  else match home with
    | some h =>
      if v == norm h then some s!"the agy vault {vault} is the daemon's own home, which agy runs share"
      else if within (System.FilePath.mk h / ".gemini").toString then
        some s!"the agy vault {vault} is in {h}/.gemini, which agy's sandbox is granted"
      else none
    | none => none

/-- The credential of an agy run on a Google sign-in held in `vault` (`AuthKind.googleSignin`): a
    token file with an access token and no refresh token, from the vault's sign-in, which agy
    itself refreshes there first when it has to (`AgyVault.issue`). -/
def agyRunCredential (label vault : String) : IO RunCredential := do
  if let some e := agyVaultProblem? vault (← IO.getEnv "HOME") then throw (IO.userError e)
  let (content, usableUntil, secrets) ← AgyVault.issue (← AgyVault.ioOps) label vault
  return { content, usableUntil, secrets }

/-- Put a run's token file (`agyRunCredential`) where agy looks for it in the run's home: in the
    run's own `antigravity-cli` (`agyRunHome`) when every run shares this machine's home, or
    carried to the pod's home (`PathGrant.hostPath`) when the run has one of its own.

    In a shared home it refuses when that home holds a sign-in of its own: the run's directory
    links every file of the shared `antigravity-cli`, and a sign-in there is one every agy sandbox
    reads, which is what keeping it in the vault is for. -/
def agyInstallToken (ctx : String) (agentHome : Option System.FilePath) (cred : RunCredential) :
    IO (Array Exec.PathGrant) := do
  if ctx.isEmpty then throw (IO.userError "agy: a Google sign-in needs HOME set for the daemon")
  let dir := System.FilePath.mk ctx
  match agentHome with
  | none =>
    let state := dir / "home" / ".gemini" / "antigravity-cli"
    let file := dir / "home" / AgyVault.tokenRel
    if ← file.pathExists then
      let shared := (← IO.getEnv "HOME").getD "~"
      throw (IO.userError s!"agy: {shared}/{AgyVault.tokenRel} holds a Google sign-in, which every agy sandbox can read; with a google_signin source the sign-in belongs in the vault only. Remove that file (agy logout as the daemon's user) and sign in to the vault instead.")
    unless ← state.isDir do
      if (← state.symlinkMetadata.toBaseIO) matches .ok _ then IO.FS.removeFile state
      IO.FS.createDirAll state
    agyWritePrivate file cred.content
    return #[]
  | some _ =>
    let file := dir / "antigravity-oauth-token"
    agyWritePrivate file cred.content
    return #[{ path := AgyVault.tokenRel, access := .ro, scope := .home, from_ := .orchestra
               hostPath := some file.toString }]

/-- Whether an agy run stopped because its access token lapsed: agy says so when it cannot
    refresh a token that has no refresh token, and after the browser sign-in it then falls back to
    times out. -/
def agyCredentialLapsed (output : String) : Bool :=
  containsCI output "refresh token is not set" ||
    containsCI output "authentication failed or timed out"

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
  -- instead, so each run gets a home of its own with its own copy of that file (`agySetupMcp`);
  -- the user's is read, never written, and two runs never read each other's.
  setupMcp agentHome mcp _model _systemPrompt := do
    -- The binary replaces itself in `~/.local/bin` when it finds a newer release. The sandbox
    -- grants that directory read-only, and a CLI that changes under a running daemon is not one
    -- anybody chose.
    let env : Array (String × Option String) := #[
      ("AGY_CLI_DISABLE_AUTO_UPDATE", some "true"),
      ("GEMINI_API_KEY", ← IO.getEnv "GEMINI_API_KEY")]
    match ← IO.getEnv "HOME" with
    | none => return ("", env, #[])
    | some home =>
      let (ctx, runEnv, files) ← agySetupMcp home agentHome mcp
      return (ctx, env ++ runEnv, files)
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
  parseOutputLine := fun line => StreamFormat.one (parseAgyOutput line)
  -- The conversation id is the `init` line's, read from the stream.
  extractSessionId _ := pure none
  -- The run's own directory, links and all (`agyRemoveTree`, which does not follow them).
  cleanup ctx := do
    if !ctx.isEmpty then
      let dir := System.FilePath.mk ctx
      if ← dir.pathExists then agyRemoveTree dir
  isUsageLimitError := agyUsageLimitError
  -- A Google sign-in is never handed to the run: a token file with only an access token is.
  runCredential src := match src.kind with
    | .googleSignin vault => some (agyRunCredential src.label vault)
    | _ => none
  installCredential := agyInstallToken
  credentialLapsed := agyCredentialLapsed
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
