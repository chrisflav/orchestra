import Orchestra.AgentDef
import Orchestra.PromptArg
import Orchestra.StreamFormat
import Orchestra.Exec
import Orchestra.Kleis
import Orchestra.Redact
import Orchestra.Effects.Sandbox
import Orchestra.Effects.Logger
import Orchestra.Effects.Clock

import Std.Sync

/-!
# Launching an agent, and supervising it while it runs

This module answers *what the run needs* and *what the run said*; it no longer answers *how the
run is confined*. The first is a `RunSpec` (`Orchestra.Exec.Spec`), built here from the task's
parameters and the agent backend's declared needs. The second is everything below the launch:
parsing the output stream, writing the logs, honouring the cancel token, and deciding whether the
run hit a usage limit. Confinement is an `Exec.Session`, opened for the whole task by whichever
backend is configured — landrun by default — and swapping it changes nothing in this file.

All three ways to launch an agent go through the same session, and therefore through the same
environment: headless, the TUI, and the bidirectional stream an interactive session holds open.
That is the same reason the landrun arguments used to be factored into one place, taken one step
further — a sandbox that differs by launch mode is a sandbox nobody can reason about, and so is
one that differs by *where* it runs.

See `docs/execution.md`.
-/

namespace Orchestra.Sandbox

open Orchestra.Exec

/-- The turns, time and cost of the parts of a run continued with a fresh credential whose results
    are not the run's (`runAgent`): added to the one result that is, so that the run reports what
    all its parts did. -/
structure PartTotals where
  turns : Option Nat := none
  durationMs : Option Nat := none
  costUsd : Option Lean.Json := none
deriving Inhabited

namespace PartTotals

private def addOpt (a b : Option Nat) : Option Nat :=
  match a, b with
  | some x, some y => some (x + y)
  | some x, none | none, some x => some x
  | none, none => none

/-- Costs are added when both are numbers; otherwise the one there is stands. -/
private def addCost (a b : Option Lean.Json) : Option Lean.Json :=
  match a, b with
  | some x, some y => match x.getNum?, y.getNum? with
    | .ok m, .ok n => some (Lean.ToJson.toJson (m.toFloat + n.toFloat))
    | _, _ => some y
  | some x, none | none, some x => some x
  | none, none => none

/-- `t` and what a result reported. -/
def add (t : PartTotals) (numTurns durationMs : Option Nat) (costUsd : Option Lean.Json) :
    PartTotals :=
  { turns := addOpt t.turns numTurns, durationMs := addOpt t.durationMs durationMs
    costUsd := addCost t.costUsd costUsd }

/-- `e` with `t` added, when it is a result. -/
def addTo (t : PartTotals) : StreamFormat.Event → StreamFormat.Event
  | .result sub n d c res =>
    let all := t.add n d c
    .result sub all.turns all.durationMs all.costUsd res
  | e => e

end PartTotals

/-- Result of launching an agent. -/
structure LaunchResult where
  exitCode       : UInt32
  sessionId      : Option String
  /-- True if the agent exited because it hit a usage or quota limit. -/
  usageLimitHit  : Bool
  /-- True if the agent was killed because the cancel token was signalled. -/
  wasCancelled   : Bool := false
  /-- The subtype from the agent's result event, if one was emitted. -/
  resultSubtype  : Option StreamFormat.ResultSubtype := none
  /-- The result text from the agent's result event, if one was emitted. -/
  resultText     : Option String := none
  /-- Reset timestamp reported by a `rate_limit_event`, if the agent emitted one. Lets the usage
      monitor record when a limit actually lifts instead of falling back to a default backoff. -/
  rateLimitReset : Option String := none
  /-- The credentials the run was handed (`Redact.runSecrets`), as `onSecrets` was told them. -/
  secrets        : List String := []
  /-- True if the run was ended, or ended, because the credential it was handed as a file
      (`AgentDef.runCredential`) lapsed: a run `runAgent` continues with a fresh one. -/
  credentialLapsed : Bool := false
  /-- What the results kept out of the log so far reported: this part's, and those of the parts
      before it (`PartTotals`). -/
  partTotals : PartTotals := {}

/-- `s` capped to `maxPromptBytes`, saying so on stderr when it had to cut. `label` names which
    prompt overflowed, since the two are built from entirely different inputs and the fix
    differs accordingly.

    Loud, because an over-long prompt means something expanded without a bound —
    `{{issue_comments}}` on a long thread is the usual one — and cutting it only keeps the task
    running, it does not make the prompt right. -/
private def capPromptArg [Monad m] [MonadLogger m] (label : String) (s : String) : m String := do
  if s.utf8ByteSize ≤ maxPromptBytes then return s
  logLine s!"  [sandbox] warning: the {label} is {s.utf8ByteSize} bytes, over the \
{maxPromptBytes}-byte ceiling for a single command-line argument; cutting it off at the end. \
The agent will not see what was cut — check whether a prompt template is expanding something \
unbounded."
  return truncatePrompt s

/-! ## Building the spec

Three pure functions, so that what a run is granted can be checked without launching anything —
which is the point of having a spec at all. They are also what keeps the three launch modes
honest: headless, TUI and streaming differ in their command and their streams, and in nothing
else.

They replace what used to be one `sandboxArgs` producing landrun flags. Same reasoning, one level
up: the flags belonged in one place so they could not drift between launch modes, and the *needs*
belong in one place so they cannot drift between execution backends either. -/

/-- Every path an agent run may touch, in the order they are granted.

    `paths` is the agent backend's own list and `additional` is the instance-wide
    `additional_sandbox_paths` from `config.json`. The two are not quite equal in standing: a
    missing path in the backend's list means the machine is not set up to run that agent, and is
    reported (`PathGrant.required`), while the configured list is advisory — it exists to grant
    access to directories that may or may not be there — and stays quiet. -/
def grantsFor (paths additional : SandboxPaths) (repoPath : System.FilePath) (readOnly : Bool)
    (pluginDirs memoryDirs : Array String) (tmpDir : String := "/tmp") : Array PathGrant := Id.run do
  let ofList (scope : Scope) (access : Access) (required : Bool) (ps : List String) :=
    ps.toArray.map fun p => { path := p, access, scope, required : PathGrant }
  let mut grants : Array PathGrant := #[]
  -- The workspace, read-only for review tasks and writable for everything else, and `/tmp`, which
  -- every agent CLI uses for its own scratch files. Both are required: the run cannot do anything
  -- useful without them.
  grants := grants.push
    { path := repoPath.toString, access := if readOnly then .rox else .rwx, required := true
    , from_ := .orchestra }
  -- `/tmp` unless the task has a scratch directory of its own (`tmpDir`): an isolated checkout's,
  -- since `/tmp` is shared with every other task on the machine and with what they leave there.
  -- That scratch directory is orchestra's own, like the checkout: it lives inside the data
  -- directory (`Repo.checkoutTmpPath`), where `Landrun.usable` refuses every grant the
  -- environment asks for and lets through only what orchestra grants (`Landrun.reachesGuarded`).
  -- The shared `/tmp` is the machine's.
  grants := grants.push
    { path := tmpDir, access := .rw, required := true
    , from_ := if tmpDir == "/tmp" then .environment else .orchestra }
  -- The agent backend's declared needs.
  grants := grants ++ ofList .absolute .rox false paths.rox
  grants := grants ++ ofList .absolute .ro  false paths.ro
  grants := grants ++ ofList .absolute .rw  false paths.rw
  grants := grants ++ ofList .home     .rox false paths.homeRox
  grants := grants ++ ofList .home     .rw  true  paths.homeRw
  grants := grants ++ ofList .home     .rwx true  paths.homeRwx
  -- This instance's extra paths, on top.
  grants := grants ++ ofList .absolute .rox false additional.rox
  grants := grants ++ ofList .absolute .ro  false additional.ro
  grants := grants ++ ofList .absolute .rw  false additional.rw
  grants := grants ++ ofList .home     .rox false additional.homeRox
  grants := grants ++ ofList .home     .rw  false additional.homeRw
  grants := grants ++ ofList .home     .rwx false additional.homeRwx
  -- The folders the operator granted to this run alone.
  grants := grants ++ additional.granted
  -- Plugins are read and run; memories are written back by the agent. Both are orchestra's own
  -- content, like the checkout: they sit on the daemon's disk and in no image, so a backend that
  -- runs the agent elsewhere has to carry them there — and carry the memories back.
  grants := grants ++ pluginDirs.map fun p =>
    { path := p, access := .rox, from_ := .orchestra : PathGrant }
  grants := grants ++ memoryDirs.map fun p =>
    { path := p, access := .rw, from_ := .orchestra : PathGrant }
  return grants

/-- The ports an agent run may use: the MCP server it was started for, HTTPS, and whatever the
    backend, the instance config and the task itself asked for on top.

    Everything but the MCP port and 443 is granted in both directions, because the reason a port
    is named here is a local service the agent both starts and talks to (an Ollama, a language
    server). The two orchestra grants are outbound only: the agent has no business listening on
    them, so an extra port that happens to be the MCP server's is connected to and never bound.
    Nor may it listen where orchestra's own dashboard does; `Landrun.usable` takes those out
    (`Exec.orchestraPorts`). -/
def portsFor (paths additional : SandboxPaths) (mcp : McpEndpoint) (extraPorts : Array Nat)
    : Ports := Id.run do
  let extra : Array UInt16 :=
    paths.extraPorts.toArray ++ additional.extraPorts.toArray ++ extraPorts.map UInt16.ofNat
  return { connect := #[mcp.port, 443] ++ extra, bind := extra.filter (· != mcp.port) }

/-- The environment every agent run starts with, whichever way it was launched.

    An empty token is left unset rather than exported empty: that is what a task with no GitHub
    App installation behind it gets, and `gh` treats `GH_TOKEN=` as a credential it must use,
    failing every call with an authentication error instead of saying it has none. -/
def envFor (ghToken : String) (agentEnv extraEnv : Array (String × Option String))
    : Array (String × String) :=
  (if ghToken.isEmpty then #[] else #[("GH_TOKEN", ghToken)])
    ++ #[("CLAUDE_CODE_DISABLE_AUTO_MEMORY", "1")]
    -- Agent-specific env vars (e.g. VIBE_HOME, MISTRAL_API_KEY), then the caller's.
    ++ (agentEnv ++ extraEnv).filterMap fun (k, v) => v.map ((k, ·))

/-- What an agent reaching its MCP server over a network gets on top of its environment: a bound on
    how long one tool call may take (Claude Code's `MCP_TOOL_TIMEOUT`, in milliseconds).

    Such an agent outlives the daemon (`Exec.Runner`), and its MCP relay answers every request it
    sent whose connection ended (`McpEndpoint.relayScript`) — but a request can in principle still
    be lost (the relay itself killed mid-line), and the client's own default would then leave the
    agent waiting for most of a day. Ten minutes is longer than any tool orchestra serves takes. -/
def remoteMcpEnv (mcp : McpEndpoint) : Array (String × String) :=
  if mcp.token.isSome then #[("MCP_TOOL_TIMEOUT", "600000")] else #[]

/-- Everything an agent run needs except its own command line: the same spec for all three launch
    modes, which then differ only in `command`, `args` and `stdio`. -/
def specFor (agentDef : AgentDef) (repoPath : System.FilePath) (mcp : McpEndpoint)
    (ghToken : String) (agentEnv extraEnv : Array (String × Option String))
    (pluginDirs memoryDirs : Array String) (readOnly : Bool) (extraPorts : Array Nat)
    (additionalPaths : SandboxPaths) (kleis : Option Kleis.Launch := none)
    (tmpDir : String := "/tmp") (mcpFiles : Array PathGrant := #[]) : RunSpec :=
  { command := agentDef.command
    workdir := repoPath
    -- What `setupMcp` wrote is granted as well as carried: it is not always somewhere the rest
    -- already covers (a task with a scratch directory of its own has no `/tmp`).
    grants  := grantsFor agentDef.sandboxPaths additionalPaths repoPath readOnly
                 pluginDirs memoryDirs tmpDir
                 ++ (kleis.map (·.files)).getD #[] ++ mcpFiles
    ports   := portsFor agentDef.sandboxPaths additionalPaths mcp
                 (extraPorts ++ (kleis.map (·.port)).toArray)
    -- With kleis the sandbox holds no GitHub token at all, whatever the caller passed: the
    -- proxy attaches the credential, and a token here would be a way around it.
    env     := (match kleis with
      | none   => envFor ghToken agentEnv extraEnv
      -- The MCP server is reached directly, never through the proxy: on a backend where it is not
      -- on the loopback (a pod reaching the daemon) its traffic would otherwise go through kleis,
      -- and then stop the moment kleis stops passing that host through.
      --
      -- A variable kleis's setup sets that the agent's own environment already sets is dropped:
      -- the agent's endpoint, key and configuration are orchestra's (`Kleis.Launch.setupEnvNames`).
      | some k =>
        let own := envFor "" agentEnv extraEnv
        own ++ (k.env.filter fun (n, _) =>
            !(k.setupEnvNames.contains n && own.any (·.1 == n))).map fun (n, v) =>
          if n == "NO_PROXY" || n == "no_proxy" then (n, s!"{v},{mcp.host}") else (n, v))
      ++ remoteMcpEnv mcp
    -- Inherited by name, not by value: `PATH` and `HOME` mean what they mean wherever the agent
    -- ends up running, which is not necessarily here.
    envPassthrough := #["SHELL", "PATH", "HOME", "USER", "TERM"]
    label   := s!"orchestra-{agentDef.command}" }

/-! ## Supervising a run -/

/-- The complete lines of a log file's text, and how many there are: everything up to and
    including its last newline. One event is one line, so a run replayed after a restart skips
    that many events rather than writing them again (`launchAgent`). -/
def completeLines (raw : String) : String × Nat :=
  let parts := raw.splitOn "\n"
  let complete := parts.dropLast
  if complete.isEmpty then ("", 0)
  else ("\n".intercalate complete ++ "\n", complete.length)

/-- The args that ask `agentDef` for `display`, or none: when nothing is configured, and — said
    once per launch — when the backend has no such option, rather than passing it a flag it would
    reject. -/
def thinkingArgsFor [Monad m] [MonadLogger m] (agentDef : AgentDef) (display : Option String) :
    m (Array String) := do
  let some d := display | return #[]
  match agentDef.thinkingDisplayArgs d with
  | some args => return args
  | none =>
    logLine s!"  [sandbox] warning: backend '{agentDef.command}' cannot be asked for a \
thinking display; running with its default."
    return #[]

/-- Fold every `--settings <json object>` pair in `args` into one, at the place of the first.

    The goal (`AgentDef.goalArgs`) and the attribution (`AgentDef.attributionArgs`) are both
    Claude Code settings, and each arrives as its own `--settings`. The CLI keeps only one of
    them, so passed as they are the attribution would quietly cost the run its goal. The merge is
    shallow — the two never set the same key, and if they did the later one wins. A value that is
    not a JSON object is left where it is, untouched. -/
def mergeSettingsArgs (args : Array String) : Array String := Id.run do
  let mut out : Array String := #[]
  let mut fields : Array (String × Lean.Json) := #[]
  let mut firstAt : Option Nat := none
  let mut skip := false
  for i in [:args.size] do
    if skip then
      skip := false
      continue
    let a := args[i]!
    if a == "--settings" then
      if let some v := args[i+1]? then
        if let .ok (.obj kvs) := Lean.Json.parse v then
          if firstAt.isNone then firstAt := some out.size
          fields := fields ++ kvs.toList.toArray
          skip := true
          continue
    out := out.push a
  match firstAt with
  | none => return out
  | some n =>
    let merged := (Lean.Json.mkObj fields.toList).compress
    return (out.extract 0 n).push "--settings" |>.push merged |>.append (out.extract n out.size)

/-- Everything one launch of the agent is given (`runAgent`), as a value: `launchAgent`'s
    parameters, which say what each is for. -/
structure AgentLaunch where
  agentDef : AgentDef
  repoPath : System.FilePath
  prompt : String
  serverPort : UInt16
  ghToken : String
  debug : Bool := false
  extraEnv : Array (String × Option String) := #[]
  pluginDirs : Array String := #[]
  memoryDirs : Array String := #[]
  subAgent : Option String := none
  model : Option String := none
  systemPrompt : Option String := none
  resume : Option String := none
  budget : Float := 4.0
  tmpDir : String := "/tmp"
  /-- Watched by the sandbox while the run runs (`RunSpec.cancel`). -/
  cancelToken : Option Std.CancellationToken := none
  readOnly : Bool := false
  extraPorts : Array Nat := #[]
  additionalPaths : SandboxPaths := {}
  interactiveAgent : Bool := false
  goal : Option String := none
  thinkingDisplay : Option String := none
  attribution : Option Attribution := none
  mcpToken : Option String := none
  kleis : Option Kleis.Launch := none
  runId : Option String := none

/-- Where a run's output is written on orchestra's side (`AgentHost.openLogs`). -/
structure RunLogs (m : Type → Type) where
  /-- One line of the agent's stdout, as it wrote it: the debug log. -/
  raw : String → m Unit
  /-- One event, as a line of JSON: the structured log. -/
  event : String → m Unit
  /-- How many events at the start of the structured log an earlier daemon already wrote. -/
  skipLines : Nat := 0

/-- How a run is handed a credential as a file (`AgentHost.credential`). -/
structure CredentialHost (m : Type → Type) where
  /-- Mint one, for each launch and each continuation (`AgentDef.runCredential`); with `true`,
      renewed first whatever it says about its expiry. -/
  issue : (force : Bool) → m RunCredential
  /-- Put it where the run finds it (`AgentDef.installCredential`). -/
  install : (ctx : String) → (agentHome : Option System.FilePath) → RunCredential →
    m CredentialFiles

/-- What a launch of the agent needs on orchestra's side of the sandbox (`runAgent`): the agent
    backend's MCP configuration (`AgentDef.setupMcp`, `cleanup`, `extractSessionId`), the console the
    trace is followed on, and the run's logs. Files on this machine, which stay `IO`
    (`AgentHost.io`); a test hands in functions of its own. -/
structure AgentHost (m : Type → Type) where
  setupMcp : (agentHome : Option System.FilePath) → Exec.McpEndpoint →
    (model systemPrompt : Option String) →
    m (String × Array (String × Option String) × Array Exec.PathGrant)
  cleanup : String → m Unit
  extractSessionId : String → m (Option String)
  /-- A line on orchestra's standard output. -/
  say : String → m Unit
  /-- Open the run's logs, for a run of which an earlier daemon already read `replayBytes` bytes. -/
  openLogs : (replayBytes : Nat) → m (RunLogs m)
  /-- The credential a run is handed as a file (`AgentDef.runCredential`); `none` for a run whose
      credentials are all in its environment. -/
  credential : Option (CredentialHost m) := none

/-- `CredentialHost` in `IO`, for a run of `agentDef` on `src`, when the backend hands that
    source's runs a credential as a file. -/
def CredentialHost.io? [MonadLiftT IO m] (agentDef : AgentDef) (src : AuthSource) :
    Option (CredentialHost m) :=
  (agentDef.runCredential src).map fun issue =>
    { issue := fun force => liftM (issue force)
      install := fun ctx agentHome cred => liftM (agentDef.installCredential ctx agentHome cred) }

/-- `AgentHost` in `IO`: `agentDef`'s own functions, standard output, and the logs at
    `debugLogFile` (each raw line, created fresh) and `logFile` (each event, redacted; kept and
    appended to for a run picked up after a restart). -/
def AgentHost.io [MonadLiftT IO m] (agentDef : AgentDef)
    (debugLogFile logFile : Option System.FilePath) : AgentHost m where
  setupMcp agentHome mcp model systemPrompt :=
    liftM (agentDef.setupMcp agentHome mcp model systemPrompt : IO _)
  cleanup ctx := liftM (agentDef.cleanup ctx : IO _)
  extractSessionId ctx := liftM (agentDef.extractSessionId ctx : IO _)
  say line := liftM (do let out ← IO.getStdout; out.putStrLn line; out.flush : IO Unit)
  openLogs replayBytes := liftM (show IO (RunLogs m) from do
    -- One debug log per launch, created fresh.
    let debugHandle : Option IO.FS.Handle ← match debugLogFile with
      | none      => pure none
      | some path => some <$> IO.FS.Handle.mk path .write
    -- The structured JSON log (always created when a path is given). A run picked up after a
    -- restart is replayed from its beginning (`runAgent`); the lines the daemon before wrote are
    -- kept rather than written again, so the file only ever grows and every item a client
    -- following it (`TaskLog`) has seen keeps its number. A last line cut off mid-write is dropped
    -- first: no reader has counted it (`TaskLog.readLines`).
    let (logHandle, skipLines) : Option IO.FS.Handle × Nat ← match logFile with
      | none      => pure (none, 0)
      | some path => do
        if let some dir := path.parent then
          IO.FS.createDirAll dir
        if replayBytes > 0 && (← path.pathExists) then
          let raw ← IO.FS.readFile path
          let (kept, lines) := completeLines raw
          if kept.length != raw.length then IO.FS.writeFile path kept
          pure (some (← IO.FS.Handle.mk path .append), lines)
        else
          pure (some (← IO.FS.Handle.mk path .write), 0)
    let write (h? : Option IO.FS.Handle) (line : String) : m Unit :=
      liftM (show IO Unit from do
        if let some h := h? then
          h.putStrLn line
          h.flush)
    return { raw := write debugHandle, event := write logHandle, skipLines })

/-- What `runAgent` keeps while it reads a run's output. -/
private structure ReadState where
  sessionId : Option String := none
  resultSubtype : Option StreamFormat.ResultSubtype := none
  resultText : Option String := none
  rateLimitReset : Option String := none
  /-- Bytes of stdout read so far, to tell a replayed line from a new one. -/
  consumed : Nat := 0
  /-- Events still to be kept out of the structured log: an earlier daemon wrote them. -/
  skipLines : Nat := 0
  /-- What the agent last said, so a result that merely repeats it is printed without it. -/
  said : Option String := none
  /-- Everything the run wrote on stderr. -/
  stderr : String := ""
  /-- The run was asked to stop because its credential is about to lapse (`superviseRun`). -/
  ending : Bool := false
  /-- The run's result said its credential had lapsed; kept out of the log, since the run goes on. -/
  lapsedResult : Bool := false
  /-- What the results kept out of the log reported, with the parts before this one's. -/
  partTotals : PartTotals := {}

/-- `runAgent` once a run that orchestra reads has started: its output read to the end, its exit
    waited for, and what it said made into a `LaunchResult`. -/
private def superviseRun [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m] [MonadSandbox m]
    [MonadClock m]
    (host : AgentHost m) (l : AgentLaunch) (run : MonadSandbox.Run m) (spec : RunSpec)
    (mcpContext : String) (cancelRequested : m Bool) (onSessionId : String → m Unit)
    (onSecrets : List String → m Unit) (logs? : Option (RunLogs m)) (cred : Option RunCredential)
    (carried : PartTotals) :
    m (LaunchResult × RunLogs m) := do
  let agentDef := l.agentDef
  let replayBytes := runReplayBytes run
  -- A continuation (`runAgent`) writes on in the logs its first launch opened.
  let logs ← match logs? with
    | some logs => pure { logs with skipLines := 0 }
    | none => host.openLogs replayBytes
  -- The credentials this run is handed, taken out of every line before it is written: the log
  -- outlives the run, and an API client may read it (`Orchestra.Redact`).
  -- The spec's environment is all of them: the backend's own (`setupMcp`), the caller's and
  -- kleis's, and the credential it was handed as a file.
  let logSecrets := (Redact.runSecrets l.ghToken l.mcpToken spec.env ++
    ((cred.map (·.secrets)).getD []).filter (·.length ≥ Redact.minSecretLength)).eraseDups
  try onSecrets logSecrets
  catch e : IO.Error => logLine s!"  [sandbox] warning: could not hand on the run's secrets: {e}"
  -- A run this daemon picked up from the one before it is read from its beginning, which is how
  -- the session id, the result and a usage limit are known again (`Exec.Runner`); the part the
  -- other daemon already printed is kept off the console. The log files are written whole, so
  -- they hold the entire run across the restart.
  if replayBytes > 0 then
    host.say s!"  [sandbox] re-reading {replayBytes} bytes of output from before the \
  restart; showing what follows"
  let mut st : ReadState := { skipLines := logs.skipLines, partTotals := carried }
  -- Both streams, one line at a time, in the order they were written, until the run closes
  -- them (`MonadSandbox.runOutput`).
  repeat
    let some (stream, line) ← runOutput run | break
    -- A run on a credential that lapses is stopped before it does, to go on with a fresh one: the
    -- agent does not read a replaced file. Checked as its output arrives; a run that says nothing
    -- past the deadline is caught by what it says when the credential fails (`credentialLapsed`).
    if let some c := cred then
      if !st.ending && (← epochSecs) ≥ c.usableUntil then
        host.say "  [sandbox] the run's sign-in token is about to expire; stopping the run to \
continue its conversation with a fresh one"
        try terminateRun run catch _ : IO.Error => pure ()
        st := { st with ending := true }
    match stream with
    | .stderr =>
      -- Shown, and kept for usage-limit detection.
      st := { st with stderr := st.stderr ++ line ++ "\n" }
      logLine line
    | .stdout =>
      let replayed := st.consumed < replayBytes
      st := { st with consumed := st.consumed + line.utf8ByteSize + 1 }
      -- Every raw line goes to the debug log, and when debug is on, to stderr.
      logs.raw line
      if l.debug then
        logLine s!"[raw] {line.trimAscii}"
      let events := agentDef.parseOutputLine line
      if events.isEmpty && l.debug then
        logLine s!"[suppressed] {line.trimAscii}"
      -- One line can carry several events — an assistant message that thinks, narrates and
      -- then calls a tool is three — so each is handled in the order the agent emitted it.
      for event in events do
        -- The result of a run stopped for a fresh credential, or one that says the credential
        -- lapsed, is not the task's: the run goes on, and its last result is the one that counts.
        if let .result sub n d c res := event then
          if cred.isSome then
            let lapsed := match sub with
              | .error msg => agentDef.credentialLapsed (msg ++ "\n" ++ res)
              | _ => false
            if st.ending || lapsed then
              st := { st with lapsedResult := st.lapsedResult || lapsed
                              partTotals := st.partTotals.add n d c }
              continue
        -- The result that is the run's counts what the parts before it did as well.
        let event := st.partTotals.addTo event
        if let .init sid _ := event then
          let first := st.sessionId.isNone
          st := { st with sessionId := some sid }
          if first then
            try onSessionId sid
            catch e : IO.Error =>
              logLine s!"  [sandbox] warning: could not record session id {sid}: {e}"
        if let .result sub _ _ _ res := event then
          st := { st with
            resultSubtype := some sub
            resultText := if res.isEmpty then st.resultText else some res }
        -- Rate-limit events are bookkeeping, not progress: they are recorded for the usage
        -- monitor but kept off the console.
        --
        -- The reset is only a hint, used if the run ends on a limit. One from an event that
        -- reports the limit hit (or carries no status, as older CLIs sent) replaces what is
        -- known; one from an `allowed` event only fills a gap, since it may name another window.
        if let .rateLimit status reset := event then
          if reset.isSome && (status.all (· == "rejected") || st.rateLimitReset.isNone) then
            st := { st with rateLimitReset := reset }
        -- The console is the trace as it happens: the agent's bookkeeping stays in the
        -- structured log below, and a result that only repeats the last message prints
        -- without the repeat.
        else unless replayed || StreamFormat.isSystemNoise event do
          host.say (StreamFormat.format (StreamFormat.withoutEchoedResult st.said event))
        st := { st with said := StreamFormat.spokenAfter st.said event }
        -- Write the parsed event as a JSON line to the structured log
        if st.skipLines > 0 then st := { st with skipLines := st.skipLines - 1 }
        else logs.event (Redact.redact logSecrets (Lean.Json.compress (Lean.ToJson.toJson event)))
  -- Both streams are closed: the run is over, or as good as. Its exit code.
  let exitCode ← waitRun run
  -- If the stream didn't yield a session ID, ask the backend (e.g. read from log files)
  let sessionId ← match st.sessionId with
    | some sid => pure (some sid)
    | none     => host.extractSessionId mcpContext
  -- Determine whether this run ended due to user cancellation
  let wasCancelled ← cancelRequested
  -- Detect a usage limit from everything the run said about itself, not just stderr.
  --
  -- Both halves matter. A subscription run reports the limit through the output stream — an
  -- error result reading "You've reached your <model> limit" — and writes nothing to stderr, so
  -- stderr alone never sees it. And an error result is itself evidence the run failed, so it
  -- stands in for a non-zero exit: a backend that reports the limit in the stream and still
  -- exits 0 would otherwise read as a clean success.
  let combinedOutput := st.stderr ++ "\n" ++ st.resultText.getD ""
  let effectiveExit :=
    if exitCode != 0 then exitCode
    else match st.resultSubtype with
      | some (.error _) => 1
      | _               => 0
  let credentialLapsed := cred.isSome && !wasCancelled &&
    (st.ending || st.lapsedResult || agentDef.credentialLapsed combinedOutput)
  let usageLimitHit := !credentialLapsed && agentDef.isUsageLimitError effectiveExit combinedOutput
  let result : LaunchResult := { exitCode, sessionId, usageLimitHit, wasCancelled, credentialLapsed }
  return ({ result with
    resultSubtype := st.resultSubtype, resultText := st.resultText
    rateLimitReset := st.rateLimitReset, secrets := logSecrets, partTotals := st.partTotals }, logs)

/-- The run's own home where the agent runs, when the session gives it one, for `setupMcp`: a
    backend that runs every task in this machine's `$HOME` has none. -/
def runHome [MonadSandbox m] (session : MonadSandbox.Sandbox m) : Option System.FilePath :=
  (sandboxInfo (m := m) session).agentHome.map System.FilePath.mk

/-- One launch of the agent, in `runAgent`: its MCP configuration and its credential written, the
    run started and supervised to its end, and the configuration removed. A continuation writes on
    in `logs?`, the logs the first part opened; the logs are returned for the next. -/
private def runSegment [Monad m] [MonadExceptOf IO.Error m] [MonadFinally m] [MonadLogger m]
    [MonadSandbox m] [MonadClock m] (host : AgentHost m) (session : MonadSandbox.Sandbox m)
    (l : AgentLaunch) (cancelRequested : m Bool) (onSessionId : String → m Unit)
    (onSecrets : List String → m Unit) (logs? : Option (RunLogs m)) (cred : Option RunCredential)
    (carried : PartTotals) :
    m (LaunchResult × Option (RunLogs m)) := do
  let agentDef := l.agentDef
  -- Where the agent reaches the MCP server: loopback for a backend that runs it on this machine,
  -- and whatever a remote one says instead. Resolved before `setupMcp`, which writes it into the
  -- agent's config file.
  let mcp ← sandboxEndpoint session { host := "127.0.0.1", port := l.serverPort, token := l.mcpToken }
  let (mcpContext, agentEnv, mcpFiles) ←
    host.setupMcp (runHome (m := m) session) mcp l.model l.systemPrompt
  -- Everything after `setupMcp` runs under `finally`, so that its config is put back however the
  -- launch ends: a failed start, a throw while streaming, or the normal end of the run.
  try
    -- The credential the run is handed as a file, beside its MCP configuration and carried with it.
    let credFiles : CredentialFiles ← match cred with
      | some c => match host.credential with
        | some h => h.install mcpContext (runHome (m := m) session) c
        | none => pure {}
      | none => pure {}
    -- Written into the run's own home directly, never staged as a file on this machine.
    for (rel, content) in credFiles.homeFiles do
      putHomeFile session rel "0600" content
    let mcpFiles := mcpFiles ++ credFiles.grants
    -- The config `setupMcp` just wrote is on this machine; the agent may not be. It could not be
    -- staged when the session opened — it did not exist then, since it holds an address that needs
    -- a server that is started after the session — so it is carried across now, before launch.
    provideFiles session mcpFiles
    -- The CA bundle the proxy's certificates are verified against, carried like the MCP config.
    if let some k := l.kleis then provideFiles session k.files
    -- Memory dirs are exposed as plugin dirs to the agent (so they appear as --plugin-dir args)
    let allPluginDirs := l.pluginDirs ++ l.memoryDirs
    -- Enforced here rather than where the prompts are built: every backend and every caller
    -- reaches the CLI through this one spawn, and the limit is a property of `execve`, not of any
    -- one template. The system prompt is capped even in interactive mode, where there is no task
    -- prompt but `--append-system-prompt` is still passed.
    let prompt ← capPromptArg "prompt" l.prompt
    let systemPrompt ← l.systemPrompt.mapM (capPromptArg "system prompt")
    -- The goal rides alongside the built args rather than through them: every backend would
    -- otherwise need one more parameter it ignores. A backend with no goal mechanism says so by
    -- returning `none`, and the run proceeds without one — loudly, since a task that asked to be
    -- held to a condition and silently was not looks exactly like one that met it.
    --
    -- Placed ahead of the built args because those end in the prompt, which several backends pass
    -- as a positional argument; a flag after it is not reliably read as a flag.
    let goalArgs : Array String ← match l.goal with
      | none => pure #[]
      | some g =>
        match agentDef.goalArgs g with
        | some extra => pure extra
        | none =>
          logLine s!"  [sandbox] warning: backend '{agentDef.command}' cannot be held to a \
  goal; running without the goal condition."
          pure #[]
    -- Ahead of the built args for the same reason as the goal. Not for an interactive session,
    -- which is a person at the TUI with their own settings for it.
    let thinkingArgs ← if l.interactiveAgent then pure #[] else thinkingArgsFor agentDef l.thinkingDisplay
    -- Ahead of the built args too. A backend with no attribution setting runs without a banner;
    -- that is said in the README rather than on every run, since nothing about the run is wrong.
    let attributionArgs := (l.attribution.bind agentDef.attributionArgs).getD #[]
    let agentArgs :=
      if l.interactiveAgent then
        agentDef.buildInteractiveArgs mcpContext allPluginDirs l.subAgent l.model systemPrompt
          l.resume l.budget
      else
        agentDef.buildArgs mcpContext allPluginDirs l.subAgent l.model systemPrompt l.resume
          l.budget prompt
    let spec : RunSpec :=
      { specFor agentDef l.repoPath mcp l.ghToken agentEnv l.extraEnv l.pluginDirs l.memoryDirs
          l.readOnly l.extraPorts l.additionalPaths l.kleis l.tmpDir mcpFiles with
        args  := mergeSettingsArgs (goalArgs ++ thinkingArgs ++ attributionArgs) ++ agentArgs
        stdio := if l.interactiveAgent then .inherit else .piped
        runId := l.runId
        -- The sandbox kills the run if the task is cancelled. Never signal `cancelToken` itself to
        -- say the run is over: the task's later attempts and its validation are cancelled through
        -- the same token (`Exec.killOnCancel`, #68).
        cancel := l.cancelToken }
    if l.debug then
      logLine (← describeRun session spec)
    let run ← startRun session spec
    -- Released however the run ends: a launch that throws while streaming would otherwise leave
    -- the sandbox watching the task's token, to kill a run — or a reused PID — long after it is gone.
    try
      if l.interactiveAgent then
        -- Interactive mode: the run has orchestra's own terminal, and the user is looking at the
        -- agent's TUI. Nothing to parse; just wait for it to exit.
        let exitCode ← waitRun run
        let wasCancelled ← cancelRequested
        let sessionId ← host.extractSessionId mcpContext
        return (({ exitCode, sessionId, usageLimitHit := false, wasCancelled } : LaunchResult),
          (none : Option (RunLogs m)))
      tryCatchThe IO.Error
        (do
          let res ← superviseRun host l run spec mcpContext cancelRequested onSessionId
            onSecrets logs? cred carried
          return (res.1, some res.2))
        fun e => do
          -- Its output could not be read: killed rather than left working, unwatched, until the
          -- session closes.
          try killRun run catch _ : IO.Error => pure ()
          throwThe IO.Error e
    finally
      releaseRun run
  finally
    host.cleanup mcpContext

/-- What a run continued with a fresh credential is told: nothing has happened to its task. -/
def continuationPrompt : String :=
  "(orchestra: this run was paused for a moment to renew its sign-in. Nothing else has changed. \
Carry on with the task exactly where you left off.)"

/-- How many times one launch is continued with a fresh credential: a day's worth of runs on
    hour-long tokens, which no task should need. -/
def maxContinuations : Nat := 24

/--
Launch the coding agent in `session` — the environment the configured execution backend opened for
this task — and supervise the run: its output read line by line, the console and the logs written,
the session id announced, and the end read for a usage limit.

The agent backend's `setupMcp` hook runs before launch to configure MCP connectivity, at the
address the session says the MCP server is reachable at. Returns a `LaunchResult` with the exit
code, session ID, and usage-limit flag.

`cancelRequested` says whether the task was cancelled, which is how a run that ended is told from
one that was killed for it; the kill itself is the sandbox's (`RunSpec.cancel`). `onSessionId` is
called with the session id the moment the agent's stream announces it, at most once; a throw is
logged and swallowed, since failing to record the id is no reason to stop the agent that owns it.
`onSecrets` is called with the credentials this run was handed (`Redact.runSecrets`) before its
log is written.

A run handed a credential that lapses (`AgentHost.credential`, agy's Google sign-in) is one launch
for the caller however long it takes: before the credential lapses the run is stopped, and its
conversation continued (`resume`) with a fresh credential, in the same logs, as often as it needs
(`maxContinuations`). The caller sees one result, the last part's, with the turns, time and cost
of the parts before it added (`PartTotals`), so a continuation is never counted as an attempt of
its own and what it did is not lost. A part whose token stopped working before its `usableUntil`
— a revoked sign-in — is continued only on a credential renewed first (`CredentialHost.issue`), and
a renewal that fails, or a renewed token that stops working early as well, ends the run.
-/
def runAgent [Monad m] [MonadExceptOf IO.Error m] [MonadFinally m] [MonadLogger m]
    [MonadSandbox m] [MonadClock m] (host : AgentHost m) (session : MonadSandbox.Sandbox m)
    (l : AgentLaunch)
    (cancelRequested : m Bool := pure false)
    (onSessionId : String → m Unit := fun _ => pure ())
    (onSecrets : List String → m Unit := fun _ => pure ()) : m LaunchResult := do
  let mut l := l
  let mut logs : Option (RunLogs m) := none
  let mut carried : PartTotals := {}
  -- Whether the next credential is to be renewed first: the last one stopped working before its
  -- `usableUntil`, which no token agy has not been told to drop does — a revoked sign-in, say.
  let mut force := false
  let baseRunId := l.runId
  for k in [0:maxContinuations + 1] do
    -- Minted before each part, by the backend: for agy that is the official CLI refreshing its own
    -- sign-in, in the vault, and a file with only the access token for the run. A refresh that
    -- fails throws, saying why, and the task stops there rather than starting a part that cannot
    -- sign in either.
    let cred ← match host.credential with
      | some h => some <$> h.issue force
      | none => pure none
    let (r, logs') ← runSegment host session l cancelRequested onSessionId onSecrets logs cred carried
    logs := logs'
    carried := r.partTotals
    match r.sessionId with
    | some sid =>
      if r.credentialLapsed && !l.interactiveAgent && k < maxContinuations then
        let now ← epochSecs
        let early := match cred with
          | some c => now < c.usableUntil
          | none => false
        if early && force then
          throwThe IO.Error (IO.userError "the run's sign-in token stopped working before it \
should have, again right after the sign-in was renewed; check the sign-in (orchestra usage \
--refresh)")
        force := early
        if early then
          host.say "  [sandbox] the run's sign-in token stopped working early; renewing the sign-in \
before continuing"
        host.say s!"  [sandbox] continuing conversation {sid} with a fresh sign-in token"
        -- Its own run id, so that an execution backend that keeps runs by id does not take the
        -- continuation for the part that ended. The system prompt is in the conversation already.
        l := { l with resume := some sid, prompt := continuationPrompt, systemPrompt := none
                      runId := baseRunId.map (s!"{·}-{k + 1}") }
      else return r
    | none => return r
  throwThe IO.Error (IO.userError "runAgent: continued more often than it may be")

/-- Whether the run ended because someone cancelled it, as opposed to any other reason the token
    may have been signalled for. -/
def endedCancelled (cancelToken : Option Std.CancellationToken) : IO Bool := do
  match cancelToken with
  | none    => pure false
  | some ct => pure ((← ct.getCancellationReason) == some .cancel)

/--
`runAgent` in `IO`, in `session`: the logs at `debugLogFile` and `logFile`, and the cancel read
from `cancelToken`.
-/
def launchAgent (agentDef : AgentDef) (repoPath : System.FilePath) (prompt : String)
    (serverPort : UInt16)
    (ghToken : String)
    (debug : Bool := false)
    (extraEnv : Array (String × Option String) := #[])
    (pluginDirs : Array String := #[])
    (memoryDirs : Array String := #[])
    (subAgent : Option String := none)
    (model : Option String := none)
    (systemPrompt : Option String := none)
    (resume : Option String := none)
    (budget : Float := 4.0)
    (tmpDir : String := "/tmp")
    (cancelToken : Option Std.CancellationToken := none)
    (debugLogFile : Option System.FilePath := none)
    (logFile : Option System.FilePath := none)
    -- If true, mount the project repository read-only in the sandbox.
    (readOnly : Bool := false)
    -- Additional TCP ports to allow, beyond what the agent backend already opens.
    (extraPorts : Array Nat := #[])
    -- Additional sandbox paths from global app config, merged with the agent-backend's built-in paths.
    (additionalPaths : SandboxPaths := {})
    -- If true, launch the agent in interactive (TUI) mode: inherit stdio and omit -p <prompt>.
    (interactiveAgent : Bool := false)
    -- Condition the run is held to: the agent must not stop before it holds. Passed to the
    -- backend on its own, never folded into `prompt` — see `AgentDef.goalArgs`.
    (goal : Option String := none)
    -- How the model's thinking is shown in the trace, from the backend's config — see
    -- `AgentDef.thinkingDisplayArgs`. `none` leaves it to the CLI's default.
    (thinkingDisplay : Option String := none)
    -- The banner the agent puts on the pull requests and commits it writes, already templated
    -- for this run — see `AgentDef.attributionArgs`. `none` leaves the backend's own.
    (attribution : Option Attribution := none)
    -- The environment the agent runs in, opened for the whole task by whichever execution backend
    -- is configured. Defaults to this machine under landrun, which is what a caller that has not
    -- read `execution.backend` from the config should get.
    (session : Exec.Session := Exec.Landrun.session)
    -- Secret the agent must present to the MCP server, when the server had to listen somewhere
    -- other than loopback for this backend to reach it. Minted with the server by
    -- `Exec.mcpBinding`; `none` for every loopback run.
    (mcpToken : Option String := none)
    -- How the agent reaches GitHub when kleis holds the credentials; see `Orchestra.Kleis`.
    (kleis : Option Kleis.Launch := none)
    -- Called with the session id the moment the agent's stream announces it (its `init` event),
    -- rather than only through the `LaunchResult` once the run is over. A run that never gets
    -- to the end — the daemon SIGKILLed at the close of a drain — would otherwise take the one
    -- thing that makes it resumable down with it.
    (onSessionId : String → IO Unit := fun _ => pure ())
    -- What the execution backend should call this run if its runs outlive the daemon
    -- (`RunSpec.runId`): the task runner's `agent-<attempt>`, so that a daemon picking the task up
    -- after a restart follows the agent that is already running instead of starting another.
    (runId : Option String := none)
    -- Called with the credentials this run was handed (`Redact.runSecrets`), before it starts
    -- writing its log: the task runner scrubs its validation's output with them as well.
    (onSecrets : List String → IO Unit := fun _ => pure ()) : IO LaunchResult :=
  withSession session <|
    runAgent (AgentHost.io agentDef debugLogFile logFile) session
      { agentDef, repoPath, prompt, serverPort, ghToken, debug, extraEnv, pluginDirs, memoryDirs,
        subAgent, model, systemPrompt, resume, budget, tmpDir, cancelToken, readOnly, extraPorts,
        additionalPaths, interactiveAgent, goal, thinkingDisplay, attribution, mcpToken, kleis,
        runId }
      (cancelRequested := endedCancelled cancelToken)
      (onSessionId := fun sid => liftM (onSessionId sid))
      (onSecrets := fun ss => liftM (onSecrets ss))

/-! ## Streaming mode

The third way to launch an agent, alongside headless and TUI: one process that stays up across
many turns, reading each as a JSON line on stdin and streaming its events back on stdout. It is
what an interactive session holds — the sandbox, the clone, the MCP server and the credentials
are acquired once and kept, and a turn costs a line on a pipe rather than a process start.

Unlike the other two, this one does not block until the agent exits. It hands back a handle, and
the caller decides when the conversation is over. What it does is generic (`startStreaming`,
`pumpEvents`, `shutdownRun`); the `StreamingSession` that holds it in `IO` is the threads and the
lock around them. -/

/-- Ceiling on the stderr a streaming session keeps.

    Unbounded here is not what it is on a one-shot run: this process lives for hours across
    many turns, and `String.append` is O(n), so an unbounded tail is a leak and quadratic at
    once. The end is the part worth keeping — a usage limit or a crash reason is written last. -/
private def maxStderrChars : Nat := 32768

/-- How long `shutdownRun` gives the agent to go on its own before insisting, in 100ms polls. -/
def shutdownGracePolls : Nat := 50

/-- Start the agent in bidirectional streaming mode in `session`: the run and the context
    `AgentDef.cleanup` wants back. `none` when the backend has no streaming mode.

    `opts.mcpContext` is filled in here from the backend's own `setupMcp`; whatever the caller
    put there is replaced. Everything else in `opts` is the caller's. -/
def startStreaming [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m] [MonadSandbox m]
    (host : AgentHost m) (session : MonadSandbox.Sandbox m) (agentDef : AgentDef)
    (repoPath : System.FilePath) (serverPort : UInt16) (ghToken : String) (opts : StreamOptions)
    (debug : Bool := false)
    (extraEnv : Array (String × Option String) := #[])
    (pluginDirs : Array String := #[])
    (memoryDirs : Array String := #[])
    (readOnly : Bool := false)
    (extraPorts : Array Nat := #[])
    (additionalPaths : SandboxPaths := {})
    (mcpToken : Option String := none)
    (kleis : Option Kleis.Launch := none)
    (thinkingDisplay : Option String := none) :
    m (Option (MonadSandbox.Run m × String)) := do
  let mcp ← sandboxEndpoint session { host := "127.0.0.1", port := serverPort, token := mcpToken }
  let (mcpContext, agentEnv, mcpFiles) ←
    host.setupMcp (runHome (m := m) session) mcp opts.model opts.systemPrompt
  -- Carried to wherever the agent runs, for the same reason as on the queued path: this file
  -- holds the address of the tools, and it was written here.
  provideFiles session mcpFiles
  if let some k := kleis then provideFiles session k.files
  -- Capped for the same reason as everywhere else: it is one `execve` argument, and the limit
  -- belongs to `execve` rather than to any one caller.
  let systemPrompt ← opts.systemPrompt.mapM (capPromptArg "system prompt")
  let opts := { opts with
    mcpContext, systemPrompt
    -- One list, not two. The sandbox grant and the `--plugin-dir` flag have to name the same
    -- directories: granted but not passed and the agent silently runs with no plugins and no
    -- skills; passed but not granted and landrun denies the read. Whatever the caller put in
    -- `opts.pluginDirs` is replaced for that reason — the parameter is the one that also
    -- reaches the sandbox. Memory dirs reach the agent as plugin dirs, as on every other path.
    pluginDirs := pluginDirs ++ memoryDirs }
  let some agentArgs := agentDef.buildStreamArgs opts | do
    host.cleanup mcpContext
    return none
  let thinkingArgs ← thinkingArgsFor agentDef thinkingDisplay
  let spec : RunSpec :=
    { specFor agentDef repoPath mcp ghToken agentEnv extraEnv pluginDirs memoryDirs readOnly
        extraPorts additionalPaths kleis (mcpFiles := mcpFiles) with
      args  := thinkingArgs ++ agentArgs
      -- The mode that keeps stdin open: a turn is a line written to it, and closing it is how the
      -- conversation ends.
      stdio := .stream }
  if debug then
    logLine (← describeRun session spec)
  -- Cleaned up on the way out of a failed start — a missing `landrun`, an unreachable cluster, a
  -- clone that vanished — which would otherwise leave the backend's temp MCP config behind, one
  -- per attempt.
  let run ← try startRun session spec
    catch e : IO.Error =>
      host.cleanup mcpContext
      throwThe IO.Error e
  return some (run, mcpContext)

/-- Read a streaming run's output until the run closes it: each event on stdout handed to
    `onEvent`, in the order the agent emitted them (one line can carry several), and each line on
    stderr to `onStderr`.

    A throw from `onEvent` loses that event and nothing else. Nothing else drains the run's output,
    so an agent whose output is no longer read stops working — and since whether it has exited is
    asked of the run, not of this loop, it would do so with nothing reporting it. One event is
    worth losing; the session is not. -/
def pumpEvents [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m] [MonadSandbox m]
    (agentDef : AgentDef) (run : MonadSandbox.Run m) (debug : Bool)
    (onEvent : StreamFormat.Event → m Unit) (onStderr : String → m Unit) : m Unit := do
  repeat
    let some (stream, line) ← runOutput run | break
    match stream with
    | .stderr => onStderr line
    | .stdout =>
      if debug then
        logLine s!"[raw] {line.trimAscii}"
      let size := (agentDef.contextTokens line).toArray.map StreamFormat.Event.contextSize
      for event in agentDef.parseOutputLine line ++ size do
        try onEvent event
        catch e : IO.Error => logLine s!"  [sandbox] dropped an event: {e}"

/-- Stop a run that has had its input closed, and wait for it.

    **`SIGTERM`, then poll.** Polling `tryWaitRun` rather than waiting for the output to end,
    because the output only ends when the agent closes it — precisely what a wedged agent will not
    do. An earlier version waited for the output first and then asked whether the process had
    gone, which made the escalation below unreachable by construction *and* let one stuck agent
    block the reaper for every session.

    **`SIGKILL`.** Reached after `shutdownGracePolls` polls 100 ms apart, for an agent that ignored
    the first two (closing its input is the first). On a backend that runs the agent elsewhere the
    second is also what releases what was holding it. -/
def shutdownRun [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadSandbox m]
    (run : MonadSandbox.Run m) : m Unit := do
  try terminateRun run catch _ : IO.Error => pure ()
  let mut gone := false
  for _ in List.range shutdownGracePolls do
    if (← tryWaitRun run).isSome then
      gone := true
      break
    sleepMs 100
  unless gone do
    try killRun run catch _ : IO.Error => pure ()
  let _ ← try waitRun run catch _ : IO.Error => pure (0 : UInt32)

/-- A live agent process: turns go in, events come out, and it stays up in between. -/
structure StreamingSession where
  /-- The environment it runs in. -/
  private session : Exec.Session
  /-- The run, whatever is running it: a process here, an exec into a pod elsewhere. What this
      needs of it — a stream in, two streams out, and a way to ask it to stop and then insist — is
      exactly what a run in `MonadSandbox` is.

      Its stdin is `none` once closed. A handle closes when its last reference drops, and a `Child`
      holds one of its own — so while the child owned this handle nothing could deliver EOF,
      however hard it tried. `Handle.ofStreamChild` takes it off the child at launch, which is what
      makes dropping it the last reference; EOF is how a CLI reading turns from a pipe is told
      there are no more. -/
  private run : Process.ProcessIO
  /-- Serialises writes to stdin, and the close in `shutdown` against them. Two turns posted at
      once — one from the CLI, one from a dashboard — would otherwise interleave halfway
      through a JSON line and give the agent neither of them. -/
  private stdinLock : Std.BaseMutex
  /-- The last `maxStderrChars` the process has said on stderr. -/
  private stderrRef : IO.Ref String
  /-- Set once `shutdown` has run, so a second call is a no-op rather than a second `cleanup`. -/
  private closed : IO.Ref Bool
  /-- The task reading the run's output (`pumpEvents`). It finishes when the agent closes it.

      Deliberately *not* what `hasExited` reads: this task can also end because reading failed,
      which says nothing about the process. -/
  pump : _root_.Task (Except IO.Error Unit)
  /-- Handed back to `AgentDef.cleanup` at teardown. -/
  mcpContext : String
  private agentDef : AgentDef

namespace StreamingSession

/-- Write one line to the agent's stdin, under the lock. -/
def sendLine (s : StreamingSession) (line : String) : IO Unit := do
  s.stdinLock.lock
  try
    match ← s.run.stdin.get with
    | none   => throw (.userError "the agent's input is closed")
    | some h => h.putStrLn line; h.flush
  finally s.stdinLock.unlock

/-- The tail of what the agent has written to stderr.

    Cumulative across turns, not per turn: it is a diagnostic string for a caller reporting why
    a session died, and nothing should decide a *turn's* outcome from it. -/
def stderrSoFar (s : StreamingSession) : IO String := s.stderrRef.get

/-- Whether the agent process has exited.

    Asks the process, not the pump. The pump also ends when reading fails, and reading that as
    "the agent is gone" would have the daemon kill a healthy session mid-conversation. -/
def hasExited (s : StreamingSession) : IO Bool :=
  return (← s.run.tryWait).isSome

/-- Stop the process and release what the backend set up for it.

    **Close stdin** first, under the lock: that is the graceful ending, since a CLI reading turns
    from a pipe stops when the pipe does. It is also the only step that works on an agent which is
    ignoring signals. Then `shutdownRun`: `SIGTERM`, a grace, `SIGKILL`. -/
def shutdown (s : StreamingSession) : IO Unit := do
  if ← s.closed.modifyGet (fun c => (c, true)) then return
  s.stdinLock.lock
  try s.run.stdin.set none finally s.stdinLock.unlock
  withSession s.session (shutdownRun (m := SandboxT IO) s.run)
  s.agentDef.cleanup s.mcpContext

end StreamingSession

/-- Launch the agent in bidirectional streaming mode and hand back the live process
    (`startStreaming`), with its output read on a thread of its own (`pumpEvents`).

    Answers `none` when the backend has no streaming mode — the caller is expected to say so
    rather than quietly launch something else. -/
def launchStreaming (agentDef : AgentDef) (repoPath : System.FilePath)
    (serverPort : UInt16) (ghToken : String)
    (opts : StreamOptions)
    (onEvent : StreamFormat.Event → IO Unit)
    (debug : Bool := false)
    (extraEnv : Array (String × Option String) := #[])
    (pluginDirs : Array String := #[])
    (memoryDirs : Array String := #[])
    (readOnly : Bool := false)
    (extraPorts : Array Nat := #[])
    (additionalPaths : SandboxPaths := {})
    -- The environment the session's agent lives in, held for as long as the conversation is.
    (session : Exec.Session := Exec.Landrun.session)
    -- Secret the agent presents to the MCP server, when the server had to listen off loopback.
    (mcpToken : Option String := none)
    -- How the agent reaches GitHub when kleis holds the credentials; see `Orchestra.Kleis`.
    (kleis : Option Kleis.Launch := none)
    -- How the model's thinking is shown in the trace; see `launchAgent`.
    (thinkingDisplay : Option String := none) : IO (Option StreamingSession) := do
  let some (run, mcpContext) ← withSession session <|
      startStreaming (m := SandboxT IO) (AgentHost.io agentDef none none) session agentDef repoPath
        serverPort ghToken opts debug extraEnv pluginDirs memoryDirs readOnly extraPorts
        additionalPaths mcpToken kleis thinkingDisplay
    | return none
  -- A streaming session needs all three: turns go in, events come out, and a death rattle comes
  -- out beside them. A backend that cannot supply one says so here rather than handing back a
  -- session that silently never speaks.
  let refuse (why : String) : IO Unit := do
    run.kill; agentDef.cleanup mcpContext
    throw (IO.userError why)
  if (← run.stdin.get).isNone then
    refuse "the execution backend gave this session no way to send it turns"
  unless run.hasStdout do
    refuse "the execution backend gave this session no output to read"
  unless run.hasStderr do
    refuse "the execution backend gave this session no stderr to read"
  let stderrRef ← IO.mkRef ""
  let pump ← IO.asTask (prio := .dedicated) <| withSession session <|
    pumpEvents (m := SandboxT IO) agentDef run debug (fun e => liftM (onEvent e)) fun line =>
      liftM (stderrRef.modify fun acc =>
        let acc := acc ++ line ++ "\n"
        if acc.length ≤ maxStderrChars then acc else (acc.takeEnd maxStderrChars).toString : IO Unit)
  return some {
    session, run, stderrRef, pump, mcpContext, agentDef
    stdinLock := ← Std.BaseMutex.new
    closed    := ← IO.mkRef false
  }

end Orchestra.Sandbox
