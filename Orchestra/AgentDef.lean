import Orchestra.StreamFormat
import Orchestra.Config
import Orchestra.Exec.Spec
import Lean.Data.Json

open Lean (Json)
open Orchestra.StreamFormat

namespace Orchestra

/-- Everything a bidirectional streaming invocation needs to know.

    A structure rather than eight more positional parameters, because that is what the two
    existing builders already cost to read: `buildArgs` takes six `Option String`s in a row, and
    which one is the system prompt is a matter of counting commas. Nothing here is shared with
    those two, so the new field can be spelled the better way without touching them. -/
structure StreamOptions where
  /-- The context string `setupMcp` returned — for most backends, the MCP config path. -/
  mcpContext : String
  pluginDirs : Array String := #[]
  subAgent : Option String := none
  model : Option String := none
  systemPrompt : Option String := none
  /-- Resume a session this backend created earlier. Set when a dead session is revived; the
      agent picks up the conversation rather than starting one. -/
  resume : Option String := none
  /-- Assign the session id up front rather than reading it back out of the stream.

      Worth doing because the alternative only works if the process lives long enough to say
      it: a crash before the first event leaves a session with no id, and so no way to resume
      the conversation it had already started. Ignored by a backend whose CLI cannot be told
      what to call a session. -/
  sessionId : Option String := none
  /-- Maximum spend, in USD, for the whole session — not for one turn. -/
  budget : Float := 20.0
  /-- Ask for partial message chunks as they arrive, for a client that renders text as it is
      typed. Off by default: it multiplies the volume of the transcript several times over. -/
  partialMessages : Bool := false

/-- A credential minted for one run of the agent, and handed to it as a file (`AgentDef.runCredential`).

    It lapses: `usableUntil` is the last moment, in epoch seconds, the run may still be relying on
    it. A run that outlives it is ended before then and continued with a fresh one
    (`Sandbox.runAgent`), since the agent does not read a replaced file. -/
structure RunCredential where
  /-- What the file holds. -/
  content : String
  /-- The epoch second by which the run has to be done with it. -/
  usableUntil : Int
  /-- The parts of `content` that are secret, taken out of every line of the run's log. -/
  secrets : List String := []

/-- Where a run's `RunCredential` goes (`AgentDef.installCredential`): paths to carry to the run,
    as `setupMcp` returns them, and files to write under the run's own home
    (`Exec.Session.putHomeFile`, path and content, readable by their owner only), which reach a
    pod without passing through a file on this machine. -/
structure CredentialFiles where
  grants : Array Exec.PathGrant := #[]
  homeFiles : Array (String × String) := #[]

/-- Describes how to invoke and communicate with a specific coding agent backend. -/
structure AgentDef where
  /-- The executable name (e.g., "claude"). -/
  command : String
  /-- Filesystem paths the agent needs inside the sandbox. -/
  sandboxPaths : SandboxPaths
  /-- Set up agent-specific infrastructure before launch (e.g., write MCP config files).
      Receives the address the agent should reach the MCP server at, an optional model override,
      and an optional appended system prompt. Returns a context string (passed to buildArgs,
      extractSessionId, and cleanup), any extra sandbox env vars, and the paths it wrote.

      The address is an `Exec.McpEndpoint`, not a port, because where the server is depends on
      where the agent is: loopback while it runs on this machine, something routable as soon as an
      execution backend moves it. A backend that hard-codes `127.0.0.1` here fails silently when
      that happens — the agent starts, finds no tools, and does the task without them.

      The third component exists for the same reason, one step further on. Getting the *address*
      right is no help if the *file* holding it is on the wrong machine: everything here writes to
      the daemon's `/tmp` or the daemon's `$HOME`, which for a backend that runs the agent
      elsewhere is neither the agent's `/tmp` nor its `$HOME`. Every path written has to be
      declared here — as an `.orchestra` grant, home-scoped when it was written under `$HOME` — so
      that `Exec.Session.provide` can carry it to wherever the agent actually is. The failure of
      omitting one is silent in the same way: an agent with no tools that does the task anyway.

      The first argument is the run's own home where the agent runs, for an execution backend that
      gives each run one (`Exec.Session.agentHome`), and `none` where every run shares this
      machine's `$HOME`. A backend whose CLI reads its configuration from one fixed path in the
      home must not write that path in a shared home — a second task's run would read it — and
      can in a home of the run's own. -/
  setupMcp : (agentHome : Option System.FilePath) → Exec.McpEndpoint → Option String → Option String
           → IO (String × Array (String × Option String) × Array Exec.PathGrant)
  /-- Build command-line args for a specific invocation.
      Receives: context string from setupMcp, plugin directories, sub-agent name,
      model override, appended system prompt, session ID to resume, budget in USD,
      and the user prompt. -/
  buildArgs : String → Array String → Option String → Option String → Option String → Option String → Float → String
            → Array String
  /-- Build command-line args for an interactive (TUI) invocation.
      Same parameters as `buildArgs` minus the prompt; omits headless-only flags
      like `--print` and `--output-format=stream-json`. -/
  buildInteractiveArgs : String → Array String → Option String → Option String → Option String → Option String → Float
                       → Array String
  /-- Build command-line args for a **bidirectional streaming** invocation: one process that
      reads user turns from stdin as they arrive and streams its events on stdout, rather than
      one process per prompt.

      `none` — the default — for a backend whose CLI has no such mode. That is not a detail to
      paper over: a caller that asks such a backend to host an interactive session is told so
      and refused, rather than silently given something else. -/
  buildStreamArgs : StreamOptions → Option (Array String) := fun _ => none
  /-- Extra command-line args that hold the run to a *goal*: a condition the agent must not stop
      before it satisfies, judged by a second model call rather than by the agent itself.

      Receives the goal condition on its own — never the task prompt, which carries the issue
      body and its whole comment thread and would make the judge's job unanswerable.

      `none` for a backend whose CLI has no such mechanism. The caller
      (`Sandbox.launchAgent`) then says so once and runs without a goal, rather than passing a
      flag the backend would reject. -/
  goalArgs : String → Option (Array String) := fun _ => none
  /-- Extra command-line args that ask for the model's thinking to be shown in the given display
      (`AgentAuthConfig.thinkingDisplay`) — for Claude Code, `--thinking-display <display>`.

      Only ever added when configured. The flag is recent and hidden, the CLI that runs the agent
      is not pinned, and an older CLI rejects an option it does not know — so passed
      unconditionally, it would fail every run at spawn on whichever machine updates last.

      `none` for a backend with no such option; the caller says so and runs without it. -/
  thinkingDisplayArgs : String → Option (Array String) := fun _ => none
  /-- Extra command-line args that set the attribution the agent appends to the pull requests
      and commits it writes (`AttributionConfig`) — for Claude Code, its `attribution` setting
      through `--settings`.

      `none` for a backend whose CLI has no such setting; that run then carries no banner. -/
  attributionArgs : Attribution → Option (Array String) := fun _ => none
  /-- Parse one line of the agent's stdout stream output into the events it carries.

      An array because one line is not one event: an assistant message carries a list of content
      items, and rendering only one of them loses the rest. An empty array is a line with
      nothing to show — one that does not parse, or one that is deliberately suppressed. -/
  parseOutputLine : String → Array Event
  /-- Try to extract the session ID after the run.
      Used for agents that don't emit the session ID in the output stream.
      Receives the context string from setupMcp. -/
  extractSessionId : String → IO (Option String)
  /-- Clean up any resources created by setupMcp. -/
  cleanup : String → IO Unit
  /-- Return true if the agent exited because it hit a usage/quota limit.
      Receives the process exit code and the full stderr content. -/
  isUsageLimitError : UInt32 → String → Bool
  /-- Map an authentication source to environment variable names for this backend.
      Called to determine which environment variables to inject when a specific auth source is selected.
      Authentication kinds not supported by the backend produce an empty array. -/
  envVarsOfAuthSource : AuthSource → Array (String × String)
  /-- A credential each run on `src` is given as a file of its own, minted for it before it starts
      and again for each continuation (`RunCredential`); `none` for a source whose credential is
      an environment variable (`envVarsOfAuthSource`), which is every source of every backend but
      agy's Google sign-in. With `true` (`force`), the one handed out last stopped working
      before it should have, and the source is to be renewed whatever it says about its own
      expiry. -/
  runCredential : AuthSource → Option (Bool → IO RunCredential) := fun _ => none
  /-- Put `cred` where the run finds it: in the run's context `ctx` (`setupMcp`'s), with
      `agentHome` as `setupMcp` was given it. Returns what to carry to the run or write in its
      home (`CredentialFiles`). -/
  installCredential : (ctx : String) → (agentHome : Option System.FilePath) → RunCredential →
      IO CredentialFiles := fun _ _ _ => pure {}
  /-- Whether a run that ended with this output (stderr and the result's text) stopped because
      its `RunCredential` had lapsed, which is a run to continue with a fresh one, not a failure. -/
  credentialLapsed : String → Bool := fun _ => false
  /-- Whether two tasks on this backend may run at the same time in one daemon.

      False for backends whose CLI keeps per-run state at a fixed, process-global location —
      a hard-coded port, or a config file under `$HOME` that `setupMcp` overwrites and
      `cleanup` restores. Two concurrent runs then read each other's configuration, so an
      agent can end up talking to another task's MCP server and acting on its repository and
      issue. The queue daemon runs such backends exclusively; see `Main.queueStartHandler`. -/
  parallelSafe : Bool := true

namespace AgentDef

/-- Case-insensitive substring check. -/
def containsCI (haystack needle : String) : Bool :=
  (haystack.toLower.splitOn needle.toLower).length > 1

/-- Whether `s` (lowercased) says "you've hit your … limit" the way Claude Code reports a spent
    subscription window: `"You've hit your session limit · resets 1:20pm (UTC)"`,
    `"You've hit your weekly limit"`, `"You've hit your Opus limit"`, `"You've hit your limit"`.

    Anchored on the whole sentence shape rather than on `"hit your"`, which ordinary prose uses
    ("you've hit your target"): the words between `"hit your"` and `"limit"` must be at most three,
    and plain — letters, digits, `.` and `-`, so a model name with a version fits and a clause that
    happens to mention a limit further on ("you've hit your stride; the limit lemma …") does not. -/
def saysHitYourLimit (s : String) : Bool :=
  ["you've hit your ", "you’ve hit your ", "you have hit your "].any fun pre =>
    (s.splitOn pre).drop 1 |>.any fun rest =>
      -- The leading space lets an empty qualifier ("you've hit your limit") match too.
      match (" " ++ String.ofList (rest.toList.take 40)).splitOn " limit" with
      | qual :: _ :: _ =>
        let words := (qual.splitOn " ").filter (!·.isEmpty)
        words.length ≤ 3 && qual.all fun c => c.isAlphanum || c == ' ' || c == '.' || c == '-'
      | _ => false

/-- Shared usage-limit detection patterns used by all backends.

    Matched against the agent's stderr *and* the text of its final result event, because the two
    backends differ in where they say it: an API-key run reports the 429 on stderr, while a
    subscription run reports it through the output stream as a result the CLI marks as an error
    (`"You've reached your Fable 5 limit."`). Reading only one of the two misses half the cases.

    The patterns are deliberately phrase-level rather than word-level. `"limit"` alone would fire
    on an agent that merely discussed a rate limiter; each phrase here is one a provider writes
    and ordinary output does not. -/
def stdUsageLimitError (exitCode : UInt32) (output : String) : Bool :=
  exitCode != 0 && (
    let s := output.toLower
    containsCI s "usage limit" ||
    containsCI s "rate_limit_error" ||
    containsCI s "rate limit exceeded" ||
    containsCI s "reached your" ||
    containsCI s "limit reached" ||
    containsCI s "exceed your" ||
    containsCI s "exceeded your" ||
    containsCI s "insufficient credits" ||
    containsCI s "credit balance" ||
    saysHitYourLimit s)

end AgentDef

end Orchestra
