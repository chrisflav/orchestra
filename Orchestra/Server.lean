import Lean.Data.Json
import Std.Internal.UV.TCP
import Std.Net
import Orchestra.Config
import Orchestra.Effects.GitHubApp
import Orchestra.Effects.GitHubPat
import Orchestra.Effects.Logger
import Orchestra.GitHub
import Orchestra.QueueTaskTool
import Orchestra.ReadTaskLogTool
import Orchestra.Resident.CancelTaskTool
import Orchestra.Secret
import Orchestra.Utils.Files

open Lean (Json)
open Std.Net
open Std.Internal.UV.TCP

namespace Orchestra.Server

/-- Mutable state for the server, shared with request handlers. -/
structure State where
  /-- Repositories the running task works on, or `none` for a repository-independent task.

      Every tool that names a repository — `create_pr`, `merge_pr`, `label_issue`, `comment`,
      `get_pr_comments` — is withheld when this is `none`, both from `tools/list` and from
      `evalToolCall`, since there is no repository for them to act on. What is left is what such a
      task is for: the typed task input/output and `queue_task`. -/
  repo : Option RepoPair
  /-- Optional tools enabled for this run.
      Always-available tools (health, refresh_token, get_pr_comments) are never in this list.
      The names this server itself understands are `"create_pr"`, `"merge_pr"`, `"label_issue"`,
      `"comment"` and `"create_repository"` (see `optionalToolDefs`). -/
  allowedTools : List String
  appId : Nat
  privateKeyPath : String
  /-- Installation the App mints tokens from. `none` when the running task has no repository and
      the config named no installation of its own, so there is no installation to pick — the
      `refresh_token` tool is then not offered. -/
  installationId : Option Nat
  /-- What a token minted from `installationId` for the task is narrowed to: a read-only task's
      fork, read (`TaskRunner.TaskGitHubAuth.runScope`). `none` mints at the installation's
      scope. -/
  tokenScope : Option TokenScope := none
  /-- The personal access token for this server's `repo`, already resolved by
      `AppConfig.patFor` at construction — a server serves one task, and a task one repository,
      so there is nothing left to choose between here. Empty means no source covered the
      repository and `github.pat` is unset; the tools that need one say so and decline. -/
  pat : String
  /-- Input type of the current task. When not `.unit`, the `get_task_input` tool is exposed. -/
  inputType : ResultType := .unit
  /-- Output type of the current task. When not `.unit`, the `submit_task_output` tool is exposed. -/
  outputType : ResultType := .unit
  /-- The task input serialized as JSON. `none` when `inputType = .unit`. -/
  inputJson : Option Json := none
  /-- Mutable cell where the agent stores its typed output via `submit_task_output`. -/
  outputRef : Option (IO.Ref (Option Json)) := none
  /-- Issue or PR number this task was launched from. Required for the `comment` tool. -/
  issueNumber : Option Nat := none
  /-- Orchestra task ID, recorded as who queued a task `queue_task` puts on the queue. -/
  taskId : Option String := none
  /-- What this task may put on the queue itself (`Orchestra.Spawn`). `none` — the ordinary
      case — is what keeps `queue_task` out of `tools/list` and out of `evalToolCall` alike.

      Not a member of `allowedTools`: a tool whose entire safety is that somebody wrote down its
      bounds should not have a second way to be switched on that carries none of them. -/
  spawnPolicy : Option SpawnPolicy := none
  /-- The running task's own backend, model, repository and tools, which is what every field the
      agent omits in a `queue_task` call inherits. -/
  spawnContext : SpawnContext := {}
  /-- Hook that puts an approved spawn on the queue. Plumbed to
      `QueueTaskTool.Env.enqueueTask`. -/
  enqueueTask : Option (ResolvedSpawn → String → IO (Except String (String × String))) := none
  /-- Who a `queue_task` call is recorded as queued by, for a session that is not a task: a
      resident (`Orchestra.Interactive`). A task is its own `taskId`. -/
  spawnerId : Option String := none
  /-- How a resident's `read_task_log` call is answered: a hook that already knows which resident
      the session is (`ReadTaskLogTool.eval`). `none` for every task, and for every session that is
      not a resident's. -/
  readTaskLog : Option (ReadTaskLogTool.Request → IO (Except String String)) := none
  /-- Labels to apply automatically to every PR created via `create_pr`.
      Missing labels are created on the target repository before the PR is opened. -/
  prLabels : List String := []
  /-- Secret a client must send as its first line before anything it says is acted on.

      `none` — the default, and what every loopback run uses — means no line is expected and the
      protocol is exactly what it was. It is set when the agent runs somewhere that had to be let
      in over a network (see `Exec.Exposure`), because this server hands out the PAT's authority:
      it opens pull requests, posts comments and merges. Whoever can talk to it can do those
      things as the person who configured it. -/
  authToken : Option String := none
  /-- The organisation `create_repository` creates repositories in: `default_organization` from
      the config, the same org tasks are forked into.

      Deliberately the only destination the tool offers. An agent that could name the owner could
      create repositories anywhere the App is installed, including under the accounts it is
      working on; the configured fork org is the one place the operator has already agreed is
      orchestra's to write to. `none` — no `default_organization` — means the tool has nowhere to
      create anything and refuses. -/
  defaultOrganization : Option String := none
  /-- The kleis proxy this task reaches GitHub through, when one is configured.

      With it the GitHub tools are not offered: the agent opens pull requests, comments and
      merges with `gh api` itself, through the proxy, and what it may do is decided by the
      grants in kleis against its own token rather than by which of these tools it was given.
      The tools would otherwise be a second way to do the same things past the grants, on
      credentials the grants never see spent. Creating a repository is among them: the token says
      the task may (`task_tool("create_repository")`, `task_org`), and kleis lets the token that
      created a repository push to it. -/
  kleis : Option KleisConfig := none
  /-- The resident this server's session is, and how its own tools — `watch`, `unwatch`,
      `list_watches` (`docs/design/resident-sessions.md` §6), `schedule`, `unschedule`,
      `list_schedules` (§16) — are served: given the tool and its
      arguments, the text the agent is shown or why the call was refused. `none` for every
      session and task that is not a resident, which is what keeps the tools out of
      `tools/list` and refused by `evalToolCall`. A hook, so this module need not know feeds. -/
  residentTools : Option (String × (String → Json → IO (Except String String))) := none
  /-- Whether a resident is offered its watch and schedule tools. `false` for a resident with an
      API client (`ApiClient.resident`): it manages its watches and schedules with the
      `orchestra` CLI instead, through that client, and `refresh_kleis_token` is all that is left
      of its own tools. -/
  residentWatchTools : Bool := true
  /-- Whether the resident may cancel tasks, whoever queued them (`cancel_any_task`), and so is offered
      `cancel_task`, served by `residentTools`: with an API client too, which reaches its own entries only.
      An action, run at each call and each `tools/list`, so that a right taken away is gone at once. -/
  residentCancelsAnyTask : IO Bool := pure false


/-! ## Across a daemon restart

A task whose agent outlives the daemon (`Exec.Runner`) keeps talking to the same address after a
restart: its MCP client is a relay that dials the server again when the connection drops
(`McpEndpoint.relayScript`), with the token it was given at launch. So the next daemon serves the
task on the **same port with the same token** (`start`'s `exactPort`, `TaskRunner`), and two things
here keep that working:

* the ports of tasks about to be picked up are set aside before any new task can be handed one
  (`reservePorts`), since a range (`mcp_ports`) is shared by every task the daemon runs;
* a daemon handing its tasks over stops running tool calls, answers each new one at once with an
  error that says to try again shortly, and waits for the ones already running to finish
  (`beginHandOff`, `toolCallsInFlight`) — a call the old server had started and never answered
  would otherwise leave the agent waiting on a reply that cannot come. -/

/-- Ports a task this daemon is picking up again is going to ask for by number, kept out of the
    range search until it has. -/
initialize reservedPortsRef : IO.Ref (Std.HashSet UInt16) ← IO.mkRef {}

/-- Keep `ports` for the tasks that will ask for them by number. -/
def reservePorts (ports : Array UInt16) : IO Unit :=
  reservedPortsRef.modify fun s => ports.foldl (·.insert ·) s

/-- Give a reserved port back to the range: its task has its server, or will never ask. -/
def releasePort (port : UInt16) : IO Unit :=
  reservedPortsRef.modify (·.erase port)

/-- Set once the daemon has decided to hand its tasks over. -/
initialize handOffRef : IO.Ref Bool ← IO.mkRef false

/-- Tool calls being run right now, across every task's server. -/
initialize inFlightRef : IO.Ref Nat ← IO.mkRef 0

/-- Stop running tool calls: every one that arrives from now on is answered with an error saying
    the daemon is restarting (`handOffReply`), and nothing is started that the exit could cut off
    half way. -/
def beginHandOff : IO Unit := handOffRef.set true

/-- How many tool calls are still being run, for a hand-off waiting until there are none. -/
def toolCallsInFlight : IO Nat := inFlightRef.get

/-- What a tool call that arrives during a hand-off is told. An error result rather than a
    JSON-RPC error, so the agent reads it as the tool's answer and can act on it. -/
def handOffReply : String :=
  "orchestra is restarting, so this tool call was not run. Your tools come back by themselves \
in a minute or two: try the call again then. Nothing else about your task is affected."

private def log (msg : String) : IO Unit := do
  let err ← IO.getStderr
  -- Escaped: most of what is logged here is an agent's tool arguments.
  err.putStrLn s!"[mcp] {Utils.escapeForLog msg}"
  err.flush

-- JSON-RPC helpers

private def jsonrpcResult (id : Json) (result : Json) : Json :=
  Json.mkObj [("jsonrpc", "2.0"), ("id", id), ("result", result)]

private def jsonrpcError (id : Json) (code : Int) (msg : String) : Json :=
  Json.mkObj [
    ("jsonrpc", "2.0"),
    ("id", id),
    ("error", Json.mkObj [("code", .num ⟨code, 0⟩), ("message", .str msg)])
  ]

private def toolContent (text : String) (isError : Bool := false) : Json :=
  Json.mkObj [
    ("content", .arr #[Json.mkObj [("type", "text"), ("text", .str text)]]),
    ("isError", isError)
  ]

private def initializeResult : Json :=
  Json.mkObj [
    ("protocolVersion", "2024-11-05"),
    ("capabilities", Json.mkObj [("tools", Json.mkObj [])]),
    ("serverInfo", Json.mkObj [("name", "agent"), ("version", "0.1.0")])
  ]

private def healthToolDef : Json :=
  Json.mkObj [
    ("name", "health"),
    ("description", "Check that the agent MCP server is running."),
    ("inputSchema", Json.mkObj [("type", "object"), ("properties", Json.mkObj [])])
  ]

private def refreshTokenToolDef : Json :=
  Json.mkObj [
    ("name", "refresh_token"),
    ("description", "Mint a fresh GitHub App installation token and return it. \
Export it as GH_TOKEN to use it; it is not applied to the gh CLI for you, because other \
tasks may be running in the same daemon and share that configuration."),
    ("inputSchema", Json.mkObj [("type", "object"), ("properties", Json.mkObj [])])
  ]

private def getPrCommentsToolDef : Json :=
  Json.mkObj [
    ("name", "get_pr_comments"),
    ("description", "Fetch review comments on a pull request from the upstream repository."),
    ("inputSchema", Json.mkObj [
      ("type", "object"),
      ("properties", Json.mkObj [
        ("pr_number", Json.mkObj [
          ("type", "integer"),
          ("description", "Pull request number.")
        ]),
        ("unresolved_only", Json.mkObj [
          ("type", "boolean"),
          ("description", "Only show unresolved conversations (default: false).")
        ]),
        ("exclude_outdated", Json.mkObj [
          ("type", "boolean"),
          ("description", "Exclude outdated comments (default: false).")
        ])
      ]),
      ("required", .arr #["pr_number"])
    ])
  ]

/-- The tools every task gets without asking — as far as it has what they need.

    `refresh_token` mints from an installation, `get_pr_comments` reads a pull request on the
    upstream: neither exists for a repository-independent task, so neither is offered to one.
    Listing a tool that can only answer "this task has no repository" would spend an agent's
    turn to tell it something the tool list already says. -/
private def alwaysAvailableTools (state : State) : Array Json :=
  #[healthToolDef]
    ++ (if state.installationId.isSome && state.kleis.isNone then #[refreshTokenToolDef] else #[])
    ++ (if state.repo.isSome && state.kleis.isNone then #[getPrCommentsToolDef] else #[])

/-- The tools kleis replaces: with a proxy configured the agent does these with `gh api`, and
    the grants decide what it may do. `toolsList` withholds them and `evalToolCall` refuses them. -/
def kleisReplacedTools : List String :=
  ["refresh_token", "get_pr_comments", "create_pr", "merge_pr", "label_issue", "comment",
   "create_repository"]

/-- Optional tools that act on a repository, and are therefore never granted to a
    repository-independent task.

    Only the *optional* ones: `get_pr_comments` and `refresh_token` need a repository and an
    installation too, but no task asks for them by name — `alwaysAvailableTools` is what withholds
    those. `create_repository` is deliberately absent: it creates a repository in
    `default_organization` rather than acting on one the task named, which is exactly the kind of
    thing meta-work does. -/
def repoScopedTools : List String := ["create_pr", "merge_pr", "label_issue", "comment"]

/-- Drop the tools that act on a repository from a repository-independent run's tool list, naming
    each one it removes.

    Loud rather than silent: a task file or a `--tools` flag that asks for `create_pr` and names no
    repository has said two contradictory things, and the one that wins decides whether the run can
    deliver anything at all. `evalToolCall` refuses these calls as well — this is what keeps them
    out of the tool list the agent plans against in the first place.

    `warn := false` for a caller whose list was never a request for these in particular:
    `--tools all` asks for whatever is going and has no opinion about what that includes, so
    naming what it does not get is noise on every repository-independent session. -/
def withoutRepoScopedTools [Monad m] [MonadLogger m] (repo : Option RepoPair) (tools : List String)
    (warn : Bool := true) : m (List String) := do
  if repo.isSome then return tools
  let (dropped, kept) := tools.partition repoScopedTools.contains
  if warn && !dropped.isEmpty then
    logLine s!"  Warning: this run has no repository, so {", ".intercalate dropped} \
{if dropped.length == 1 then "is" else "are"} not granted — there is no repository to act on."
  return kept

private def optionalToolDefs : List (String × Json) := [
  ("create_pr", Json.mkObj [
    ("name", "create_pr"),
    ("description",
      "Create a pull request. By default the PR is opened on the upstream " ++
      "repository (cross-repo, head=fork-owner:branch, authenticated by the " ++
      "configured PAT). Set target=\"fork\" to open the PR on the fork " ++
      "repository instead — same-repo head, authenticated by a freshly-minted " ++
      "GitHub App installation token, no PAT required."),
    ("inputSchema", Json.mkObj [
      ("type", "object"),
      ("properties", Json.mkObj [
        ("title", Json.mkObj [("type", "string")]),
        ("body", Json.mkObj [("type", "string")]),
        ("head", Json.mkObj [
          ("type", "string"),
          ("description", "Branch name in the fork.")
        ]),
        ("base", Json.mkObj [("type", "string")]),
        ("target", Json.mkObj [
          ("type", "string"),
          ("enum", Json.arr #["upstream", "fork"]),
          ("description",
            "Where to open the PR. \"upstream\" (default) targets " ++
            "the task's upstream via PAT; \"fork\" targets its fork via the " ++
            "GitHub App installation token.")
        ])
      ]),
      ("required", .arr #["head"])
    ])
  ]),
  ("merge_pr", Json.mkObj [
    ("name", "merge_pr"),
    ("description",
      "Merge a pull request on the upstream repository. Squash-merges it and deletes the head " ++
      "branch by default; pass merge_method and " ++
      "delete_branch to change that.\n\n" ++
      "Refuses, with the reason, when the pull request is already merged, closed, still a " ++
      "draft, in conflict with its base branch, or held back by branch protection (a missing " ++
      "review or a failing required check). Report that reason back rather than calling again — " ++
      "none of those clear up by retrying."),
    ("inputSchema", Json.mkObj [
      ("type", "object"),
      ("properties", Json.mkObj [
        ("pr_number", Json.mkObj [
          ("type", "integer"),
          ("description", "Pull request number on the upstream repository.")
        ]),
        ("merge_method", Json.mkObj [
          ("type", "string"),
          ("enum", Json.arr #["merge", "squash", "rebase"]),
          ("description", "How to merge (default: squash).")
        ]),
        ("delete_branch", Json.mkObj [
          ("type", "boolean"),
          ("description", "Delete the head branch after merging (default: true).")
        ])
      ]),
      ("required", .arr #["pr_number"])
    ])
  ]),
  ("label_issue", Json.mkObj [
    ("name", "label_issue"),
    ("description",
      "Add and remove labels on an issue or pull request of the upstream repository — the " ++
      "triage tool. Give the number and at least one label in add or remove; both may be " ++
      "given at once.\n\n" ++
      "Only labels the repository already defines can be applied: an unknown name is refused " ++
      "with the list of labels that do exist, rather than inventing one. Names are matched " ++
      "case-insensitively. An addition the issue already carries and a removal it does not are " ++
      "reported and skipped, so a repeated call changes nothing.\n\n" ++
      "Any issue or pull request may be labelled, not only the one this task was launched " ++
      "from — unlike comment."),
    ("inputSchema", Json.mkObj [
      ("type", "object"),
      ("properties", Json.mkObj [
        ("issue_number", Json.mkObj [
          ("type", "integer"),
          ("description",
            "Issue or pull request number on the upstream repository (they share one numbering).")
        ]),
        ("add", Json.mkObj [
          ("type", "array"),
          ("items", Json.mkObj [("type", "string")]),
          ("description", "Labels to add. Must already exist on the repository.")
        ]),
        ("remove", Json.mkObj [
          ("type", "array"),
          ("items", Json.mkObj [("type", "string")]),
          ("description", "Labels to remove.")
        ])
      ]),
      ("required", .arr #["issue_number"])
    ])
  ]),
  ("create_repository", Json.mkObj [
    ("name", "create_repository"),
    ("description",
      "Create a new GitHub repository in orchestra's configured organisation (the one tasks " ++
      "are forked into). Only `name` is required.\n\n" ++
      "The owner is not yours to choose: the repository is always created in that organisation, " ++
      "and the tool refuses when none is configured. It is created **private** unless you pass " ++
      "private=false, and with no commits unless you pass auto_init=true — an empty repository " ++
      "accepts a push of any history, whereas an auto-initialised one already has a README " ++
      "commit that a local history would have to be reconciled with.\n\n" ++
      "Not idempotent, unlike forking: a name the organisation already uses is refused rather " ++
      "than handed back, so nothing is pushed to a repository other than the one just made. " ++
      "Pick another name or work on the existing repository.\n\n" ++
      "The result carries a GitHub token that reaches the new repository and nothing else, and " ++
      "gives the push command to use it in. Do not export it as GH_TOKEN: that variable is what " ++
      "authenticates your work on the task's own fork, and this token cannot reach that. It " ++
      "expires in an hour, like every installation token."),
    ("inputSchema", Json.mkObj [
      ("type", "object"),
      ("properties", Json.mkObj [
        ("name", Json.mkObj [
          ("type", "string"),
          ("description",
            "Repository name, without an owner. Letters, digits, '-', '_' and '.' only.")
        ]),
        ("description", Json.mkObj [
          ("type", "string"),
          ("description", "Repository description (default: empty).")
        ]),
        ("private", Json.mkObj [
          ("type", "boolean"),
          ("description", "Create it private (default: true).")
        ]),
        ("auto_init", Json.mkObj [
          ("type", "boolean"),
          ("description",
            "Create an initial commit with a README (default: false, i.e. an empty repository).")
        ])
      ]),
      ("required", .arr #["name"])
    ])
  ]),
  ("comment", Json.mkObj [
    ("name", "comment"),
    ("description",
      "Post a comment on the issue or pull request this task was launched from.\n\n" ++
      "Four modes determined by the arguments provided:\n" ++
      "• Regular comment: provide only `body`.\n" ++
      "• Pull-request review: provide `body` and set `review` to true. " ++
        "Optionally include `inline_comments` — an array of `{path, line, body, side}` objects " ++
        "to attach inline comments to the review (COMMENT event, no approval/rejection).\n" ++
      "• Reply to an existing inline PR review comment: provide `body` and `reply_to_comment_id`.\n" ++
      "• New inline PR review comment on a specific file and line: provide `body`, `path`, and `line`.\n\n" ++
      "`review`, `reply_to_comment_id`, and `path`/`line` are mutually exclusive."),
    ("inputSchema", Json.mkObj [
      ("type", "object"),
      ("properties", Json.mkObj [
        ("body", Json.mkObj [
          ("type", "string"),
          ("description", "The comment text.")
        ]),
        ("review", Json.mkObj [
          ("type", "boolean"),
          ("description",
            "When true, post body as a pull-request review (COMMENT event) rather than a plain comment. " ++
            "Mutually exclusive with reply_to_comment_id and path/line.")
        ]),
        ("inline_comments", Json.mkObj [
          ("type", "array"),
          ("description",
            "Optional list of inline comments to include in the review (only valid with review=true). " ++
            "Each item must have path (string), line (integer), and body (string); " ++
            "side (\"LEFT\" or \"RIGHT\", default \"RIGHT\") is optional."),
          ("items", Json.mkObj [
            ("type", "object"),
            ("properties", Json.mkObj [
              ("path",  Json.mkObj [("type", "string")]),
              ("line",  Json.mkObj [("type", "integer")]),
              ("body",  Json.mkObj [("type", "string")]),
              ("side",  Json.mkObj [("type", "string"), ("enum", .arr #["LEFT", "RIGHT"])])
            ]),
            ("required", .arr #["path", "line", "body"])
          ])
        ]),
        ("reply_to_comment_id", Json.mkObj [
          ("type", "integer"),
          ("description",
            "ID of the inline PR review comment to reply to. " ++
            "Mutually exclusive with review, path and line.")
        ]),
        ("path", Json.mkObj [
          ("type", "string"),
          ("description",
            "File path for a new inline review comment. " ++
            "Required together with line. Mutually exclusive with review and reply_to_comment_id.")
        ]),
        ("line", Json.mkObj [
          ("type", "integer"),
          ("description",
            "Line number for a new inline review comment. " ++
            "Required together with path. Mutually exclusive with review and reply_to_comment_id.")
        ]),
        ("side", Json.mkObj [
          ("type", "string"),
          ("description",
            "Which side of the diff to comment on when creating a new inline review comment " ++
            "(default: RIGHT)."),
          ("enum", .arr #["LEFT", "RIGHT"])
        ])
      ]),
      ("required", .arr #["body"])
    ])
  ]),
]

private def ioToolDefs (inputType outputType : ResultType) : Array Json :=
  let inputTool := match inputType with
    | .unit => #[]
    | t => #[Json.mkObj [
        ("name", "get_task_input"),
        ("description", s!"Retrieve the input value for this task. \
The value is {t.toDescription}. \
JSON schema: {t.toJsonSchema.compress}"),
        ("inputSchema", Json.mkObj [("type", "object"), ("properties", Json.mkObj [])])
      ]]
  let outputTool := match outputType with
    | .unit => #[]
    | t => #[Json.mkObj [
        ("name", "submit_task_output"),
        ("description", s!"Submit the output value for this task. \
The value must be {t.toDescription}. \
JSON schema for the 'value' field: {t.toJsonSchema.compress}. \
Call this tool exactly once when the task is complete."),
        ("inputSchema", Json.mkObj [
          ("type", "object"),
          ("properties", Json.mkObj [
            ("value", t.toJsonSchema)
          ]),
          ("required", Json.arr #[.str "value"])
        ])
      ]]
  inputTool ++ outputTool

/-- The names of a resident's own tools. -/
def residentToolNames : List String :=
  ["watch", "unwatch", "list_watches", "schedule", "unschedule", "list_schedules",
   "refresh_kleis_token"]

/-- The names of a resident's schedule tools (`docs/design/resident-sessions.md` §16). -/
def scheduleToolNames : List String := ["schedule", "unschedule", "list_schedules"]

private def watchKeySchema : Json := Json.mkObj [
  ("type", "object"),
  ("description", "For Zulip: the stream, and the topic — without one, every topic in it."),
  ("properties", Json.mkObj [
    ("stream", Json.mkObj [("type", "string")]),
    ("topic", Json.mkObj [("type", "string")])]),
  ("required", .arr #["stream"])]

private def feedSchema : Json := Json.mkObj [("type", "string"),
  ("description", "The feed, by name (\"zulip\" unless it was named otherwise); may be left out \
when there is only one.")]

/-- A resident's tools (`docs/design/resident-sessions.md` §6): offered only to a resident. -/
def residentToolDefs : Array Json := #[
  Json.mkObj [
    ("name", "watch"),
    ("description", "Be told about every new message in a topic (or a whole stream) on one of \
your feeds, from now on — and, after a reconnect, about what arrived meanwhile. Refused for a \
private stream the bot is not subscribed to. Take watch requests only from trusted senders."),
    ("inputSchema", Json.mkObj [("type", "object"), ("properties", Json.mkObj [
      ("feed", feedSchema), ("key", watchKeySchema),
      ("until", Json.mkObj [("type", "string"), ("description",
        "When the watch lapses on its own: an instant (2026-11-01T00:00:00Z, or a date) or a \
span from now (90m, 12h, 3d, 2w). Leave out to watch until unwatch.")]),
      ("note", Json.mkObj [("type", "string"), ("description",
        "Why you are watching it, for yourself and for list_watches.")])]),
      ("required", .arr #["key"])])],
  Json.mkObj [
    ("name", "unwatch"),
    ("description", "Stop watching a topic or stream you watched."),
    ("inputSchema", Json.mkObj [("type", "object"), ("properties", Json.mkObj [
      ("feed", feedSchema), ("key", watchKeySchema)]), ("required", .arr #["key"])])],
  Json.mkObj [
    ("name", "list_watches"),
    ("description", "What you are watching, with notes and when each lapses."),
    ("inputSchema", Json.mkObj [("type", "object"), ("properties", Json.mkObj [
      ("feed", feedSchema)])])],
  Json.mkObj [
    ("name", "schedule"),
    ("description", "Schedule a wake-up: at the time you name, or on a cron expression, you are \
handed the prompt as a turn — woken if you are asleep. It survives restarts and resets of your \
session. Once with 'at', recurring with 'cron'. A run missed while you or orchestra were down is \
delivered once, late (or dropped with missed: skip); a run is not delivered again while the last \
one is still waiting for you."),
    ("inputSchema", Json.mkObj [("type", "object"), ("properties", Json.mkObj [
      ("at", Json.mkObj [("type", "string"), ("description",
        "Once: an instant (2026-12-10T09:00 in the time zone, or 2026-12-10T09:00:00Z) or a span \
from now (90m, 2h, 1d).")]),
      ("cron", Json.mkObj [("type", "string"), ("description",
        "Recurring: a five-field cron expression, minute hour day-of-month month day-of-week \
(\"0 9 * * 1-5\" is 09:00 on weekdays), or @hourly, @daily, @weekly, @monthly.")]),
      ("tz", Json.mkObj [("type", "string"), ("description",
        "The time zone 'cron' and a wall-clock 'at' are read in (Europe/Berlin); yours by default.")]),
      ("prompt", Json.mkObj [("type", "string"), ("description",
        "What you will be handed when it fires: write it for yourself, with what you need to act.")]),
      ("missed", Json.mkObj [("type", "string"), ("enum", .arr #["once", "skip"]),
        ("description", "A run nobody was there for: once (default, delivered late) or skip.")])]),
      ("required", .arr #["prompt"])])],
  Json.mkObj [
    ("name", "unschedule"),
    ("description", "Remove one of your scheduled wake-ups, by its id."),
    ("inputSchema", Json.mkObj [("type", "object"), ("properties", Json.mkObj [
      ("id", Json.mkObj [("type", "integer"), ("description", "The id list_schedules shows.")])]),
      ("required", .arr #["id"])])],
  Json.mkObj [
    ("name", "list_schedules"),
    ("description", "Your scheduled wake-ups: when each fires next, and what it says."),
    ("inputSchema", Json.mkObj [("type", "object"), ("properties", Json.mkObj [])])]]

/-- `refresh_kleis_token` (`docs/design/resident-sessions.md` §7.3): offered to a resident that
    reaches the network through kleis. -/
def refreshKleisTokenToolDef : Json := Json.mkObj [
  ("name", "refresh_kleis_token"),
  ("description", "Get a new kleis token for your shell commands, for a turn that runs long or a \
command refused with \"token expired\". Commands you start from now on use it; it answers when it \
expires and what it allows. Your session is restarted on a fresh token after this turn — you need \
not do anything for that."),
  ("inputSchema", Json.mkObj [("type", "object"), ("properties", Json.mkObj [])])]

/-- Whether `queue_task` is offered. Gated on the policy rather than on a permission label, and on
    the hook as well: a queue this process cannot write to is a tool that would be listed and
    always refused. -/
private def State.queuesTasks (state : State) : Bool :=
  state.spawnPolicy.isSome && state.enqueueTask.isSome

/-- The `read_task_log` hook, where the tool is offered: to a resident that has `queue_task`. -/
private def State.taskLogReader? (state : State) :
    Option (ReadTaskLogTool.Request → IO (Except String String)) :=
  if state.queuesTasks then state.readTaskLog else none

/-- What a `read_task_log` call answers when reading the log threw. The reason is in the daemon's
    log only. -/
def readTaskLogFailed : String :=
  "the log could not be read, because of an error in orchestra; the details are in the daemon's log"

/-- The `tools/list` answer for `state`: the always-available tools, plus every optional one the
    task was granted.

    Not private, for the same reason `evalToolCall` is not: a tool is offered under one name and
    gated under another, in two lists written out separately, and a disagreement between them
    leaves a tool that is listed and always refused — or granted and never offered. That is worth
    a test, and the test needs no network.

    `cancelsAnyTask` is the answer of `state.residentCancelsAnyTask`; `toolsListNow` asks it. -/
def toolsList (state : State) (cancelsAnyTask : Bool := false) : Json :=
  let optional := optionalToolDefs.filterMap fun entry =>
    if state.allowedTools.contains entry.1
       && (state.repo.isSome || !repoScopedTools.contains entry.1)
       && (state.kleis.isNone || !kleisReplacedTools.contains entry.1) then some entry.2 else none
  let io := ioToolDefs state.inputType state.outputType ++
    (if state.residentTools.isSome && state.residentWatchTools then residentToolDefs else #[]) ++
    (if state.residentTools.isSome && cancelsAnyTask then #[Resident.CancelTaskTool.toolDef] else #[]) ++
    (if state.residentTools.isSome && state.kleis.isSome then #[refreshKleisTokenToolDef] else #[])
  let queueTask := (if state.queuesTasks then #[QueueTaskTool.queueTaskToolDef] else #[]) ++
    (if state.taskLogReader?.isSome then #[ReadTaskLogTool.toolDef] else #[])
  Json.mkObj [("tools",
    .arr (alwaysAvailableTools state ++ queueTask ++ optional.toArray ++ io))]

/-- `toolsList` with the rights the resident has now. -/
def toolsListNow (state : State) : IO Json :=
  return toolsList state (cancelsAnyTask := ← state.residentCancelsAnyTask)

-- Types

/-- Where a `create_pr` call should open its PR. -/
inductive PrTarget where
  /-- Cross-repo PR: head=`fork.owner:branch`, against the task's upstream. PAT-auth.
      This is the default and the original behaviour. -/
  | upstream
  /-- Same-repo PR: head=bare branch, against the task's fork. Authenticated by a
      freshly-minted GitHub App installation token, no PAT required. -/
  | fork
deriving Repr, Inhabited

/-- The action performed by the `comment` tool. -/
inductive CommentAction where
  /-- Post a top-level comment on the issue or PR. -/
  | issue (body : String)
  /-- Post a pull-request review body with optional inline comments (COMMENT event, no approval/rejection). -/
  | review (body : String) (inlineComments : Array GitHub.InlineComment)
  /-- Reply to an existing inline PR review comment. -/
  | replyInline (body : String) (commentId : Nat)
  /-- Create a new inline PR review comment on a specific file and line. -/
  | newInline (comment : GitHub.InlineComment)

/-- A parsed and validated tool call. `parseError` carries an argument validation failure. -/
inductive ToolCall where
  | health
  | refreshToken
  /-- Where a `create_pr` call should open its PR. -/
  | createPr (title : String) (body : String) (head : String) (base : String)
             (target : PrTarget)
  /-- Merge a pull request on the upstream repository. -/
  | mergePr (prNumber : Nat) (method : GitHub.MergeMethod) (deleteBranch : Bool)
  /-- Add and remove labels on an issue or pull request of the upstream repository. -/
  | labelIssue (issueNumber : Nat) (add : List String) (remove : List String)
  /-- Create a repository in the configured `default_organization`. -/
  | createRepository (name : String) (description : String) (isPrivate : Bool) (autoInit : Bool)
  | getPrComments (prNumber : Nat) (unresolvedOnly : Bool) (excludeOutdated : Bool)
  | comment (action : CommentAction)
  | getTaskInput
  | submitTaskOutput (value : Json)
  /-- A `queue_task` call, parsed (or the reason its arguments were refused). -/
  | queueTask (request : Except String SpawnRequest)
  /-- A `read_task_log` call, parsed (or the reason its arguments were refused). -/
  | readTaskLog (request : Except String ReadTaskLogTool.Request)
  /-- One of a resident's own tools (`residentToolNames`), with its arguments as given. -/
  | resident (tool : String) (args : Json)
  | unknown (name : String)
  | parseError (msg : String)

/-- The name of a tool that acts on GitHub — `refresh_token`, `create_pr`, `merge_pr`,
    `label_issue`, `create_repository`, `get_pr_comments`, `comment` — or `none` for any other.

    The one list of them. `evalToolCall` refuses exactly these when the task reaches GitHub through
    kleis and hands exactly these to `evalGitHubTool`, which serves nothing else; so a GitHub tool
    added later is either listed here, and gated, or not served at all. -/
def ToolCall.gitHubToolName? : ToolCall → Option String
  | .refreshToken => some "refresh_token"
  | .createPr .. => some "create_pr"
  | .mergePr .. => some "merge_pr"
  | .labelIssue .. => some "label_issue"
  | .createRepository .. => some "create_repository"
  | .getPrComments .. => some "get_pr_comments"
  | .comment _ => some "comment"
  | _ => none

/-- Whether `call` is one of the tools that act on GitHub (`gitHubToolName?`). -/
def ToolCall.isGitHubTool (call : ToolCall) : Bool :=
  call.gitHubToolName?.isSome

/-- A parsed JSON-RPC request or notification. -/
inductive Request where
  | initialize (id : Json)
  | initialized
  | toolsList (id : Json)
  | toolsCall (id : Json) (call : ToolCall)
  | unknown (id : Json) (method : String)

-- Parsing

/-- Read one of `label_issue`'s label lists. An absent list is empty; anything that is not an
    array of non-empty strings is an error rather than a silently dropped label, since a triage
    agent told its call succeeded would report a label it never applied. -/
private def parseLabelList (args : Json) (key : String) : Except String (List String) :=
  match args.getObjVal? key |>.toOption with
  | none => .ok []
  | some j =>
    match j.getArr? |>.toOption with
    | none => .error s!"'{key}' must be an array of label names"
    | some items =>
      items.toList.foldlM (init := []) fun acc item =>
        match item.getStr? |>.toOption with
        | none => .error s!"'{key}' must contain only strings"
        | some s =>
          let trimmed := s.trimAscii.toString
          if trimmed.isEmpty then .error s!"'{key}' must not contain an empty label name"
          else .ok (acc ++ [trimmed])

def parseToolCall (name : String) (args : Json) : ToolCall :=
  match name with
  | "health" => .health
  | "refresh_token" => .refreshToken
  | "queue_task" => .queueTask (QueueTaskTool.parseArgs args)
  | "read_task_log" => .readTaskLog (ReadTaskLogTool.parseArgs args)
  | "watch" | "unwatch" | "list_watches" | "refresh_kleis_token"
  | "schedule" | "unschedule" | "list_schedules" | "cancel_task" => .resident name args
  | "create_pr" =>
    let title := args.getObjValAs? String "title" |>.toOption |>.getD "Agent PR"
    let body  := args.getObjValAs? String "body"  |>.toOption |>.getD ""
    let head  := args.getObjValAs? String "head"  |>.toOption |>.getD ""
    let base  := args.getObjValAs? String "base"  |>.toOption |>.getD "main"
    let targetStr := args.getObjValAs? String "target" |>.toOption |>.getD "upstream"
    let target? : Option PrTarget := match targetStr with
      | "upstream" => some .upstream
      | "fork"     => some .fork
      | _          => none
    match target? with
    | none =>
      .parseError s!"invalid 'target' (expected \"upstream\" or \"fork\", got {repr targetStr})"
    | some target =>
      if head.isEmpty then .parseError "missing 'head' (branch name)"
      else .createPr title body head base target
  | "merge_pr" =>
    match args.getObjVal? "pr_number" |>.toOption with
    | none => .parseError "missing required argument: pr_number"
    | some prNumJson =>
      match prNumJson.getInt? |>.toOption with
      | none => .parseError "pr_number must be an integer"
      | some prNumInt =>
        if prNumInt <= 0 then .parseError "pr_number must be a positive integer"
        else
          let methodStr := args.getObjValAs? String "merge_method" |>.toOption |>.getD "squash"
          match GitHub.MergeMethod.ofString? methodStr with
          | none =>
            .parseError s!"invalid 'merge_method' (expected \"merge\", \"squash\" or \"rebase\", \
              got {repr methodStr})"
          | some method =>
            let deleteBranch := args.getObjValAs? Bool "delete_branch" |>.toOption |>.getD true
            .mergePr prNumInt.toNat method deleteBranch
  | "label_issue" =>
    match args.getObjVal? "issue_number" |>.toOption with
    | none => .parseError "missing required argument: issue_number"
    | some numJson =>
      match numJson.getInt? |>.toOption with
      | none => .parseError "issue_number must be an integer"
      | some numInt =>
        if numInt <= 0 then .parseError "issue_number must be a positive integer"
        else
          match parseLabelList args "add" with
          | .error e => .parseError e
          | .ok add =>
            match parseLabelList args "remove" with
            | .error e => .parseError e
            | .ok remove =>
              if add.isEmpty && remove.isEmpty then
                .parseError "nothing to do: give at least one label in 'add' or 'remove'"
              else .labelIssue numInt.toNat add remove
  | "create_repository" =>
    match args.getObjValAs? String "name" |>.toOption with
    | none => .parseError "missing required argument: name"
    | some rawName =>
      let name := rawName.trimAscii.toString
      match GitHub.repoNameError? name with
      | some e => .parseError e
      | none =>
        let description := args.getObjValAs? String "description" |>.toOption |>.getD ""
        -- Both default to the cautious answer: a repository that is private and empty can be
        -- opened up or filled in afterwards, while neither publishing nor an unwanted initial
        -- commit can be taken back from a caller that simply omitted the argument.
        let isPrivate := args.getObjValAs? Bool "private"   |>.toOption |>.getD true
        let autoInit  := args.getObjValAs? Bool "auto_init" |>.toOption |>.getD false
        .createRepository name description isPrivate autoInit
  | "get_pr_comments" =>
    match args.getObjVal? "pr_number" |>.toOption with
    | none => .parseError "missing required argument: pr_number"
    | some prNumJson =>
      match prNumJson.getInt? |>.toOption with
      | none => .parseError "pr_number must be an integer"
      | some prNumInt =>
        if prNumInt <= 0 then .parseError "pr_number must be a positive integer"
        else
          let unresolvedOnly  := args.getObjValAs? Bool "unresolved_only"  |>.toOption |>.getD false
          let excludeOutdated := args.getObjValAs? Bool "exclude_outdated" |>.toOption |>.getD false
          .getPrComments prNumInt.toNat unresolvedOnly excludeOutdated
  | "comment" =>
    match args.getObjValAs? String "body" |>.toOption with
    | none => .parseError "missing required 'body' argument"
    | some body =>
      if body.isEmpty then .parseError "'body' must not be empty"
      else
        let review    := args.getObjValAs? Bool "review"              |>.toOption |>.getD false
        let replyToId := args.getObjValAs? Nat "reply_to_comment_id" |>.toOption
        let path      := args.getObjValAs? String "path"             |>.toOption
        let line      := args.getObjValAs? Nat "line"                |>.toOption
        let side      := args.getObjValAs? String "side"             |>.toOption |>.getD "RIGHT"
        if review then
          match replyToId, path, line with
          | none, none, none =>
            let inlineComments : Array GitHub.InlineComment :=
              match args.getObjVal? "inline_comments" |>.toOption with
              | none => #[]
              | some arr =>
                match arr.getArr? |>.toOption with
                | none => #[]
                | some items =>
                  items.filterMap fun item =>
                    match item.getObjValAs? String "path" |>.toOption,
                          item.getObjValAs? Nat  "line"   |>.toOption,
                          item.getObjValAs? String "body" |>.toOption with
                    | some p, some l, some b =>
                      let s := item.getObjValAs? String "side" |>.toOption |>.getD "RIGHT"
                      some { path := p, line := l, body := b, side := s }
                    | _, _, _ => none
            .comment (.review body inlineComments)
          | _, _, _          =>
            .parseError "'review' is mutually exclusive with 'reply_to_comment_id' and 'path'/'line'"
        else
          match replyToId, path, line with
          | some cid, none, none => .comment (.replyInline body cid)
          | none, some p, some l => .comment (.newInline { path := p, line := l, body, side })
          | none, none, none     => .comment (.issue body)
          | some _, _, _         =>
            .parseError "'reply_to_comment_id' and 'path'/'line' are mutually exclusive"
          | none, some _, none   => .parseError "'path' requires 'line'"
          | none, none, some _   => .parseError "'line' requires 'path'"
  | "get_task_input" => .getTaskInput
  | "submit_task_output" =>
    match args.getObjVal? "value" with
    | .ok j  => .submitTaskOutput j
    | .error _ => .parseError "missing required 'value' argument"
  | _ => .unknown name

/-- Parse a JSON-RPC message into a typed `Request`.
    Returns `none` if the message has no method field. -/
def parseRequest (msg : Json) : Option Request :=
  let id     := msg.getObjVal? "id"     |>.toOption |>.getD .null
  let params := msg.getObjVal? "params" |>.toOption |>.getD (Json.mkObj [])
  match msg.getObjValAs? String "method" |>.toOption with
  | none => none
  | some method => some <| match method with
    | "initialize"                => .initialize id
    | "notifications/initialized" => .initialized
    | "tools/list"                => .toolsList id
    | "tools/call" =>
      let toolName := params.getObjValAs? String "name"      |>.toOption |>.getD ""
      let toolArgs := params.getObjVal?    "arguments"        |>.toOption |>.getD (Json.mkObj [])
      .toolsCall id (parseToolCall toolName toolArgs)
    | _ => .unknown id method

-- Evaluation

/-- What the GitHub tools need to know about the task besides its credentials. The credentials
    themselves are not here: the PAT is in `MonadGitHubPat`'s instance and the App key in
    `MonadGitHubApp`'s, so `evalGitHubTool` can use them only through those classes
    (`docs/effects.md`, §7.1). -/
structure GitHubToolScope where
  repo : Option RepoPair
  allowedTools : List String
  installationId : Option Nat
  /-- What a token `refresh_token` mints is narrowed to (`State.tokenScope`). -/
  tokenScope : Option TokenScope := none
  issueNumber : Option Nat
  prLabels : List String
  defaultOrganization : Option String

/-- The part of `State` the GitHub tools read. -/
def State.gitHubScope (state : State) : GitHubToolScope :=
  { repo := state.repo, allowedTools := state.allowedTools, installationId := state.installationId
    tokenScope := state.tokenScope
    issueNumber := state.issueNumber, prLabels := state.prLabels
    defaultOrganization := state.defaultOrganization }

/-- Evaluate one of the tools that act on GitHub — `refresh_token`, `create_pr`, `merge_pr`,
    `label_issue`, `create_repository`, `get_pr_comments`, `comment` — once `evalToolCall` has
    established that the task reaches GitHub through this server rather than through kleis.

    Generic in its monad: in production `evalToolCall` runs it under `withApp` and `withPat`, so
    it acts on GitHub exactly as before; a test runs it in a fake world that records the pull
    requests and comments instead of creating them. Any other call is refused, and so is one that
    `ToolCall.isGitHubTool` does not list, which is what the kleis gate goes by. -/
def evalGitHubTool {m : Type → Type} [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m]
    [MonadGitHubPat m] [MonadGitHubApp m] (scope : GitHubToolScope) (call : ToolCall) : m Json := do
  unless call.isGitHubTool do
    return toolContent "not a GitHub tool" (isError := true)
  let log (msg : String) : m Unit := logLine s!"[mcp] {msg}"
  -- The refusal a repository-scoped tool gets when the task has no repository. Reaching it
  -- means a task file granted the tool by name: `TaskRunner` drops these from a
  -- repository-independent task's tool list, and `toolsList` hides whatever survives that. It
  -- is still checked here, because a tool that is merely unlisted is not a tool an agent
  -- cannot name.
  let noRepo (tool : String) : Json :=
    toolContent s!"{tool} acts on a repository, and this task runs without one" (isError := true)
  -- What a tool that spends the PAT answers when the task holds none: none is configured for the
  -- repository, or the task was checked out without a GitHub App installation
  -- (`TaskRunner.TaskGitHubAuth.serverPat`) and may not act as the PAT's owner.
  let noPat (repo : RepoPair) (what : String) : String :=
    s!"no GitHub PAT for {repo.upstream} in this task (required to {what}): github.pat is unset \
and no github.pats entry covers it, or the task runs without a GitHub App installation and is \
given none"
  match call with
  | .refreshToken =>
    log "tool refresh_token: creating new installation token"
    let some installationId := scope.installationId
      | return toolContent "no GitHub App installation is configured for this task" (isError := true)
    try
      let token ← match scope.tokenScope with
        | some s => scopedInstallationToken installationId s
        | none => installationToken installationId
      -- Returned to the calling agent only, never written to `~/.config/gh/hosts.yml`.
      -- This tool is reachable from inside any task's sandbox at any moment, so a global
      -- `gh auth login` here would swap the credentials out from under every other task
      -- running in the daemon. The agent uses the value by exporting it as `GH_TOKEN`,
      -- which is also how the sandbox supplied its original token.
      log "tool refresh_token: ok"
      return toolContent token
    catch e : IO.Error =>
      log s!"tool refresh_token: error: {e}"
      return toolContent (toString e) (isError := true)
  | .createPr title body head base target =>
    if !scope.allowedTools.contains "create_pr" then
      log "tool create_pr: denied (not in allowed tools)"
      return toolContent "PR creation is not enabled for this task" (isError := true)
    let some repo := scope.repo | return noRepo "create_pr"
    match target with
    | .upstream =>
      if !(← hasPat) then
        log "tool create_pr: error: PAT not configured (target=upstream)"
        return toolContent
          (noPat repo "open a pull request on the upstream; pass target=\"fork\" to use the App \
token")
          (isError := true)
      log s!"tool create_pr [upstream]: {repo.fork}:{head} -> {repo.upstream} base={base} title={repr title}"
      try
        let result ← openPullRequest repo.upstream
          s!"{repo.fork.owner}:{head}" base title body scope.prLabels
        log s!"tool create_pr: ok: {result.trimAscii}"
        return toolContent result
      catch e : IO.Error =>
        log s!"tool create_pr: error: {e}"
        return toolContent (toString e) (isError := true)
    | .fork =>
      log s!"tool create_pr [fork]: {repo.fork}:{head} base={base} title={repr title}"
      let some installationId := scope.installationId
        | return toolContent "no GitHub App installation is configured for this task" (isError := true)
      try
        -- Opened with a freshly minted installation token, so the PR is attributed to the
        -- GitHub App, not the PAT owner.
        let result ← openPullRequestAsApp installationId repo.fork
          head base title body scope.prLabels
        log s!"tool create_pr: ok: {result.trimAscii}"
        return toolContent result
      catch e : IO.Error =>
        log s!"tool create_pr: error: {e}"
        return toolContent (toString e) (isError := true)
  | .mergePr prNumber method deleteBranch =>
    if !scope.allowedTools.contains "merge_pr" then
      log "tool merge_pr: denied (not in allowed tools)"
      return toolContent "merging pull requests is not enabled for this task" (isError := true)
    let some repo := scope.repo | return noRepo "merge_pr"
    if !(← hasPat) then
      log "tool merge_pr: error: PAT not configured"
      return toolContent (noPat repo "merge on the upstream repository") (isError := true)
    log s!"tool merge_pr: {repo.upstream}#{prNumber} {method.flag} \
      delete_branch={deleteBranch}"
    try
      let result ← GitHub.mergePullRequest repo.upstream prNumber method deleteBranch
      log s!"tool merge_pr: ok: {result.trimAscii}"
      return toolContent result
    catch e : IO.Error =>
      log s!"tool merge_pr: error: {e}"
      return toolContent (toString e) (isError := true)
  | .labelIssue issueNumber add remove =>
    if !scope.allowedTools.contains "label_issue" then
      log "tool label_issue: denied (not in allowed tools)"
      return toolContent "labelling issues is not enabled for this task" (isError := true)
    let some repo := scope.repo | return noRepo "label_issue"
    if !(← hasPat) then
      log "tool label_issue: error: PAT not configured"
      return toolContent (noPat repo "label on the upstream repository") (isError := true)
    log s!"tool label_issue: {repo.upstream}#{issueNumber} \
      add=[{String.intercalate ", " add}] remove=[{String.intercalate ", " remove}]"
    try
      let change ← GitHub.setIssueLabels repo.upstream issueNumber add remove
      let summary := change.summary s!"{repo.upstream}#{issueNumber}"
      log s!"tool label_issue: ok: {summary}"
      return toolContent summary
    catch e : IO.Error =>
      log s!"tool label_issue: error: {e}"
      return toolContent (toString e) (isError := true)
  | .createRepository name description isPrivate autoInit =>
    if !scope.allowedTools.contains "create_repository" then
      log "tool create_repository: denied (not in allowed tools)"
      return toolContent "creating repositories is not enabled for this task" (isError := true)
    match scope.defaultOrganization with
    | none =>
      log "tool create_repository: no default_organization configured"
      return toolContent
        "default_organization not set in config (it names the organisation repositories are \
created in; there is no other destination this tool will use)"
        (isError := true)
    | some org =>
      log s!"tool create_repository: {org}/{name} private={isPrivate} auto_init={autoInit}"
      try
        -- Two tokens, both the organisation installation's: the task's own reaches only the
        -- repositories it was launched against, and the one handed back below is narrowed to the
        -- new repository. Neither is ever logged — the log line names the repository, not the
        -- credential.
        let (repo, pushToken) ← createRepository org
          name description isPrivate autoInit
        let visibility := if isPrivate then "private" else "public"
        let contents := if autoInit then "initialised with a README commit" else "empty"
        -- The push token is carried, not thrown, so its failure would otherwise reach the agent
        -- and nothing else; an operator asked why the agent got no token needs the reason here.
        -- Neither token is ever logged: these lines name the repository, not the credential.
        match pushToken with
        | .ok _    => log s!"tool create_repository: ok: {repo}"
        | .error e => log s!"tool create_repository: created {repo}, but minting its push token \
            failed: {e}"
        -- What `GH_TOKEN` is for, named as the task would recognise it. A repository-independent
        -- task has no clone for it to authenticate — and, where no installation was resolved,
        -- no `GH_TOKEN` at all — so it is described by what it is rather than by a repository
        -- the task never named.
        let ownCredentials := match scope.repo with
          | some r => s!"your work on {r.fork}"
          | none   => "this task's own GitHub access"
        -- The token goes in the URL rather than into `GH_TOKEN`. Exporting `GH_TOKEN` is how the
        -- sandbox supplies the task's *own* credentials, and `Repo`'s helpers authenticate every
        -- push and fetch from it, so an agent that overwrites it with a token good for one
        -- repository loses the one that pushes its actual work. The URL form also needs no
        -- credential helper, which only the task's own clone is configured with.
        let credential := match pushToken with
          | .ok t =>
            s!"Push with this token, which reaches this repository and no other:\n  \
              git push https://x-access-token:{t}@github.com/{repo} HEAD:main\n\
              Do not export it as GH_TOKEN — that is what authenticates \
              {ownCredentials}, and this token cannot reach that. Like every installation token \
              it expires in an hour; refresh_token mints the task's own, which reaches this \
              repository only if that installation covers {org}."
          | .error e =>
            s!"The repository exists, but no push token could be minted for it: {e}\n\
              Do not create it again — it is there. refresh_token mints the task's own token, \
              which reaches it only if that installation covers {org}."
        return toolContent s!"created {repo} ({visibility}, {contents})\n\
          https://github.com/{repo}\n{credential}"
      catch e : IO.Error =>
        log s!"tool create_repository: error: {e}"
        return toolContent (toString e) (isError := true)
  | .getPrComments prNumber unresolvedOnly excludeOutdated =>
    log s!"tool get_pr_comments: pr={prNumber} unresolved_only={unresolvedOnly} \
      exclude_outdated={excludeOutdated}"
    let some repo := scope.repo | return noRepo "get_pr_comments"
    -- Without a PAT `gh` would fall back to whatever login the daemon's user has.
    if !(← hasPat) then
      log "tool get_pr_comments: error: PAT not configured"
      return toolContent (noPat repo "read review threads") (isError := true)
    try
      let response ← prReviewThreads repo.upstream prNumber
      let text := GitHub.formatPrReviewThreads response unresolvedOnly excludeOutdated
      log "tool get_pr_comments: ok"
      return toolContent text
    catch e : IO.Error =>
      log s!"tool get_pr_comments: error: {e}"
      return toolContent (toString e) (isError := true)
  | .comment action =>
    if !scope.allowedTools.contains "comment" then
      log "tool comment: denied (not in allowed tools)"
      return toolContent "comment tool is not enabled for this task" (isError := true)
    let some repo := scope.repo | return noRepo "comment"
    -- Without a PAT `gh` would fall back to whatever login the daemon's user has.
    if !(← hasPat) then
      log "tool comment: error: PAT not configured"
      return toolContent (noPat repo "comment on the upstream repository") (isError := true)
    match scope.issueNumber with
    | none =>
      log "tool comment: no issue number configured"
      return toolContent "no issue_number configured for this task" (isError := true)
    | some n =>
      match action with
      | .issue body =>
        log s!"tool comment: posting to {repo.upstream}#{n}"
        try
          let result ← postIssueComment repo.upstream n (GitHub.markAgentComment body)
          log "tool comment: ok"
          return toolContent result
        catch e : IO.Error =>
          log s!"tool comment: error: {e}"
          return toolContent (toString e) (isError := true)
      | .review body inlineComments =>
        log s!"tool comment: posting review to {repo.upstream}#{n} \
          ({inlineComments.size} inline comments)"
        try
          let result ← postPrReview repo.upstream n (GitHub.markAgentComment body)
            (inlineComments.map fun c => { c with body := GitHub.markAgentComment c.body })
          log "tool comment: ok"
          return toolContent result
        catch e : IO.Error =>
          log s!"tool comment: error: {e}"
          return toolContent (toString e) (isError := true)
      | .replyInline body cid =>
        log s!"tool comment: replying to inline comment {cid} on {repo.upstream}#{n}"
        try
          let cidPr ← reviewCommentPr repo.upstream cid
          if cidPr ≠ n then
            log s!"tool comment: comment {cid} belongs to PR #{cidPr}, not #{n}"
            return toolContent s!"comment {cid} does not belong to issue #{n}" (isError := true)
          let result ← replyToReviewComment repo.upstream n cid (GitHub.markAgentComment body)
          log "tool comment: ok"
          return toolContent result
        catch e : IO.Error =>
          log s!"tool comment: error: {e}"
          return toolContent (toString e) (isError := true)
      | .newInline comment =>
        log s!"tool comment: new inline comment on {repo.upstream}#{n} \
          {comment.path}:{comment.line} ({comment.side})"
        try
          let result ← postReviewComment repo.upstream n
            (GitHub.markAgentComment comment.body) comment.path comment.line comment.side
          log "tool comment: ok"
          return toolContent result
        catch e : IO.Error =>
          log s!"tool comment: error: {e}"
          return toolContent (toString e) (isError := true)
  | _ =>
    return toolContent "not a GitHub tool" (isError := true)

/-- A call of one of the tools that act on GitHub (`ToolCall.gitHubToolName?`), answered: refused
    when the task reaches GitHub through kleis (`throughKleis`), else `evalGitHubTool`. `none` for
    any other call, which `evalToolCall` serves itself.

    Generic, as `evalGitHubTool` is: a test runs a task's tool calls through it in a fake world. -/
def evalGitHubToolCall {m : Type → Type} [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m]
    [MonadGitHubPat m] [MonadGitHubApp m] (scope : GitHubToolScope) (throughKleis : Bool)
    (call : ToolCall) : m (Option Json) := do
  -- With kleis these are done through the proxy, on the task's own token and under the grants
  -- configured there. Served here they would be a second way to do the same things on the PAT,
  -- past those grants.
  if let (true, some tool) := (throughKleis, call.gitHubToolName?) then
    logLine s!"[mcp] tool {tool}: denied (GitHub is reached through kleis)"
    return some <| toolContent s!"{tool} is not offered here: this task reaches GitHub through a \
proxy, with `gh api` and `git` themselves. See the orchestra-pull-requests skill." (isError := true)
  if call.isGitHubTool then
    return some (← evalGitHubTool scope call)
  return none

/-- Evaluate a parsed tool call against the server's state.

    Not private: the permission gates live here and in `evalGitHubTool`, and a call the task was
    not granted is refused before anything reaches GitHub — which makes the refusals worth testing
    without a network. `tools/list` already hides an ungranted tool, but an agent naming it
    anyway must be turned away rather than served. -/
def evalToolCall (state : State) (call : ToolCall) : IO Json := do
  if let some answer ← withApp state.appId state.privateKeyPath <| withPat state.pat <|
      evalGitHubToolCall state.gitHubScope state.kleis.isSome call then
    return answer
  match call with
  | .health =>
    log "tool health"
    return toolContent "ok"
  | .getTaskInput =>
    log "tool get_task_input"
    match state.inputJson with
    | some j => return toolContent j.compress
    | none   => return toolContent "no input available" (isError := true)
  | .submitTaskOutput value =>
    log s!"tool submit_task_output: {value.compress.take 200}"
    match state.outputRef with
    | some ref =>
      ref.set (some value)
      return toolContent "output recorded"
    | none =>
      return toolContent "output submission not available for this task" (isError := true)
  | .queueTask request =>
    QueueTaskTool.eval
      { spawnPolicy := state.spawnPolicy, spawnContext := state.spawnContext
      , enqueueTask := state.enqueueTask, taskId := state.taskId
      , spawnerId := state.spawnerId } request
  | .readTaskLog request =>
    let some read := state.taskLogReader?
      | log "tool read_task_log: denied (not a resident that queues tasks)"
        return toolContent "read_task_log is for a resident that may queue tasks with queue_task"
          (isError := true)
    let answer ← match request with
      | .error e => pure (.error e)
      | .ok req =>
        log s!"tool read_task_log: {req.entry}"
        try read req
        catch e =>
          -- What went wrong is the operator's to read: it may name paths or the database.
          log s!"tool read_task_log: could not read {req.entry}: {e}"
          pure (.error readTaskLogFailed)
    match answer with
    | .ok text => return toolContent text
    | .error e =>
      log s!"tool read_task_log: refused — {e}"
      return toolContent e (isError := true)
  | .resident tool args =>
    match state.residentTools with
    | none =>
      log s!"tool {tool}: denied (not a resident)"
      return toolContent s!"{tool} is a resident's tool, and this session is not a resident's"
        (isError := true)
    | some (name, serve) =>
      -- Which entry, for the log: as the agent wrote it, so quoted and cut.
      let entry := if tool == "cancel_task" then
          s!" {((args.getObjValAs? String "id").toOption.getD "").take 80 |>.toString.quote}"
        else ""
      if tool == "cancel_task" then
        unless ← state.residentCancelsAnyTask do
          log s!"tool {tool}{entry}: denied (resident {name} has no cancel_any_task)"
          return toolContent s!"{tool} is not granted to this resident (cancel_any_task)" (isError := true)
      else if !state.residentWatchTools && tool != "refresh_kleis_token" then
        log s!"tool {tool}: denied (resident {name} uses the orchestra CLI)"
        return toolContent s!"{tool} is not offered to this resident: use the `orchestra` CLI \
(`orchestra resident watch|unwatch|watches|schedule|unschedule|schedules`)" (isError := true)
      log s!"tool {tool}{entry} (resident {name})"
      match ← (try serve tool args catch e => pure (.error (toString e))) with
      | .ok text => return toolContent text
      | .error e => return toolContent e (isError := true)
  | .unknown name =>
    log s!"tool {name}: unknown"
    return toolContent s!"unknown tool: {name}" (isError := true)
  | .parseError msg =>
    log s!"tool call error: {msg}"
    return toolContent msg (isError := true)
  -- The GitHub tools (`ToolCall.isGitHubTool`), served above.
  | _ => return toolContent "not a tool this server serves" (isError := true)

/-- Evaluate a parsed JSON-RPC request. Returns `some` response, or `none` for notifications. -/
private def evalRequest (state : State) (req : Request) : IO (Option Json) := do
  match req with
  | .initialize id =>
    log "initialize"
    return some (jsonrpcResult id initializeResult)
  | .initialized =>
    log "initialized"
    return none
  | .toolsList id =>
    log "tools/list"
    return some (jsonrpcResult id (← toolsListNow state))
  | .toolsCall id call =>
    let result ← evalToolCall state call
    return some (jsonrpcResult id result)
  | .unknown id method =>
    log s!"unknown method: {method}"
    return some (jsonrpcError id (-32601) s!"method not found: {method}")

-- TCP transport (raw JSON-RPC, newline-delimited)

private def awaitTcp (p : IO.Promise (Except IO.Error α)) : IO α := do
  let result ← IO.wait p.result!
  match result with
  | .error e => throw e
  | .ok a => return a

/-- The longest line a connection may hold before sending its token. The token is 48 characters;
    anything this long that has not ended in a newline is not a client of ours. -/
def maxUnauthedLine : Nat := 4096

/-- The longest line an authenticated client may send. A tool call's arguments are text an agent
    wrote, so this is generous; it exists so that one connection cannot hold the daemon's memory. -/
def maxAuthedLine : Nat := 16 * 1024 * 1024

/-- Split off the complete lines at the front of `buf`, returning them (without their `\n`) and
    the partial line that remains. Lines are split as bytes and decoded one by one, so a multi-byte
    character arriving across two receives is decoded whole, and a line that is not UTF-8 comes
    back as `none` rather than taking the rest of the buffer with it. -/
def takeLines (buf : ByteArray) : Array (Option String) × ByteArray := Id.run do
  let mut lines := #[]
  let mut start := 0
  for i in [0:buf.size] do
    if buf[i]! == 10 then
      lines := lines.push (String.fromUTF8? (buf.extract start i))
      start := i + 1
  return (lines, buf.extract start buf.size)

/--
Handle one TCP client connection as a JSON-RPC session.
Reads newline-delimited JSON messages, dispatches them, and writes responses.
A line buffer handles the case where a single TCP receive spans multiple messages
or a message is split across multiple receives.
-/
private def handleClient (state : State) (client : Socket) : IO Unit := do
  let buf ← IO.mkRef ByteArray.empty
  -- Authenticated from the start when no token is configured, which is the loopback case and
  -- every case orchestra had before there were any others.
  let authed ← IO.mkRef state.authToken.isNone
  repeat do
    let data? ← awaitTcp (← client.recv? 65536)
    match data? with
    | none => return
    | some bytes =>
      let (lines, rest) := takeLines ((← buf.get) ++ bytes)
      buf.set rest
      -- A partial line past the limit is a client that is not going to send a newline, or one
      -- sending more than any tool call needs; either way it is not read any further.
      let limit := if ← authed.get then maxAuthedLine else maxUnauthedLine
      if rest.size > limit then
        log "client line exceeds the size limit; closing the connection"
        try let _ ← awaitTcp (← client.shutdown) catch _ => pure ()
        return
      for line? in lines do
        -- Not UTF-8, so not JSON either; dropped like any other unparseable line.
        let some line := line? | continue
        let trimmed := line.trimAscii.toString
        if trimmed.isEmpty then continue
        -- The first line a client sends is its token. Nothing else is read from a connection that
        -- has not sent it, and a wrong one ends the connection rather than being retried: this is
        -- a secret handed to exactly one agent, so a second guess is not a typo.
        unless ← authed.get do
          if state.authToken.any (Secret.constantTimeEq trimmed) then
            authed.set true
            continue
          else
            log "client failed authentication"
            -- Closed rather than merely abandoned: a client that is never going to be served
            -- should find that out now, and the only way it learns anything is the connection
            -- ending. Best-effort — the connection is being dropped either way.
            try let _ ← awaitTcp (← client.shutdown) catch _ => pure ()
            return
        match Json.parse trimmed with
        | .error _ => pure ()
        | .ok msg =>
          match parseRequest msg with
          | none => pure ()
          | some req =>
            -- A tool call is counted from before it runs until its answer is sent, so a hand-off
            -- waiting for `toolCallsInFlight` to reach zero waits for the answer too; and one
            -- that arrives once the hand-off has begun is not run at all (`handOffReply`). Counted
            -- *before* the hand-off flag is read: read first, a call could pass the check, the
            -- hand-off could then see zero in flight and exit, and the call would be cut off.
            let counted := req matches .toolsCall ..
            if counted then inFlightRef.modify (· + 1)
            try
              let refused ← if counted then handOffRef.get else pure false
              let response? ← if refused then
                  match req with
                  | .toolsCall id _ =>
                    pure (some (jsonrpcResult id (toolContent handOffReply (isError := true))))
                  | _ => pure none
                else evalRequest state req
              if let some response := response? then
                let _ ← awaitTcp (← client.send #[(response.compress ++ "\n").toUTF8])
            finally
              if counted then inFlightRef.modify (· - 1)

/-- Parse a dotted-quad address. `none` for anything else, including a hostname: this binds a
    socket, and a name would have to be resolved to do that. -/
def parseIPv4? (s : String) : Option IPv4Addr :=
  match s.splitOn "." with
  | [a, b, c, d] => do
    let p (x : String) : Option UInt8 := do
      let n ← x.toNat?
      if n > 255 then none else some (UInt8.ofNat n)
    return IPv4Addr.ofParts (← p a) (← p b) (← p c) (← p d)
  | _ => none

/-- Start the MCP server. Returns (port, shutdown action).

    Running the shutdown action frees the port: by the time it returns, the accept loop has left
    and nothing holds the listening socket — the action included, so a caller may keep it as long
    as it likes, and running it again does nothing. That matters twice over off loopback — the socket
    carries the PAT's authority behind a per-task token, and the port came out of `mcp_ports`,
    a range sized to the queue's parallelism, so one leaked listener is both a secret left
    reachable and a port no later task can have.

    `bindHost` is loopback unless the execution backend says the agent runs somewhere that cannot
    reach loopback (`Exec.Backend.exposure`). Binding wider is only ever done together with
    `State.authToken`; the two are decided in one place, `Exec.mcpBinding`, so that neither can be
    set without the other.

    `exactPort` is for a task this daemon picked up from the one before (`TaskRunner`): its agent's
    relay dials the port it was given at launch, so that port and no other — and failing to get it
    is an error, since a server anywhere else is one the agent never finds. -/
def start (state : State) (bindHost : String := "127.0.0.1")
    (portRange : Option (UInt16 × UInt16) := none)
    (exactPort : Option UInt16 := none) : IO (UInt16 × IO Unit) := do
  let bindAddr := match parseIPv4? bindHost with
    | some a => a
    | none   =>
      -- Refusing to start would take the whole task down over a typo in one config key; loopback
      -- is the safe reading of an address that cannot be parsed.
      dbg_trace s!"[mcp] cannot parse bind address '{bindHost}', listening on 127.0.0.1 instead"
      IPv4Addr.ofParts 127 0 0 1
  -- Port zero unless a range was asked for, in which case the first free port in it. A range is
  -- how a daemon whose agents are somewhere else stays routable: the firewall rule, port-forward
  -- or tunnel between them has to name a port before the task that uses it exists.
  -- Bound *and* listening before a port counts as taken: `bind` here succeeds on a port another
  -- socket is already serving, and the conflict only surfaces at `listen`. Probing with `bind`
  -- alone hands two tasks the same port and splits the agents' connections between their two MCP
  -- servers at the kernel's discretion.
  let listenOn (port : UInt16) : IO (Option Socket) := do
    try
      let sock ← Socket.new
      sock.bind (SocketAddress.v4 { addr := bindAddr, port })
      sock.listen 8
      return some sock
    catch _ => return none
  let server ← match exactPort, portRange with
    | some p, _ =>
      match ← listenOn p with
      | some sock => pure sock
      | none => throw (IO.userError s!"could not listen on port {p} again for this task's MCP \
server; its agent's tools are configured for that port and no other")
    | none, none =>
      match ← listenOn 0 with
      | some sock => pure sock
      | none      => throw (IO.userError "could not listen for this task's MCP server")
    | none, some (lo, hi) => do
      let reserved ← reservedPortsRef.get
      let mut found : Option Socket := none
      for i in List.range (hi.toNat + 1 - lo.toNat) do
        let candidate := UInt16.ofNat (lo.toNat + i)
        -- Promised to a task being picked up again, which will ask for it by number.
        if found.isNone && !reserved.contains candidate then
          found ← listenOn candidate
      match found with
      | some sock => pure sock
      | none =>
        -- One server per task, so an exhausted range is the daemon running more tasks at once than
        -- the range has room for. Said plainly, because the alternative reading — "the network is
        -- broken" — sends someone looking in the wrong place.
        throw (IO.userError s!"no free port between {lo} and {hi} for this task's MCP server. Every port in the range is in use, which means as many tasks are already running; widen execution.options.mcp_ports or lower the queue's parallelism.")
  let localAddr ← server.getSockName
  let port := match localAddr with
    | .v4 a => a.port | .v6 a => a.port
  let running ← IO.mkRef true
  -- The shutdown's only hold on the listening socket. A closure that captured the socket itself
  -- would keep it for as long as the closure lives, and the closure lives as long as whatever was
  -- handed it: a session keeps its shutdown in its record, so a record kept past its session —
  -- by a resident's runtime, or by a reference cycle, which reference counting never frees — kept
  -- the port bound for the life of the daemon, one per session, until `mcp_ports` ran dry. The
  -- shutdown takes the socket out of the ref, so what outlives it holds an empty ref and not the
  -- port, and a second call finds nothing to do.
  let listener ← IO.mkRef (some server)
  -- The connections being served, so that a shutdown ends them as well as the listener: a client
  -- still connected to a server that is gone is served by nothing, and one told so (EOF) can dial
  -- again — which is what an agent's relay does (`McpEndpoint.relayScript`).
  let clients ← IO.mkRef (#[] : Array (Nat × Socket))
  let nextClient ← IO.mkRef (0 : Nat)
  let acceptTask ← IO.asTask (prio := .dedicated) do
    while ← running.get do
      -- `result?`, not `result!`: `cancelAccept` drops the pending promise rather than resolving
      -- it, and `result!` panics on a dropped one — which in a dedicated task takes the process
      -- with it rather than ending the loop. `none` *is* the cancellation, and it means the same
      -- thing as an accept error here: stop listening.
      match ← IO.wait (← server.accept).result? with
      | none => break
      | some (.error _) => break
      | some (.ok client) =>
        if !(← running.get) then break
        let n ← nextClient.modifyGet fun n => (n, n + 1)
        clients.modify (·.push (n, client))
        -- Asked again now that it is on the list: a shutdown between the check above and the push
        -- has already taken the list it would have been on, and nothing would ever end this
        -- connection — an agent keeping the session's tools after the session. `running` goes
        -- false before the list is taken, so one of the two always sees the other.
        if !(← running.get) then
          clients.modify (·.filter (·.1 != n))
          try awaitTcp (← client.shutdown) catch _ => pure ()
          break
        let _ ← IO.asTask (prio := .dedicated) do
          log "client connected"
          try handleClient state client
          catch _ => pure ()
          clients.modify (·.filter (·.1 != n))
          log "client disconnected"
  let shutdown : IO Unit := do
    let some sock ← listener.swap none | return
    running.set false
    for (_, c) in ← clients.modifyGet fun cs => (cs, #[]) do
      -- In the background: a client that is not reading must not hold the shutdown up.
      discard <| IO.asTask (prio := .dedicated) do
        try awaitTcp (← c.shutdown) catch _ => pure ()
    -- Cancel the `accept` the loop is sitting in. This is what actually frees the listening
    -- socket: the pending promise is dropped, the loop takes its `break`, and the reference it
    -- held goes with its frame. Nothing here closes the socket by hand because the libuv binding
    -- offers no `close` — the handle goes when the last reference does, so what a shutdown has to
    -- do is make sure no reference outlives it.
    --
    -- Repeated until the loop is gone, for the case the first cancel has nothing to cancel
    -- because the loop is between iterations: it may still have read `running` before it went
    -- false and be about to block in `accept` again. Not woken with a connection of our own, as
    -- this once was: the binding's connection callback can then run on the event loop while the
    -- loop's frame is finalizing the socket on another thread, and dereferences it as it goes
    -- (a segfault in `lean_uv_tcp_listen`, about one shutdown in twenty). And waited for, not
    -- merely started: until the loop has left, the port is still bound, and a task asking for it
    -- straight after a shutdown finds it taken. Bounded, so a loop that never wakes cannot hold a
    -- shutdown up.
    for _ in [0:200] do
      try sock.cancelAccept catch _ => pure ()
      if ← IO.hasFinished acceptTask then break
      IO.sleep 10
  return (port, shutdown)

end Orchestra.Server
