# remote interactive sessions

A **session** is a conversation with an agent, hosted by the daemon and reachable over the HTTP
API. A CLI, the dashboard and a mobile app are all clients of the same endpoints; nothing in the
server is specific to any of them.

This is a third shape alongside the two orchestra already had. A **queued task** is one prompt in
and one run out, with multi-turn available only as `--continues` / `orchestra resume` — a new run
per turn, minutes apart. **`orchestra interactive`** is a real conversation, in the same sandbox
with the same credentials and MCP tools, but strictly local: it spawns the vendor TUI with
inherited stdio, parses nothing, logs nothing, and is unreachable from anywhere but the terminal
on the daemon's host. A session is the conversation without the terminal.

## the shape of it

```
  orchestra chat  ┐
  dashboard       ├─ HTTPS ─► orchestrad dashboard ─┬─ writes ─► daemon.sock ─┐
  mobile app      ┘                                 │                         │
                                                    └─ reads ──► <data>/orchestra.db
                                                                        ▲     │
                                                 orchestrad queue ──────┘     │
                                                 (session manager) ◄──────────┘
                                                        │
                                      landrun sandbox ── agent process
                                                        │  (one process, many turns)
                                                        └─ MCP server, clone slot, GitHub token
```

Two processes, one database. `orchestrad dashboard` and `orchestrad queue` are separate
containers in the compose deployment sharing `/data`, and that split dictates the design:
**writes travel over the daemon's control socket**, because only the daemon holds a live process
handle, and **reads are queries**, so they answer identically whether the API and the daemon are
one process or two.

There is no new transport. Server-Sent Events already carry the session cookie, survive proxies
and work on mobile; `Std.Http` is an HTTP/1.1 server with no WebSocket upgrade, and a socket
would buy nothing over the POST-in / SSE-out pair.

## what a session holds

For its whole lifetime, not per turn:

| held | acquired by | released by |
|---|---|---|
| a clone slot, reserved | `Repo.ensureCloned`, `Repo.ensureSlot` | teardown, in a `finally` |
| a GitHub App installation token | `GitHub.createInstallationToken` | expiry, refreshed through the MCP tool |
| the MCP server, which holds the PAT | `Server.start` | its own `shutdown` |
| a resolved authentication source | `Usage.resolveLabel`, `Usage.markUsed` | — |
| the agent process | `Sandbox.launchStreaming` | kill, on end or crash |

Reserving the clone slot for the session — in the same table the queue claims from — is what
stops a queued task taking the slot and resetting the working tree in the middle of a
conversation. A session is repository-bound like every other unit of work here: it takes an
`upstream`/`fork` pair and gets the sandbox, the credentials and the tools a task would get.

States are `starting → idle → running → idle → … → ended | failed`. A turn begins when a message
is written to the agent's stdin and ends when its stream emits a result.

## the API

Seven routes, under the same rules as every other route: `Authorization: Bearer` or the session
cookie, and `Content-Type: application/json` on everything that is not a `GET`.

| method | path | body | success | errors |
|---|---|---|---|---|
| `GET` | `/api/v1/interactive` | — | collection of sessions | `400` bad paging |
| `POST` | `/api/v1/interactive` | `{upstream,fork,backend?,model?,budget?,tools?,systemPrompt?,resumeFrom?}` | `201` + the session | `400` malformed or unsupported backend; `409` daemon unreachable, or the session cap is reached |
| `GET` | `/api/v1/interactive/{id}` | — | the session | `404` |
| `DELETE` | `/api/v1/interactive/{id}` | — | `204` | `404`; `409` daemon unreachable |
| `GET` | `/api/v1/interactive/{id}/events` | — | collection of transcript events, `?after=<seq>` | `404`; `400` bad parameter |
| `POST` | `/api/v1/interactive/{id}/messages` | `{"text": "…"}` | `202` + `{seq}` | `404`; `400` empty text; `409` not idle, ended, or daemon unreachable |
| `POST` | `/api/v1/interactive/{id}/interrupt` | `{}` | `200` + `{id}` | `404`; `409` no turn running, or daemon unreachable |

Both reads are also Server-Sent Events at the same path under `/sse/v1/`, as every read in this
API is.

`409` covering "the daemon is not answering" is what `POST /api/v1/queue/{id}/cancel` already
does, and for the same reason: it is a statement about the daemon rather than about the server
answering.

### the transcript stream

`/sse/v1/interactive/{id}/events?after=<seq>` is the one stream that cannot re-send its whole
payload on every tick — a transcript grows, and re-sending it in full is quadratic in the length
of the conversation. It carries a cursor instead: each frame holds only what follows the last one
sent, with `id: <seq>` on every frame, so a browser's `EventSource` reconnect sends
`Last-Event-ID` and resumes exactly where it dropped. `?after=` is the same thing for clients
that are not browsers. It ticks faster than the dashboard streams, because chat latency is felt.

## where a session is kept

Two tables of `<data>/orchestra.db`, written by the daemon and read by the API (see
[storage.md](storage.md)):

| table | contents |
|---|---|
| `interactive_session` | the session record, one row, rewritten on every state change |
| `interactive_event` | the transcript, one row per event, keyed `(session_id, seq)` |

A monotone `seq` is what makes the transcript cheap to tail from another process with a cursor,
and what makes a dropped stream lossless to resume: `readEvents id after atMost` is `WHERE
session_id = id AND seq > after ORDER BY seq LIMIT atMost`, so a poll that finds nothing new
costs an index probe rather than the whole conversation.

Both writes are single statements, so there is no half-written record and no torn line for a
reader to step over — which is what the write-and-rename and the tolerant tail decoding of the
files this replaced were for. That tolerance survives only in the one-time import of a legacy
`events.jsonl`, which is the one place a line torn by a killed daemon can still turn up.

A transcript row stores the whole event as JSON in one `doc` column rather than a column per
field, so a reader hands the document straight back to the client and a field a newer orchestra
writes is not lost on the way through.

### the session record

Instants are RFC 3339 UTC in a `...At` field, durations are integer seconds in a `...Seconds`
field, and absent is `null` — the conventions the rest of the API holds to.

```json
{
  "id": "i20260821T100412-a3f1",
  "status": "starting|idle|running|ended|failed",
  "createdAt": "2026-08-21T10:04:12Z",
  "lastActivityAt": "2026-08-21T10:11:03Z",
  "endedAt": null,
  "upstream": "owner/repo",
  "fork": "your-org/repo",
  "backend": "claude",
  "model": null,
  "budget": 20.0,
  "slot": 0,
  "agentSessionId": "b7c1…",
  "turnCount": 3,
  "costUsd": 0.42,
  "lastEventSeq": 128,
  "title": "why does the queue stall when…",
  "error": null
}
```

`agentSessionId` is the agent CLI's own session id — the one `--resume` takes. Persisting it is
what makes a dead session recoverable. `title` is the first user message, truncated, so a list of
sessions reads as a list of conversations rather than of ids.

### the transcript

One envelope per event, `seq` monotone from 1, stored whole in the row's `doc` column:

```json
{"seq":12,"occurredAt":"…","kind":"user","text":"add a test for the retry path"}
{"seq":13,"occurredAt":"…","kind":"turnStarted","turn":3}
{"seq":14,"occurredAt":"…","kind":"agent","event":{"type":"assistant","item":{"type":"text","text":"…"}}}
{"seq":15,"occurredAt":"…","kind":"turnEnded","turn":3,"subtype":"success","costUsd":0.02,"durationSeconds":12}
{"seq":16,"occurredAt":"…","kind":"notice","level":"error","message":"the agent exited unexpectedly"}
```

`kind: "agent"` wraps a `StreamFormat.Event` unchanged, so a client that can already render a
task log can render a transcript. The envelope adds what the agent's own stream cannot say: user
turns, turn boundaries, and the daemon's notices — a crash, a usage limit, an interrupt, an idle
reap.

## driving the agent

One process per session, spawned once inside the sandbox and fed turns over stdin, rather than
one process per turn. For Claude Code that is:

```
claude --print --input-format stream-json --output-format stream-json --verbose \
       --session-id <uuid> --replay-user-messages \
       --dangerously-skip-permissions --mcp-config <path> --max-budget-usd <n> [--model …]
```

`--session-id` **assigns** the session id rather than scraping it from the stream, so the daemon
knows what to `--resume` even if the process dies before it says anything.

The transcript has one writer for each kind of line and they do not overlap: the daemon records
the turn it sends, because it is the thing that sent it, and the agent's own events arrive on the
stream. (`--replay-user-messages`, which echoes stdin turns back on stdout, would buy a second
copy of every turn and a second writer racing the first, so it is deliberately not passed.)

`--max-budget-usd` bounds the **whole session**, not a turn; a conversation therefore wants a
larger default than a one-shot task's. Exhausting it arrives as a result subtype the session
manager turns into a notice and an `ended` session, rather than a silent stall.

Only backends whose CLI can read turns from stdin can host a session. A backend that cannot says
so at creation — a `400` naming it — rather than silently falling back to something slower than
the caller asked for.

## when things go wrong

| event | what happens |
|---|---|
| the agent process crashes | a notice carrying the exit code, session `failed`, transcript kept, everything released |
| a usage limit mid-turn | recorded against the resolved source, a notice, session `ended` |
| the budget is exhausted | a notice, session `ended` — said distinctly from a crash |
| the daemon restarts | the processes are gone; every non-terminal session in the database is reconciled to `ended` at startup. A dead session never reads as a live one |
| reviving a session | not resurrection: a new session with `resumeFrom` inherits the repository and settings and `--resume`s the old agent session |
| the daemon is down, the API up | writes are `409` naming the daemon; reads keep working, straight off the database |
| a session sits idle too long | a notice, session `ended`, the slot released |

A session pins a clone slot and an agent process, so two limits bound them — a cap on concurrent
sessions and an idle timeout — configured like `parallel` and `parallel_per_repo` are. These are
capacity controls, not access controls: an abandoned browser tab should not hold a slot forever.

## clients

`orchestra chat` starts a session and attaches, re-attaches to one by id, lists them, and ends
one. It is a plain HTTP/SSE client — it resolves its URL and credential exactly as
`orchestra config` does — and renders events with the same formatter `orchestra run` prints, so a
chat looks like a run that answers back. Detaching is not ending: closing the client leaves the
session running, and ending it is a separate word.

The dashboard adds a page over the same routes. A native mobile app needs nothing built for it:
a bearer token and SSE are the whole contract. Two things it should know — the API is plain HTTP
behind one password, so put TLS in front of it, and no CORS headers are served, so a
*browser-based* client on another origin needs a proxy where a native app does not.

## a note on what this changes

`POST /api/v1/interactive` is the first route in this API that starts an agent. Everything before
it read state or edited configuration, and the documentation said plainly that nothing here
enqueues work — that being the daemon's control socket, which is not on the network. This adds a
way to run an agent, with a repository, credentials and tools, to a surface gated by the one
shared secret that already grants every read and every write. No separate credential and no
additional gate: the same secret, the same cookie, the same content-type rule as every other
write.

## residents

A **resident** is an identity with one session that never ends — the design is
[`design/resident-sessions.md`](design/resident-sessions.md), all three of whose phases are built:
resident sessions, the Zulip feed and watches, and token cycling with `refresh_kleis_token` and the
dashboard's residents page.
An identity becomes one with a `resident` block in its `identity.json`:

```json
{
  "name": "secretary",
  "kleis_spec": "secretary",
  "resident": {
    "budget_per_day": 20,
    "process_idle_seconds": 1800,
    "pod_idle_seconds": 21600,
    "batch_window_seconds": 3,
    "model": "claude-opus-5-5",
    "feeds": [
      { "kind": "zulip", "site": "zulip.merten.dev",
        "notify": ["dm", "mention"],
        "allow_senders": ["christian@flavigny.de", "*@merten.dev", "id:8"],
        "watch_senders": "any" }
    ]
  }
}
```

Every field is optional and falls back to the `residents` block of `config.json`: `enabled`
(`true`), `budget_per_day` (`100`, USD), `process_idle_seconds` (`1800`), `pod_idle_seconds`
(`21600`), `conversation_idle_seconds` (`0`, never; below), `conversation_min_tokens` (`50000`;
below), `batch_window_seconds` (`3`), `timezone` (`"UTC"`, for the budget day), `max_awake`
(`4`, residents with a process at once, counted apart from `interactive.max_sessions`),
`max_turns_per_hour` (`60`), `token_refresh_margin` (`"2h"`, or seconds; config only, below),
`turn_timeout_seconds` (`1800`, or a span; config only, below),
`max_schedules` (`50`; config only, below), `min_schedule_interval` (`"5m"`, or seconds; config
only, below), `memory_sync_interval` (`"15m"`, or seconds, `0` for never; config only: how often an
awake resident's memory directory is copied back from its pod; a copy that fails is tried again
after a minute, doubling up to ten minutes), `memory_sync_timeout` (`"2m"`; config only: the most
each session's copy may take when the daemon stops, on the timer, and at a sleep or cycle) and
`volume_size` (the backend's own size when absent). The block
may carry `tools`, `agent` (the backend), `feeds` (below), `spawn_policy`, `additional_sandbox_paths` (below), `read_any_task` (below), `auth_sources` and
`auth_mode` (below), `execution_image` and
`timezone` (the zone its scheduled wake-ups default to; `residents.timezone` when absent);
it may not carry `upstream` or `fork`. `execution_image` is the image its pod runs in on the
`kubernetes` backend, for a resident whose work needs tools the default agent image lacks: with no
repository to ask for one, a resident otherwise always runs in `execution.options.image`. It is
the session's task image, so it is held to `allowed_task_images` ([kubernetes.md](kubernetes.md));
what the resident queues does not inherit it. `resources` and `node_selector` likewise replace
`execution.options.resources` and `execution.options.node_selector` whole for the resident's own
pod, as a task file's do ([several nodes](kubernetes.md#several-nodes)): for a resident whose image
is only on one node, or that should not take the cpu request a task's pod is given. A resident is
reached through its inbox: its feeds, the chat, and listeners
with `deliver_to`.

**Its own accounts.** `auth_sources` names the accounts the resident's own conversation runs on,
by the labels of its backend's `auth_sources`, and `auth_mode` (`"ordered"` or `"distribute"`) how
they are chosen between:

```json
"resident": { "agent": "claude", "auth_sources": ["lana", "kitsune"], "auth_mode": "distribute" }
```

Every agent process of the session — a cold wake, a warm one, a token cycle — picks among exactly
these, against their usage, as a queued task that names its own `auth_sources` does; without
`auth_mode` they are tried in order, as for such a task. It never falls back to another account:
with every listed one at its limit, the wake is backed off as for a full cluster and tried again,
without counting as a failure. A conversation resumed on another of them goes on where it was —
it is the session's own files, not the account's. Without `auth_sources` the resident runs on the
backend's default account(s) (`default_auth_source`), as before; `auth_mode` alone applies to
that pool. The list must not be empty, and every label must be one the backend configures: a
resident naming another is not taken up, and the daemon's log says which label, once. A session
already awake keeps the accounts it was woken with: a change to the block reaches it at its next
cold wake, after it has idled out. What the resident
**queues** is not bound by this: a queued task's accounts are its spawn policy's
(`auth_sources`, [queue-task.md](queue-task.md)) or its API client's to decide. `budget_per_day`
is counted as before, whichever account a turn ran on.

**Queueing work.** With a `spawn_policy` ([queue-task.md](queue-task.md)) a resident is offered
`queue_task`. What it queues is not the resident: the task runs under no identity, so it has
neither the resident's memory nor its kleis spec, and its token comes from wherever a task's would
(`kleis.default_spec`, for a task with no identity). A resident has no repository to inherit, so a
task that is to work on one names it, and the policy's `repos` says which it may name. `max_tasks`
counts per budget day (`spawned_by` is `resident-<name>@<day>`): a resident never ends, and an
allowance over its whole life would run out once and stay out. With `queue_task` comes
`read_task_log`, which reads the logs of what the resident queued itself and nothing else ([a resident
reading its tasks' logs](queue-task.md#a-resident-reading-its-tasks-logs)).

**Folders of its own.** `additional_sandbox_paths` in the `resident` block gives folders of this
machine to this resident alone, in the form `config.json` gives them to every agent (`ro`, `rox`, `rw`
for absolute paths, `home_rox`, `home_rw`, `home_rwx` for paths in the home directory):

```json
"resident": {
  "additional_sandbox_paths": { "ro": ["/srv/data/reports"], "rw": ["/srv/data/drafts"] },
  "spawn_policy": {
    "repos": ["acme/widgets"],
    "additional_sandbox_paths": { "ro": ["/srv/data/reports"] }
  }
}
```

- **Its tasks get none of them** unless the same key in the `spawn_policy` lists them, as above. That
  goes for what it queues with `queue_task` or through its API client, and for tasks run in its name
  (`identity`), such as a listener's. They cannot have more than the resident: with a folder it does not
  have, or more access to one than it has, the resident is not taken up, and the log says why. The
  `spawn_policy` of anything but a resident, and an API client's `queue_policy`, may not have the key.
- **No agent can ask for a folder**, with `queue_task` or over the API.
- **Orchestra's own folders are refused**: a path that is, contains or lies inside the data or
  configuration directory, once symlinks and `..` are resolved.
- **The grants are read when a run starts**, a resumed one included, for the resident the run belongs to:
  a folder taken out of the file is gone with the next start, and one added is there. A process already
  running keeps what it was started with. A task that continues one of another resident gets no folders.
  So does one `orchestra queue retry` starts afresh, without a conversation to continue, unless it runs
  in the resident's name or was queued by its API client.
- **A folder inside one that is open to everybody is not private**, since the sandbox only adds access.
  The daemon warns of it when it reads the configuration (`/tmp`, `additional_sandbox_paths` in
  `config.json`, and what the agent backends need are open to everybody).
- **Only `landrun` enforces this.** `local` confines nothing and `kubernetes` does not provide the
  folders; both warn ([execution.md](execution.md#folders-of-one-resident)).

Only the folder itself is kept apart. What a resident copies out of it is not: under `landrun` every
agent shares `/tmp` and the agent's state directory in the home directory, where its transcripts are.

**Reading the whole queue.** A resident sees the tasks it queued itself. With `"read_any_task": true`
in its `resident` block it also sees everybody else's: `list_queue` lists every entry, whoever queued
it, and `read_task_log` is offered without a `spawn_policy` too and reads any entry's log, in the views
and with the redaction it has for the resident's own (`docs/queue-task.md`). `list_queue` shows the
first line of each prompt, redacted the same way. It is off by default.

The right is read from the identity file at each call and each listing of the tools. Taken away, it is
gone from the next call on, with no reset: `list_queue` is refused, and `read_task_log` reads only what
the resident queued itself, or is refused if it has no `queue_task`. The same goes for a resident that
is no longer configured or whose file cannot be read. Granted, a call is accepted at once too, but an
agent that is already running may not list its tools again, and then sees `list_queue` from its next
start.

It is not limited by repository or by who queued a task, so give it only to a resident that may know
what every task on this instance says and does. A prompt or a log holds text from outside, such as issues and web
pages, which may be written to look like an instruction. Residents' conversations are not tasks and
are not shown. The tasks the resident queues do not inherit it. A resident with an API client has
these tools as well, since a client reaches only its own entries.

#### A resident on the CLI

A resident can do the things its own tools are for — queueing work, managing its watches and
its scheduled wake-ups — with the `orchestra` CLI against the HTTP API instead, as any other client of orchestra
does. Give it an [API client](../README.md#queueing-over-http) whose file names it:

```json
{
  "token": "{{steward_api_token}}",
  "resident": "steward",
  "backend": "claude", "model": "sonnet",
  "queue_policy": { "repos": ["acme/widgets"], "models": ["opus", "sonnet"],
                    "tools": ["create_pr", "comment"], "max_budget": 8.0 },
  "max_active": 10
}
```

With that file in place the resident is offered neither `queue_task`, `read_task_log` nor `watch`, `unwatch`,
`list_watches`, `schedule`, `unschedule` and `list_schedules` (`refresh_kleis_token` stays), and
it runs:

```sh
orchestra queue submit --upstream acme/widgets --model opus --tools create_pr --budget 6 \
                       --prompt-file task.md     # held to the client's queue_policy
orchestra queue mine                             # what it queued, newest first, with status and task
orchestra queue entry <id>                       # its own entries only
orchestra queue log <id>                         # its final answer, or the last few events
orchestra queue log <id> --follow --tail 10      # live until it ends
orchestra queue withdraw <id>

orchestra resident show steward                  # awake or asleep, turns, spend today, inbox
orchestra resident watches steward
orchestra resident watch steward releases "v2 plan" --until 3d --note "…"
orchestra resident unwatch steward releases "v2 plan"
orchestra resident schedules steward
orchestra resident schedule steward --cron "0 9 * * 1-5" --tz Europe/Berlin --prompt-file digest.md
orchestra resident schedule steward --at 24h --prompt "Has acme/widgets#12 been answered? Chase it if not."
orchestra resident unschedule steward 3
orchestra resident schedule-trust steward 3 trusted
```

When an entry the resident queued ends, the resident is told in its inbox (source `queue`): the
entry, its status and why, its pull requests and the end of its answer, several within the batch
window in one turn. `orchestra queue submit --no-notify` (or `notify: false` to `queue_task`)
opts one entry out. See [being told when a task ends](queue-task.md#being-told-when-a-task-ends).

The client owns what the resident queued through it and, so that the move from the tool does not

hide earlier work, what it queued with `queue_task`: `queue mine` lists both, and `queue entry`
reads either. One gap: a `queue_task` entry the daemon resumes after a restart is no longer stamped
as the resident's, so the resumed run is not the client's to see.

Which tools a resident is offered is decided when its session starts, while the dashboard reads
client files on every request: adding, changing or removing the client takes effect for the tools
at the resident's next start (`orchestra resident reset`). A resident given a client must also be
able to reach the API from its sandbox, or it can neither queue nor watch.

The CLI reads `$ORCHESTRA_API_URL` and `$ORCHESTRA_API_TOKEN`; the token, when set, is presented
by every command in place of the operator's password, so do not export it in an operator's shell. Behind kleis the token is a
placeholder and kleis holds the client's real one: an account for orchestra's API in the
resident's kleis spec, whose setup sets both variables, keeps the client's token out of the
sandbox as every other credential is kept out of it. The client's `queue_policy` takes the place
of the resident's `spawn_policy` (with `max_active` for `max_tasks`), and a watch added over the
API is checked against the bot's live feed exactly as one added with the tool.

**One session, by name, never ended.** At start-up the daemon creates each resident's session
asleep (id `resident-<name>`, no process), with no repository: a scratch workspace kept across
wakes (`<data>/workspaces/sessions/<id>` on landrun, its task volume on Kubernetes), no clone
slot, no repository-scoped tools, and the repository-less form of the kleis task facts. Behind
kleis it needs no GitHub App either: no installation token is minted for it and no JWT signed, so
a daemon whose App key is unreadable still wakes it (without kleis a repository-less session tries
for an installation token and starts without one if it cannot have it). What ends or fails another
session puts a resident to sleep instead — a dead process, a turn that could not be written, a
failed wake — and the next delivery wakes it, with a backoff. A turn that ended in an error (any
result but a clean `success`: `error_during_execution`, an API error, a refused credential) counts
as a failure too, and its items stay in the inbox. A turn still running after
`residents.turn_timeout_seconds` is interrupted, the resident put to sleep (warm), and the turn
counted as a failure; its items go again with the next turn. Three failures in a row pause it
(`paused: failed`) for 30 minutes, after which the delivery loop tries it once more (one more
failure pauses it again), or until an operator resumes it; `orchestra resident pause` on it makes
the pause the operator's, which nothing lifts on its own. A wake that found **no room** — the
cluster full or at its quota, every account out of quota — is not a failure: it is backed off
(30s, doubling, at most five minutes) and tried again, and never pauses the resident. The failure
count, the backoff and the recent
turns counted against `max_turns_per_hour` are kept in `resident_runtime`, so a daemon restart does
not reset them. `DELETE /api/v1/interactive/{id}` is refused for it. Only `orchestra resident
reset` ends its conversation, by starting a new one in the same session: the memory directory, the
inbox, the **watches** and the **scheduled wake-ups** carry over — they are the resident's standing
configuration, not part of the conversation — and the new conversation's first turn says so
(`unwatch` drops one).

**Tokens** (§7 of the design). Every agent process a resident starts holds a kleis token of its
own, derived from the identity's source (or minted): the first with the environment, each later
one — a warm wake, a cycle — anew, so the token and the card in its prompt are current however long
it slept; the tokens a new process replaces are revoked once it is up, and a warm sleep revokes
everything the session holds. Every token a session holds is also recorded by revocation id
(`session_token`) until it is revoked, and a daemon starting revokes whatever the last one left
there — one that was killed or crashed holding tokens. The system prompt's card is the one of the
token the process starts on, so it too is current after every wake and cycle. Before a turn is
handed to a running resident it is **cycled** —
stopped and started again at once in the environment it has, the conversation resumed — when its
budget day is over, when its token expires within `residents.token_refresh_margin` (default `2h`),
or when `refresh_kleis_token` was called during its last turn. That tool, offered to a resident
behind kleis, derives a new token for the agent's shell commands mid-turn and answers its expiry
and card: the agent's command shell is pointed (`CLAUDE_ENV_FILE`) at a stub that sources a
per-session env file, which the tool rewrites with the new `HTTPS_PROXY`; the CLI replays the
stub's content before every Bash command, so the next command uses the new token while the agent
process itself keeps its own until the cycle. The files live in `<data>/session-env/<id>/` (granted
read-only to the run) on landrun and local, and in `~/.orchestra/env/` of the pod's own home on
Kubernetes; the env file is emptied before the tokens it named are revoked. Queued tasks are not
offered the tool: their token lives `kleis.ttl` (12h) and they are not cycled. A resident may call
it at most three times a turn and ten times an hour; past that it is refused with a message saying
why.

**The inbox.** Everything a resident is handed goes through `resident_inbox`: a person's message
(source `human`), a listener event (`listener:<name>`). Items are unique per
`(resident, source, event_id)`, so a source that replays delivers once. The daemon's delivery
loop, once a second, waits `batch_window_seconds` from the oldest ready item (not at all when a
person is waiting), wakes the resident if needed, renders every ready item into **one turn** and
marks them `sent_in` it; the turn's `result`, if it is a clean `success`, marks them
`confirmed`. A turn that never got a result, or ended in an error, leaves its items ready, and the
next turn carries them again headed "these may have reached you already; your previous turn was
interrupted". In the turn, each item is a heading on one line — where it came from, its id, and
"[not from a trusted source]" where it is not — and then its text quoted, every line prefixed
`  > `, so nothing an item carries can start a line that passes for a heading, a trusted item or
a note. A lone trusted chat message is handed over as written. A message posted to a resident's
session (`POST /interactive/{id}/messages` or `/residents/{name}/messages`) is queued rather than
refused while it is busy: the answer is the turn's `seq` once it is sent, or `queued` with the
inbox item and why.

**The day's budget** is enforced by the process: every agent process a resident starts gets
`--max-budget-usd` = what is left of today's `budget_per_day` (spend is recorded per turn in
`resident_spend`; a process that resumes a conversation is first asked what its cost total starts
from, so that what it carried over is not counted again). A process whose budget day has rolled
over is restarted before its next turn, to pick up the new allowance. A spent day pauses the
resident (`paused: budget:<day>`); its inbox keeps filling and the next day it is woken with
everything that arrived.

An operator can set another daily budget without touching configuration: on the resident's page of
the dashboard, with `orchestra resident budget <name> <usd>`, or with
`PUT /api/v1/residents/{name}/budget` (`{"budgetPerDay": 5}`, from 0.01 to 1000). It is kept in the
database (`resident_budget`) and stands in for the configured `budget_per_day`, across restarts and
configuration changes, until it is removed: *Use configured* on the page,
`orchestra resident budget <name> configured`, or `DELETE` on the same path. It holds from the next
turn on — a running process is restarted before it with what is left of the new budget; a turn
already running keeps the cap it was started with. Raising it above what today has cost lifts a
`budget:<day>` pause at once, and no other pause; lowering it to or below that pauses the resident
at its next delivery. A resident's own API client may read its budget and not set it. The tasks a
resident queues are not counted: they have budgets of their own (`spawn_policy.max_budget`).

**What its tasks spent** is shown next to it, on the resident's page of the dashboard, by
`orchestra resident show` and in `GET /api/v1/residents/{name}` (`tasksToday`, `totalSpentToday`;
not in the list, which is polled): "own $2.10 of $20.00, tasks $5.40 of $9.00 (3 tasks), total
$7.50". It limits nothing. A task belongs to the budget day it was queued on, even if it ends later.
What it was given is its own budget, or the default a run uses ($4) when it names none; if the
spawn policy sets `max_budget`, `max_tasks * max_budget` is shown as what the policy allows a day.
What the tasks were given can go above that: the policy bounds the tasks as queued, and every retry
and resume has the task's budget again. A task is shown with the status of its latest run.
The figures come from the runs' logs:

- A process reports its cost when it ends. A task that is running, was killed, or whose log is gone
  has a cost that is not fully known; it is counted as such, and the sums then say "at least".
- Restart resumes, and retries that continue the run, count with the task, spend and budget both;
  they are found by `continues_from`, since they have no `spawned_by`. A retry that starts afresh
  (the run was not left `unfinished`, or has no conversation to continue) has no link to the task
  and is not counted.
- A process started with `--resume` starts from a total Claude Code saved for the conversation,
  which can be all, some or none of what it had cost. So when one conversation has more than one
  report, its cost is only known to be at least the highest of them: that is what is counted, and
  the task's cost is not fully known (`costComplete: false`, "at least"). The cost on a task's own
  page adds the reports up, and can be higher than what was spent.
- What the resident queues through an API client of its own, rather than with `queue_task`, has no
  such stamp and is not counted.

**Asleep: warm, then cold.** After `process_idle_seconds` idle the agent process is stopped and
everything else kept — the environment (on Kubernetes, the pod), the MCP server — but its kleis
tokens are revoked and, on Kubernetes, its memory directory is copied back from the pod then
rather than only when the pod goes: `warm`, and the next turn is a process start (`--resume`) on a
new token. After `pod_idle_seconds` the environment goes too: `cold` (`dormant` on the record),
and the next turn is a full wake. On
Kubernetes a resident's pod has no `deadline_seconds`, and its task volume — keyed by its session
— is labelled `orchestra.dev/resident` and exempt from `retention_days`. A volume lost anyway (or
a backend that keeps none) starts a fresh conversation in the same session, said in the
transcript and at the head of the next turn. A daemon stop puts residents to sleep cold.

**A fresh start after a quiet spell.** By default a resident has one conversation until an operator
resets it, kept to size by the agent's own compaction. Once the provider's prompt cache has expired,
the first turn after a pause pays for all of it again. With `conversation_idle_seconds` (in
`config.json` also a span, `"50m"`) a conversation that has been idle that long is closed instead.
The resident is given one more turn, in which it is asked to write what is still open to its memory
directory and to do nothing else. When that turn ends well, its process is stopped (warm), and the
next turn starts a new conversation and says so. The session, its transcript, the memory directory,
the watches and the inbox all stay. Set it a little below the lifetime of the agent's prompt cache,
so that the notes are written from the cache: below an hour where that is an hour.
`process_idle_seconds` counts as at least as long, since the notes need the process.

The conversation is kept, and the resident goes to sleep as usual, when its context is smaller than
`conversation_min_tokens`, when it waits for a task it queued, when the turn for the notes fails, or
when the day's budget or the hour's turns are used up. So does an item that arrives after the notes
and before the conversation is closed, handed over already or still waiting in the inbox, and a task
the resident queued meanwhile. A turn for the notes that fails does not count as a failure of the
resident. The request for them is always a turn of its own, never part of a message, and tells the
agent so. Only a backend that reports the size of its context
(`claude`) has its conversations closed. A daemon stop puts residents to sleep without this. The
turn's cost counts against the day, and a schedule the resident makes in it is untrusted.

**`deliver_to`.** A listener action may name `"deliver_to": "<resident>"` instead of queueing a
task: each event's rendered `prompt_template` becomes an inbox item from `listener:<name>`, keyed
by the event's id, and is marked untrusted unless the action says `"trusted": true`.

**Feeds.** Each entry of `feeds` is a Zulip event queue the daemon holds open for the resident: a
listener named `resident-<name>-<feed>` (the feed's `name`, default `zulip`) with a `zulip-feed`
source and a `deliver_to` action, on the dashboard and switched with `orchestra listener
enable|disable` like any other. A listener file may declare one too (`"source": {"type":
"zulip-feed", "site": …}`, with `deliver_to`; no `interval_seconds`). Instead of polling, the
daemon long-polls it, through kleis with the **resident's own key**: a token derived from the
identity's own source (its `kleis_spec` or `kleis_token` — never `kleis.default_spec`; a feed whose
identity has neither is not started, and says so on the listener), narrowed to
`zulip: only read` and `services: zulip`, task id `resident:<name>/feed:<feed>`, living 4h and
derived again half an hour before it expires, revoked when the feed stops; its revocation id is on
the listener's state so a daemon that died holding it has it revoked by the next. Requests go to
`https://<site>` through the proxy at kleis's `url` (not the pods' `proxy`), the token on curl's
config stdin, with kleis's CA. The feed reads `users/me`, registers a queue for messages
(`all_public_streams`), catches up from its checkpoint — the last message id it saw, on the
listener's state — with one `GET /messages` per term (`is:dm`, `is:mentioned`, the bot's name in
public streams, one per watch), then long-polls `GET /events` (`--max-time 120`), again at once;
an expired queue is registered again. A feed with no checkpoint starts at the newest message. An
event is acknowledged (`last_event_id`) only once its message is in the inbox; an insert that
fails registers the queue again, so the catch-up reads the message back.

A message becomes an inbox item (source `zulip:<site>#<feed>`, event id its message id) when it is not the
bot's own and: it is a DM (if `notify` has `dm`), or mentions the bot — by name (`mentioned`,
`@**<bot name>**` in a public stream it is not subscribed to) if `notify` has `mention`, or with a
wildcard (`@**all**`, `@**topic**`) if it has `wildcard`, each on its own — from a sender in
`allow_senders` or `notify_senders`;
or it is in a watched topic, from a sender `watch_senders` admits (`"any"` or a list). An entry of
`allow_senders`, `notify_senders` or a `watch_senders` list is an address pattern (`*` matches
anything), matched against the address Zulip shows and, where the server lets the bot see it, the
real one (`delivery_email`) — or a user id, `id:8`, for a server that hides addresses. A DM or
mention from anyone on neither list is dropped. Items are `trusted` only when the sender is in
`allow_senders`, whichever rule let them in; the turn lists them under "New on Zulip (<site>)",
marking the others "[not from an allowed sender]".

So `allow_senders` is who the resident takes instructions from, and `notify_senders` who may wake
it without being trusted — other residents, say, that must be able to get its attention but whose
messages it reads as information, not as orders. Without `notify_senders` only `allow_senders` can
wake it, as before. An operations manager that Christian (user 8) instructs and the product manager
(24) and the secretary (30) may ping:

```json
{ "kind": "zulip", "site": "zulip.merten.dev",
  "allow_senders": ["id:8"],
  "notify_senders": ["id:24", "id:30"] }
```

Watched topics already keep the two apart — `watch_senders` decides who gets in, `allow_senders`
who is trusted — and `notify_senders` does not widen `watch_senders`. The catch-up after a reconnect
decides each message by the same rules. A failure backs off up to five minutes and is shown on the listener
(`feed.error`, `feed.connection`, `feed.checkpoint`) and on `GET /api/v1/residents/{name}`.

**Watches.** A resident's MCP server, and only a resident's, offers `watch(feed?, key, until?,
note?)` — `key` is `{stream, topic?}`, `until` an instant or a span (`12h`, `3d`) — `unwatch(feed?,
key)` and `list_watches(feed?)`. `watch` asks the server, with the feed's own token, which streams
the bot can see, and refuses a private stream it is not subscribed to. Watches are kept in
`resident_watch`, read on every event and for the catch-up, and lapse on their own at `until`.

**Scheduled wake-ups** (§16 of the design). A resident can have itself woken later: once
(`schedule(at, prompt)`, `at` a span such as `24h`, a wall-clock time such as `2026-12-10T09:00`
read in the time zone, or an instant with an offset) or on a cron expression
(`schedule(cron, prompt, tz?)`, five fields — `"0 9 * * 1-5"` is 09:00 on weekdays — or `@daily`
and the like, read in `tz`, the resident block's `timezone` or `residents.timezone`, with
daylight-saving changes taken care of: a time the clocks skip runs just after the change, a
repeated one runs once). `list_schedules` and `unschedule(id)` go with it. Schedules are kept in
`resident_schedule`, not in the agent's session, so they survive session restarts, resets and
daemon restarts, and they wake a sleeping resident: when one is due the daemon puts its prompt in
the inbox as a trusted item, which the turn heads "Scheduled wake-up (schedule 3, cron "0 9 * * *"
in Europe/Berlin, due 2026-12-10 09:00 Europe/Berlin)", and delivers it like anything else — within
`max_awake`, `max_turns_per_hour`, the day's budget and any pause. The item is trusted when the
schedule is: one the operator made, or one the resident made in a turn that carried at least one
trusted item and in which every other item is trusted too or is a queue notice that carries status
alone. So a message from a sender outside `allow_senders`, an untrusted listener event, an
untrusted schedule's wake-up, or a queue notice (an entry the resident queued has ended) that
quotes the run's prompt or the end of its answer — text the task wrote — makes it untrusted; a
queue notice with neither is orchestra's own and does not. Any other schedule — one made in such
a turn, in a turn of untrusted items alone, or by the resident's own API client — is delivered
untrusted. Which item asked for a schedule cannot be told from the turn, so the rule looks at
everything the turn carried, and a schedule a trusted sender asked for in a turn that also
carried a notice or another untrusted item comes out untrusted. `orchestra resident schedules`
marks the untrusted ones, and `orchestra resident schedule-trust <name> <id> trusted|untrusted`
(operator only) re-marks one — the way to fix a schedule made in such a mixed turn. The dashboard's
resident page does the same with a Trust / Untrust button on each schedule, shown to the operator
session (a password or pyle login); marking one trusted first shows its full prompt and asks for
confirmation;
schedules a resident made before `resident_schedule.trusted` existed start untrusted. A run missed while the daemon
was down is delivered **once** on the next start, marked "late by 3h" (with how many later runs it
stands for), never as a burst; `missed: "skip"` drops missed runs instead. A run whose previous
delivery is still waiting in the inbox is not delivered again. A fired one-shot stays listed, as
done, for a week. Limits: `residents.max_schedules` (`50`) per resident, and
`residents.min_schedule_interval` (`"5m"`) — no cron expression may recur faster and no one-shot be
due sooner — so a resident cannot wake itself in a loop; a bad expression, an unknown zone or a
breach of either is refused with the reason. Time zones are read from the host's zone database
(`/usr/share/zoneinfo`, or `$TZDIR`), which the Docker image carries (`tzdata`). The CLI is
`orchestra resident schedules|schedule|unschedule` (above), the API
`GET`/`POST /api/v1/residents/{name}/schedules` and `DELETE …/schedules/{id}`: a resident's own
API client reaches its own and no other resident's; the operator all of them, and alone
`PUT …/schedules/{id}/trust`.

**Control.** `orchestra resident list|show|inbox|pause|resume|reset <name>`,
`orchestra resident budget <name> <usd>|configured` and `orchestra resident send <name> <text…>`
go through the API (`/api/v1/residents…`), as `orchestra chat` does; `orchestra chat --resident <name>` attaches to its session. The
dashboard's **Residents** page lists each one's state (running, idle, warm, cold, waking, paused
and why), inbox depth, last event, today's spend against its budget, failures and backoff, and when
its process's token expires; a resident's own page adds its feeds' connection and last error, its
watches, its scheduled wake-ups and its recent inbox, pause / resume / reset buttons, its daily
budget to change, and a link to its chat.

**Who can do what.** Two consequences of the above that are easy to miss:

* **Writing listener files is as privileged as owning an identity.** A listener file with
  `deliver_to` puts items into a resident's inbox, and its action's `"trusted": true` marks them
  trusted — instructions the resident is told it may follow. A `zulip-feed` listener file defines
  a feed on the resident's own kleis key, with its own `allow_senders` (who is trusted, and who may
  wake it), `notify_senders` (who else may wake it) and `watch_senders`. Whoever can write to the listeners directory, or to the listeners
  API, can therefore make a resident read, and act on, what they choose: grant it only to those
  you would let edit the identity's `resident` block.
* **Dashboard readers see residents' inboxes.** The residents page and its API
  (`GET /api/v1/residents/{name}`, the inbox) show each item's payload — the Zulip messages a feed
  admitted, DMs included, and listener events — as well as the transcript. Anyone with the
  dashboard password can read them; treat it accordingly.
