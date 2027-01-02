# queueing tasks from inside a task

An agent can put work on orchestra's queue itself, through the `queue_task` MCP tool.

This is how one agent hands off work rather than doing it: a task that decomposes a job and
queues one task per piece, a reviewer that queues a second opinion it cannot give itself, an
agent that queues the boring half of a job on a cheaper model.

## the policy is the switch

Every other tool an agent holds does one bounded thing. `create_pr` opens a pull request against
the repository the task already has; `comment` posts on a thread that already exists. `queue_task`
hands the agent a whole task to configure — which backend runs it, on which model, holding which
tools, against which repository — and each of those is a way to reach further than the task
itself was ever granted.

So the tool has no fixed capability. Everything it may do is written down in a `spawn_policy`,
and **a task with no policy is not offered the tool at all**. There is deliberately no permission
label for it: naming `queue_task` in a `tools` list grants nothing, because a label would be a
second way to switch on a tool whose whole safety is that somebody wrote down its bounds.

## where a policy is written

`spawn_policy` sits beside the rest of the task's shape, at whichever level the task is
described:

| level | file | applies to |
|---|---|---|
| task file | the task object in `tasks.json` | that task |
| queue entry | `spawn_policy` on the entry | that entry's run |
| listener | `action.spawn_policy` | every task the listener queues |
| resident | `resident.spawn_policy` in `identity.json` | the resident's session; its tasks run under no identity and `max_tasks` is per budget day ([interactive.md](interactive.md#residents)) |

A listener that names a `workflow_path` starts a concert instead of queueing a task, and never
reads its `action` block's policy. The workflow YAML has no `spawn_policy` key of its own, so a
concert step cannot carry one either.

## what a policy says

```json
{
  "spawn_policy": {
    "backends": ["claude", "codex"],
    "models": ["opus", "haiku"],
    "tools": ["create_pr", "comment"],
    "repos": ["acme/widgets", "acme/docs"],
    "images": ["ghcr.io/acme/reviewer:1.4"],
    "nodes": ["lana"],
    "auth_sources": ["lana-max"],
    "require_node": false,
    "require_auth_sources": false,
    "max_tasks": 5,
    "max_budget": 6.0,
    "priority": 20,
    "read_only": false
  }
}
```

The choices a policy bounds — `backend`, `model`, `repo`, `execution_image` and `tools` — all
follow one rule:

> **Omitted means "the same as mine".** A value the agent names has to appear in the policy's
> list for that field; an empty list means nothing may be named, so the field is inherited and
> the agent has no say at all.

That holds for `backend`, `model`, `repo` and `execution_image` alike, which is why an empty
policy — `"spawn_policy": {}` — is still a useful one: it lets a task queue more of *itself*, with
the same backend, model, repository and image, and the tools it already holds, and nothing else.

- **`backends`** / **`models`** — what may be named instead of inheriting. Models are not checked
  against the backend: orchestra holds no per-backend model list, and one written into a config
  would go stale on the vendor's schedule rather than the operator's. A model the backend does
  not know fails when the task runs, the same way it does when a task file names one.
- **`additional_sandbox_paths`** — only in a resident's policy: which of the resident's own folders its
  tasks get ([interactive.md](interactive.md)). None when absent, and never more than it has.
- **`repos`** — upstream repositories, as `owner/name`, or `owner/*` for every repository of
  that owner, including ones created later. An entry with a leading `!` — `!owner/name` or
  `!owner/*` — excludes what it matches, and an exclusion wins over every inclusion wherever in
  the list either stands, so every repository of an owner but a few is

  ```json
  "repos": ["chrisflav/*", "!chrisflav/nixos-config", "!chrisflav/orchestra-config"]
  ```

  and a repository the owner creates later is admitted without a config change. Owner and name
  match without regard to case, as GitHub does, and a trailing `.git` is ignored. A refusal names
  what is allowed and what is carved out of it (`chrisflav/* except chrisflav/nixos-config,
  chrisflav/orchestra-config`). An entry that is not one of those four shapes is refused when the
  config is read, as is a list of nothing but exclusions, which would admit no repository. The fork is never named here; it is
  resolved when the task is queued by the same rule every other dispatch path uses (the target
  itself when the GitHub App can push to it, a fork in `default_organization` otherwise), and it
  is resolved even when the repository was inherited rather than named, so one rule decides where
  a task pushes no matter how it got there. A repository the App can neither push to nor fork is
  refused, and nothing is queued.
- **`images`** — images the queued task may run in (`execution_image`), on a backend that runs
  tasks in images. Inherited when omitted: a task with an image of its own queues into the same
  one, a task without one queues a task without one, which then runs wherever its repository and
  the operator's configuration put it. A listed image beats the operator's per-repository pin —
  a task's image says what kind of work it is, and that work needs its tools whatever the
  repository ([what is installed, when repositories
  disagree](kubernetes.md#what-is-installed-when-repositories-disagree)) — which is why this is an
  exact list rather than a prefix: it is the strongest thing a policy can let an agent say about
  where its work runs, and the operator should be able to read off exactly what was granted. Only
  an `absolute` pin beats it, and every task image is also held to the backend's
  `allowed_task_images`. Unlike the other fields, naming the image the task would inherit anyway
  is allowed unlisted: a caller that always states its image should not be refused for asking for
  what it already has.
- **`nodes`** — cluster nodes the queued task may be pinned to, by name: a request's `node`
  becomes the task's `node_selector`, `{"kubernetes.io/hostname": "<node>"}` ([several
  nodes](kubernetes.md#several-nodes)). **`auth_sources`** — the authentication-source labels a
  request's `auth_sources` (a list) may name: the accounts the queued task runs on, as a queue
  entry's `auth_sources`, tried in the backend's `default_auth_mode` — a request has no field for
  a mode, so the entry is given the backend's (a task file that names `auth_sources` without
  `auth_mode` gets `ordered`). Both follow a narrower rule than the fields above: named means listed,
  an empty list means nothing may be named — and omitted is **not** inherited. A task that names
  neither gets the configured node selector and the backend's default account, whatever the
  queueing task ran on. A node or label outside the list is refused with the list in the message.
- **`require_node`** / **`require_auth_sources`** (default `false`) — make naming one mandatory:
  a request that names no node (no auth source) is refused, with the policy's `nodes`
  (`auth_sources`) in the message. Without them the two lists only bound what may be named, and a
  request that names nothing still runs wherever the configuration puts it, on the default
  account. Set with the lists, they are how one node's owner lets a resident or a client queue
  work onto that node only, on that owner's accounts only:

  ```json
  "queue_policy": { "nodes": ["lana"], "require_node": true,
                    "auth_sources": ["lana-max"], "require_auth_sources": true }
  ```

  Either one set over an empty list would refuse every request, and the policy is refused when it
  is read instead. Both must be `true` or `false` if given: anything else is refused rather than
  read as `false`, which would quietly let the client run anywhere.
- **`tools`** — by the same names a task's `tools` use, and checked against the policy
  vocabulary (`create_pr`, `comment`, `label_issue`) wherever a policy is validated (see below).
  What the spawning task already holds is grantable without being listed — naming what you
  already hold reaches nothing new, though it does mean a task itself granted `merge_pr` or
  `create_repository`, neither of which a policy may list, can pass them on. The list **may**
  name tools the spawning task does not hold, and that is the point rather than an oversight: a
  read-only task queueing one that can open a pull request is the case the tool exists for, and
  the operator writing the policy is the one deciding it.
- **`max_tasks`** — how many tasks one task may queue over its whole run, counted over the queue
  rather than in memory, so a daemon restart mid-run cannot hand an agent its allowance a second
  time. Terminal entries count too: the ceiling is on how much work a task may create, not on how
  much of it is still running. Defaults to **1**.
- **`max_budget`** — a ceiling in USD, and the budget a queued task gets when the agent names
  none. Both halves matter: without the default, a policy capping spend at 2.0 would still hand
  an unbudgeted task orchestra's own default of 4.0. A budget over the ceiling is refused with
  the ceiling in it rather than silently lowered — a task queued at a quarter of the budget its
  prompt assumes stops halfway and looks like a failure. With no `max_budget` set the agent may
  not name a budget at all: this field is closed like every other one, so that the ceiling on how
  many tasks may be queued does not sit beside an unbounded amount each of them may spend.
- **`priority`** — the agent has no say: a priority is only meaningful against every other entry
  in the queue, and is a way to starve all of them.
- **`read_only`** — the agent has no say here either, but unlike `priority` this one *inherits*
  when the policy omits it. Otherwise an empty policy would hand a read-only reviewer a
  read-write child, which is the single way "queue a copy of itself" could grant more than the
  queueing task had. Set it explicitly for the case the tool exists for: a read-only task
  queueing one that has to write.

## what the agent calls

```json
{
  "prompt": "Implement the parser described in acme/widgets#412 and open a pull request.",
  "backend": "claude",
  "model": "opus",
  "repo": "acme/widgets",
  "tools": ["create_pr", "comment"],
  "budget": 4.0,
  "execution_image": "ghcr.io/acme/reviewer:1.4"
}
```

Only `prompt` is required; everything else is inherited when omitted — except `checkout`, which
names the commit the queued task's workspace is checked out at (`{"commit": "<full sha>",
"fetch_ref": "refs/pull/7/head", "isolate": true}`, see [checking out a
commit](../README.md#checking-out-a-commit)). It is never inherited, because it describes one
piece of work: a task reviewing one commit that queues a fix wants the fix on the default
branch. Nor is it bounded by the policy: it can only name a commit the queued task's
own upstream has published — the daemon refuses anything the upstream's refs do not reach. That
is not the same as harmless: anyone can publish a commit as a pull request, and the task's hooks
run in that commit's tree, where `lake`, `npm`, `uv` or `make` follow what the commit says. So a
checkout is refused on an execution backend that runs hooks on the daemon's own machine
(`landrun`, `local`) unless `execution.allow_checkout_hooks_on_host` is set — the refusal comes
back from `queue_task` at once. `tools` distinguishes
absent (inherit the spawning task's set) from `[]` (a task with no optional tools at all), which
is a thing worth being able to ask for.

`queue_task` takes `node` and `auth_sources`, bounded by the policy's `nodes` and `auth_sources`
(and required by `require_node` and `require_auth_sources`) as above.

A task file's `resources` — the size of its pod on the `kubernetes` backend — is neither taken nor
inherited here: a queued task's pod gets the configured `execution.options.resources`, whatever
the queueing task's was. Only task files, and anything that can reach the daemon's control socket
(operator-only once that socket is authenticated, PR #224), can name one ([sizing one task's
pod](kubernetes.md#sizing-one-tasks-pod)). The same holds for a raw `node_selector`; a policy
can only let a request pin a task by node name (`nodes`, above).

**`max_budget` is a ceiling *and* a default; `tools` is a ceiling only.** An agent that omits
`tools` gets what the queueing task holds, not the policy's whole list — so a task holding
only `comment`, under a policy permitting `create_pr`, queues a task that cannot open a pull
request unless it asks for one. Say so in the prompt template if the queued task
needs the tools the policy went to the trouble of permitting.

Refusals carry the list the agent may pick from, which is the point at which it needs it. The
tool's own description deliberately does not list the allowed sets: they are per task, the
description is not, and one that named them would be wrong for every task but the one it was
written against.

## where a policy is checked

A policy's `tools` are checked against the policy vocabulary, and `max_tasks: 0` is refused, when
a listener is written **through the API** — which is what `orchestra listener` edits and the
dashboard use. A listener, task file or queue entry written straight to disk skips that check: an
unknown tool name is then silently ignored when the queued task runs, and `max_tasks: 0` becomes
a tool that is offered and refuses every call. A file that fails to parse at all is reported on
stderr and the listener is skipped.

## the fan-out is one level deep

A task queued through `queue_task` never carries a policy of its own, so it cannot queue tasks in
turn. That is what bounds the fan-out to `max_tasks` rather than `max_tasks` to the power of
however many generations the agent felt like — and it is a rule rather than a depth counter
because a counter has to be got right in every path that builds a queue entry, while "the field
is never set" only has to be got right where entries are built from a spawn.

## following it afterwards

An entry queued this way records the task that queued it as `spawned_by`, which is both the
counter behind `max_tasks` and the provenance shown in the dashboard's queue rows: without it, a
task that appeared out of a running agent's turn is indistinguishable from one a person added.

## a worked example: a listener whose tasks split their work

A listener's `action` block:

```json
{
  "prompt_template": "Issue #{{issue_number}}: {{title}}\n\n{{body}}\n\nSplit the work into independent pieces and queue one task per piece with queue_task, passing tools: [\"create_pr\"].",
  "read_only": true,
  "spawn_policy": {
    "tools": ["create_pr"],
    "max_tasks": 5,
    "max_budget": 8.0,
    "read_only": false
  }
}
```

The task the listener queues is read-only and holds no optional tools. The tasks it queues *may*
be granted `create_pr` — which is why the template tells the agent to ask for it; omit it and the
queued task inherits nothing and cannot open a pull request. They run on the queueing task's own
backend, model and repository, are budgeted at 8.0 apiece (named or not, since the ceiling is
also the default), and there are at most five of them per run. `read_only` is set to `false`
explicitly: left out, it would inherit, and the queued tasks would be read-only too.

## inspecting what was queued

Every entry keeps a history: each status it passes through — `pending`, `running`, and how it
ended — with when, who moved it there and why (`queue_entry_event`). An actor is one of:

| actor | who |
|---|---|
| `client:<name>` | an API client, over HTTP (`orchestra queue submit`/`withdraw`) |
| `resident:<name>` | a resident, with `queue_task` |
| `task:<id>` | a task, with `queue_task` |
| `listener:<name>`, `concert:<id>` | what dispatched it |
| `operator` | a person: the CLI on the daemon's host, or the dashboard's password |
| `daemon` | the queue daemon: a claim, a run ending, a put-back, a restart, a cascade |

The first change is the entry's queueing, so it says who submitted it — including the entries the
daemon queues *under* a client: a run a restart interrupted is resumed as a new entry carrying the
same client, and its history says `daemon`, "resumes entry … which a daemon restart interrupted".
A cancellation says who cancelled and why: a client withdrawing it (with the `reason` its cancel
carried, if any), the operator (`orchestra queue cancel`, the dashboard, `queue shutdown --force`),
or the daemon (the task it continued did not finish, its concert did not survive a restart, a
second termination signal). Entries queued before this was recorded have an empty history.

`GET /api/v1/queue/{id}` serves all of it, beside the entry itself — the whole prompt, the
upstream, backend and model, the tools, budget, `read_only` and `spawn_policy` it was granted —
and the run it became, as `task`: the record's status, what its log says it spent and how it
ended (`success`, `error_max_budget_usd`, …), and the pull requests the log mentions.
`GET /api/v1/queue/{id}/log` is the tail of that run's log. `GET /api/v1/queue` takes `status`.

Entries and tasks are shown by their number, `orchestra#1234` (the `label` field of the API's
answers; `docs/storage.md`, "record numbers"). Wherever `<id>` is asked for, the number
(`orchestra#1234` or `1234`) and the long id both work.

From the CLI, as an API client:

```sh
orchestra queue mine                       # number, status, who queued it, repo, model, task, first line
orchestra queue mine --status cancelled --json
orchestra queue entry <id>                 # everything above, history and canceller included
orchestra queue entry <id> --prompt        # just the prompt
orchestra queue entry <id> --json
orchestra queue task <id> --tail 50        # the run: status, spend, end reason, PRs, log tail
orchestra queue withdraw <id> --reason "superseded"   # recorded as withdrawn by this client
```

A client sees its own entries and, if it is a resident's client, the entries that resident queued
with `queue_task` — never another client's, whose prompts are a `404` like any entry it may not
read. The operator sees every entry.

### Following a task's log

`orchestra queue log <id>` (`GET /api/v1/queue/{id}/log`) is the run's whole log, readable by the
client that queued the entry under the same rule as `queue entry`: the agent's events (tool calls,
their results, its text), a marker per attempt, each attempt's validation result, and the entry's
status changes with who made them. Every item has a `seq` that only grows, so a reader can resume
where it stopped.

It is compact unless asked otherwise, so an agent reading it does not flood its own context:

```sh
orchestra queue log <id>                # the final answer once it has ended, the last 5 events before
orchestra queue log <id> --final        # only the final answer and the status
orchestra queue log <id> --tail 20      # the last 20 events, long output shortened
orchestra queue log <id> --summary      # one line per attempt: how it ended, validation, PRs
orchestra queue log <id> --full         # everything, a page at a time (--since N to resume)
orchestra queue log <id> --follow       # live until it ends (any of the above, plus --follow)
```

The API takes the same choice as `view=auto|final|tail|summary|full`, with `tail`, `since` and
`limit`; `/sse/v1/queue/{id}/log` streams it — a `view` frame, `update` frames with what is new
(each frame's SSE `id` is the last seq: reconnect with `Last-Event-ID` or `since`), and an `end`
frame with the final answer, after which it closes. `--follow` reconnects by itself.

**Redaction.** Nothing a client reads of a log carries a credential orchestra handed the run. The
values themselves are taken out when the log is written (the agent's API key or OAuth token, the
GitHub token, the MCP secret, the kleis token in the proxy URL) and the configured ones when it is
read; on top, anything shaped like one is replaced with `[REDACTED]`: GitHub (`ghp_`, `ghs_`,
`github_pat_`, …) and Anthropic (`sk-ant-`) tokens, JWTs, the password in a URL (or a token as its
user), `Bearer` values and credential headers (`Authorization:`, `X-Api-Key:`), `NAME=value`,
`name = "value"` and JSON or YAML keys for a name that says it is a secret (escaped once or twice
inside a JSON string, too), `curl -u user:password`, `--password x` and similar options, MySQL's
`-psecret`, and a netrc password. Daemon errors are shown as they are.

### A resident reading its tasks' logs

A resident that is offered `queue_task` is offered `read_task_log` with it, and needs no API client
to follow what it queued. There is nothing to configure.

```json
{ "entry": "orchestra#1234", "view": "tail", "tail": 20 }
```

- **`entry`** — as `queue_task` answered it and the notice of its end names it.
- **`view`** — `summary` (the default): the status changes, a line per attempt and the whole final
  answer; `tail`: the last `tail` events (default 5, at most 200), shortened; `full`: every event
  whole, one JSON object per line.
- **`since`**, **`offset`** — where to go on. An answer carries at most 32 KiB of the log; one that
  is cut, or that has another page, says so and with which of these to ask for the rest.

A resident with `read_any_task` reads every entry's log this way (*Reading the whole queue* in
`docs/interactive.md`). Any other only reads entries it queued with `queue_task`, on whichever day: the
entry's `spawned_by` is held against the name of the resident whose session it is, which is not an
argument. Any other entry is refused in the same words as one that does not exist. Reading counts
against neither `max_tasks` nor a budget. A run the daemon resumed after a restart, or the operator
retried, is an entry of its own that the resident did not queue, so it is refused too; the
interrupted entry's own log stays readable.

It works while the task runs and after it ended, and says when there is no log. What it answers is
redacted like `orchestra queue log`, and is quoted under a heading that marks it as another agent's
text, not instructions, as in the notices below. When reading fails, the answer says only that; the
reason is in the daemon's log. A task with a `spawn_policy` is not offered it, nor
is a resident with an API client, which uses `orchestra queue log`.

### Being told when a task ends

When an entry reaches `done`, `failed`, `unfinished` or `cancelled`, whoever queued it is told —
unless it was queued with `notify: false` (`orchestra queue submit --no-notify`, or `notify: false`
in `queue_task`):

- **A resident** (its client queued the entry, or it did with `queue_task`) gets an inbox item, as
  for a watch or a wake-up: the entry and its task, the repository, the status and why, the pull
  requests the run mentions, and the end of its final answer — as short as `queue log --final` —
  and how to read more: `read_task_log` if the resident has that tool when the task ends, else
  `orchestra queue log`.
  Several completions within the inbox's batch window (`residents.batch_window`) arrive as one
  turn.
- **Any API client** reads them from `GET /api/v1/queue/completions?after=<cursor>` — its own
  entries' completions, oldest first, and the `cursor` to ask from next (`after=latest` for only
  what ends from now) — or follows `/sse/v1/queue/completions`, whose frames' SSE `id` is the
  cursor. Nothing is pushed to the client: orchestra holds no address of its, and one that was down
  catches up from its cursor.

```sh
orchestra queue completions                 # what has ended, with a cursor to continue from
orchestra queue completions --after 4711
orchestra queue completions --follow        # print each as it ends
```

A run waiting for input is not a state a queued task has, so there is nothing to tell about one.

