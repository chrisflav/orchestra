# orchestra

orchestra is a daemon that runs agentic coding tasks. Listeners watch issues, comments, pull
request reviews, labels or the output of a shell command, turn what they find into tasks, and the daemon runs each one
in a sandbox with credentials the agent never gets to hold.

## the moving parts

Three pieces carry everything else.

- A **task** is the unit of work and the only thing that ever runs an agent: a repository pair (or
  none, for meta-work), a prompt, a set of tools, a budget → [task files](#task-files)
- The **queue** is where tasks wait for the daemon that runs them, by priority and in parallel →
  [queue mode](#queue-mode)
- **Listeners** poll an event source and enqueue a task whenever something matches →
  [listeners](#listeners)

It ships as two binaries. `orchestrad` is the backend — the queue daemon and the HTTP API — and
`orchestra` is the client you type at, which reaches the backend over that API. See
[the two binaries](#the-two-binaries).

```
 task file      workflow       listener event      API / queue_task
      \             \                /                  /
       ─────────────► queue (priority, parallel slots) ◄──────
                             │
                             ▼
                        task runner
                             │
          clone + GitHub App token + per-repo hooks
                             │
                             ▼
            execution backend ──── agent backend
                             │           │
                             └► MCP server ◄┘
                                 (GitHub)
```

## what it does

- **Sandboxed runs.** Every agent runs under landrun: write access to its own clone and a scratch
  directory (`TMPDIR`; the shared `/tmp` only for a task without a repository),
  read+execute on the toolchain, outbound TCP to HTTPS and the MCP port, nothing else. A task can
  mount its clone read-only, which is what review tasks use. What a task may do is described apart
  from how that is enforced, so another execution model — a container, a cluster — is a backend
  rather than a rewrite → [the execution model](docs/execution.md)
- **Repository-independent tasks.** A task can name no repository at all and run in a scratch
  workspace instead of a checkout — for maintenance and coordination that spans every repository
  rather than belonging to one → [repository-independent tasks](#repository-independent-tasks)
- **Credentials the agent never sees.** A GitHub App installation token is minted per task and
  handed to `gh` for git transport only. The personal access token used for upstream pull
  requests, reviews and comments stays in the MCP server process.
- **Agents where you need them.** Every task goes through an execution backend: landrun on this
  machine by default, or a Kubernetes cluster, one pod per task, running the repository's hooks and
  validation where the agent works, with the MCP server authenticated per task →
  [kubernetes](docs/kubernetes.md)
- **Four agent backends** — `claude` (Claude Code), `vibe` (mistral-vibe), `pi` and
  `agy` (Google Antigravity) — plus a built-in agent-less backend,
  `triage`, which applies and removes labels deterministically.
- **GitHub actions as MCP tools.** Creating pull requests, comments, reviews with inline
  annotations, and reading review threads are tools, not `gh` invocations. Each task is granted a
  subset of them.
- **A queue daemon** with priorities, parallel execution backed by per-repository clone slots,
  re-enqueueing of unfinished entries, and a graceful drain on `SIGTERM`.
- **Usage-limit awareness.** Every Claude subscription limit is tracked — session, weekly, and
  the weekly limits scoped to one model family — so work is routed to an account that can still
  run it instead of into a wall. Several accounts can back one listener, used in order or
  balanced across, and what each one has spent is kept window by window and graphed →
  [usage limits](#usage-limits)
- **Listeners** that poll GitHub issues, comments, pull request reviews, labels, or an arbitrary
  shell command, and enqueue a task — or a whole workflow — when something matches.
- **Persistent identities.** A task can be performed under a named identity: it gets a memory of
  its own that carries across every run under that name → [identities](#identities)
- **Concert workflows**: YAML multi-step programs with typed step outputs, loops and conditionals.
- **Per-repository hooks** for setup, validation and teardown, with an automatic retry loop when
  validation fails.
- **Recorded history.** Every run is stored, can be grouped into a named series, and resumed with
  a follow-up prompt.
- **A native app.** One client for macOS, Windows, Linux, iOS and Android that holds *several*
  backends at once and switches between them — reading the same API the dashboard reads, over a
  bearer token kept in the OS keychain. Its own repository:
  [orchestra-app](https://github.com/chrisflav/orchestra-app) → [native app](#native-app)
- **Chat sessions the backend holds.** A conversation with an agent, in the same sandbox a task
  gets, reachable over the API from the CLI, the dashboard or a phone — and still running after
  the client that started it goes away → [interactive sessions](#interactive-sessions)

## prerequisites

It is recommended to run all of orchestra inside a virtual machine or container. Two ready-made
environments provide the full set of tools: a NixOS incus image (see the
[container section](#container)) and a Docker image running the queue daemon (see the
[docker section](#docker)).

Before starting you will need to create a GitHub App with a private key, installed on the organization owning the fork. Download the private key.

You will also want a personal access token with repo scope. The two are not alternatives: every
task mints an installation token from the App and gives it to `gh` for cloning and pushing, so
without the App no task runs at all, while the PAT covers what an installation token cannot —
pull requests against the *upstream* repository, issue comments, PR reviews, and the triage
backend. One PAT is enough until orchestra works across repositories no single token can see;
then give it several → [per-repository PATs](#per-repository-pats).

Inside the container (or VM), the following must be available (all installed
automatically when using the provided container image):

- [Lean 4 / Lake](https://leanprover.github.io/lean4/doc/setup.html) to build
  the tool
- [landrun](https://github.com/Zouuup/landrun) for sandboxing
- at least one agent CLI, installed and authenticated: `claude` (Claude Code), `vibe`
  (mistral-vibe), `pi`, or `agy` (Google Antigravity; see
  [the agy backend](#the-agy-backend))
- `gh` (GitHub CLI) for repository operations
- [pi-mcp-adapter](https://github.com/nicobailon/pi-mcp-adapter) — **Optional**
  MCP OAuth support for the **Pi agent** specifically (not needed for the other
  backends). Tested with the MCP tools defined in this project. Install in
  the container with `pi install npm:pi-mcp-adapter`.

In addition, the private key from the GitHub App must be included as a file in the container.

### the agy backend

`agy` is the command-line agent of Google Antigravity. Install it with Google's script
(`curl -fsSL https://antigravity.google/cli/install.sh | bash`), which puts a single binary at
`~/.local/bin/agy`, and run it once interactively, as the user the daemon runs as, before the first
task. That first start creates `~/.gemini/config` (which the sandbox then grants read-only) and is
where you sign in. orchestra runs it as `agy --print <prompt> --output-format stream-json
--dangerously-skip-permissions --disable-slash-commands`, plus `--model`, `--agent` and
`--conversation` when the task names them.

**Signing in: prefer an API key.** Use a Gemini API key: set `"modelProvider": "gemini"` in
`~/.gemini/antigravity-cli/settings.json` and give the key as an `api_key`
[authentication source](#authentication-sources) of the `agy` backend, or as `GEMINI_API_KEY` in the
daemon's environment. orchestra passes it as `GEMINI_API_KEY`, and a source's `base_url` as
`GOOGLE_GEMINI_BASE_URL`. A key can be scoped, and revoked without touching your Google account.

**Signing in with a Google subscription: a `google_signin` source.** Without an API key (a Google
AI Pro or Ultra subscription has none), agy needs a Google sign-in, and a sign-in is a refresh
token: in a sandbox, a prompt-injected agent could send it anywhere, and it stays valid until you
revoke Antigravity in your Google account (`agy logout` revokes nothing). So orchestra keeps the
sign-in out of every sandbox:

- The sign-in lives in a **vault**: a home directory of agy's own that only the daemon reads, which
  no sandbox and no pod is ever given. Sign in there once, interactively, as the user the daemon
  runs as:

  ```
  VAULT=~/.local/share/orchestra/agy/vault
  mkdir -p $VAULT && chmod 700 $VAULT
  HOME=$VAULT AGY_CLI_FORCE_FILE_TOKEN_STORAGE=true ~/.local/bin/agy login --no-browser
  ```

  Run the `agy` the daemon runs by its absolute path, never a bare `agy` from `PATH`: the first one
  there may be one a sandbox wrote, and it would run with the vault as its home. When the sign-in
  has to be renewed, orchestra prints this command with that path filled in.

  The vault has to be a directory of its own in `agy` in orchestra's data directory
  (`~/.local/share/orchestra/agy`, but not `agy/runs`), because no sandbox grant may reach into
  it. orchestra resolves links before it checks, and refuses a vault anywhere else.
- Configure it as the source of the `agy` backend:

  ```json
  "agents": [{"name": "agy", "auth_sources": [
    {"label": "google", "google_signin": "/home/orchestra/.local/share/orchestra/agy/vault"}]}]
  ```

  The daemon runs `~/.local/bin/agy` of its own home in the vault, where agy's installer puts it,
  and never an `agy` found on `PATH`. If agy is elsewhere, set `"agy_binary": "/abs/path/agy"` on
  the source. orchestra refuses to run an agy that lies in a directory a sandbox may write, such as
  `~/.elan` or `~/.cache`, as written or with links resolved, or when a link on the way to it does.
  A task whose own configuration file grants write access to that `agy` or a directory above it is
  refused. Every other task's grants are kept in `agy/sandbox-writable.json` in orchestra's data
  directory, and count as writable from then on, after a restart and in `orchestra usage` too.

- Only the official, unmodified `agy` refreshes the token, in the vault (`HOME=<vault> agy usage`),
  before a run when the token is more than ten minutes old and every 30 minutes while the daemon
  runs. orchestra never calls Google's token endpoint itself. To get a whole hour from a refresh,
  it marks the vault's token expired before it runs agy, which is the one edit it makes to agy's
  file.
- Each run gets a token file of its own that holds only the access token and its expiry, never
  the refresh token. agy uses such a file until five minutes before it expires, and does not read
  a replaced one. So orchestra stops a run about seven minutes before its token expires and
  continues the same conversation (`--conversation`) with a fresh token. That happens inside one
  attempt: the task stays one task, with one log, one result and one validation, and the
  continuation is told to carry on where it stopped. The stop is checked whenever the run writes
  output. A run that is silent past that point, for example while a long command runs, fails
  when agy next needs the token ("authentication failed or timed out"), and is continued the same
  way. The result counts the turns and time of every part.
- A token that stops working well before it should, as after a revocation, makes orchestra have
  agy refresh the vault before the run goes on. If that fails, the task fails with the command to
  sign in again, and `orchestra usage` shows the error.
- Your own `~/.gemini/antigravity-cli` must hold no sign-in: every agy sandbox reads it. A
  `google_signin` run refuses to start while `antigravity-oauth-token` is there. Sign out there
  (`agy logout`) and sign in to the vault instead.
- `orchestra usage` shows whether the sign-in is valid, for whom, until when its access token is
  good, and when agy last refreshed it; `--refresh` checks it now. A missing or revoked sign-in
  fails the task with the command to sign in again, and the daemon logs it at start-up and on
  each check. Signing in again is always manual: after a revocation, when agy asks for a new
  permission after an update, or, for a Workspace account, when the admin's Google Cloud session
  length runs out (1 to 24 hours).
- Under the [kubernetes execution backend](docs/kubernetes.md) the vault stays on the daemon's
  machine. The run's token file is written into the pod's home over `kubectl exec`, from memory,
  with no copy of it in a file on the daemon's machine, and the pod's image must not contain a
  sign-in of its own.

**The terms risk, plainly.** Section 6 of Antigravity's terms forbids using its OAuth tokens in
third-party software, and Google has suspended Antigravity access, not the Google account, for
it. Running the unmodified agy headless is explicitly allowed, and here agy does every refresh
itself. But orchestra still copies an access token that agy minted from the vault into another agy
run. The terms do not address that case, so it is not settled. If your Antigravity access matters
to you, use an API key, or a Google account for orchestra alone. The details are in
[docs/agy-auth.md](docs/agy-auth.md).

**State.** agy's settings, conversations and logs live in `~/.gemini/antigravity-cli`. The sandbox
grants that directory read-only, with write access only where a run stores its own output:
`brain`, `conversations`, `cache`, `log`, `crashes`, `presence`, `implicit` and
`conversation_summaries.db`. The rest stays read-only because your own, unsandboxed `agy` trusts it.
`bin` comes first on the `PATH` of every command agy runs, and `builtin` holds the skills it reads.
Those directories only exist after agy's first start, so run it once before the first task. The `conversation_id` of a run is its session id, so a follow-up resumes
it with `--conversation`. MCP servers come from `~/.gemini/config/mcp_config.json` and nowhere else:
agy has no flag, variable or setting that names another file. So each run gets a home of its own,
a directory orchestra makes for the run and points `HOME` at. Run directories are made in
`agy/runs` in orchestra's data directory, readable by the daemon's user only. A run is granted its
own directory there, and no sandbox can read another run's MCP configuration, relay token or
Google token. Every entry of your home is a
symbolic link there, so agy and the commands it runs find your sign-in, settings, conversations,
git configuration and toolchains where they always are. The sandbox still decides what may be
read or written, on the paths the links lead to, exactly as before. The one exception is
`.gemini/config/mcp_config.json`: that is the run's own copy of yours, with orchestra's server
added as `agent`. orchestra reads your file and never writes it. `.gemini/antigravity-cli` is a
directory of the run's own too, of links to every entry of yours, so that a run on a Google
sign-in can be given its own token file there. Two agy runs never see each
other's server, so agy tasks run in parallel like any other backend's, within `parallel` and
`parallel_per_repo`. Conversations are still stored in your
`~/.gemini/antigravity-cli/conversations`, so `--conversation` resumes one from any later run.
orchestra removes the run's home when the run ends, without following its links. The entries are
linked when the run starts, so something new you create in your home during a run is not in it.
Under the [kubernetes execution backend](docs/kubernetes.md) the pod's home already belongs to the
task: orchestra writes the run's `mcp_config.json` into the pod's home and nothing into its own.
orchestra also sets `AGY_CLI_DISABLE_AUTO_UPDATE=true`, so the binary does not replace itself under
a running daemon.

Earlier versions edited your `mcp_config.json` for each run and kept the original beside it as
`mcp_config.json.orchestra-backup` (or `.orchestra-absent` when you had none). If such a daemon
was killed in the middle of a run, the next agy run puts your file back. That cleanup will be
removed in a later release.

**Terminals.** agy runs every command on a pseudo-terminal, so the sandbox has to grant write
access to `/dev/ptmx` and `/dev/pts`. No other backend gets this. Landlock cannot grant less:
`/dev/pts` covers every terminal of the daemon's user, including your shells and tmux panes. An
agent can write to those terminals, and fake output there. Where the kernel still allows
`TIOCSTI`, it could also type commands into them. So under landrun, orchestra refuses to start an
agy task when `/proc/sys/dev/tty/legacy_tiocsti` is not `0`. That includes kernels older than 6.2,
which have no such switch. On such a host, set `sysctl dev.tty.legacy_tiocsti=0`. Even then, the
safer way to run agy is the [kubernetes execution backend](docs/kubernetes.md), where the agent's
terminals belong to its own pod.

**What it does not have.** agy has no option for a system prompt, so a task's `system_prompt` is
put ahead of the prompt itself. Together they are held to the size of one command-line argument,
and the system prompt gives way first. An interactive session gets the system prompt as its first
turn (`--prompt-interactive`). It has no spending cap, so `budget` does not apply. Its stream
carries no thinking text, and no goals (see [goals](#goals)). A quota hit is recognised from the
error agy reports (`RESOURCE_EXHAUSTED`, "exhausted your quota"). Its reset time is not, so a source
marked limited waits out the default back-off. orchestra does not poll agy's quota the way it polls
Claude's.

## building

```
lake build
```

Two binaries land in `.lake/build/bin/`: `orchestra` (the CLI) and `orchestrad` (the backend).
`lake build orchestra` and `lake build orchestrad` build one each.

### the two binaries

`orchestrad` is the half that runs continuously and holds the credentials: the queue daemon that
dispatches agents, and the HTTP API that everything reads and writes orchestra's configuration
through.

```
orchestrad serve                  # the API and the queue daemon, one process
orchestrad queue                  # the queue daemon alone
orchestrad dashboard --site web/dist   # the API and the web UI alone
```

`orchestra` is the client. Its configuration commands — `orchestra config`, `orchestra listener`
— are HTTP clients of `orchestrad`, so a running daemon picks up a change without a restart and
there is never a second writer racing it for the same file. `orchestra chat` is one too: the
session it talks to runs on the backend. Its other commands (`run`, `interactive`, `prepare`)
execute locally, because what they do is launch a sandbox on the machine you are sitting at.

`orchestra queue start` and `orchestra dashboard` still work and still mean what they meant: they
start `orchestrad`, looked for next to the `orchestra` binary, then at `$ORCHESTRA_SERVER_BIN`,
then on `PATH`.

## configuration

Create `~/.config/orchestra/config.json`:

```json
{
  "github_app": {
    "app_id": 12345,
    "private_key_path": "/path/to/private-key.pem",
    "installation_id": 67890
  },
  "github": {
    "pat": "github_pat_..."
  },
  "plugin_dirs": [],
  "claude_token": "...",
  "authorized_users": ["<GitHub_username>"],
  "default_organization": "my-org",
  "queue": {
    "parallel": 4,
    "parallel_per_repo": 2
  }
}
```

`authorized_users` lists the GitHub logins that may trigger a listener, for every listener that
does not set its own. `["*"]` admits every GitHub user. An empty or missing list admits nobody;
this used to mean everyone, and the daemon refuses to start while a GitHub listener would be left
admitting nobody, naming it.

Agents post on GitHub as the account their PAT belongs to. The issue, comment and PR-review
listeners do not take anything that account wrote as a trigger unless `authorized_users` names it
explicitly — `["*"]` does not admit it — so text an agent posts, by the `comment` tool or any other
way its token allows, does not start another task. Comments posted through the `comment` tool also
carry an invisible marker, and listeners skip anything carrying it whoever wrote it.

Do not list the PAT's login in `authorized_users` if you can avoid it. Trigger listeners from an
account of your own instead. An agent that reaches GitHub through kleis posts with `gh api`, so
nothing it writes carries the marker. If the PAT is your own account and you do list your login,
listeners only take what that account wrote while no task on the same upstream was running: an
issue, comment or review the PAT's account created or last edited between a task's queueing and
its last status change (two minutes either side) on that upstream is never a trigger, nor is a
label that account applied in such a window (a label listener reads the item's events for this).
Your own comments in that window are skipped as well. While a task on the upstream is pending or
running, an edited issue or comment — `updated_at` more than two minutes after `created_at` — is
not taken from anyone: an edit names no author of its own. Each item held back is logged as
`[listener] not taking …`.

The windows only come from tasks on the listener's own upstream. A task on another upstream that
can post here, a task with no repository, and resident and interactive sessions are not seen, so
nothing they post as the PAT's account is held back.
The account excluded is the one the listener's own PAT for the repository belongs to (`gh api
user`). An agent that reaches GitHub through kleis with a different PAT posts as that token's
account, which is not excluded; name it out of `authorized_users` by listing logins rather than
`"*"`. When the listener cannot learn its PAT's login, it logs a warning once and, until it can,
excludes nobody.

`default_organization` is the organisation under which orchestra may create repositories. It is
used whenever orchestra resolves the fork for a task that pushes (a task queued over the API, for
instance, names only its target): a task targets a repository its pull requests must land in, and the agent works on a *fork* it can
push to. When the GitHub App already has write access to the target, the fork is the target itself
and nothing is created; when it does not, the target is forked into `default_organization` and that
fork is what the agent pushes to. If the App cannot push to a target and `default_organization` is
unset, the task is skipped rather than dispatched at a repository it cannot push to — so set this
whenever orchestra queues work on repositories the App is not directly installed on. The App must be
installed on `default_organization` with permission to create repositories.

**A fork that already exists is reused, not re-created.** orchestra first looks for a repository
under `default_organization` whose `parent` is the target, which needs nothing but that
organisation's own installation. Only creating a fork that is not there yet goes through GitHub's
fork endpoint, and that endpoint hangs off the *source* repository: an installation token may call
it only where the App is installed on the source account as well, answering `403 Resource not
accessible by integration` otherwise. A public source does not lift that — an installation token is
scoped to its installation's repositories rather than being a user who may fork anything it can
read. Since installing the App on the source is the access forking exists to avoid, orchestra then
sends the same request with `github.pat` (or the `github.pats` entry covering the target): a user
who can read the target and create repositories in `default_organization` forks it there, and the
App, installed on that organisation, takes over. Without such a PAT, create the fork once by hand;
orchestra picks it up from then on.
It has to keep the
target's own repository name — `{default_organization}/{name}` is the single path the lookup reads,
so a fork renamed by hand, or renamed by GitHub on a name collision, is invisible to it and
orchestra goes back to needing the source-side installation.

It is also the destination of the `create_repository` MCP tool, which is the only way an agent
creates a repository from scratch rather than by forking — and the only owner that tool will use.

**A private target needs the App or a vouched-for PAT.** A task's token is minted for the *fork's*
installation, and that token is what fetches the upstream — unless the upstream belongs to another
owner the App is not installed on, and the operator named it as one the PAT may read: a
`github.pats` entry covers it, or the task was queued by an API client whose file names it
(`queue_policy.repos`, or its default repository). Then the daemon fetches the upstream with that
PAT instead, so a private upstream the App is not installed on works; a failed fetch then says the
PAT was used, so check that it is valid and covers the repository. Interactive sessions follow the
same rule, vouched for by a `github.pats` entry. The PAT goes
only to the daemon's own `git`, through that process's environment, while the workspace is prepared;
it is never written to the workspace's git configuration, and the fork's clone, the agent's token
and everything pushed or opened stay on the installation token. Public targets are fine either way.
A private target with neither cannot be fetched, and a target that cannot be forked is skipped, with
the reason on stderr under `[fork]`.

A **read-only reviewer** never forks: it pushes nothing, so it works in the pull request's own
repository and needs no writable fork at all.

**A read-only task needs no installation.** A task queued directly on a repository the App is not
installed on — a review an API client queues on the reviewed repository itself — would have no
installation to mint its token from. If the task is `read_only` (and is not a triage
task), the daemon checks it out anonymously instead, which is enough for a public repository, and
logs that it did. It uses the PAT configured for the repository instead only where the operator
named that repository: a `github.pats` entry covers it, or the task was queued by an API client
whose file names it (`queue_policy.repos`, or its default repository). Otherwise a repository chosen
by whoever queued the task, such as an agent through `queue_task`, could make the daemon read anything the
PAT can. The PAT goes only to the daemon's own `git`, through that process's environment, while the
workspace is prepared. The task itself is given no GitHub token, and its MCP server no PAT, so
`comment`, `create_pr`, `merge_pr`, `label_issue` and `get_pr_comments` decline; it reaches GitHub
only through kleis, if it has a kleis source. A task that writes is refused as before, with
`no installation found for owner '…'`.

`installation_id` is optional; if omitted it is looked up automatically.
`pat` is a personal access token used to create pull requests to the upstream
repository. The agent itself never sees this token. When one token cannot see every repository
orchestra works on, add `github.pats` beside it → [per-repository PATs](#per-repository-pats).

`claude_token` is an optional long-lived Claude OAuth token. Claude login
sessions lapse frequently; a stable token avoids repeated re-authentication.
Obtain one by running `claude setup-token` and copy the token value here. When
set, it is passed to the agent as the `CLAUDE_CODE_OAUTH_TOKEN` environment
variable.

`additional_sandbox_paths` grants every agent launched by this instance extra filesystem access on
top of what its backend already needs — `rox`/`ro`/`rw` for absolute paths, `home_rox`/`home_rw`/
`home_rwx` for `$HOME`-relative ones. A path that is or contains orchestra's own data or
configuration directory is refused (see [sandboxing](#sandboxing)). It is the usual fix when a
repository's build needs a shared cache directory:

```json
{
  "additional_sandbox_paths": {
    "home_rw": [".cache/mybuildtool"]
  }
}
```

To open a folder to a single resident instead, put `additional_sandbox_paths` in its `resident` block
([docs/interactive.md](docs/interactive.md)).

TCP ports beyond HTTPS and the MCP server are opened per backend, via `extra_ports` on that
backend's entry in the `agents` array — for a local model server, for instance.

Thinking appears in a claude trace only if the CLI is asked for it: set `"thinking_display":
"summarized"` on the `claude` entry in `agents`, which passes `--thinking-display summarized`.
It is off by default because the flag is recent and a Claude Code CLI older than it refuses to
start, so turn it on once every image and machine that runs the agent has a current CLI.

Pull requests an agent opens carry an orchestra banner. Under kleis the agent opens them itself,
with `gh`, so the banner is not something orchestra adds afterwards: it is the agent's own
attribution setting, which for claude is Claude Code's `attribution` passed through `--settings`
in place of its "Generated with Claude Code" line. The `attribution` block configures it, and is
on by default:

```json
{
  "attribution": {
    "enabled": true,
    "pr": "Generated by [orchestra](https://github.com/chrisflav/orchestra/) using {backend} ({model}), task {task}",
    "commit": "Co-Authored-By: orchestra ({backend}, {model}) <noreply@example.com>"
  }
}
```

`{backend}`, `{model}` (`default model` when the task names none), `{task}` (the task's number,
`orchestra#1234`) and `{task_id}` (its long id) are filled in per task. `commit` is unset by default, which keeps the CLI's own `Co-Authored-By` trailer;
`"enabled": false` leaves both to the CLI. The banner is set for queued tasks, not for
interactive or resident sessions. vibe, pi and agy have no comparable setting in their
CLIs, so their pull requests carry no orchestra banner.

The `execution` block chooses what runs the agent — `landrun` (the default), `local`, which does
not confine it at all, or `kubernetes`, which runs it in a pod. See
[other execution backends](#other-execution-backends).

The `queue` block sets how many tasks the daemon runs at once. Both keys default
to `1`, which is the serial behaviour, and `orchestra queue start --parallel N` /
`--parallel-per-repo N` override them for a single run.

`resume_after_restart` (default `true`) is the third key: when the daemon starts, each task the
previous daemon was killed in the middle of is queued again as a continuation of itself — same
conversation, same working tree, with a prompt telling the agent what happened — as long as the
execution backend keeps task workspaces (the kubernetes backend with `task_volumes`), the task started
within the last 24 hours, and its chain has not already been resumed three times in a row. Elsewhere
such tasks stay `unfinished` for `orchestra queue retry`. See
[docs/kubernetes.md](docs/kubernetes.md#operating-it).

`reattach_after_restart` (default `true`) goes one step further on the same backend: a task
running when the daemon is restarted is not interrupted at all. A daemon stopped by a signal (or
`orchestra queue shutdown --hand-off`) hands its running tasks over instead of draining them — their
pods, agents and validation runs keep going — and the daemon that starts next carries each one on
from where it is, same pod, same agent, same MCP endpoint. A plain `queue shutdown` still drains. A
task that cannot be handed over (on another backend, a concert step, or still setting up its pod) is
drained as before, and one the new daemon cannot pick up falls back to `resume_after_restart`. See
[docs/kubernetes.md](docs/kubernetes.md#operating-it), which also says how to roll back past it.

`parallel_per_repo` is capped separately because concurrent tasks on the same
repository each need their own clone — a *slot* — so that two agents can create
the same branch name without git refusing. Raising it costs one working tree per
slot plus a copy of the git history: a slot is cloned from a shared cache clone
with `--no-hardlinks`, so nothing written in one slot reaches the cache the others
are cloned from. (The Kubernetes backend's per-task checkouts, which no agent works
in on the daemon's machine, borrow the cache's objects instead; see
[docs/kubernetes.md](docs/kubernetes.md).) Run

```sh
orchestra prepare <upstream> <fork> --slots 2
```

with `--slots` matching `parallel_per_repo`, so each slot's init hook is paid up
front rather than charged to whichever task lands there first.

[Repository-independent tasks](#repository-independent-tasks) are pooled the same way and under
the same cap, in one pool they share with each other and with nothing else — their workspaces cost
a directory each rather than a checkout, and there is nothing to prepare up front.

One backend always runs exclusively regardless of these settings: `pi` keeps
its MCP configuration at a fixed path under `$HOME` (`~/.pi/agent/mcp.json`),
so a second concurrent run would read the first one's. A `pi` task starts only
while the daemon is otherwise idle. `agy` gives each run its MCP configuration
in a home of its own (see [the agy backend](#the-agy-backend)) and runs in
parallel.

### files and directories

orchestra separates configuration from state:

| Path | Contents |
| --- | --- |
| `$XDG_CONFIG_HOME/orchestra/` (or `~/.config/orchestra/`) | `config.json`, `secrets.json`, `prompts/`, `listeners/`, `skills/`, `identities/`, `clients/` |
| `$XDG_DATA_HOME/orchestra/` (or `~/.local/share/orchestra/`) | `orchestra.db`, clones, logs, per-identity memory |

The records — task history, queue entries, concert runs, interactive sessions and their
transcripts, usage history, listener state — are rows of `orchestra.db`, one SQLite file. They
used to be directories of one JSON file per record; a binary that finds those directories still
there imports them once, says so, and leaves them where they are. See
[docs/storage.md](docs/storage.md).

Installations predating this split keep everything in `~/.agent/`; that layout is still read, with
a deprecation warning. `orchestra migrate` moves it into place, and the import then picks the
records up.

### secrets

Values that should not sit in `config.json` — or that are shared between it and the listener
configs — can live in `secrets.json` next to it:

```json
{
  "github_pat": "github_pat_...",
  "work_pat": "github_pat_..."
}
```

Every `{{key}}` occurrence in `config.json` and in listener configs is replaced with the
corresponding value before the file is parsed, so `"pat": "{{github_pat}}"` works in either.
The file is optional; when absent, nothing is substituted.

A `{{key}}` that `secrets.json` does not define is left standing verbatim, which for most settings
is a visible mistake. For a token it is not: the entry keeps a non-empty, token-shaped value that
authenticates as nobody. `github.pats` therefore refuses to load an entry still holding one — see
below for why that particular failure is worth catching early.

## per-repository PATs

One personal access token covers one account's repositories. When orchestra works across
repositories that no single token can see — a personal account and an organisation, two
organisations, a client's repository beside your own — name a token per repository in
`github.pats`:

```json
{
  "github": {
    "pat": "{{github_pat}}",
    "pats": [
      { "label": "work",     "token": "{{work_pat}}",     "repos": ["acme/*", "acme-labs/tooling"] },
      { "label": "consult",  "token": "{{consult_pat}}",  "repos": ["acme/client-work"] }
    ]
  }
}
```

Each entry needs a unique `label` (used in diagnostics — orchestra never logs the token itself), a
`token`, and the `repos` it covers. A pattern is `owner/name`, `owner/*`, or `*` for everything;
matching is case-insensitive, as GitHub's own names are. Nothing else is a pattern — `acme-*/x`
and `acme/widget*` are rejected at load rather than silently matching nothing.

**The most specific match wins**, so a config reads top-down: the broad line for an account, then
the individual repositories that are exceptions to it. Exact `owner/name` beats `owner/*` beats
`*`, whichever order they are written in; two entries claiming the same repository at the same
specificity resolve to the one written first. A repository no entry covers falls back to
`github.pat`, so adding a second token cannot change where an existing repository's calls go.

The token is resolved per repository at every point a PAT is spent: the MCP server's `create_pr`,
`merge_pr`, `label_issue`, `comment` and `get_pr_comments`, the triage backend, and — per
repository within a single tick — listener polling. A
listener's `repos` list may therefore span accounts. Because GitHub's rate limits are per token,
splitting a busy listener across two also raises its ceiling; polling is the heaviest PAT consumer
there is.

Two things it deliberately does not do. It is not selected per task the way an agent
[authentication source](#authentication-sources) is: which PAT is *correct* is a property of the
repository, not a choice, and keying it by repository is what reaches the dispatch paths — a task
enqueued by a listener, a concert step — that have nowhere to name a label and would otherwise
fall back to the wrong account. And it does not extend the GitHub App: cloning, pushing, forking
and merging all run on installation tokens, so a repository in a new organisation still needs the
App installed there, or `default_organization` set so orchestra can fork into somewhere it can
push.

Get the mapping wrong and the symptom is misleading: GitHub answers a read a token is not
entitled to with a **404**, the same answer it gives for a repository that does not exist. So a
misrouted token reports "no such repository" on a repository that plainly exists. To keep that
from happening quietly, a `pats` block that is present but unreadable fails the whole config
rather than being skipped, entries with a blank token or an unsubstituted `{{secret}}` are
refused, and `orchestrad` prints the coverage — labels and patterns, never tokens — at startup:

```
GitHub PAT sources (2, most specific match wins; anything uncovered falls back to github.pat):
  work: acme/*, acme-labs/tooling
  consult: acme/client-work
```

## authentication sources

The `agents` array in `config.json` lets you configure multiple named
authentication sources per backend. Each source carries either an OAuth token
or an API key:

```json
{
  "github_app": { "..." : "..." },
  "agents": [
    {
      "name": "claude",
      "auth_sources": [
        { "label": "work", "oauth_token": "sk-ant-oat-..." },
        { "label": "personal", "api_key": "sk-ant-api-..." }
      ],
      "default_auth_source": "work"
    },
    {
      "name": "vibe",
      "auth_sources": [
        { "label": "main", "api_key": "mistral-..." }
      ]
    }
  ]
}
```

Each authentication source object has the following fields:

- `label` — unique name within the backend, used to reference the source
- `oauth_token` — an OAuth token (sets `CLAUDE_CODE_OAUTH_TOKEN` for the
  claude backend)
- `api_key` — an API key (sets `ANTHROPIC_API_KEY` for claude,
  `MISTRAL_API_KEY` for vibe)
- `base_url` — optional base URL used with `api_key` (sets
  `ANTHROPIC_BASE_URL` for claude)

Exactly one of `oauth_token` or `api_key` must be present per source.

The `default_auth_source` field selects which source is used when a task does
not specify one. When omitted and only one source is configured, that source
is selected automatically. It also accepts a *list*, which pools the accounts
it names instead of pinning one — see
[defaulting to several sources](#defaulting-to-several-sources).

To select a specific source in a task, set the `auth_source` field:

```json
{
  "upstream": "owner/repo",
  "fork": "org/repo",
  "mode": "pr",
  "prompt": "Fix the bug.",
  "auth_source": "personal"
}
```

The same `auth_source` field is available on queue entries and listener
actions.

The legacy flat fields (`claude_token`, `anthropic_api_key`,
`anthropic_base_url`, `anthropic_auth_token`) still work when no `agents`
array is present, so existing configurations remain valid.

### using several sources, and failing over between them

A task, queue entry or listener action can name *several* candidate sources
instead of one, and say how to choose between them:

```json
{
  "upstream": "owner/repo",
  "fork": "org/repo",
  "mode": "pr",
  "prompt": "Fix the bug.",
  "auth_sources": ["work", "personal"],
  "auth_mode": "ordered"
}
```

- `ordered` (default) — use the sources in the order listed, falling through
  to the next when one is out of quota. Burn the subscription first, then the
  API key.
- `distribute` — spread work across every source that is not limited, by where
  each source's limits are *projected* to stand rather than where the last poll
  left them. The projection adds, to the polled session and weekly usage, what
  the agents already running on the source and the one about to start are
  expected to consume before the window resets (a learned rate per
  running-agent hour; see `Orchestra.Usage.Estimate`). Sources with headroom
  under that projection — session at most 80%, weekly at most 98% — come
  first; among them, the one with the most weekly capacity left to lose per
  hour until its weekly reset goes first, so a week about to expire is spent
  before a fresh one. When no source has headroom, work still starts, on the
  source projected to go least far past it; it waits only when every source
  is actually limited. Ties (rare between polled sources, whose reset times
  differ) are broken by least-recently-used.

Which source ran a task is recorded on its queue entry. Under `distribute` the
choice is made and stamped while the daemon holds its claim lock, so parallel
workers cannot all read the same pre-dispatch state and pick the same account.

`auth_sources` takes precedence over `auth_source`; either can be omitted, in
which case `default_auth_source` applies as before.

### defaulting to several sources

Naming candidates per task only reaches the paths that have somewhere to write
them. One does not: a concert step is built from its own YAML, which has no auth
fields. It arrives at resolution naming nothing, so it takes whatever
`default_auth_source` says — and a single label there means every workflow
step runs on one account while the others idle.

Give the field a list to pool them instead:

```json
{
  "name": "claude",
  "auth_sources": [
    { "label": "work",     "oauth_token": "sk-ant-oat-..." },
    { "label": "personal", "oauth_token": "sk-ant-oat-..." }
  ],
  "default_auth_source": ["work", "personal"],
  "default_auth_mode": "distribute"
}
```

`default_auth_mode` takes the same two values as a task's `auth_mode` and means
the same things. It is what the pool is walked with when the task says nothing —
which is the point, since a task that names no mode must not be read as asking
for `ordered`, and walking a pool in `ordered` picks the first account every
time. A task that *does* set `auth_mode` still gets it, with or without
candidates of its own.

The narrower forms win. A task's own `auth_sources` beats the pool, a task's
`auth_source` pins past it, and a `default_auth_source` written as a plain
string keeps pinning as it always did.

A pool label that is not among the backend's `auth_sources` is dropped. Under
`distribute` an unknown label would otherwise be *preferred* — nothing has been
recorded against it, so it looks like the least-consumed account — and the task
would then fail against a source that has no credentials behind it. Both keys
are parsed strictly when present: a misspelled `default_auth_mode` fails config
load rather than quietly reverting the pool to `ordered`.

**Which source a task runs on is decided when it starts, not when it is
queued.** An entry can sit in the queue for hours, and the account that was
free when a listener created it may be exhausted by the time a worker picks it
up. The daemon resolves the list at claim time and records the winner on the
entry.

### usage limits

Orchestra tracks how much of each subscription is left, so it can route around
a limit instead of running into it. For OAuth sources it polls the same
endpoint Claude Code itself uses, which reports every limit at once: the
rolling session window, the weekly total, and weekly limits scoped to a single
model family.

```
$ orchestra usage --select --model claude-opus-4-8
claude:
  work [oauth]: BLOCKED (weekly_scoped limit for Opus at 100%, resets in 16h 22m)
    session: 13% [normal], resets in 1h 51m
    weekly_all: 77% [warning], resets in 16h 22m
    weekly_scoped (Opus): 100% [critical], resets in 16h 22m
  personal [api-key]: available
    no subscription limits to report (API-key sources are billed per token)
  → would select: personal (ordered)
```

Two details matter in practice:

- **Model-scoped limits only close one model family.** An exhausted weekly-Opus
  window leaves Sonnet work on the same account perfectly runnable, so
  availability is a question about *(source, model)* — not about the account.
  Pass `--model` to ask about a specific one.
- **A limited source does not cancel anything.** Queue entries that would land
  on it stay pending and run when the window resets; entries on any other
  source, backend or model family keep going. Earlier versions cancelled every
  pending entry sharing a backend, which threw away work that was about to
  become runnable.

Limits are learned two ways, and the two cover each other: the poll sees a
limit coming and knows the exact reset time, while a run that comes back
rate-limited is recorded immediately, before anything else can be dispatched to
that source. A resident's session records it as soon as Claude Code reports a
`rate_limit_event` with status `rejected`; the `allowed` and `allowed_warning`
events it sends along the way are not limits and leave the source available. An
event with no status (from an older CLI) counts only if its reset lies ahead. Both write a row of `usage_source` in `<data>/orchestra.db`, which
is shared across processes — a limit `orchestra run` discovers in a terminal
stops the daemon from dispatching to that source too.

Every poll is also kept, so the account's past is readable and not only its
present. It is kept one record per *window* rather than one per poll: a session
window and a weekly total are counters that fill and then reset, so the peak
reading inside one is what that session or that week consumed. The records are
rows of `usage_window`, they are what the [dashboard's](#dashboard) usage graphs
are drawn from, and they are bounded — 240 windows per series, nothing older
than six months.

A window is identified by the reset time every poll inside it reports, so a new
reset time is a new window; where nothing reports one, utilisation that dropped
is what marks the rollover. Only polls are recorded. An observed hit knows that
a limit was reached but not where its counter stood, so folding one in would
invent a reading rather than keep one — the poll that follows it reports the
real number.

API-key sources have no subscription window to poll (they bill per token
against an organisation), so they are always considered available until a run
proves otherwise.

Polling is an account-metadata call, not an inference call: **it costs no input
or output tokens and consumes none of the quota it reports.** It is metered as
*requests*, though, and the budget is small: about five of them before the
endpoint answers `429` with a `retry-after` of five minutes, so roughly one
request per minute per token — shared by everything that polls.

There is therefore one poller, and everything else reads what it wrote. The
daemon refreshes each source every five minutes; dispatch goes to the network
only if the stored numbers are older than that, which while the daemon is up
they never are. A poll that fails backs off before anything retries it — for as
long as the server's `retry-after` asks after a `429`, a minute otherwise —
because a failed poll leaves the source stale, and a stale source with no
backoff is re-polled by every claim decision until the budget is gone.
`orchestra usage` reuses fresh data too; pass `--refresh` to force a poll or
`--cached` to make none. While a backoff is in effect the command says so, and
dispatch falls back to the last known limits — an unreachable endpoint is never
treated as an exhausted account.

`orchestra usage` flags: `--backend` to narrow to one backend, `--model` to
judge model-scoped limits, `--cached` to skip polling, `--select` to also show
which source a task queued now would be dispatched to, and `--auth_mode` to
simulate `distribute` instead of `ordered`.

System prompts can be placed in `~/.config/orchestra/prompts/`. The file
`~/.config/orchestra/prompts/default.md` is loaded automatically; named prompts can be
referenced via the `system_prompt` field in a task file.

### the plan a setup-token cannot state

Claude Code checks a model's entitlement against the subscription it is
holding, and it learns that subscription from the account profile it fetches at
`/login`. A long-lived `claude setup-token` — which is what an `oauth_token`
source carries — has inference scope and nothing else, so that profile is never
fetched and the client ends up holding no plan at all. Checks that cannot
confirm the subscription covers a model then fail closed: a Max account is told
that Fable, a standard part of that plan, requires usage credits
([anthropics/claude-code#79597][fable-issue]). The server grants the very same
token Fable perfectly well — it is the client refusing, in the plan's name.

In that mode the client reads the plan and the rate-limit tier from
`CLAUDE_CODE_SUBSCRIPTION_TYPE` and `CLAUDE_CODE_RATE_LIMIT_TIER` instead of
from a profile, precisely because there is no profile to read. So orchestra
sets both beside every OAuth token it passes — an `oauth_token` source or the
legacy flat `claude_token`: `max` and `default_claude_max_20x`, the plan its
accounts are on. Nothing to configure, and nothing granted by it — every
request is still authorised and priced by the server against the token, so the
value can only make the client's local guess right or wrong. API-key sources
get neither: they bill an organisation per token and have no subscription to
describe.

[fable-issue]: https://github.com/anthropics/claude-code/issues/79597

## task files

Tasks are described in a JSON file:

```json
{
  "tasks": [
    {
      "upstream": "owner/repo",
      "fork": "your-org/fork-repo",
      "tools": ["create_pr"],
      "prompt": "Implement feature X and open a pull request.",
      "budget": 8.0
    }
  ]
}
```

Fields:

- `upstream` — upstream repository in `owner/repo` format. Omit it together with `fork` for a
  [repository-independent task](#repository-independent-tasks)
- `fork` — fork repository the agent has write access to. A task names both repositories or
  neither; naming one is an error
- `prompt` — instruction sent to the agent
- `goal` — condition the run is held to: the agent may not stop before it holds, and a second
  model call decides whether it does. Keep it one short, checkable sentence — it is judged on its
  own, without the prompt around it. Only the `claude` backend can enforce one today; the others
  say so on stderr and run without it → [goals](#goals)
- `tools` — optional tools granted to this task on top of the always-available ones; see
  [MCP tools](#mcp-tools)
- `mode` — legacy shorthand for `tools`, kept for compatibility: `"fork"` grants nothing, `"pr"`
  grants `create_pr`. Ignored when `tools` is present
- `backend` — `"claude"` (default), `"vibe"`, `"pi"`, `"agy"`, or the agent-less
  backend `"triage"`. `"opencode"` was removed, and a task file that still names it is refused
  when it is loaded; so is `"merger"`, which went with the projects subsystem
- `model` — optional model override passed to the agent
- `agent` — optional sub-agent name passed to the backend
- `auth_source` — label of the authentication source to use
- `auth_sources` — candidate authentication sources, tried per `auth_mode`; takes precedence over
  `auth_source` → [authentication sources](#using-several-sources-and-failing-over-between-them)
- `auth_mode` — `"ordered"` (default) or `"distribute"`
- `system_prompt` — optional name of a file in `~/.config/orchestra/prompts/` (without
  `.md`); defaults to `default.md` if present
- `budget` — maximum spend in USD (default `4.0`)
- `read_only` — mount the clone read-only; used by review tasks
- `memory` — which shared memory directories the agent may persist to: `"none"`, `"global"`,
  `"project"`, or `"both"` (default). See [memory directories](#memory-directories)
- `identity` — name of the [identity](#identities) this task is performed under. The task gets
  that identity's own memory. Naming one that is not configured fails the task
- `priority` — queue priority, higher runs first (default `10`)
- `series` — name of the series this run belongs to
- `issue_number` — GitHub issue or PR the task was launched from; enables the `comment` tool
- `pr_labels` — labels applied to every pull request `create_pr` opens during the task, created on
  the target repository if missing
- `triage_add_labels` / `triage_remove_labels` — labels the `triage` backend applies
- `spawn_policy` — what this task may itself put on the queue through the `queue_task` tool, and
  how much of it. Absent means nothing, and the tool is not offered →
  [queueing tasks from inside a task](docs/queue-task.md)
- `execution_image` — the container image the task runs in, on the `kubernetes` backend, for work
  that needs tools of its own. It beats the repository's own image and the operator's
  per-repository pin, unless that pin is `absolute`, and is held to `allowed_task_images`; on
  landrun and local it is logged and the task runs on the host as usual.
  Listener actions, workflow steps (`execution-image`) and API clients take it too →
  [what is installed, when repositories
  disagree](docs/kubernetes.md#what-is-installed-when-repositories-disagree)
- `checkout` — the commit to check the workspace out at instead of the default branch:
  `{"commit": "<full sha>", "fetch_ref": "refs/pull/7/head", "isolate": true}`. The daemon fetches
  and checks it out on a detached `HEAD` before the sandbox exists — which a read-only task cannot
  do for itself — and fails the task if the commit cannot be had. → [checking out a
  commit](#checking-out-a-commit)
- `resources` — Kubernetes container `resources` for the task's pod on the `kubernetes` backend,
  e.g. `{"requests": {"cpu": "2", "memory": "8Gi"}, "limits": {"cpu": "12", "memory": "28Gi"}}`.
  Replaces `execution.options.resources` whole for this task, and is kept by retries, resumes and
  continuations; it must be an object. The namespace's `ResourceQuota` still applies, so a pod
  asking for more than it leaves room for waits and goes back to `pending`. Ignored by landrun and
  local. Task files set it, and so can anything that reaches the daemon's control socket →
  [sizing one task's pod](docs/kubernetes.md#sizing-one-tasks-pod)
- `node_selector` — Kubernetes `nodeSelector` for the task's pod on the `kubernetes` backend, e.g.
  `{"kubernetes.io/hostname": "attic"}`, for a task that must run on one node of several. Replaces
  `execution.options.node_selector` whole for this task, and is kept by retries, resumes and
  continuations; it must be an object of strings. `orchestra queue add --node <name>` sets the
  hostname form for every task it queues (`--node-selector <json>` any other). A pod whose node has
  no room waits and goes back to `pending`. Ignored by landrun and local → [several
  nodes](docs/kubernetes.md#several-nodes)

## checking out a commit

A task normally starts on an up-to-date default branch. A review of a pull request wants the pull
request's head instead, and a task scored against a past commit must not see what was merged after
it. `checkout` says where the workspace should stand:

```json
{ "upstream": "acme/widgets", "fork": "acme/widgets", "read_only": true,
  "prompt": "Review pull request #7.",
  "checkout": { "commit": "4f1c…e9a2", "fetch_ref": "refs/pull/7/head", "isolate": true } }
```

- `commit` — the full 40- or 64-hex commit name, lower case. A branch or an abbreviation could
  come to mean another commit between queueing and running.
- `fetch_ref` — `refs/pull/<n>/head`, `refs/pull/<n>/merge` or `refs/heads/<branch>` on the
  upstream: fetched, and the commit must be it or an ancestor of it. Without one, the upstream's
  branches are fetched and the commit must be reachable from one of them. Either way a commit is
  only ever checked out if the task's own upstream has published it. Prefer `refs/pull/<n>/head`:
  GitHub stops updating `merge` once a pull request is closed or conflicts, and drops it.
- `isolate` — run the task in a repository holding only the commit and its history: no branches,
  no tags, no remote-tracking refs, no remotes, no reflog, and none of the objects that came after
  it, so `git log --all` and `git cat-file --batch-all-objects` reach nothing past it. The commit's
  parents are still there: a task that sees a commit sees how it was reached. With no remotes, a
  `gh` call in it has to say `--repo owner/name`, and nothing can be pushed from it, so it suits
  read-only work. No build output is carried into it or out of it on a backend that keeps
  workspaces.

**How it is made.** Never in a pooled slot. For each such task the daemon fetches the upstream's
branches and the `fetch_ref`, by the upstream's URL and with its own token, into a repository only
it touches, with replacement objects, grafts, hooks and every configuration file but that
repository's own switched off. It checks the commit there, against the refs that fetch just wrote,
and builds the task's tree from it: an ordinary repository on a detached `HEAD` at the commit, or
the isolated one. A slot an earlier agent wrote into — a planted ref, a `refs/replace/`, a hook —
plays no part. The cost is a fresh fetch of the upstream's history for every such task, which for a
large repository is a large pack, and a tree that starts without the build output a slot keeps.

**Its configuration is the default branch's.** The commit's own `.orchestra/` is part of what the
task looks at, and nothing more: `config.json` (`execution.image` among it), `init.sh`, `before.sh`,
`validation.sh` and `after.sh` are taken from the upstream's default branch, copied by the daemon
into a directory of its own before the commit is checked out, and run from there. A symlink in
that copy that leads outside it, or nowhere, fails the task: the hooks would otherwise run a file
the copy does not hold.

**Hooks still run in the commit's tree**, and what they call reads it: `lake` and elan follow the
commit's `lean-toolchain` and `lakefile`, `npm`, `uv` and `make` its scripts. Anyone can publish a
commit to an upstream as a pull request. So on `landrun` and `local`, which run hooks on the
daemon's machine outside any sandbox, a checkout is refused — when it is queued, from every path,
and again when it runs — unless `"execution": {"allow_checkout_hooks_on_host": true}` is set, for a
deployment where everyone who can name a commit is trusted; each such task then logs a warning.
Use the `kubernetes` backend, which runs hooks in the task's pod, for checkouts named by API
clients or agents. A checkout is refused for the `triage` backend, which runs no agent on one.

**What isolation is not.** It holds within git only. The agent still has the network, the token
the task was given, and the memories it is granted; a determined task can fetch what came after
the commit from GitHub itself. For a scored task, withhold those as well — a read-only token, a
kleis narrowing, `memory: "none"`. On `landrun`, as every task with a repository, an isolated task
gets a scratch directory of its own as `TMPDIR` instead of the shared `/tmp`, so it cannot read what
other tasks leave there; on `local`, which confines nothing, `isolate` is refused.

That scratch directory is the only temporary directory such a task may write: a tool that
hard-codes `/tmp` fails there. So can one that puts a Unix socket under `TMPDIR` (`gpg-agent`,
`ssh-agent`, `tmux`, some test harnesses): the directory is
`<data>/repos/<owner>/<fork>-tasks/<id>.tmp`, and a socket's path may be at most 108 bytes long. A
shorter data directory (`XDG_DATA_HOME`) is what makes room.

A task file, a queue entry, `queue_task` and an API client's request may carry a checkout; a retry,
a restart resume and the continuations built from a task record carry it on. On `kubernetes` with
task volumes a continuation gets its predecessor's workspace back, tree and edits included, and no
new tree is built for it; elsewhere it gets a fresh tree at the same commit, so a writable task
checked out at a commit loses its uncommitted edits across a continuation. `orchestra run` outside
the queue builds the same per-task tree and never touches the cache clone. The tree, the source,
the configuration copy and the scratch directory are removed when the task ends, by a daemon that
picked the task up too; a crash's leftovers go with the startup sweep, which leaves a picked-up
task's alone, and any temporary `refs/orchestra/*` with them, whatever their age.

## repository-independent tasks

A task that names no `upstream` and no `fork` runs with nothing checked out. It is sandboxed like
any other task, but instead of a clone slot it gets an empty scratch workspace, and the tools that
act on a repository are withheld from it.

```json
{
  "tasks": [
    {
      "prompt": "Go through the open pull requests across our repositories and write up which of them are blocked on one another.",
      "budget": 6.0
    }
  ]
}
```

This is the shape meta-work takes: maintenance across the whole set of repositories, coordinating
efforts between them, anything where checking out one
repository would mean picking an arbitrary one of the several the task is about.

What such a task gets, and what it does not:

- **A scratch workspace** at `~/.local/share/orchestra/workspaces/`, mounted read-write, and
  `/tmp`. It is *emptied* between tasks rather than cleaned selectively — a clone slot can keep
  gitignored build output because git says which files those are, and a workspace has nothing
  that could draw that line. Anything meant to outlive a run belongs in a memory directory.
- **The task tools** — `get_task_input`, `submit_task_output`, `health`.
- **`create_repository`**, which creates a repository in `default_organization` rather than acting
  on one the task named, so there is nothing about it a repository-independent task lacks. Starting
  a repository that does not exist yet is meta-work like any other.
- **No `create_pr`, `merge_pr`, `label_issue` or `comment`.** Asking for one in `tools` is reported
  on stderr and dropped, and the MCP server refuses the call as well. `get_pr_comments`, which no
  task has to ask for, is simply not offered — nor is `refresh_token` when there is no
  installation behind it.
- **No per-project memory.** There is no upstream to name a directory after, so `memory: "project"`
  resolves to nothing and `"both"` to the global directory alone — which is the right home for
  what work spanning repositories learns anyway.
- **A GitHub App token only if the config says which installation.** With `installation_id` or
  `default_organization` set, one is minted and reaches `gh` in the sandbox as `GH_TOKEN`; with
  neither, the task runs without GitHub credentials rather than refusing to start.

The `triage` backend needs a repository by definition and refuses to run without one.

Workspaces are pooled the way clone slots are, so `--parallel-per-repo` bounds how many
repository-independent tasks run at once — they share one pool with each other, and with nothing
else. A continuation goes back to its predecessor's workspace and keeps the files there, on the
same terms as a continuation on a repository.

Listeners and concert workflows can queue these too: a listener whose action names no
`upstream`/`fork` (and whose event source supplies neither) queues a repository-independent task,
and so does a workflow step with no repositories at either the step or the program level.

## sandboxing

Agents are confined with landrun, which uses the Linux Landlock LSM — no container or VM is
involved, so this works inside the Docker image as well. A task's agent gets:

- read+write+execute on its own clone (read+execute only when `read_only` is set) and read+write
  on `/tmp`
- read+execute on the toolchain paths its backend declares, and read+write on the `$HOME`
  subdirectories that backend needs for its own configuration and state
- read+execute on plugin directories, read+write on the memory directories permitted by `memory`
- outbound TCP to port 443 and to the local MCP server port, plus any `extra_ports` configured for
  the backend
- `GH_TOKEN` (the installation token) and the selected authentication source's key in the
  environment — nothing else is inherited beyond `SHELL`, `PATH`, `HOME`, `USER` and `TERM`

With `kleis` configured the sandbox gets no `GH_TOKEN`: it reaches GitHub — and whatever else the
task's kleis spec names — through a credential proxy on a token made for the task, and may connect
to the proxy's port as well. See [docs/kleis.md](docs/kleis.md).

**Nothing reaches orchestra's own directories.** The data directory (`$XDG_DATA_HOME/orchestra`,
by default `~/.local/share/orchestra`) holds every clone of every repository, every task's log,
the queue's control socket and `dashboard.secret`; the configuration directory
(`$XDG_CONFIG_HOME/orchestra`, by default `~/.config/orchestra`) holds `secrets.json` and the API
clients. No grant may be one of them, lie inside one, or contain one: the agent backends' home
grants name precise subpaths (`~/.local/bin`, `~/.local/share/claude`, …) rather than `~/.local`,
and landrun drops any grant that would reach either directory — from a backend, from
`additional_sandbox_paths` or anywhere else — with a warning, since a Landlock rule on a directory
covers everything below it and cannot carve out an exception. The comparison is made on the
resolved path, the one landrun will actually open: a symlink to the data directory, or
`~/.local/bin/../share/orchestra`, is refused like the directory itself. The task's own checkout,
plugins and memories are the one exception: orchestra grants those itself, deliberately, and they
may lie inside these directories but never contain one, so a `plugin_dirs` entry of `~/.local` is
refused too. Keep the GitHub App's private key inside the configuration directory, or anywhere no
grant reaches.

**No agent listens where orchestra answers.** An `extra_ports` entry is granted for both connecting
and listening, but never listening on the dashboard's port (8080 by default, or whatever
`orchestrad dashboard --port` bound, or the port of a loopback `$ORCHESTRA_API_URL`), nor on the
task's own MCP port. An agent listening on 8080 while the dashboard is down would be handed the
bearer password by the next `orchestra` command; such a grant is dropped with a warning.

Two more home paths are held back for the same reason. `~/.gitconfig` and `~/.config/git` are
granted read-only: the daemon runs `git` as the same user outside the sandbox, and an agent that
could set `core.hooksPath` or a `url.*.insteadOf` there would run code, or redirect a fetch, the
next time the daemon touched a clone. `~/.config/gh` is not granted at all: its `hosts.yml` is the
operator's own GitHub login, and an agent's `gh` authenticates with the `GH_TOKEN` it is given.

**The daemon's own programs are not the agents'.** At its start the daemon drops from its own `PATH`
every directory an agent may write (`~/.elan`, `~/.cache`, `/tmp`, the data directory, …), so the
`git`, `gh`, `kubectl` and `landrun` it runs with its credentials are never one an agent put there;
`orchestra run` and `orchestra resume` do the same. A queue entry whose own configuration file
(`config_path`) grants agents a directory that is still on that `PATH` through
`additional_sandbox_paths` is refused rather than run: name the directory in the daemon's own
configuration as well, so it is dropped at the start.
Agents and the repository's scripts are still given the `PATH` the daemon started with. Nor is a
run's environment on `landrun`'s command line, which every process on the machine can read: the
values travel in `landrun`'s own environment, by name.

**Nothing an agent started outlives its task.** Landlock limits what a process may touch, not how
long it lives. Each agent run (under `landrun` and `local` alike) is started in a session and
process group of its own, and when the task ends every one of those groups is killed. A build
server or a `nohup`ed loop the agent left behind cannot go on writing to the clone the next task
is handed. A process that leaves its group by calling `setsid` itself is found by a mark every run of
the task carries in its environment (`ORCHESTRA_SESSION`), and killed too; only one that also clears
its environment escapes, which a cgroup or a PID namespace would catch. An interactive run in
orchestra's own terminal keeps the terminal's group.
Being in sessions of their own, the daemon's agent runs are also out of reach of the terminal the
daemon was started from: Ctrl-C there signals the daemon alone, not the agents. An agent run
ends with its task; one left behind by a daemon that was killed outright has to be stopped by
hand (`ps -o pid,pgid,args`, then `kill -- -<pgid>`).

`orchestra run --debug` prints the exact landrun invocation before executing it, which is the
quickest way to find out why an agent cannot see a path. A path that does not exist cannot be
granted — orchestra warns about missing `$HOME`-relative paths rather than letting the agent hang.

### other execution backends

What an agent is allowed to do and how that is enforced are two separate things: a task's needs
are described once, as a backend-neutral spec, and an *execution backend* renders it. `landrun` is
the default and the one described above. `local` runs the agent with no confinement at all, for
machines without Landlock — an agent under it can read and write everything the daemon can,
orchestra's own credentials included, so it is opt-in and says so on every launch. `kubernetes`
gives each task a pod on a cluster — one per task, reused for every command in it — and runs
everything there — the repository's hooks, the agent,
the validation script and its retries — with the checkout copied in when the task starts and back
out when it ends → [running agents on a Kubernetes cluster](docs/kubernetes.md)

```json
{
  "execution": {
    "backend": "landrun"
  }
}
```

An unknown name, or a backend that cannot run on this machine, fails the task at the start with
one line saying which — before the clone and the token, and without burning the retry budget.
[docs/execution.md](docs/execution.md) describes the interface and what adding a backend that runs
agents elsewhere (a container, a Kubernetes pod) involves.

## MCP tools

The agent has access to the following tools via the built-in MCP server. `health`, `refresh_token`,
and `get_pr_comments` are always available; `create_pr`, `merge_pr`, `label_issue`, `comment` and
`create_repository` must be enabled explicitly by adding them to the `tools` list in the task
configuration.

With `kleis` configured, `refresh_token`, `get_pr_comments`, `create_pr`, `merge_pr`,
`label_issue` and `comment` are not offered: the agent does these with `gh api` through the proxy,
and the tool names in `tools` become facts on the task's token that kleis's grants read. See
[docs/kleis.md](docs/kleis.md).

- `health` — check that the MCP server is running
- `refresh_token` — refresh the GitHub App installation token
- `get_pr_comments` — fetch review threads for a pull request
- `create_pr` — create a pull request on the upstream repository
- `merge_pr` — merge a pull request on the upstream repository, authenticated by the configured
  PAT. Takes `pr_number`, plus an optional `merge_method` (`merge` | `squash` | `rebase`,
  default `squash`) and `delete_branch` (default `true`). A pull request that is already merged, closed, still a draft, in conflict with its base
  branch, or held back by branch protection is refused with that reason, for the agent to report
  back. Grant it deliberately: holding `create_pr` does not imply it, and most tasks have no
  business merging anything — a review task that should land what it approves is the case it was
  added for
- `label_issue` — add and remove labels on an issue or pull request of the upstream repository:
  the triage tool. Takes `issue_number` plus `add` and/or `remove`, each a list of label names.
  Only labels the repository already defines can be applied — an unknown name is refused with the
  list of labels that do exist, rather than creating one — and names are matched
  case-insensitively. An addition the issue already carries and a removal it does not are reported
  and skipped, so calling twice changes nothing. Unlike `comment`, it can label any issue, not
  only the one the task was launched from
- `create_repository` — create a new repository in `default_organization`, the organisation tasks
  are forked into. Takes `name` plus optional `description`, `private` (default `true`) and
  `auto_init` (default `false`, i.e. an empty repository ready for a first push). The owner is not
  an argument: the configured organisation is the one place the operator has already agreed is
  orchestra's to write to, and the tool refuses when none is set. Unlike forking it is not
  idempotent — a name the organisation already uses is refused rather than handed back, so a push
  never lands in a repository the task did not just create. Authenticated by the organisation's own
  GitHub App installation, which needs the `Administration: read and write` permission. The result
  carries a token to push with, scoped to the new repository alone and expiring in an hour like
  every installation token — the agent is given it as a remote URL to use once, not as a `GH_TOKEN`
  to export, since that variable is what authenticates its work on its own fork. A token from
  `refresh_token` is minted for whichever installation the task runs under, so it reaches the new
  repository only when that installation covers `default_organization` — which is the case when
  the task works on a fork, and not when the App could push to the target directly. Grant it
  deliberately, like `merge_pr`
- `comment` — post a comment on the issue or pull request the task was launched from.
  Supports four modes:
  - **regular comment**: provide only `body`
  - **PR review**: provide `body` and set `review: true`; optionally include `inline_comments`
  - **reply to inline comment**: provide `body` and `reply_to_comment_id`
  - **new inline comment**: provide `body`, `path`, and `line`

  The `comment` tool requires the task to carry an `issue_number` (set automatically by the
  listener when triggered from an issue or pull request).

- `queue_task` — put a task on orchestra's queue for an agent to pick up. This is the one tool
  the `tools` list cannot enable: what it may do — which backends, models, tools and repositories
  a queued task may be given, and how many may be queued — is written in the task's
  `spawn_policy`, and a task without one is not offered the tool at all. Everything the agent omits is inherited from the
  queueing task, so an empty policy still lets it queue more of itself and nothing else, and a
  queued task never carries a policy of its own → [queueing tasks from inside a
  task](docs/queue-task.md)

- `read_task_log` — read the log of a task queued with `queue_task`. Offered to a resident that has
  `queue_task`, for its own entries only → [a resident reading its tasks'
  logs](docs/queue-task.md#a-resident-reading-its-tasks-logs)

## skills

`skills/` is a Claude plugin directory loaded into every agent by default. It carries one skill:

- **`orchestra-pull-requests`** — opening PRs, commenting, reading review feedback.

It exists mainly to state one rule the agent cannot infer: **`gh` must never be used for pull
requests or issues.** Everything goes through the MCP tools, which select the right credential
(PAT vs GitHub App token), record what the task did, and enforce the per-task permission groups.
`gh` is authenticated for git transport only. Plain `git` is fine.

Install by copying into the config directory, from where orchestra picks it up automatically:

```
cp -r skills $XDG_CONFIG_HOME/orchestra/skills      # or ~/.config/orchestra/skills
```

The Docker image bundles it and seeds `/config/orchestra/skills` on first start, so nothing is
needed there. Local edits survive restarts; delete the directory to get the shipped copy back.

Anything in `plugin_dirs` in `config.json` is loaded as well — the skills directory is prepended,
not a replacement.

Skills are also editable through the API, which is the way to change one on a machine you are not
sitting at — see [configuration over the API](#configuration-over-the-api). A new or edited skill
applies to tasks launched after the write; a task already running keeps the skills it started
with.

## identities

An identity is a persistent someone for a task to be. A task or a listener names one, and
the run gets a memory that was there before it started.

An identity is a directory, because it is a bundle rather than a record:

```
~/.config/orchestra/identities/maintainer/
├── identity.json      # who it is to orchestra
└── AGENTS.md          # how it works — optional
```

```json
// identity.json
{
  "name": "maintainer",
  "description": "Keeps the tracker in order: triages what comes in and chases what has gone quiet."
}
```

| Field | |
| --- | --- |
| `name` | Must match the directory name. Every surface refers to the identity by it |
| `description` | One or two sentences, shown to the agent as part of who it is |

Name it from a task file or a listener's `action`:

```json
{ "prompt": "Triage what came in overnight.", "identity": "maintainer" }
```

A [concert step](docs/workflow.md) takes `identity:` the same way. An
[interactive session](#interactive-sessions) takes one too, so a conversation you hold with an
agent can be held as somebody in particular:

```sh
orchestra chat --upstream owner/repo --fork you/repo --identity maintainer
```

The identity is fixed for the session's life and is kept on its record, so a session that goes
dormant and is woken later comes back as the same one. A session gets the identity's memory and
no other: there is no `memory` field on a session to select the shared ones with.

Naming an identity that is not configured fails the task, rather than running it as the instance:
the fallback would use the wrong memory, and look like it had worked.

### what an identity is, and is not

A task's prompt, tools and model say what it does. An **identity** says who does it, and it is the
half that accumulates: two tasks queued with the same prompt a week apart share nothing, while two tasks run under the same identity share everything the first one wrote down.

An identity is **not a permission**. What a task may do is still its `tools`, and where it may
write is still its workspace; an identity narrows neither and widens neither. Per-identity
permissions want an authorization service to hold them and are not here yet.

An identity is **assigned, never chosen**. It is written in configuration, and `queue_task` has no
field for it — a task queued by a task inherits the identity of the task that queued it, so an
agent can pass its own on but cannot put on another one.

### AGENTS.md

`AGENTS.md` beside the record is the identity's standing instructions: how this one works, what
it always checks, which conventions it holds itself to. It is the half of an identity that does
not change from run to run — the task's prompt is the half that does.

It reaches the agent as a section of its system prompt, under a heading naming whose instructions
they are, with your file inside it unedited. Deliberately *not* written into the checkout, where
the agent's CLI would find an `AGENTS.md` on its own: a repository may have one of its own, and
overwriting it would be orchestra editing the project's instructions — quite apart from leaving a
file in the working tree that the agent then has to remember not to commit. The repository's own
`AGENTS.md` is read by the agent as usual; the identity's is added to it, not swapped for it.

A blank file contributes nothing rather than an empty heading, and the whole system prompt is
capped at 120 KB with a warning on stderr if it has to be cut — so an `AGENTS.md` the length of a
manual is a thing you will hear about.

`examples/identities/` ships two written out in full.

### the memory

Each identity gets `$XDG_DATA_HOME/orchestra/identities/<name>/memory/`, mounted read-write into
the sandbox and named in the agent's system prompt as its own.

It sits outside `<data>/memory/` on purpose: that tree holds the shared memories, named after
repositories, and an identity's memory is reachable only by naming the identity. For the same
reason `"memory": "none"` does not switch it off: that field chooses among the shared memories, and an identity's own is
part of the identity.

The one-file-per-subject convention of [memory](#task-files) applies here too. Two tasks can run
under one identity at the same time, and neither can see the other's edits.

Worth knowing: memory directories are also passed to the agent as plugin directories, so a run can
leave behind a skill that every later run under that identity loads as instructions. That is how
shared memory has always worked; per-identity memory makes it durable and scoped to one name.

## memory directories

The shared memories live under `$XDG_DATA_HOME/orchestra/memory/`:

```
memory/_global/          global memory: tasks whose `memory` is "global" or "both"
memory/<owner>/<name>/   one upstream repository's memory: "project" or "both"
memory/_unclaimed/       what an upgrade could not attribute (given to no task)
```

A task is given only the directories its `memory` asks for: its own upstream repository's, and
global memory. No directory is inside another, so a task cannot reach another repository's memory
through either. Owner and name are lowercased (GitHub treats `Owner/Repo` and `owner/repo` as one
repository) and held to GitHub's characters, so two repositories never share a directory.

Global memory is shared on purpose: it is for what spans repositories, and every task given it can
read and write what the others left there. Give tasks `"project"` (or `"none"`) where that sharing
is not wanted.

**Upgrading.** Before this layout, global memory was `memory/` itself and each repository's was
`memory/<owner>-<name>` inside it. The daemon (and `orchestra run`) moves an old tree into the new
layout at start-up, once: a directory named `<owner>-<name>` for exactly one repository this
instance has queued or run tasks for becomes that repository's; one that fits several (`a-b/c` and
`a/b-c`) goes to `memory/_unclaimed/` for the operator to sort out; everything else becomes global
memory. It prints each move. Until the tree is migrated, a task given memory fails rather than
writing into a mixed layout.

## running tasks

```
orchestra run tasks.json
```

Run only one task from the file (0-based index):

```
orchestra run --task 0 tasks.json
```

Continue a previous agent session:

```
orchestra run --task 0 --continues <task-id> tasks.json
```

Group runs into a named series for later resumption:

```
orchestra run --series my-series tasks.json
```

To sit in front of the agent yourself, with the same clone, credentials and sandbox a task would
get, use its interactive TUI:

```
orchestra interactive --upstream owner/repo --fork your-org/fork
```

Leave both flags out for a session with no repository, which is what a
[repository-independent task](#repository-independent-tasks) sees: an empty workspace, the task
tools, and none of the ones that act on a repository.

```
orchestra interactive
```

That one is local: it hands *this* terminal to the agent. For the same conversation held by the
backend instead — reachable from the dashboard or a phone, and still there after you close the
terminal — see [interactive sessions](#interactive-sessions).

## concert workflows

Workflows are YAML files that describe a multi-step agent program. Steps run
sequentially; later steps can receive typed outputs from earlier ones. The
workflow is compiled to a _Concert_ program and evaluated step by step.

Pass a `.yaml` file directly to `run`:

```
orchestra run workflow.yaml
```

Pass initial variable values with `--vars`:

```
orchestra run --vars '{"difficulty": 5}' workflow.yaml
```

See `docs/workflow.md` for the full workflow DSL reference and
`examples/concerts/` for ready-made examples:

- `examples/concerts/sequence.yaml` — plan / implement / review pipeline
- `examples/concerts/loop.yaml` — for-each loop with typed outputs
- `examples/concerts/conditionals.yaml` — conditional exit on difficulty score

## task history

```
orchestra tasks
orchestra task <id>
orchestra series
orchestra tag <id> <series>    # append a finished task to a series
```

## resuming a series

```
orchestra resume my-series --prompt "Now add tests."
```

This picks up the repository and settings from the latest run in the series and
resumes the agent session from where it left off.

## queue mode

Start a daemon that picks up tasks from a queue:

```
orchestrad queue          # or: orchestra queue start, which starts this for you
```

Add tasks to the queue:

```
orchestra queue add tasks.json
orchestra queue add --resume my-series --prompt "Next step."
```

Add a workflow (concert) to the queue:

```
orchestra queue add workflow.yaml
orchestra queue add --vars '{"key": "value"}' workflow.yaml
```

Inspect and control the daemon:

```
orchestra queue                # show queued entries
orchestra queue status         # daemon status and running tasks
orchestra queue cancel         # cancel the running tasks, keep the daemon going
orchestra queue shutdown       # stop after the current task (--force cancels it)
```

Re-enqueue unfinished or cancelled entries:

```
orchestra queue retry
orchestra queue retry --series my-series
```

Unfinished entries resume the partial agent session they died in; cancelled ones start over. On
`SIGTERM` the daemon stops accepting work and drains what is in flight, so a `docker compose down`
does not lose a running task.

## per-repository configuration

A repository can provide a `.orchestra/` directory with optional hooks and a config
file:

- `.orchestra/init.sh` — run once after cloning
- `.orchestra/before.sh` — run before each agent launch
- `.orchestra/validation.sh` — run after each agent launch; non-zero exit triggers
  a retry
- `.orchestra/after.sh` — run after the validation loop completes
- `.orchestra/config.json` — validation settings, and the image the repository's tasks need:

```json
{
  "validation": {
    "max_retries": 3,
    "retry_prompt": "Validation failed. Please fix the issues."
  },
  "execution": {
    "image": "ghcr.io/acme/widgets-ci:latest"
  }
}
```

The failing script's output is available to the retry prompt as `{{validation_output}}`.

The hooks run wherever the agent runs: on this machine under the default landrun backend, and
inside the task's pod under the `kubernetes` one — `validation.sh` decides whether the agent is
finished, so it has to see the tree the agent worked on and the toolchain that builds it. Run on
this machine, a script gets a scrubbed environment: `PATH`, `HOME`, the locale, the proxy and CA
variables, and nothing else of the daemon's.

**They come from the default branch.** The checkout is the agent's to write, `.orchestra/`
included, so the scripts and `config.json` are never read from it. Before any agent runs, orchestra
asks the upstream for its default branch's tip, copies the script directory out of that commit into
a directory only the daemon writes (`<data>/repos/<owner>/<name>-tasks/<task>.config`), checking
that every object it reads hashes to its name, and runs every hook from that copy, with the
checkout as the working directory. That holds for every task: a slot, a per-task checkout, and a task
checked out at a pull request's head, which is validated with the default branch's
`validation.sh` rather than the pull request's own. To change what a hook does,
merge the change to the default branch. A task with no repository has no hooks. Whether `init.sh`
has run for a tree is recorded beside it, not in it. A script finds the checkout as its working
directory; `$(dirname "$0")` is the copy, so it reaches the script's siblings in `.orchestra/` but
not the rest of the repository.

**Git in an agent's tree.** The daemon runs `git` again in every clone an agent has had. Each of
those runs (`Repo.runGit`) pins `core.hooksPath=/dev/null`, `core.fsmonitor=false`, an empty
`core.askPass`, `protocol.ext.allow=never` and `safe.bareRepository=explicit`, sets
`GIT_CONFIG_NOSYSTEM`, `GIT_CONFIG_GLOBAL=/dev/null`, `GIT_NO_REPLACE_OBJECTS` and a
`GIT_CEILING_DIRECTORIES` that stops it walking up out of the clone, and passes the pins on to the
git `gh` runs through `GIT_CONFIG_COUNT`. Before reusing a
clone, orchestra rewrites its `.git/config` from scratch: a few harmless keys are kept, then its own
remotes and credential helper are written back, so no filter or diff driver, include, `core.worktree`
or `insteadOf` survives. `config.worktree`, `info/attributes` and `objects/info/alternates` are
removed, fetches name the upstream's URL rather than a remote, the default branch is the one the
upstream names rather than the one the clone's refs say, and a `.git` that is a symlink, a
`gitdir:` file or a linked worktree is not reused at all. Under the `kubernetes` backend the pod's
`.git` never comes back to this machine (see there).

**Upgrading from a version before this.** Three things behave differently the first time the new
daemon runs:

- The hooks and `config.json` are read from the default branch, as above. A change to
  `.orchestra/` on a feature branch, or in a pull request, takes effect only once it is merged; a
  task working on that branch runs the default branch's scripts in the meantime.
- The markers moved out of the trees they describe: which task last held a slot is recorded in
  `<slot>.occupant` beside the slot, and that `init.sh` has run in `<tree>.orchestra-initialized`
  beside the tree. The old markers inside the checkouts are no longer read, so on the first run
  every slot counts as unoccupied — a continuation does not find its predecessor's slot and
  starts from a fresh one — and `init.sh` runs once more in every tree.
- A slot whose `.git` holds a symlink, a hard link or a special file is not reused: it is
  removed and cloned again, which costs one full clone per such slot. That includes a slot whose
  object files are hard links into the cache clone, as slots made before `--no-hardlinks` are.

`execution.image` is how a repository says what it needs installed, for a backend that runs tasks
in an image; the landrun backend ignores it, since what is installed on the daemon's machine is
what is installed. It is an ordinary OCI reference, pulled by the cluster with the cluster's own
credentials. An operator can pin a repository to an image of their choosing, restrict which
registries a repository may name, or refuse repository-declared images entirely →
[running agents on a Kubernetes cluster](docs/kubernetes.md).

## listeners

Listeners poll event sources and automatically enqueue tasks. Listener configs
are JSON files placed in `~/.config/orchestra/listeners/`, and can equally be written through the
API — see [configuration over the API](#configuration-over-the-api).

**A listener is named by its file.** `~/.config/orchestra/listeners/issue-comments.json` is the
listener `issue-comments`, and that is the name its state, its API routes, `orchestra listener
enable` and every line the daemon logs about it use. The config document carries no name of its
own; a `name` field left over from an older version is ignored, and the daemon carries that
listener's state across to the file's name the first time it starts.

Either way the running daemon picks them up: it re-reads each listener's config on every tick,
and rescans the directory every fifteen seconds, so a listener added, changed, disabled or
deleted takes effect without a restart.

Example — `issue-comments.json`, responding to issue comments containing a trigger word:

```json
{
  "source": {
    "type": "github-comments",
    "repos": [
      {"upstream": "upstream-org/upstream-repo", "fork": "your-org/upstream-repo"}
    ],
    "trigger": "@orchestra",
    "authorized_users": ["alice", "bob"]
  },
  "action": {
    "upstream": "{{upstream}}",
    "fork": "{{fork}}",
    "mode": "fork",
    "prompt_template": "A comment has been left on issue/PR #{{issue_number}}.\n\nAuthor: {{author}}\nURL: {{url}}\n\n{{body}}\n\nPlease read the comment and take the appropriate action.",
    "series": "issue-{{issue_number}}"
  },
  "interval_seconds": 120
}
```

Fields:

- `source.type` — one of `"github-issues"`, `"github-comments"`, `"github-pr-reviews"`,
  `"github-labels"`, `"github-label-count"` or `"shell"`
- `source.repos` — list of `{"upstream": "...", "fork": "..."}` pairs
- `source.trigger` — only events whose body contains this string are processed
- `source.authorized_users` — list of GitHub logins that may trigger the listener. Left out or
  empty, the top-level `authorized_users` of `config.json` applies. `["*"]` admits every GitHub
  user, except the account the PAT belongs to, which must be listed by name to trigger an
  issue, comment or PR-review listener; an empty list admits nobody, and the daemon refuses to
  start while a GitHub listener would admit nobody (see [Breaking changes](CHANGELOG.md))
- `action.prompt_template` — template rendered with event variables (e.g. `{{upstream}}`, `{{fork}}`, `{{issue_number}}`, `{{body}}`, `{{author}}`)
- `action.upstream` / `action.fork` — the repositories the queued task works on, as templates.
  Left out, they fall back to the `{{upstream}}`/`{{fork}}` variables the event source supplies —
  every GitHub source supplies both. A `shell` source supplies neither, so a listener on one that
  names neither queues a [repository-independent task](#repository-independent-tasks)
- `action.series` — the series the queued task joins, as a template that may name only
  `{{issue_number}}`, `{{pr_number}}`, `{{upstream}}`, `{{fork}}`, `{{upstream_escaped}}` and
  `{{fork_escaped}}` (`"pr-{{pr_number}}"`); any other placeholder is refused when the listener is
  loaded. A series named after an issue's title would let whoever wrote it choose which series the
  task joins, and so what `orchestra resume` continues
- `action.workflow_path` — path to a `.yaml` workflow file; when set the listener starts a concert
  instead of enqueueing a single task. It may name only `{{upstream}}`, `{{fork}}`,
  `{{upstream_escaped}}` and `{{fork_escaped}}`, which come from the listener's own configuration;
  any other placeholder is refused when the listener is loaded, since a path an event chose could
  run a workflow somebody else put on this disk. The event fills in only the steps' prompts and
  `issue-number` → [what an event fills in](docs/workflow.md#what-an-event-fills-in). A relative
  path is looked up in `<config>/concerts/` first, then in `<config>` itself (`"review.yaml"` →
  `~/.config/orchestra/concerts/review.yaml`); an absolute path is read as it is
- `action.auth_sources` / `action.auth_mode` — candidate authentication sources for the tasks this
  listener queues, and how to pick among them. A listener that fires repeatedly is the case
  several accounts exist for: it keeps producing runnable work after one account's weekly window
  closes → [usage limits](#usage-limits)
- `interval_seconds` — how often the listener *looks*. What it may *do* once it has looked is
  `rate_limits`, below
- `rate_limits` — ceilings on how often this listener may dispatch (see below)

To trigger a multi-step workflow from a listener, replace `prompt_template` with `workflow_path`:

```json
{
  "source": {
    "type": "github-issues",
    "repos": [{"upstream": "owner/repo", "fork": "your-org/fork"}],
    "trigger": "@orchestra",
    "authorized_users": ["alice"]
  },
  "action": {
    "upstream": "{{upstream}}",
    "fork": "{{fork}}",
    "mode": "fork",
    "workflow_path": "/path/to/workflow.yaml"
  },
  "interval_seconds": 120
}
```

Listeners are picked up by the running daemon; they can be inspected and switched on or off
without restarting it:

```
orchestra listener list
orchestra listener enable <name>
orchestra listener disable <name>
```

### how often a listener may fire

`interval_seconds` says how often a listener looks; it says nothing about how much it may do
when it looks. A source can hand a listener twenty events in a single tick, and a listener
watching a busy repository can have something to do on every tick of the day — neither is a
reason to spend twenty tasks' worth of an account's budget in a minute.

`rate_limits` is the ceiling on the doing. Each entry is a `max` and a window, and a dispatch
has to fit under all of them:

```json
{
  "source": {
    "type": "github-issues",
    "repos": [{"upstream": "owner/repo", "fork": "your-org/fork"}],
    "labels": ["orchestra"]
  },
  "action": {
    "mode": "pr",
    "prompt_template": "Issue #{{issue_number}}: {{title}}\n\n{{body}}"
  },
  "interval_seconds": 300,
  "rate_limits": [
    {"max": 5,  "per": "hour"},
    {"max": 20, "per": "day"}
  ]
}
```

The window is either `per` — a unit (`"second"`, `"minute"`, `"hour"`, `"day"`, `"week"`) or a
count and a unit (`"6h"`, `"90 minutes"`) — or `per_seconds` for the same thing in seconds. A
spelling that cannot be read (`"hourly"`, a `max` with no window at all) fails the config rather
than quietly becoming no ceiling at all. `"max": 0` is refused on the way in too — through the
API or `orchestra config set`, which is where configs written by a person arrive — because it is
an off switch and `orchestra listener disable` is a better one, keeping the listener's configured
pace for when it comes back.

The windows are rolling, not calendar ones: "5 per hour" means five in the last sixty minutes,
not five since the top of the hour.

**Nothing is dropped.** A listener that is already at a ceiling does not poll at all until the
window moves — a poll is neither free nor side-effect-free, and for a source that consumes what
it reads there would be nothing to come back to. When a tick starts with room and fills up
part-way through, what is left over is *held*: not marked processed, so a later tick offers it
again. `github-comments`, the one source that pages by time rather than re-deriving what it is
looking at, keeps its `since` cursor where it was for that tick, so a held comment is still
there to be found. What a rate limit changes is the pace, not the work.

Where each ceiling stands is visible without reading the log:

```
$ orchestra listener show nightly
...
Rate limits:
  5 per hour (5 used, next at 2026-08-24T21:12:04Z)
  20 per day (11 used)
```

Listeners with no `rate_limits` — which is every listener written before the field existed — are
unpaced and cost nothing: no clock is read, no timestamps are kept and no check is made. Removing
the field from a listener that had one drops the timestamps it had kept, too.

See `examples/listeners/` for further listener examples.

## goals

A task can carry a **goal**: one sentence saying what must hold for it to be done. The agent is
held to it: it may not stop before the condition holds, and a second model call, not the agent
itself, decides whether it does. Every hop preserves it, so a queued task that runs after a daemon
restart, or a continuation of one that hit a usage limit, is still held to the same bar.

What the agent is *told* and what it is *judged on* are deliberately different things. The prompt
can run to thousands of words of context; the goal is the `goal` field alone. Nothing derives one
from the other, in either direction: a goal assembled out of a prompt would be unjudgeable, and a
prompt cut down to a goal would starve the agent of context.

Only the `claude` backend can enforce a goal (it is what its `/goal` command does). Give a goal to
`vibe`, `pi` or `agy` and the run says so once on stderr and proceeds without it, rather than
failing or pretending.

A task file sets `goal` directly — see [task files](#task-files).

## dashboard

A web view of everything above: the queue and concert runs, listeners and when they last
checked, task history with the full structured log of each run, and every configured authentication source with the usage limits last reported
for it. Pages stream updates over Server-Sent Events, so they stay current without a reload.

It reads, with one exception: a running task's page carries a *Cancel* button beside its status,
which stops that one run without a shell. It asks before it does anything, and it is per task,
not per batch — everything else the daemon is running carries on. The queue itself is untouched:
pending entries start as slots free up, and the cancelled entry lands as `cancelled`, which
[`orchestra queue retry`](#queue-mode) re-enqueues.

The UI is a React/TypeScript app under [`web/`](web/), built by Vite; the backend is the Lean
server behind `orchestrad dashboard`, which answers the JSON API, its SSE streams, and — with
`--site` — the built front-end, all on one port:

```sh
cd web && npm ci && npm run build && cd ..
orchestrad dashboard --site web/dist --port 8080
```

`web/dist` is a build artifact and is not tracked, so `npm run build` has to run before
`--site` has anything to point at. During front-end work `npm run dev` is the better loop: it
serves the app with hot reload and proxies `/api` and `/sse` through to an `orchestrad dashboard`
running on 8080, which keeps the app same-origin in development exactly as it is in production.

Access is gated by a password. The login screen exchanges it for an `HttpOnly`,
`SameSite=Strict` session cookie, so the secret is never held in `localStorage` and never rides
in a URL — including on the SSE streams, which authenticate with the same cookie. The password
comes from `--password`, `$ORCHESTRA_DASHBOARD_PASSWORD`, or one generated on first run and
persisted to `<data>/dashboard.secret`; a generated one is printed at start-up. Scripts can skip
the login and send `Authorization: Bearer <password>` instead:

```sh
curl -H "Authorization: Bearer $(cat ~/.local/share/orchestra/dashboard.secret)" \
     http://127.0.0.1:8080/api/v1/overview
```

The same password is what the `orchestra` CLI authenticates with, so on a single host the two
halves need no configuration to find each other: both resolve `<data>/dashboard.secret`.

Browsers can also log in through an **OpenID Connect provider** (Keycloak, Authentik, Dex,
GitLab, Google, …), with a *Log in with …* button beside the password form. It is off unless an
issuer is configured, and nothing about the password, the session or `Authorization: Bearer`
changes when it is on: a provider login ends in the very same session cookie. Each setting is a
flag on `orchestrad dashboard` / `serve` (and `orchestra dashboard`) or an environment variable:

| Flag | Env var | |
|------|---------|---|
| `--oidc-issuer` | `ORCHESTRA_OIDC_ISSUER` | The issuer URL. `https://` (plain HTTP only to `localhost`). Turns the login on. |
| `--oidc-client-id` | `ORCHESTRA_OIDC_CLIENT_ID` | The client registered with the provider. |
| `--oidc-client-secret-file` | `ORCHESTRA_OIDC_CLIENT_SECRET_FILE`, or `ORCHESTRA_OIDC_CLIENT_SECRET` | The client secret, from a file or the environment — there is no flag that takes it, so it is never in `argv`. Leave it out for a public client (PKCE alone). |
| `--public-url` | `ORCHESTRA_PUBLIC_URL` | Where browsers reach the dashboard. The redirect URI to register is `<public-url>/api/oidc/callback`; the server prints it at start-up. |
| `--oidc-allow` | `ORCHESTRA_OIDC_ALLOW` | **Required.** Who may log in, comma-separated: `sub:<id>`, `email:<address>` (only when `email_verified`), `group:<name>`. |
| `--oidc-groups-claim` | `ORCHESTRA_OIDC_GROUPS_CLAIM` | The ID-token claim `group:` entries are matched against (default `groups`). |
| `--oidc-scopes` | `ORCHESTRA_OIDC_SCOPES` | Default `openid email profile`, plus `groups` when the allowlist has a `group:` entry; `openid` is always added. An explicit list is taken as written, and one without `groups` beside `group:` entries is warned about at start-up. |
| `--oidc-name` | `ORCHESTRA_OIDC_NAME` | What the button calls the provider. |
| `--no-password-login` | `ORCHESTRA_DASHBOARD_PASSWORD_LOGIN=false` | Browsers log in through the provider only: the login page shows just the *Log in with …* button, and `POST /api/login` answers `403`. The password stays the bearer token, so `Authorization: Bearer <password>`, `<data>/dashboard.secret` and the `orchestra` CLI work as before. Refused at start-up when no provider is configured. |

```sh
ORCHESTRA_OIDC_CLIENT_SECRET_FILE=~/.config/orchestra/oidc.secret \
orchestrad dashboard --site web/dist --trusted-proxy 127.0.0.1 \
  --public-url https://orchestra.example.com \
  --oidc-issuer https://id.example.com/realms/main --oidc-client-id orchestra \
  --oidc-name Keycloak --oidc-allow 'email:alice@example.com, group:orchestra-admins'
```

With [pyle](https://github.com/chrisflav/pyle) as the provider, register the client with the
redirect URI and request the scopes pyle releases to it. pyle puts the `groups` claim in the ID
token only when the `groups` scope is asked for, and `email` is not a default scope for its
clients, so add `email` only if the client is registered with it:

```sh
pyle client add orchestra --redirect https://orchestra.example.com/api/oidc/callback

orchestrad dashboard --site web/dist --trusted-proxy 127.0.0.1 \
  --public-url https://orchestra.example.com \
  --oidc-issuer https://id.example.com --oidc-client-id orchestra --oidc-name pyle \
  --oidc-scopes 'openid profile groups' --oidc-allow 'group:orchestra-admins'
```

pyle's PKCE S256, which it requires, is what the dashboard always sends; its ES256 ID tokens need
nothing either, since the token is authenticated by the TLS connection to the token endpoint
rather than by its signature (below).

A half-configured provider — a client id with no issuer, an issuer with no allowlist — stops
the server at start-up rather than quietly leaving the button out. The flow is the authorization
code flow with PKCE (S256), `state` and `nonce`. The ID token is received only from the
provider's token endpoint, over a TLS connection the server makes itself, so per OpenID Connect
Core §3.1.3.7 that connection authenticates it in place of a signature check; its `iss`,
`aud`/`azp`, `exp` and `nonce` are all checked. Refused logins are logged with the reason, and
the login page only says which kind of failure it was. Starting a login needs no credential, so
it is rate-limited per client address (ten a minute; behind a reverse proxy listed in
`--trusted-proxy`, the address the proxy puts last in `X-Forwarded-For` — from any other peer the
header is ignored), and a provider whose
discovery document cannot be fetched is not asked again for 30 seconds. Every request to the
provider is made with `curl --proto =https` (`=http` only for a loopback issuer). The full reasoning, including how the
cookies survive the provider's cross-site redirect while the session cookie stays
`SameSite=Strict`, is in `Orchestra/Oidc.lean` and `Orchestra/Dashboard.lean`.

The server binds loopback unless `--host` says otherwise — it is plain HTTP behind that
password, so anything wider wants TLS in front. The session cookie is `Secure`, so it is only ever
sent over HTTPS; Chromium and Firefox also store a `Secure` cookie on `http://localhost`, which
keeps the default loopback setup working. Safari does not: over plain HTTP, even on localhost, it
drops the cookie and the login fails without an error, so use `--insecure-cookie` there.
`--insecure-cookie` drops `Secure`, for plain HTTP on another address during local development
only (it replaces `--secure-cookie`, now the default and
accepted for compatibility).

Behind a reverse proxy, list it in `--trusted-proxy` (or `$ORCHESTRA_TRUSTED_PROXIES`): addresses
or IPv4 networks such as `172.16.0.0/12`, comma-separated. A peer reported as an IPv4-mapped IPv6
address (`::ffff:172.17.0.1`) is matched as the IPv4 address it maps. Only a listed peer's `X-Forwarded-For`
and `X-Forwarded-Proto` are believed; nothing is by default. When a trusted proxy reports HTTPS,
responses carry `Strict-Transport-Security`. Every response carries a `Content-Security-Policy`,
enforced: scripts, styles, images, fonts and connections from the dashboard's own origin only, no
script or style written into a page, no framing. A front-end served with `--site` must load its
scripts and styles from files.

Prefer `$ORCHESTRA_DASHBOARD_PASSWORD` to `--password`: a command line is visible to every process
on the host, and the server warns when the flag is used. The docker image builds the front-end in a Node stage and runs the
server as [its own container](docker/README.md#dashboard).

The **Auth** page is the one to open when the queue has pending work but nothing is running: it
names the limit that is binding on each source and when it lifts — the same data as
[`orchestra usage`](#usage-limits), read from the usage store rather than polled, so opening the
page costs nothing.

It also draws where each source has been: a bar per session window and a bar per week, so a
week that ran hot, an account that is always the one at 100%, or a load that is not being
spread the way the pool was meant to spread it are visible as a shape rather than assembled
from a single percentage. The axis is the limit itself and never the data's own range — half
height is half a window spent, in every chart on the page — and the bar still filling is drawn
lighter, because its number is not final. A closed window is drawn at the peak it reached,
which is what it consumed; the one still filling is drawn at where the source stands *now*, so
it is the same number as the limit track above it, with a mark where its peak was. The two are
different numbers whenever a reading inside the window came back down — why upstream's figure
falls is not something a poll can see, so the graph reports both rather than choosing. That history has its own endpoint, `/api/v1/usage`,
so it is readable by anything else too.

### the API

The web UI is one client of the API, not the reason it has the shape it has. Anything that
speaks HTTP can read the same data, and the server describes itself:

```sh
curl http://127.0.0.1:8080/api/openapi.json     # needs no credential
```

That document is embedded in the binary, so it describes the server answering rather than some
checkout, and a test fails the build if a route and the spec disagree.

Reads live under `/api/v1/`, and every one of them is also a Server-Sent Events stream at the
same path under `/sse/v1/` — identical payload, pushed when it changes and not otherwise, which
is what makes it cheap to sit on:

```sh
curl -N -H "Authorization: Bearer $PASSWORD" http://127.0.0.1:8080/sse/v1/overview
```

Four conventions hold everywhere:

- **Instants** are RFC 3339 UTC in a `...At` field. Never a rendered phrase — `"3m ago"` cannot
  be compared or thresholded, and it is only useful if you read English.
- **Durations** are integer seconds, in a `...Seconds` field.
- **Absent** is `null`. `""` means present and empty, which for a name is a different fact.
- **Collections** answer in one envelope — `items`, `total`, `limit`, `offset` — and take
  `limit`, `offset`, and, where they are ordered by time, `since`. `total` counts matches
  before the window, so "50 of 812" needs no second request. A parameter that is malformed, or
  that a collection cannot honour, is a `400` rather than a shrug.

```sh
# the twenty most recent tasks since yesterday
curl -H "Authorization: Bearer $PASSWORD" \
     "http://127.0.0.1:8080/api/v1/tasks?limit=20&since=2026-07-22T00:00:00Z"
```

### writing

Two resources are configuration, and both are writable: **listeners** and **skills**. Everything else the API serves is a record of something that already happened, or is
owned by another system, and stays read-only. The operator's credential enqueues no *task* — the
queue is fed over the daemon's control socket, which is not on the network at all. The one route
that queues work is for [API clients](#queueing-over-http), each held to a policy of its own.

Some routes are actions rather than documents. None of them writes a file; each forwards a single
message to that same control socket, which is where the CLI sends its own. `POST
/api/v1/queue/{id}/cancel` stops the one running task that id names, and the five
[interactive session](#interactive-sessions) routes start, drive and end a chat. That second set
is the one place this API starts an agent — see the note at the end of that section.

Taking the cancel route as the pattern for all of them: it forwards a message naming the entry to
the socket, which is where [`orchestra queue cancel`](#queue-mode) sends its own. The socket
stays off the network; these routes are the only things on the HTTP side that speak to it, and
each takes the credential like every other non-`GET`.

The id may be a queue entry's id or the id of the run it became; both are ids this API hands out
for the same piece of work, and the server resolves either.

```sh
# stop one run; everything else the daemon is running carries on
curl -X POST -H "Authorization: Bearer $PASSWORD" -H 'Content-Type: application/json' \
     --data '{}' \
     http://127.0.0.1:8080/api/v1/queue/20260819-a3f1/cancel
# → {"id":"20260819-a3f1","taskId":"t20260819T1004"}
```

`404` means no entry and no run carries that id. `409` means it exists and is not running — the
message names the status it is in — or that the daemon is not running or did not answer, which
is a statement about the daemon rather than about the server answering. The cancelled entry
lands as `cancelled`, which `orchestra queue retry` re-enqueues, and the pending entries behind
it start as slots free up: cancelling stops a run, not the queue.

There is no unaddressed spelling of this route. Stopping *everything* is `orchestra queue cancel`
over the control socket, where the person typing it is on the host already.

```sh
# create or replace a listener; the body is the config document itself
curl -X PUT -H "Authorization: Bearer $PASSWORD" -H 'Content-Type: application/json' \
     --data @listeners/nightly.json \
     http://127.0.0.1:8080/api/v1/listeners/nightly

# turn one off without touching its config
curl -X PUT -H "Authorization: Bearer $PASSWORD" -H 'Content-Type: application/json' \
     --data '{"enabled": false}' \
     http://127.0.0.1:8080/api/v1/listeners/nightly/enabled
```

The rules, in full:

- **Every non-`GET` route requires the credential.** `POST /api/login` is the one exception,
  since it is how the credential is obtained.
- **Every write must be `Content-Type: application/json`**, or it is a `415`. That is the second
  of two locks against cross-site forgery: the session cookie is `SameSite=Strict`, so a request
  from another site carries no credential, and an HTML form cannot send JSON, so it cannot form
  the request in the first place. The reasoning — including why there is no synchroniser token
  and no `Origin` check — is written out in the module docs of `Orchestra/Dashboard.lean`.
- **`POST` to a collection creates** and refuses to overwrite (`409`), naming the record from the
  body. **`PUT` to a member creates or replaces**, naming it from the path; a body naming a
  different one is a `400` rather than a silent rename. **`DELETE`** is `204`, or `404` when
  there was nothing there. Listeners have no `POST`: a listener config carries no name of its
  own, so `PUT /api/v1/listeners/{name}` is how one is created as well as replaced.
- **A rejected body changes nothing.** Validation runs to completion before anything is opened
  for writing, and every write is a write-and-rename, so the daemon never reads a partial or
  half-checked file.
- **Documents are stored verbatim**, not re-serialised. That is what keeps `{{secret}}`
  placeholders — and any field a newer orchestra understands and your client does not — intact
  across an edit. Fetch the `config` field of a detail response, change it, `PUT` it back.

What a write costs: a listener change takes effect on that listener's next tick, and a listener
*added* or *deleted* within fifteen seconds, which is how often the daemon rescans the directory.
A skill change applies to tasks launched after it. Nothing here needs a restart.

### queueing over HTTP

Another system — a review platform asking for a review of one pull request, say — can put tasks
on the queue with `POST /api/v1/queue`. It does so as an **API client**, never with the dashboard
password: the password can rewrite every listener and read every run, which is far more than
something that only queues work should hold. A client is a file, `<config>/clients/<name>.json`:

```json
{
  "token": "{{review_platform_token}}",
  "backend": "claude",
  "model": "sonnet",
  "read_only": true,
  "kleis_spec": "reviewer",
  "execution_image": "ghcr.io/acme/reviewer:1.4",
  "queue_policy": {
    "repos": ["acme/widgets"],
    "models": ["opus"],
    "max_budget": 3.0,
    "priority": 20
  },
  "max_active": 20
}
```

- `token` — a `{{secret}}` reference into `secrets.json`, never the token itself, at least 32
  characters (`openssl rand -hex 32`). The client sends it as `Authorization: Bearer <token>`.
- `backend`, `model`, `tools`, `read_only`, `kleis_spec`, `kleis_narrow` — what a task the client
  queues gets when the request names nothing.
- `execution_image` — the image the client's tasks run in, on the `kubernetes` backend: for work
  that needs a tool of its own — a review platform's CLI that its review agents call, say — which
  has no business in orchestra's default agent image. It beats the repository's image and the
  operator's per-repository pin (unless the pin is `absolute`), because it says what kind of work
  this is ([what is installed,
  when repositories disagree](docs/kubernetes.md#what-is-installed-when-repositories-disagree));
  on landrun and local it is logged and the tools must be on the host. A request may name another
  only from `queue_policy.images`.
- `queue_policy` — a [`spawn_policy`](docs/queue-task.md), with the rules the `queue_task` tool is
  held to: the client's own fields play the spawning task, and the policy says what a request may
  name instead. `max_tasks` is refused here: a client has no run to count over. Its `repos` may
  exclude as well as include: `["chrisflav/*", "!chrisflav/nixos-config",
  "!chrisflav/orchestra-config"]` is every repository of `chrisflav` but those two, including ones
  created later; an exclusion wins regardless of order ([`repos`](docs/queue-task.md)).
- `max_active` — how many of the client's entries may be pending or running at once (default
  `10`); past it a request is a `429`.
- `resident` — the [resident](docs/interactive.md#residents) this client is the credential of.
  The client also reaches that resident's state (`GET /api/v1/residents/{name}`) and watches
  (`GET`/`POST /api/v1/residents/{name}/watches`, `POST …/unwatch`), owns the entries the resident
  queued with `queue_task` as well as its own (`GET /api/v1/queue` lists them), and the resident is offered neither `queue_task`, `read_task_log` nor its watch tools: it
  queues with `orchestra queue submit` and watches with `orchestra resident watch`, through this
  client — see [a resident on the CLI](docs/interactive.md#a-resident-on-the-cli).

The client file is read on every request, so adding, changing or removing one needs no restart.

```sh
curl -X POST -H "Authorization: Bearer $CLIENT_TOKEN" -H 'Content-Type: application/json' \
     --data '{"prompt": "Review pull request #7.", "upstream": "acme/widgets",
              "issue_number": 7, "external_id": "review-job-381"}' \
     http://127.0.0.1:8080/api/v1/queue
# → 201, and the queue entry
```

A request may carry `prompt` (required), `goal`, `upstream`, `backend`, `model`, `tools`,
`budget` (at least 0.01), `issue_number`, `external_id`, `kleis_narrow`, `execution_image`
(one `queue_policy.images` lists), `checkout` (a commit of the request's `upstream`, see
[checking out a commit](#checking-out-a-commit)), `node` (a node name `queue_policy.nodes` lists;
the task's pod is pinned to it, see [several nodes](docs/kubernetes.md#several-nodes)) and
`auth_sources` (a list of auth source labels `queue_policy.auth_sources` lists; the accounts the
task runs on, otherwise the backend's default), and `notify` (`false` not to be told when the
task ends; `orchestra queue submit --no-notify`). `orchestra queue submit --node <name>
--auth-source a,b` sends `node` and `auth_sources`. Any other field is a

`400`, so a `priority` or a `fork` the client believes it set is never silently ignored. What it
never chooses:

- **its kleis source** — every task a client queues derives its token from the client's
  `kleis_spec` (a client file without one leaves its tasks to `kleis.default_spec`, so set one);
  a request may add narrowings and nothing else. `issue_number` becomes the token's
  `task_issue` fact, which is what lets a kleis grant confine a review task to its own pull
  request.
- **the fork** — a read-only task works in the upstream itself, as the auto-reviewer does; a
  writable one gets its fork by the rule every other dispatch path uses.
- **the priority** — the policy's.
- **a series** — a series is a name the operator's own runs share, and `orchestra resume`
  continues whatever task its pointer names.

`external_id` is the client's own id for the work, unique per client. Asking again with one the
client has already queued answers that entry with `200` and queues nothing, so a client that
never received an answer can simply retry. The entry is handed to the daemon as the same `add_task`
message `orchestra queue add` sends, so the daemon stays the one writer of the queue.

A client reaches three more routes, and only for entries it queued — anyone else's is a `404`:
`GET /api/v1/queue/{id}`, its stream at `/sse/v1/queue/{id}`, which is how a client follows its
work to the end, and `POST /api/v1/queue/{id}/cancel`, which stops a running entry and withdraws a
pending one. A run a daemon restart interrupted ends `unfinished` and is carried on under a new
id (so is one `orchestra queue retry` picks up after an interrupted run); the entry's
`continuedBy` names it, and it carries the client's name, so the client may read
and cancel it too. It also reads the whole log of its own entries' runs, redacted, compact by
default and followable live (`GET /api/v1/queue/{id}/log`, `/sse/v1/queue/{id}/log`, `orchestra
queue log <id> [--final|--tail N|--summary|--full] [--follow]`), and which of them have ended
(`GET /api/v1/queue/completions`, `orchestra queue completions [--follow]`); a resident is told of
the latter in its inbox. See [following a task](docs/queue-task.md#following-a-tasks-log).

`orchestra queue retry` keeps a client's entries the client's, with the tools, budget, read-only
flag and image they were queued with. Every other route answers a client `403`,
and `POST /api/v1/queue` answers the password `403` in turn: the operator queues from a shell, and
a request made with the password would have no policy to be held to.

## native app

The dashboard is a view of the backend that served it: a browser page and its API are the same
origin by construction, and the API sends no CORS headers, so a page loaded from anywhere else
cannot reach it at all. That is fine for one orchestra and wrong for three — a machine at home, a
box in a datacentre, a container on the company network.

**[orchestra-app](https://github.com/chrisflav/orchestra-app)** is the client for that, and it
lives in its own repository: it shares no build with this one — orchestra is Lean and Lake, the
app is npm and cargo — so there is no reason to check the two out together.

It holds a list of backends, talks to whichever one is selected, and switches between them
without a reload and without logging in again. Everything the dashboard shows, it shows; the one
write the dashboard has — cancelling a run — it has too, plus a listener's on/off switch; and the
chat pages are the same [session routes](#interactive-sessions) `orchestra chat` uses, which is
what makes a conversation started on a laptop readable from a phone. One codebase for five
platforms — macOS, Windows and Linux on the desktop, Android and iOS on a handset — on Tauri v2,
with a Rust core holding the network and the OS keychain, because a webview can do neither
across origins.

It authenticates with the bearer half of the scheme above: the same password, sent as
`Authorization: Bearer`, never a cookie. Nothing in this repository has to change for it to work,
and nothing in it is aware of the app.

Two things here are its contract, and a change to either is a change the app has to follow:
`docs/openapi.json`, which is the document of record for every payload, and the `Json` builders
in `Orchestra/Dashboard.lean` that emit them. The app keeps its own copy of those types, which
the split makes load-bearing rather than incidental — its design document says so at more
length.

## interactive sessions

A **session** is a conversation with an agent, held open by the daemon and reachable over the
API. `orchestra chat` talks to one, the dashboard shows one, and a phone can too — all three are
clients of the same five routes, and nothing in the server is specific to any of them.

This is the third shape orchestra runs an agent in. A [task](#task-files) is one prompt in and
one run out; [`orchestra interactive`](#running-tasks) is a real conversation but strictly local,
because it hands your terminal to the agent's own TUI. A session is that conversation without the
terminal: the agent runs on the backend, in the same sandbox with the same credentials and the
same MCP tools a task would get, and it stays up between turns rather than being relaunched for
each one — the clone slot, the MCP server and the process are acquired once and kept, so a second
turn costs a line on a pipe.

```sh
orchestra chat --upstream owner/repo --fork your-org/repo
```

Type a turn, press enter, watch it work. The other three spellings:

```
orchestra chat --list              # every session, running and finished
orchestra chat --session <id>      # pick one back up, transcript and all
orchestra chat --end <id>          # end it and release what it holds
```

Detaching and ending are different, and only one of them can be undone. `/quit`, Ctrl-D and
closing the terminal all leave the session on the backend; `--end` is how you end it. That is
what makes it worth having a session rather than a TUI: you can start one at a desk, close the
laptop, and pick the same conversation up from the dashboard.

**A session does not expire.** Its *process* does — an agent holding a clone slot, an MCP server
and a sandbox is expensive to keep up for a conversation nobody is having, so after
`idle_timeout_seconds` without a turn the daemon stops it and hands the slot back. The session
goes `dormant`, which is not an ending: the record and the transcript are untouched, and the
next turn posted to it starts an agent again and resumes the agent-side history where it left
off. Say something and it comes back, from whichever client is to hand. A daemon restart leaves
sessions in the same state for the same reason.

The first turn to a dormant session takes as long as starting one does, because it is starting
one. If the working tree it left behind is still in the slot it gets handed back, that tree is
kept rather than reset. What ends a session is asking: `orchestra chat --end <id>`, the
dashboard's **End session**, or spending its budget.

Which model answers is yours to choose when the session starts: `orchestra chat --model <name>`
on the command line, and the box beside the two repositories on the dashboard's chat page.
Leaving it empty runs whatever the backend runs by default. The name is passed through to the
backend's own CLI untouched, so a family alias (`opus`) and a pinned id (`claude-opus-5`) are
both fine, and orchestra does not keep a list of what is valid — the backend answers that.

The model is a property of the session rather than of a turn, and it is on the record, so one
that goes dormant wakes on the same model it went to sleep on. To carry a conversation to a
*different* one, start a new session that resumes the old — repositories and all, since starting
a session always takes them:

```sh
orchestra chat --upstream owner/repo --fork your-org/repo --resume-from <id> --model opus
```

It inherits the old session's history and is launched with the model it was given.

A session can also be held under an [identity](#identities), which is how a conversation gets a
memory that outlasts it:

```sh
orchestra chat --upstream owner/repo --fork your-org/repo --identity maintainer
```

The agent is told who it is, and the identity's memory directory is mounted read-write. The
record is read when the session starts or wakes, so an edit to it reaches the session at its next
wake rather than mid-conversation. Like the model it is a property of the session and lives on the record, so a dormant session wakes as
the same identity — and, like the model, changing it means starting a new session that resumes the
old. A session gets the identity's memory and no other: there is no `memory` field on a session to
select the shared ones with. Naming an identity that is not configured is a `400` listing the ones
that are, refused before a clone slot is taken.

What a session may spend is chosen the same way, and is the whole conversation's budget rather
than a turn's: `orchestra chat --budget <usd>`, or the box next to the model on the chat page.
Left alone it is 20 USD, and the API will not accept more than 100 — a bound on the one route
that spends money, not a policy about what a session should cost. Running out is not a crash:
the agent reports it, the session ends saying so, and the transcript is kept.

Only backends whose CLI can read turns from standard input can host a session, which today means
`claude`. Asking for another is refused when the session is created, in a message naming it —
never quietly substituted, because a backend that answers the first turn and exits looks exactly
like a session that ended on its own.

Two limits bound them, in an `interactive` block in `config.json`:

```json
{ "interactive": { "max_sessions": 2, "idle_timeout_seconds": 1800 } }
```

They are capacity, not access, and they bound processes rather than conversations. A session
that is awake pins a clone slot — one of the same slots the queue claims from, so a task can
never take it and reset the working tree mid-conversation — and an abandoned browser tab should
not hold one forever; `idle_timeout_seconds` is what takes it back, by putting the session to
sleep rather than ending it. `max_sessions` bounds how many are awake at once, so waking a
dormant session can be refused when that many already are: end one, or wait. `max_sessions` of
`0` means a daemon that will not hold sessions at all.

### over HTTP

```sh
# start one
ID=$(curl -sX POST -H "Authorization: Bearer $PASSWORD" -H 'Content-Type: application/json' \
     --data '{"upstream":"owner/repo","fork":"your-org/repo"}' \
     http://127.0.0.1:8080/api/v1/interactive | jq -r .id)

# say something
curl -X POST -H "Authorization: Bearer $PASSWORD" -H 'Content-Type: application/json' \
     --data '{"text":"why does the queue stall when nothing is running?"}' \
     http://127.0.0.1:8080/api/v1/interactive/$ID/messages

# watch it answer
curl -N -H "Authorization: Bearer $PASSWORD" \
     "http://127.0.0.1:8080/sse/v1/interactive/$ID/events?after=0"
```

`POST /api/v1/interactive/{id}/interrupt` abandons the turn in flight without ending the session,
and `DELETE /api/v1/interactive/{id}` ends it.

The transcript is the one stream in this API that is not a whole document re-read. A conversation
only grows, so re-sending all of it every time a word is added is quadratic in its length. It
carries a cursor instead: every frame holds only what follows the last one, and its `id` is the
last sequence number in it, so a browser reconnecting with `Last-Event-ID` — or anything else
passing the same number as `?after=` — resumes exactly where it dropped, with nothing seen twice
and nothing missed.

Reads come off the database, where the daemon writes the session record and appends the
transcript a line per row. Writes go the other way, forwarded to the daemon's control socket,
because a session is a live process and only the daemon holds one. That split is why the reads
answer identically whether the API and the daemon are one process or the two containers the
[compose deployment](docker/README.md) runs.

### what this changes

`POST /api/v1/interactive` is the first route in this API that **starts an agent**. Everything
before it read state or edited configuration. It is gated by the same shared secret, the same
session cookie and the same `Content-Type: application/json` rule as every other write, and by
nothing else — so a credential that could read the dashboard can now also start an agent with a
repository, credentials and tools. On a loopback bind that is the same person who could already
type `orchestra interactive`; on a wider one it is worth knowing before you set `--host`.

The full design — the session lifecycle, what happens on a crash or a daemon restart, and the
schemas — is in [`docs/interactive.md`](docs/interactive.md).

## configuration over the API

`orchestra config` is the CLI front end to the routes above. It talks to the backend over HTTP
rather than editing files, so a running daemon sees the change and nothing races it for the file.

```
orchestra config list   <kind>                 # listeners | skills
orchestra config show   <kind> <name>          # the document as stored
orchestra config set    <kind> <name> [file]   # create or replace; '-' or no file reads stdin
orchestra config remove <kind> <name>
```

```sh
orchestra config list listeners
orchestra config set listeners nightly ./nightly.json
orchestra config show skills orchestra-pull-requests
```

`orchestra listener list|show|enable|disable` are the same requests with a table in front of
them, and are unchanged in spelling from before there was an API.

Both find the backend at `$ORCHESTRA_API_URL` (default `http://127.0.0.1:8080`) and authenticate
with the same secret the server uses, resolved from `--api-token`,
`$ORCHESTRA_DASHBOARD_PASSWORD`, or `<data>/dashboard.secret`. On one host that means no
configuration at all; pointing the CLI at a remote orchestra means setting both.

One thing is deliberately *not* writable through the API:

- **`config.json`** — it holds the GitHub App private key path, the PAT and the agent OAuth
  tokens. Exposing a write route for the file that holds every credential the daemon has, gated
  on one shared secret, trades a large amount of blast radius for a small amount of convenience.
  Edit it on the host.

## other commands

```
orchestra prepare <upstream> <fork>   # clone the fork and configure remotes
orchestra cleanup                     # remove all cloned repositories
orchestra cleanup list                # list clones and their task slots
orchestra chat --upstream <u> --fork <f>   # talk to an agent the backend holds open
orchestra mcp <upstream> <fork>       # start the MCP server standalone
orchestra usage                       # usage limits of every configured auth source
orchestra config list listeners       # read and change configuration through the backend API
orchestra migrate                     # move ~/.agent/ to the XDG directories

orchestrad serve                      # the backend: HTTP API + queue daemon in one process
orchestrad queue                      # the queue daemon alone
orchestrad dashboard --site web/dist  # the API, SSE and UI on one port
```

## container

The `container/` directory contains a NixOS image definition for incus. It
installs all required tools (`claude-code`, `elan`, `gh`, `landrun`,
`mistral-vibe`, and others) and creates an `orchestra` user.

To build the container image you need distrobuilder and incus:

- distrobuilder: https://linuxcontainers.org/distrobuilder/docs/latest/
- incus: https://linuxcontainers.org/incus/docs/main/installing/

Build the image (from the `container/` subdirectory):

```
distrobuilder build-incus nixos.yaml
```

Import and start the container:

```
incus image import incus.tar.xz rootfs.squashfs --alias orchestra
incus launch orchestra my-orchestra --config security.nesting=true
incus exec my-orchestra -- nixos-rebuild switch
```

The last command installs the software in the container. To login as the `orchestra`
user:

```
incus exec my-orchestra -- su orchestra
```

## docker

`docker/` packages the queue daemon and the same dependency set as an image, for hosts without
incus. See [`docker/README.md`](docker/README.md) for the details.

```
cd docker
cp .env.example .env      # fill in at least the GitHub App and an agent token
docker compose up --build
```

Two containers come up off the one image, both running `orchestrad`: the daemon, and the
[dashboard](#dashboard) on <http://127.0.0.1:8080> (`docker compose logs dashboard` prints the
password it asks for). They are separate because the daemon drains in-flight tasks for up to half
an hour on every stop, and the web console should not be unavailable for that long.

Both mount `/config` read-write, because the dashboard is where configuration is now written.

The daemon container runs `orchestrad queue`; override the command for one-off subcommands
against the same volumes:

```
docker compose run --rm orchestra listener list
```

Config and state live in gitignored host directories — `docker/config/`, `docker/data/` and
`docker/secrets/` — created on first `up`, so `config/orchestra/config.json` can be edited
directly and a GitHub App key just gets dropped in `secrets/`.

Agents are sandboxed with landrun
(Landlock), which works under Docker's default seccomp profile; the entrypoint probes it at
start-up and `docker/README.md` covers what to check if that warning appears.
