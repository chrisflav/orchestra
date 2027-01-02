# Changelog

## Unreleased

### Breaking changes

- **`authorized_users`: an empty list now admits nobody.** It used to admit every GitHub user.
  Write `["*"]` to admit everyone. This applies to the top-level `authorized_users` in
  `config.json` and to each listener's `source.authorized_users`; a listener that names none uses
  the top-level list. The daemon refuses to start while a GitHub listener (issues, comments, PR
  reviews, labels) would admit nobody, and names each such listener. Fix them by listing the
  GitHub logins that may trigger them, or with `["*"]`.
- **The PAT's own account no longer triggers issue, comment, PR-review or label listeners** unless
  `authorized_users` names it explicitly; `["*"]` does not admit it. Agents post as that account,
  so before, anything an agent wrote could start another task. If you use your own account's PAT
  and trigger listeners yourself, add your login to `authorized_users`. A label listener checks
  the author of the labelled issue or pull request, not who added the label: anyone who can label
  an item an authorized user opened can trigger it.
- **Memory directory layout.** Global memory moves from `<data>/memory` to
  `<data>/memory/_global`, and a repository's memory from `<data>/memory/<owner>-<name>` to
  `<data>/memory/<owner>/<name>` (lowercased). No memory directory is inside another any more, so
  a task given global memory no longer reaches every repository's. The daemon and
  `orchestra run` move an existing tree at start-up, once; see the README's *memory directories*
  for how ambiguous names are handled. **With the Kubernetes backend, let running tasks finish
  before upgrading:** a task the new daemon adopts across the upgrade keeps its pod's old memory
  mounts, so what it writes to memory is not copied back.
- **Repository names are validated.** `owner/name` must use GitHub's characters (owner: letters,
  digits, `-`, `_`, starting with a letter or digit; name: letters, digits, `.`, `-`, `_`, not `.`
  or `..`). A policy's `owner/*` is still accepted.
- **The dashboard's session cookie is `Secure` by default.** Browsers store it over HTTPS, and
  Chromium and Firefox also on `http://localhost`; Safari does not, so a plain-HTTP login there
  fails silently. `--insecure-cookie` turns it off for plain HTTP (Safari on localhost, or any
  other address); `--secure-cookie` is accepted and does nothing.
- **`X-Forwarded-For` is only believed from `--trusted-proxy` peers** (or
  `$ORCHESTRA_TRUSTED_PROXIES`). Before, any loopback or private peer was taken for a proxy. A
  deployment behind a reverse proxy should list it, or logins through it share one rate limit.
- **Docker: the dashboard container mounts less of `data/`**, and its generated password moves
  from `data/orchestra/dashboard.secret` to `data/dashboard/orchestra/dashboard.secret`; see
  `docker/README.md` to keep the old one.

- **The dashboard's Content Security Policy is enforced.** It was sent as
  `Content-Security-Policy-Report-Only`; it is now `Content-Security-Policy`, and `style-src` no
  longer allows `'unsafe-inline'`. The front-end's pre-paint theme script moved from `index.html`
  into `theme-init.js`. A front-end of your own served with `--site` must load its scripts and
  styles from files.
- **A listener that names the PAT's own login in `authorized_users`** no longer takes what that
  account wrote, edited or labelled while a task on the same upstream was queued or running (two
  minutes either side) as a trigger: agents that reach GitHub through kleis post as that account
  without the agent marker. An item counts as written in a task's window when its `created_at` or
  its `updated_at` falls in one; a label listener goes by the time and the account of the event
  that applied the label, read from the item's events (one more request per new labelled item).
  Trigger listeners from an account of your own instead of listing the PAT's.
- **Listeners hold back edited items while a task on the upstream is open.** An issue or comment
  whose `updated_at` is more than two minutes after its `created_at` is not taken, whoever wrote
  it, while a task on the same upstream is pending or running. An issue is taken on a later tick
  once none is; a comment, which the comment listener pages by `updated_at`, is not offered again
  unless it is edited again. Each item held back is logged as `[listener] not taking …`.
- These rules only see tasks on the listener's own upstream. A task on another upstream that posts
  here, a task with no repository, and resident and interactive sessions open no window.
- **`queue_task` and API clients: a named repository is checked under GitHub's current name.** A
  repository renamed or transferred since it was named is checked against `spawn_policy.repos` /
  `queue_policy.repos` by its new name, and queued under it. When the PAT cannot see the
  repository (GitHub answers `404` or `403`), it is asked again with a token of the GitHub App's
  installation on the repository's owner, the token a task on it is cloned with. When neither can
  see it (one reached only through kleis grants, or a private one of an owner the App is not
  installed on), the name as given is checked against the policy, exclusions included, and the
  fallback is logged (`[spawn] GitHub answers 404 for …`); an old name of such a repository is not
  followed to its new one. A rename the lookup shows onto a name the policy excludes is refused,
  and so is a lookup that fails any other way, a rate limit included (a `403` with
  `x-ratelimit-remaining: 0`, a `retry-after` or a message about the rate limit, or a `429`).

### Other changes

- **Folders for a single resident.** `additional_sandbox_paths` in a `resident` block gives folders,
  read-only or writable, to that resident alone; the tasks it queues, or that run in its name, get
  those the same key in its `spawn_policy` lists, which cannot be more than the resident has. Read at
  every start of a run, so a grant taken back does not return with a resumed one. Enforced by
  `landrun`; `local` and `kubernetes` warn that they cannot. See *Folders of its own* in
  `docs/interactive.md`.
- **A resident can read the logs of the tasks it queued.** A resident that has `queue_task` is also
  offered `read_task_log`: the summary with the whole final answer, the last events, or the full
  log in pages, for the entries it queued itself, in this or an earlier session. Any other entry is
  refused as one that does not exist is. It is read-only, counts against no limit and needs no
  configuration; a resident's session has it from its next start. The notice that a task ended
  names the tool if the resident has it, else `orchestra queue log`. When reading a log fails, the
  reason is in the daemon's log and not in the answer. See *A resident
  reading its tasks' logs* in `docs/queue-task.md`.
- **A resident can be let read every task, not only its own.** `"read_any_task": true` in its `resident`
  block (off by default) offers it `list_queue`, and lets `read_task_log` read every entry's log,
  whoever queued it. Prompts are redacted as logs are. Taken out of the identity file, the right is
  gone from the next call on. See *Reading the whole queue* in `docs/interactive.md`.
- **What a resident's tasks spent is shown next to what it spent itself.** The resident's page,
  `orchestra resident show` and `GET /api/v1/residents/{name}` (`tasksToday`, `totalSpentToday`)
  say for today's budget day how many tasks it queued, what they spent of the budgets they were
  given, what its spawn policy allows a day, and the total. A cost that is not fully known, as that
  of a resumed conversation never is, is shown as "at least". Display only: no limit changes. See
  *The day's budget* in `docs/interactive.md`. Migration `0026_queue_continues_from_index` adds the
  index it reads by.
- **A resident's conversation can start over after a quiet spell.** With
  `conversation_idle_seconds` (in `residents`, or a `resident` block; off by default), a resident
  idle that long is asked once to write what is still open to its memory directory, and its next
  turn starts a new conversation instead of paying for the whole old one from an expired prompt
  cache. Conversations below `conversation_min_tokens` (default `50000`) are kept, as is one that
  waits for a task the resident queued or whose notes could not be written. Only the `claude`
  backend reports the size this needs.
- **A resident's turn no longer marks its Claude source limited when no limit was hit.** Claude
  Code sends a `rate_limit_event` whenever what it knows about its limits changes, with a `status`
  of `allowed`, `allowed_warning` or `rejected`. Every such event used to block the session's source
  for about an hour, so queued tasks waited on "all sources limited" while the account was far
  from its limits. Now only `rejected` does, or, from a CLI too old to send a status, an event
  naming a reset still in the future. The reset time is also read when the CLI gives it as epoch
  seconds (its current shape), not only as a timestamp.
- **A fresh data directory without `memory/` no longer crashes.** `orchestra run` failed with "no such file or directory" and `orchestrad serve` logged "Could not move the memory directory into the per-repository layout", because the directory was read before its existence was checked. It is now created with the layout marker (#305, reported by phaleanopsis).
- **Request bodies: size limit and bounded number literals.** Write bodies stay limited to 256 KiB
  (login bodies to 8 KiB) and an oversized one is now answered `413`. A body with a number literal
  of more than 1000 digits or an exponent beyond ±400 is refused with `400` before it is parsed.
- **A resumed session is no longer charged twice for what it spent before.** Claude Code saves its
  running cost in the conversation and loads it again on `--resume`; orchestra took the resumed
  process's total as starting from zero, so a wake could add the earlier spend again, and a
  resident could be paused for a daily budget it had not spent. Orchestra now asks a resumed
  process what its total starts from. Spend already recorded is not corrected.
- **A resident's daily budget can be changed from the dashboard.** The resident page has a *Daily
  budget* form for the operator session; `orchestra resident budget NAME USD|configured` and
  `PUT` / `DELETE /api/v1/residents/{name}/budget` do the same. The budget set stands in for the
  configured `budget_per_day` until it is removed, and is kept in the database (migration
  `0025_resident_budget`), so a generated `identity.json` does not undo it. It holds from the next
  turn on; raising it lifts a pause for a spent budget. Only the operator may: a resident's own API
  client gets `403`. A changed `budget_per_day` in configuration now also reaches a resident that is
  awake at its next turn rather than at its next process start.
- **Dashboard: mark a resident's schedule trusted or untrusted.** The resident page lists each
  scheduled wake-up with a Trust / Untrust button for the operator session, calling
  `PUT /api/v1/residents/{name}/schedules/{id}/trust`. Marking one trusted shows the schedule's
  full prompt and asks first.
- **A resident's schedule is trusted only when the turn that made it carried a trusted item and
  every other item in it is trusted or a queue notice that carries status alone.** A schedule the
  resident makes is delivered as an untrusted item when its turn carried no trusted item, or
  carried an untrusted message (a sender outside `allow_senders`), an untrusted listener event,
  an untrusted schedule's wake-up or a queue notice that quotes its run's prompt or answer beside
  the trusted one: which item asked for a schedule cannot be told from the turn. Only a queue
  notice with neither prompt nor answer in it does not count against it. A schedule made in such
  a mixed turn is fixed with `orchestra resident schedule-trust NAME ID trusted`. One made
  over the API is trusted when the operator made it. Migration
  `0024_resident_schedule_trust` keeps the operator's existing schedules trusted and makes the
  resident's own untrusted, since the turns that made them were not recorded. Trust is taken from
  the one turn the schedule is made in: what earlier turns brought in (memory, notes) is not
  followed.
- **`orchestra resident schedule-trust NAME ID trusted|untrusted`** re-marks a schedule, for the
  resident-made schedules the migration made untrusted among others;
  `PUT /api/v1/residents/{name}/schedules/{id}/trust` with `{"trusted": true}` does the same. Only
  the operator may: a resident's own API client gets `403`. `orchestra resident schedules NAME`
  marks the untrusted ones.
- **Task slots and per-task checkouts no longer share object files with the cache clone.** They
  are cloned with `--no-hardlinks`. Every slot cloned before this change fails the reuse check
  once and is cloned again, which loses its gitignored build output (`.lake`, `node_modules`, …):
  expect the first task in each slot to rebuild from scratch. Each slot now takes the size of the
  repository's pack on disk. The cache clone itself is kept; if a task may have written into it
  through a shared object file, check it once with `git -C <cache clone> fsck --full`, or remove it
  and let `orchestra prepare` clone it again.
- **Per-task checkouts on the Kubernetes backend (`task_volumes`) borrow the cache clone's
  objects** (`git clone --shared`) instead of copying them, so a repository's pack is on the
  daemon's disk once rather than once per running task. The pod still gets a full copy: the
  borrowed objects are copied in with the checkout and its `alternates` left out. The store copied
  is the one the daemon made the checkout borrow, by its real path; a checkout whose `alternates`
  names anything else fails to stage, and no other staged directory (seeds, memory) carries an
  `alternates` file into the pod or has one read. Pooled slots keep their own copies. The cache
  clone is not fetched again once made; see `docs/kubernetes.md`.
- **A read-only task without kleis runs with a token that only reads its fork's contents.**
  `refresh_token` keeps that scope. Triage tasks keep the installation's token. Such a task can no
  longer read pull requests, issues or anything else outside its fork's contents with that token;
  on a private upstream, where those reads need a token, a read-only prompt that relied on them
  stops working. The narrowed token is minted for the fork by name, so a task whose installation
  (`installation_id`, or the one found for the owner) does not include the fork now fails to start
  instead of running with a token that could not reach it.

- **Residents no longer lose identity memory when the daemon restarts.** A resident's memory
  directory used to be copied from its pod to the daemon's disk only when the resident went to
  warm sleep or its pod was closed. A daemon stop that ran out its drain was SIGKILLed before
  either happened, and the next daemon deleted the old pods, so the next pod started from an
  older copy. Now the memory is copied back:
  - for every live session when a stop begins, alongside the drain. Each copy has at most
    `residents.memory_sync_timeout` (default `"2m"`). A failure is logged and the other
    sessions are still copied;
  - by the start-up sweep, from each pod a previous daemon left behind, before the pod is deleted.
    Only into paths that are this daemon's memory directories. A pod the sweep cannot reach, even
    after retries, is kept for the next start rather than deleted, and logged as a warning, until
    `kubernetes.leftover_keep_sweeps` sweeps (default `3`, counted in the pod's
    `orchestra.dev/kept-by-sweeps` annotation) have kept it over at least
    `kubernetes.leftover_keep_seconds` (default six hours); the sweep after that deletes it.
    Counting needs `patch` on pods, which the documented Role now grants; without it the pod is
    deleted once it is `leftover_keep_seconds` old, and the daemon warns at start;
  - on every cycle (a token renewal or a new budget day), not only on warm sleep;
  - every `residents.memory_sync_interval` (default `"15m"`, `0` turns it off) while a resident
    is awake, each copy bounded by `residents.memory_sync_timeout`. A copy that fails is tried
    again a minute later, then two, four, up to ten minutes (never longer than the interval),
    not on every reaper pass. A pod memory directory refused because a symlink in it leads
    outside it or nowhere is logged once, as staying refused until the link is fixed.

  Copying memory back never makes the daemon's copy older. Nothing is deleted. A file is
  replaced only by a pod copy with a newer modification time, compared to the nanosecond; with
  equal times and different contents the pod's copy wins. An empty or stale pod directory
  changes nothing. Each file is put in place by a rename, so a daemon killed during a copy leaves
  every file whole (old or new), never truncated. What such a cut-off copy leaves beside or
  inside a memory directory (`<dir>.orchestra-incoming-<tag>`, `<dir>.orchestra-<tag>.tar`,
  `<file>.orchestra-new-<tag>`, with an eight-hex-digit tag, and never a directory that is itself
  a memory directory) is removed when the daemon starts, and is never carried into or out of a
  pod; a checkout's files of such names are copied as usual. FIFOs, sockets
  and devices in a pod's memory directory are not copied back.
  Pods now carry an `orchestra.dev/memory` annotation that tells the sweep where their memory
  directories are; pods created by an older version have none and are deleted as before.
  Refs: taxis #738.
- **Dashboard: failed password attempts are limited per address.** A wrong password on
  `POST /api/login` and a wrong `Authorization: Bearer` token both count. After ten failures from
  one address within a minute, the operator password from it, on the form or as a bearer token,
  and every token that matches nothing answer `429` until the minute is over. The right password
  is never refused while the address is below the limit, and is not counted. An API client's
  token is neither counted nor refused. Behind a reverse proxy, name it with `--trusted-proxy`:
  otherwise every client shares the proxy's address for the limit (the dashboard logs a warning
  the first time it ignores an `X-Forwarded-For` header).
- **Dashboard: a listener's detail shows `{{secret}}` placeholders** in its source, action and
  extras, as the stored file has them, instead of the substituted values.
- **pi: the MCP configuration under `~/.pi/agent` is installed and restored without following
  symbolic links**, and the daemon no longer copies the JSON files of that directory into its
  log. An existing `mcp.json` is no longer read: it is renamed to
  `~/.pi/agent/.mcp.json.orchestra-backup-<random>` for the run and renamed back afterwards. A
  pi task now fails at the start when `~/.pi` or `~/.pi/agent` is a symbolic link. If you link
  `~/.pi` to your dotfiles, make it a real directory and link the files inside it instead.
- **Listener validation errors show `{{secret}}` placeholders** instead of the values from
  `secrets.json` when they quote a field, and so do the daemon's warnings about listener configs
  it cannot load.
- **Dashboard login screen: an unknown `oidc_error` word shows the generic failure message.**

- **Kubernetes: a task no longer hangs, or fails at once, when the connection to its pod stalls
  or drops while it starts.** The writes into a new pod (the run helper, environment files, kleis's
  files, directories, the checkout) had no time limit, so a stalled connection to the node's
  kubelet held the task, and its slot, until the daemon restarted; a dropped one
  (`error dialing backend: EOF`) failed the task. These writes, and every other `kubectl` call
  except the copies back out and the connections following a running command, are now killed,
  with what feeds them, after `kubectl_timeout_seconds` (60). A call that waits gets its own wait
  on top, and a copy its size, with 1 KiB per entry, at `copy_bytes_per_second` (256 KiB/s). A
  write that failed for its connection is tried twice more, after stopping what the attempt
  before left running in the pod; one the pod refused is not. A write that never gets through
  fails the task, saying so, and its pod is deleted. See *operating it* in `docs/kubernetes.md`.
- **A private upstream is fetched with the PAT when the operator vouched for it.** A writing task's
  token is the App installation on the fork's owner, which cannot see private repositories it is
  not installed on, so such a task failed at its first fetch with "Repository not found". When a
  `github.pats` entry or the queuing API client's file names the upstream, and the upstream's owner
  is not the fork's and has no installation of the App, the daemon's own `git` now fetches the
  upstream with the PAT, also when the fork has an installation; interactive sessions and
  `orchestra interactive` do the same where a `github.pats` entry names it. Every other upstream (the fork's
  own owner, `fork == upstream`, an owner the App is installed on) is fetched with the installation
  token as before. A fetch with the PAT that fails says the PAT was used. The fork's clone, the
  agent's token, pushes and pull requests stay on the installation token; the PAT never enters the
  sandbox or the workspace's git configuration.

- **agy with a Google subscription sign-in.** A `google_signin` auth source of the `agy` backend
  names a vault: a directory of agy's own where the operator signs in once, as the daemon's user,
  and which no sandbox or pod is ever given. The official `agy` refreshes the token there
  (`agy usage`), before each run and every 30 minutes; orchestra never calls Google's token
  endpoint. Each run gets a token file with only the access token and its expiry, never the
  refresh token. Because agy does not re-read that file, a run is stopped shortly before its token
  expires and its conversation continued with a fresh token, within the same attempt and log. A
  missing or revoked sign-in fails the task with the command to sign in again, and
  `orchestra usage` shows whether the sign-in is valid and when agy last refreshed it. A
  `google_signin` run refuses to start while the daemon's own `~/.gemini/antigravity-cli` holds a
  sign-in. The vault has to be in `agy` in orchestra's data directory. The daemon runs
  `~/.local/bin/agy` there, or the source's `agy_binary`, never one from `PATH`, and refuses one
  that lies in a directory a sandbox may write. See the README's *the agy backend* and `docs/agy-auth.md`, which also states the terms
  risk.
- Each database call makes one round trip fewer: `extra_float_digits` is set once when a
  connection is opened, not again on every call. An idle daemon sends about a third fewer
  statements. A live conversation on the dashboard redraws only the turn that is growing.
- The check of the `agy` run with a Google sign-in is stricter. A directory the path passes
  through and leaves again with `..` is refused when a sandbox may write where it is, like the
  links on the way. A granted directory is kept in `agy/sandbox-writable.json` both as written and
  with its links resolved. When that file cannot be looked at for a reason other than its absence,
  no agy is run with a sign-in. Vault files and the record are put on disk (`fsync`) before they
  replace the old ones.
- agy run homes, and now their token files, are made in `agy/runs` in orchestra's data directory
  (mode `0700`) instead of the system's temporary directory, which every sandbox may write.
  `~/.gemini/antigravity-cli` in a run's home is now a directory of links to your entries rather
  than one link.
- The MCP files a backend writes for a run (`mcpFiles`) are granted to the run, and carried into
  a pod's home, for vibe (`VIBE_HOME`) and pi as well, not only for agy.

- **agy tasks run in parallel.** Each agy run gets a home of its own: `HOME` points at a directory
  orchestra makes for the run, with every entry of your home linked in. The exception is
  `~/.gemini/config/mcp_config.json`, where the run has its own copy of yours with orchestra's
  `agent` server added. orchestra no longer edits your `mcp_config.json`, and agy runs within
  `parallel` and `parallel_per_repo` like the other backends instead of holding the daemon alone.
  Conversations stay in `~/.gemini/antigravity-cli`, so `--conversation` resumes them as before.
  Under the kubernetes backend the run's file is written into the pod's home instead of the
  daemon's. A `mcp_config.json.orchestra-backup` or `.orchestra-absent` left by an older daemon
  that was killed during a run is cleaned up at the next agy run. `pi` still runs exclusively: its
  MCP adapter reads `~/.pi/agent/mcp.json`, which lies inside `~/.pi`, a directory pi also writes
  its sign-in and lock files to. A home of its own with links in it does not fit that.
- Kubernetes task pods' seccomp profile is configurable: `execution.options.seccomp_profile`
  (`RuntimeDefault`, the default; `Unconfined`; or `Localhost:<path>`), with per-image and
  per-repository overrides under `seccomp_profiles`. An image's override applies only to an image
  the operator's configuration chose (a pin or the default image), never to one a task or a
  repository's `.orchestra/config.json` named. `docker/seccomp/user-namespaces.json` is a
  ready-made `Localhost` profile — the default one (moby/profiles at `9ee3204f0d0c`) plus what a
  non-setuid `bwrap` needs to create an unprivileged user namespace, set its hostname and remount
  — and `docs/kubernetes.md` says how to install it on a node.
  Privilege escalation stays forbidden and every capability stays dropped whatever the profile.
- The dashboard's password login can be switched off with `--no-password-login` or
  `ORCHESTRA_DASHBOARD_PASSWORD_LOGIN=false`, leaving the OpenID Connect provider the only way a
  browser logs in: the login page shows only the provider's button and `POST /api/login` answers
  `403`. The password keeps working as the bearer token for scripts and the `orchestra` CLI.
  The server refuses to start with it when no provider is configured. Off by default.
- Comments, reviews and replies an agent posts through the `comment` tool carry an invisible
  marker, and listeners skip anything carrying it. Text an agent posts some other way (`gh api`
  with the PAT, say) carries no marker; it is kept out by the rule on the PAT's account above,
  which does not hold where that account is listed in `authorized_users` by name.
- `queue_task`'s `max_tasks` holds when one task makes several calls at once.
- The dashboard sends `Strict-Transport-Security` when a trusted proxy reports HTTPS, and a
  report-only Content Security Policy with every response.
- Database URLs in error messages are redacted in every form libpq accepts.
- `orchestra dashboard --password` passes the password to `orchestrad` in its environment, and
  `orchestrad` warns when `--password` is used.
- The generated dashboard secret and the Docker entrypoint's `config.json` are owner-only (`0600`).
- MCP tool and OIDC log lines escape control characters.
- GitHub Actions are pinned by commit SHA, and the image workflows publish each image's
  `tag@sha256:` reference.
