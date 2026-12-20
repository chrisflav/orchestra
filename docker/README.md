# Running orchestra in Docker

Packages the queue daemon (`orchestrad queue`) with everything it shells out to: `landrun`,
`git`, `gh`, `openssl`, the Lean toolchain, and the Claude Code CLI. A second container off the
same image serves the web dashboard.

This is the Docker equivalent of `container/configuration.nix`, which packages the same thing for
NixOS/Incus. Both install the same dependency set; keep them in sync.

## Quick start

```sh
cd docker
cp .env.example .env      # fill in at least the GitHub App and an agent token
docker compose up --build
```

The first build takes a while — it fetches the Lean toolchain and compiles orchestra and its
dependencies from source.

Two containers come up: `orchestra` (the queue daemon) and `dashboard` (the web view, on
<http://127.0.0.1:8080> — see [Dashboard](#dashboard) for the token it asks for).

## What is in the image

| Component | Why |
| --- | --- |
| `orchestra` / `orchestrad` | The two binaries: the CLI, and the backend the entrypoint runs (`orchestrad queue` by default). A leading `orchestrad` argument selects it; anything else runs the CLI, which is what `docker compose run --rm orchestra …` relies on. |
| `landrun` | Every agent launch goes through it (`Orchestra/Sandbox.lean`). No bypass exists. |
| `git`, `gh` | Cloning, branching, opening and merging PRs. |
| `openssl` | Signs the GitHub App JWT (`Orchestra/GitHub.lean`). |
| `elan` + `build-essential` | Agent tasks build the Lean projects they work on, so the toolchain is needed at runtime, not just to build orchestra. |
| `jq` | Used by the entrypoint to render `config.json`. |
| Claude Code CLI | The default agent backend. |
| `/opt/orchestra/dashboard-site` | The dashboard's React front-end, built by the Dockerfile's Node stage and served by the `dashboard` container. |

Only the Claude backend is installed. `pi` and `vibe` exist in `Orchestra/Agents/`
and in the Nix container but are not in this image; add them to the Dockerfile if you use them.
`agy` (Google Antigravity) is in neither: it installs as one binary in `~/.local/bin` with Google's
script, and needs a sign-in or a Gemini API key of its own (see the main README).

### Pinning the published images

CI publishes two images to GitHub Container Registry: this one as `ghcr.io/chrisflav/orchestra`
(`.github/workflows/docker.yml`) and the image Kubernetes tasks run in as
`ghcr.io/chrisflav/orchestra-agent` (`.github/workflows/docker-agent.yml`). Every tag on them —
`latest`, a branch, a commit sha, `claude-<version>` — can be pushed again and then names a
different image. A deployment that pulls them should pin each by **digest**, written as
`<name>:<tag>@sha256:<digest>`: the registry pulls by the digest alone, and the tag is kept only
so a reader can tell what it is.

You cannot know a digest before the image exists, so take it from the run that built it: each
workflow writes the pushed image's reference in that form to its run summary, under
**Published**. For example (a placeholder, not a real digest):

```yaml
# docker-compose.yaml, running the published image instead of building one
image: ghcr.io/chrisflav/orchestra:<commit>@sha256:<digest>   # from the "Docker image" run summary
```

```json
"execution": { "options": {
  "image": "ghcr.io/chrisflav/orchestra-agent:claude-<version>@sha256:<digest>"
} }
```

Moving to a newer image is then a change to that line, made on purpose, rather than whatever the
tag pointed at when a container or pod last started. See also
[the image orchestra publishes](../docs/kubernetes.md#the-image-orchestra-publishes).

## Configuration

Three host directories are bind-mounted into the daemon's container, all gitignored and created on
first `up` (the dashboard's are narrower; see [Dashboard](#dashboard)):

| Host | Container | Holds |
| --- | --- | --- |
| `docker/config/` | `/config` | `orchestra/config.json`, `listeners/`, `prompts/`, `secrets.json` |
| `docker/data/` | `/data` | cloned repos, workspaces, task logs, the daemon's control socket (the records are rows of the `db` service) |
| `docker/secrets/` | `/secrets` (read-only) | GitHub App private key |

Plain directories rather than named volumes, so you can read and edit everything without
`docker cp`. Paths follow XDG (`Orchestra/Dirs.lean`), which appends `orchestra` to each root —
hence `config/orchestra/config.json`.

The entrypoint writes `config/orchestra/config.json` from environment variables on first start,
covering GitHub auth and Claude auth. **Once that file exists it is used as-is and the
environment is ignored** — so edit it in place for anything the environment can't express
(listeners, agent auth blocks, `additional_sandbox_paths`), and restart. To regenerate
from the environment instead, delete the file.

### Parallelism

The container runs `queue start`, which is serial by default. To run tasks concurrently, add a
`queue` block to `config/orchestra/config.json` after first start and restart the container:

```json
"queue": { "parallel": 4, "parallel_per_repo": 2 }
```

`parallel_per_repo` gives each concurrent task on one repository its own clone, so size
`docker/data/` accordingly — the git objects are hardlinked from a shared cache clone, but each
slot carries its own checkout and its own build output, and the build output usually dominates.
Warm them up front, matching `--slots` to `parallel_per_repo`, or the first task to reach each
new slot pays that repository's init hook:

```sh
docker compose run --rm orchestra prepare <upstream> <fork> --slots 2
```

Docker creates the bind-mount directories as root, which would leave them unwritable by the
unprivileged user agents run as. The entrypoint therefore starts as root, takes ownership of
`/config` and `/data`, and immediately re-execs itself as `orchestra` via `setpriv` — the daemon
itself never runs as root. Ownership is only rewritten when it is actually wrong, so restarts
don't walk every cloned repository under `data/`.

### GitHub credentials

A working setup wants **both** a GitHub App and a PAT. They are not alternatives:

| Credential | Covers | Without it |
| --- | --- | --- |
| GitHub App | Every task mints an installation token from it and hands that to `gh` for cloning and pushing. | No task runs at all — it fails before the agent starts. |
| PAT (repo scope) | Pull requests against the **upstream** repo, issue comments, PR reviews, the triage backend. | Those specific operations fail; tasks targeting the fork still work. |

The App is what authenticates the machinery; the PAT covers what an installation token cannot
reach. Put the downloaded `.pem` in `docker/secrets/` and point at it *inside* the container:

```sh
ORCHESTRA_GITHUB_APP_ID=123456
ORCHESTRA_GITHUB_PRIVATE_KEY_PATH=/secrets/github-app.pem
ORCHESTRA_GITHUB_PAT=ghp_...
```

`ORCHESTRA_SECRETS_DIR` overrides the host side if you keep keys elsewhere.

Note the compose file mounts the secrets *directory*, not the key file. Bind-mounting a file that
doesn't exist on the host makes Docker silently create a **directory** in its place, which
surfaces much later as a confusing openssl error; mounting the containing directory avoids that
entirely. The entrypoint still checks the key path and fails fast if it is a directory.

## Dashboard

The `dashboard` service runs `orchestrad dashboard` off the same image, published on
`127.0.0.1:8080` by default:

```sh
docker compose logs dashboard    # prints the generated password
open http://127.0.0.1:8080
```

The page asks for that password once. Logging in exchanges it for an `HttpOnly`,
`SameSite=Strict` session cookie, so the password itself is never stored in the browser and
never appears in a URL. Leaving `ORCHESTRA_DASHBOARD_PASSWORD` empty generates one on first
start and persists it to `data/dashboard/orchestra/dashboard.secret`, so it survives restarts — set
the variable instead if you would rather choose it. (An installation from before the dashboard had
a directory of its own kept it at `data/orchestra/dashboard.secret`; move it to the new path to keep
the same password, or a new one is generated.) Sessions live in memory, so restarting the
container signs everyone out.

Scripts can skip the login screen entirely and send the same secret as a bearer token:

```sh
curl -H "Authorization: Bearer $ORCHESTRA_DASHBOARD_PASSWORD" \
     http://127.0.0.1:8080/api/overview
```

### Logging in through an OpenID Connect provider

The password can be joined by a **Log in with …** button that sends people to an OpenID Connect
provider — Keycloak, Authentik, Dex, GitLab, Google, anything that serves
`/.well-known/openid-configuration`. It is off unless `ORCHESTRA_OIDC_ISSUER` is set, and the
password and bearer-token login keep working beside it either way. Register a confidential client
with the provider, with this redirect URI:

```
https://orchestra.example.com/api/oidc/callback
```

and set, in `.env`:

```sh
ORCHESTRA_PUBLIC_URL=https://orchestra.example.com    # where browsers reach the dashboard
ORCHESTRA_OIDC_ISSUER=https://id.example.com/realms/main
ORCHESTRA_OIDC_CLIENT_ID=orchestra
ORCHESTRA_OIDC_CLIENT_SECRET=…
ORCHESTRA_OIDC_NAME=Keycloak                          # the button says "Log in with Keycloak"
ORCHESTRA_OIDC_ALLOW=email:alice@example.com, group:orchestra-admins
```

`ORCHESTRA_OIDC_ALLOW` is required: without it every account the provider knows could log in.
Entries are `sub:<id>`, `email:<address>` (only when the provider marks it verified) or
`group:<name>`, matched against the `groups` claim of the ID token (`ORCHESTRA_OIDC_GROUPS_CLAIM`
renames it; the provider has to be set up to include it). `ORCHESTRA_OIDC_SCOPES` defaults to
`openid email profile`, and `groups` is added when the allowlist has a `group:` entry; a list you
set is used as written, and the server warns at start-up if it lacks `groups` while `group:`
entries need it. A refused login says why in `docker compose logs dashboard`.

With [pyle](https://github.com/chrisflav/pyle) as the provider, register the client with

```sh
pyle client add orchestra --redirect https://orchestra.example.com/api/oidc/callback
```

and set the scopes explicitly. pyle releases the `groups` claim only when the `groups` scope is
requested, and `email` is not a default scope for its clients — add it only if the client is
registered with it:

```sh
ORCHESTRA_OIDC_ISSUER=https://id.example.com
ORCHESTRA_OIDC_CLIENT_ID=orchestra
ORCHESTRA_OIDC_CLIENT_SECRET=…
ORCHESTRA_OIDC_NAME=pyle
ORCHESTRA_OIDC_SCOPES=openid profile groups
ORCHESTRA_OIDC_ALLOW=group:orchestra-admins
```

pyle's mandatory PKCE (S256) is always sent, and its ES256-signed ID tokens need no setting: the
token is authenticated by the TLS connection it arrives on, as below.

To make the provider the only way a browser logs in, also set

```sh
ORCHESTRA_DASHBOARD_PASSWORD_LOGIN=false
```

The login page then shows only the **Log in with …** button and `POST /api/login` answers `403`.
The password is still the bearer token: `Authorization: Bearer <password>`, the persisted
`dashboard.secret` and the `orchestra` CLI keep working. The dashboard refuses to start with this
set and no `ORCHESTRA_OIDC_ISSUER`, since no browser could log in at all.

Starting a login is limited to ten a minute per client address. Behind a reverse proxy — which
reaches the container from Docker's private network — list the proxy's address (or its network,
e.g. `172.16.0.0/12`) in `ORCHESTRA_TRUSTED_PROXIES` or `--trusted-proxy`: then the address the
proxy appends last to `X-Forwarded-For` is used, so have the proxy set it (Caddy, nginx's
`proxy_add_x_forwarded_for` and Traefik all do). From a peer not listed, the header is ignored.

The issuer has to be `https://`. That is what the server relies on instead of checking the ID
token's signature: it receives the token directly from the provider's token endpoint over a TLS
connection it made itself, which OpenID Connect Core §3.1.3.7 allows in place of a signature
check. The dashboard itself should be behind TLS too (see below). A
provider login ends in the same in-memory session as the password, so a restart signs those people
out as well.

What it shows: the queue and concert runs, listeners and their last check, task history with the
full structured log of each run, and **Auth** — every
configured authentication source with the usage limits last reported for it. That last page is
the one to open when the queue has pending work but nothing is running: it names the limit that
is binding and when it lifts. It reads the usage store the daemon refreshes rather than polling
Anthropic itself, and each row says how long ago it was polled.

A few deliberate choices:

- **A separate container, not a thread in the daemon.** The daemon drains for up to
  `stop_grace_period` on every stop, and a read-only web view should not be unavailable for half
  an hour exactly when someone is trying to see why a task is stuck. The dashboard dispatches
  nothing; it reads the records the daemon writes, out of the same database.
- **Only the part of `/data` it reads.** The records are rows of the `db` service, which both
  containers reach. Of the daemon's `data/` the dashboard mounts two directories:
  `orchestra/logs`, the task logs it serves, and `orchestra/queue`, which holds the daemon's
  control socket — how cancelling a task works across the container boundary. Cloned
  repositories, workspaces, identities' memory and the per-session token files stay the daemon's.
  Its own state, the generated password, is in `data/dashboard/`.
- **Narrower credentials than the daemon.** This is the only container reachable from outside.
  Its environment carries no GitHub PAT and no agent tokens, it does not mount `/secrets`, and it
  never renders `config.json`; the daemon's container does that (see `entrypoint.sh`). It does
  mount `/config`, read-write because its API edits listeners and skills there, and it reads
  `config.json` and `secrets.json` from it: their values are what it scrubs from the logs it
  serves, and an API client's token is resolved from `secrets.json`.
- **One port for the UI and the JSON.** The image builds the React front-end in a Node stage and
  bakes it in at `/opt/orchestra/dashboard-site`; `--site` serves it next to the API. One origin
  answers both, so there is no second web server, no CORS header anywhere, and nothing for a
  cross-origin page to reach.
- **Published on loopback.** The API is plain HTTP behind a password. Put TLS in front of it
  before setting `ORCHESTRA_DASHBOARD_BIND` to anything wider, and list the proxy in
  `ORCHESTRA_TRUSTED_PROXIES`. The session cookie is `Secure`, so it is only ever sent over HTTPS
  (and to `http://localhost`); `--insecure-cookie` in the service's `command` turns that off for
  plain-HTTP local development:

  ```sh
  ORCHESTRA_DASHBOARD_BIND=0.0.0.0     # only behind a reverse proxy
  ORCHESTRA_DASHBOARD_PORT=8080
  ORCHESTRA_TRUSTED_PROXIES=172.16.0.0/12   # the proxy's address or network
  ```

To run without it, `docker compose up orchestra` starts the daemon alone.

## Landlock

Every agent launch goes through `landrun`, which uses Landlock, and there is no bypass — if
landrun cannot build a sandbox, every dispatched task fails. The entrypoint probes this at
start-up and warns if it can't.

**No seccomp or AppArmor relaxation is needed.** This was verified against Docker 29 with the
default profiles: the `landlock_*` syscalls are allowlisted, and a sandbox built inside the
container works. If you find otherwise on an older Docker, check in this order before reaching
for `seccomp=unconfined` — it is a much bigger hammer than the problem needs, and it relaxes the
*outer* sandbox while landrun is the inner one:

```sh
# 1. Does the host kernel have Landlock at all?
grep landlock /sys/kernel/security/lsm

# 2. Can landrun build a sandbox in the container?
docker compose run --rm --entrypoint sh orchestra \
  -c 'landrun --rox /usr --rox /bin --rox /lib --rox /lib64 -- /bin/true && echo OK'
```

Note that `landrun --help` is *not* a valid check — it never reaches the Landlock syscalls, so it
succeeds even where sandboxing is broken. Likewise `--ro` grants read without execute, so probing
with `--ro` and then executing a binary fails for reasons that have nothing to do with Landlock.
Use `--rox` as above.

If step 2 fails while step 1 succeeds, the narrow fix is a seccomp profile that allowlists
`landlock_create_ruleset`, `landlock_add_rule` and `landlock_restrict_self` on top of Docker's
default.

## Troubleshooting

### Tasks fail with "error connecting to api.github.com"

Symptom: a queue entry fails with `sh failed (exit 1): ... error connecting to api.github.com`,
yet `curl https://api.github.com` from inside the same container returns 200.

`gh` is a Go program, and Go's DNS resolver is stricter than glibc's. On a compose network
`/etc/resolv.conf` points at Docker's embedded resolver (`127.0.0.11`), which forwards to the
host's upstreams. If one of those answers badly, Go reports `server misbehaving` and gives up,
while `curl` and `getent` fall through to another and succeed — so the usual connectivity checks
all pass and only `gh` breaks. This does not happen on Docker's default bridge network, which
skips the embedded resolver, so `docker run` can also look fine while compose fails.

Confirm it:

```sh
docker compose run --rm -e GH_DEBUG=api --entrypoint sh orchestra \
  -c 'echo bogus | gh auth login --with-token'
```

A line like `lookup api.github.com on 127.0.0.11:53: server misbehaving` is this problem. (A
`HTTP 401: Bad credentials` reply instead means DNS is fine and the token is the issue.)

Fix by naming an upstream resolver explicitly in `.env`, then recreating:

```sh
ORCHESTRA_DNS=1.1.1.1        # or your own resolver, if you need internal names
```

```sh
docker compose up -d --force-recreate
```

Leaving `ORCHESTRA_DNS` empty (the default) changes nothing. Only one address is supported —
compose interpolates the variable as a single scalar, so a comma-separated list becomes one
invalid entry. One working resolver is enough; edit `docker-compose.yaml` directly if you want a
fallback list.

Container names still resolve either way: the embedded resolver answers those itself and only
forwards external queries.

## Stopping

```sh
docker compose stop
```

This sends SIGTERM to the daemon, which stops claiming new work, lets the tasks already running
finish, and then exits — the same drain as `orchestra queue shutdown`. It returns as soon as the
last in-flight task lands, so the wait is only as long as the work outstanding. The dashboard
container holds nothing and stops immediately; `docker compose stop dashboard` takes it down on
its own if you want to keep the daemon running.

Send it again while the drain is in progress (`docker compose stop` a second time, or Ctrl-C twice
if you started it in the foreground) to cancel the running tasks instead, equivalent to
`orchestra queue shutdown --force`.

Docker's default 10s grace period is far too short for this — it would SIGKILL the daemon
mid-task and leave the entry stuck in `running`. `docker-compose.yaml` therefore sets
`stop_grace_period` to 30 minutes; override it with `ORCHESTRA_STOP_GRACE_PERIOD` if your tasks
routinely run longer.

`orchestra queue shutdown` itself is not the way to stop the container. It drains correctly, but
the daemon is PID 1, so its exit stops the container and `restart: unless-stopped` immediately
starts a new one. `docker compose stop` marks the container as deliberately stopped and does not.

## Running other subcommands

The image's `CMD` is `queue start`; override it for one-off commands against the same volumes:

```sh
docker compose run --rm orchestra listener list
docker compose run --rm orchestra queue status
```
