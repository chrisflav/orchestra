# Build context is the repository root (see docker-compose.yaml's `build.context: ..`), so every
# COPY below is relative to the repo root, not this file's directory.
#
# The dependency set here mirrors container/configuration.nix, which is the existing NixOS/Incus
# packaging of the same thing — keep the two in sync when either changes.

# ---- landrun ----
# Orchestra launches every agent through landrun (Orchestra/Sandbox.lean); there is no bypass, so
# this is a hard runtime dependency rather than an optional hardening step.
FROM golang:1.24-bookworm AS landrun
ARG LANDRUN_VERSION=v0.1.15
RUN GOBIN=/out go install github.com/zouuup/landrun/cmd/landrun@${LANDRUN_VERSION}

# ---- dashboard front-end ----
# The dashboard's UI is a React/TypeScript app built by Vite. It is a build artifact, not a
# tracked file (see .gitignore), so it is compiled here rather than copied in. Node appears
# again in the runtime stage below, but only for the Claude Code CLI — nothing at run time
# needs this toolchain, so it stays confined to its own stage.
FROM node:22-bookworm-slim AS web
WORKDIR /web
# Dependencies first: this layer is keyed on the lockfile alone, so editing a component does
# not re-run `npm ci`.
COPY web/package.json web/package-lock.json ./
RUN npm ci
COPY web/ ./
RUN npm run build

# ---- orchestra build ----
# elan is installed directly rather than using a Lean base image, so the toolchain pinned by
# lean-toolchain is fetched exactly as `lake` would locally. `build-essential` provides the `cc`
# that ffi/UnixSocket.c (the daemon's Unix-socket shim) and leansqlite's amalgamation need.
# `zlib1g-dev` provides the headers for taxis's own gzip shim, which is compiled here as part of
# the dependency and fails the whole build without them — the same package taxis's Dockerfile
# installs for the same file.
FROM debian:bookworm-slim AS build
# libpq-dev and pkg-config are for the record store, which is PostgreSQL (see
# Orchestra/Store/Connection.lean). libpq-dev carries the header the FFI shim in `db` compiles
# against and the `libpq.so` symlink the executables link by absolute path; pkg-config is how
# `libpqLinkArgs` in lakefile.lean finds where that is, rather than either of them being written
# down here and drifting when the base image moves.
RUN apt-get update && apt-get install -y --no-install-recommends \
      ca-certificates curl git build-essential zlib1g-dev libpq-dev pkg-config \
    && rm -rf /var/lib/apt/lists/*
ENV ELAN_HOME=/root/.elan
ENV PATH="${ELAN_HOME}/bin:${PATH}"
RUN curl https://raw.githubusercontent.com/leanprover/elan/master/elan-init.sh -sSf \
      | sh -s -- -y --no-modify-path --default-toolchain none
WORKDIR /src
COPY lean-toolchain lakefile.lean lake-manifest.json Orchestra.lean ./
COPY Main.lean Orchestrad.lean ./
COPY OrchestraTest.lean TestDriver.lean ./
COPY Orchestra ./Orchestra
COPY OrchestraTest ./OrchestraTest
COPY ffi ./ffi
# Orchestra/Dashboard.lean embeds docs/openapi.json with `include_str`, so the spec is a build
# input like any source file — the API and the description a client reads ship in one binary.
COPY docs ./docs
# `orchestra` is the CLI, `orchestrad` the backend that runs the queue daemon and the HTTP API,
# and `orchestra-migrate-sqlite` the one-off that carries an installation predating the PostgreSQL
# move across. The third is here because the cutover wants to run where /data is already mounted
# and libpq is already present, and it costs a small binary to make that possible. Named
# explicitly (rather than a bare `lake build`) so this doesn't also compile the test driver.
COPY MigrateSqlite.lean ./
RUN lake build orchestra orchestrad orchestra-migrate-sqlite

# ---- runtime ----
FROM debian:bookworm-slim AS runtime

# git/gh: repo and PR operations. openssl: signs the GitHub App JWT (Orchestra/GitHub.lean).
# jq: used by the entrypoint to emit config.json. build-essential + elan (below): agent tasks
# build the Lean projects they are working on, so the toolchain has to be present at *runtime*,
# not just at build time.
# netcat-openbsd provides `nc`, which is the MCP transport, not a debugging convenience: every
# agent backend points Claude/opencode/pi at the built-in MCP server with `nc 127.0.0.1 <port>`
# (see each `setupMcp` in Orchestra/Agents/). Without it the agent reports the "agent" MCP server
# as perpetually connecting and gets no orchestra tools at all.
# zlib1g-dev, like build-essential above, is here for what agent *tasks* compile rather than for
# anything orchestra links: a task working on orchestra itself, or on any Lean project that
# depends on taxis, builds taxis's gzip shim inside this container. The binaries themselves
# carry no `-lz` — orchestra never calls Taxis.Compress, so gzip.o is never pulled out of the
# static library.
RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
      ca-certificates curl gnupg git openssl jq procps build-essential netcat-openbsd zlib1g-dev \
      `# libpq5 is what the binaries actually load at run time — libpq-dev in the build stage` \
      `# supplies the header and the .so symlink, this supplies the libpq.so.5 they name. psql is` \
      `# not needed by anything here and is present on purpose: when the daemon next stops doing` \
      `# work, pg_stat_activity is the thing to look at, and a container with no client is a` \
      `# container where that means installing one first.` \
      libpq5 postgresql-client \
      `# tzdata: the zone database a resident's scheduled wake-ups are read against` \
      `# (Orchestra/Utils/TimeZone.lean), and the budget day's residents.timezone.` \
      tzdata \
    && curl -fsSL https://cli.github.com/packages/githubcli-archive-keyring.gpg \
         -o /usr/share/keyrings/githubcli-archive-keyring.gpg \
    && chmod go+r /usr/share/keyrings/githubcli-archive-keyring.gpg \
    && echo "deb [arch=$(dpkg --print-architecture) signed-by=/usr/share/keyrings/githubcli-archive-keyring.gpg] https://cli.github.com/packages stable main" \
         > /etc/apt/sources.list.d/github-cli.list \
    && curl -fsSL https://deb.nodesource.com/setup_22.x | bash - \
    && apt-get install -y --no-install-recommends gh nodejs \
    && rm -rf /var/lib/apt/lists/*

# kubectl, for the `kubernetes` execution backend: the daemon creates each task's pod, stages the
# checkout and runs every command in it through `kubectl` (docs/kubernetes.md). Without it here an
# operator has to mount a binary in from the host, which works only for a statically linked one and
# is one more thing to keep in step with the image. A static Go binary, so the cost is its ~50MB.
#
# Pinned like the agent image's (docker/agent.Dockerfile): Kubernetes supports a client one minor
# version either side of the server, so this does not have to track any particular cluster.
ARG KUBECTL_VERSION=v1.34.9
RUN curl -fsSL -o /tmp/kubectl "https://dl.k8s.io/release/${KUBECTL_VERSION}/bin/linux/amd64/kubectl" \
 && curl -fsSL -o /tmp/kubectl.sha256 "https://dl.k8s.io/release/${KUBECTL_VERSION}/bin/linux/amd64/kubectl.sha256" \
 && echo "$(cat /tmp/kubectl.sha256)  /tmp/kubectl" | sha256sum --check --status \
 && install -m 0755 /tmp/kubectl /usr/local/bin/kubectl \
 && rm -f /tmp/kubectl /tmp/kubectl.sha256 \
 && kubectl version --client=true --output=yaml >/dev/null

RUN npm install -g @anthropic-ai/claude-code

# Skills shipped with orchestra, seeded into /config on first start by the entrypoint. Baked in
# at a fixed path because /config is a bind mount and starts empty.
COPY skills /opt/orchestra/skills

COPY --from=landrun /out/landrun /usr/local/bin/landrun
COPY --from=build /src/.lake/build/bin/orchestra /usr/local/bin/orchestra
# The backend. Both services below run this one; `orchestra` is here for `docker compose run`,
# and finds this binary as its sibling on PATH when asked to start a daemon.
COPY --from=build /src/.lake/build/bin/orchestrad /usr/local/bin/orchestrad
# Run once, by hand, on an installation whose records are still in `<data>/orchestra.db`:
#   docker compose run --rm orchestra orchestra-migrate-sqlite /data/orchestra/orchestra.db
# See MigrateSqlite.lean. Nothing invokes it automatically — the cutover is a decision, and the
# daemon has to be stopped for it.
COPY --from=build /src/.lake/build/bin/orchestra-migrate-sqlite /usr/local/bin/orchestra-migrate-sqlite
# Served by the `dashboard` service in docker-compose.yaml (`--site`). Baked in at a fixed path
# for the same reason as the skills above: it must not depend on a bind mount.
COPY --from=web /web/dist /opt/orchestra/dashboard-site
COPY docker/entrypoint.sh /usr/local/bin/entrypoint.sh
RUN chmod +x /usr/local/bin/entrypoint.sh

# Agents run as this user, not root: Landlock is an unprivileged LSM, so nothing here needs root,
# and a sandboxed agent that escapes landrun should not land on a root shell.
RUN useradd --create-home --shell /bin/bash orchestra

USER orchestra

# Orchestra resolves config/data through XDG (Orchestra/Dirs.lean), appending `orchestra` to each:
# config.json lands at /config/orchestra/config.json, state under /data/orchestra/.
# HOME is set explicitly because the entrypoint starts as root (see below) — without it, the
# elan toolchain installed here would be looked up under root's home after the privilege drop.
ENV HOME=/home/orchestra \
    XDG_CONFIG_HOME=/config \
    XDG_DATA_HOME=/data \
    ELAN_HOME=/home/orchestra/.elan
ENV PATH="${ELAN_HOME}/bin:${PATH}"
RUN curl https://raw.githubusercontent.com/leanprover/elan/master/elan-init.sh -sSf \
      | sh -s -- -y --no-modify-path --default-toolchain none

# Pre-create every $HOME path the agent sandbox grants access to.
#
# Landlock rules can only attach to paths that already exist, so Sandbox.lean drops any that
# don't (`if ← p.pathExists`) rather than letting landrun hard-error. In a fresh container none
# of these exist, so their rules are silently dropped — and since $HOME itself is never granted,
# the agent cannot create them either: it reports that it can't write ~/.claude, then hangs.
#
# Keep this list in sync with `sandboxPaths` in Orchestra/Agents/Claude.lean (`homeRox` +
# `homeRw`); `.elan` is already created by the elan installer above.
#
# `.claude.json` is seeded with an empty object rather than touched: it is Claude Code's config
# file, and a zero-length file is not valid JSON.
RUN mkdir -p /home/orchestra/.claude \
             /home/orchestra/.cache \
             /home/orchestra/.local/bin \
             /home/orchestra/.config/claude \
             /home/orchestra/.config/git \
    && echo '{}' > /home/orchestra/.claude.json \
    && touch /home/orchestra/.gitconfig

# Drop the shell dotfiles useradd copied from /etc/skel. $HOME is not granted to the sandbox and
# these are not in any rule, so every interactive shell the agent starts fails to source them and
# prints "/home/orchestra/.bashrc: Permission denied". Harmless to the shell, but it lands in the
# output of every command the agent runs, which is noise it then tries to act on.
#
# Deleting rather than granting read: nothing in Debian's default .bashrc (prompt, aliases,
# colours) matters to an agent, PATH and HOME are passed into the sandbox explicitly, and a
# rule would hand the agent read access to a file people habitually put secrets in. Humans who
# exec into the container still get the system-wide /etc/bash.bashrc, since /etc is granted.
RUN rm -f /home/orchestra/.bashrc /home/orchestra/.bash_logout /home/orchestra/.profile

# Back to root *only* so the entrypoint can take ownership of the bind-mounted /config and /data
# (Docker creates missing bind-mount sources as root) before re-execing itself as `orchestra` via
# setpriv. Nothing beyond those two chowns ever runs as root.
#
# No VOLUME declaration on purpose: docker-compose.yaml bind-mounts host directories, and a VOLUME
# here would additionally spawn anonymous volumes for anyone running the image without mounts.
USER root

ENTRYPOINT ["/usr/local/bin/entrypoint.sh"]
# `orchestrad` as the first argument selects the backend binary; see docker/entrypoint.sh.
CMD ["orchestrad", "queue"]
