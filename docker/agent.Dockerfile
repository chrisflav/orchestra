# The image a task runs in under the kubernetes execution backend.
#
# Not the daemon image. `docker/Dockerfile` builds orchestra itself — the thing that holds the
# credentials and decides what runs; this builds the far smaller thing a *task* runs inside, one
# pod per task, holding nothing but the agent and the tools it needs. Keeping them apart is the
# point: this image is handed a checkout and a per-task token and nothing else, so everything it
# does not contain is something an agent cannot reach.
#
# What has to be here is fixed by the backend, not by taste (docs/kubernetes.md, "what you need"):
#
#   claude   the agent CLI orchestra spawns; `RunSpec.command` is the bare name, resolved on
#            *this* image's PATH rather than the daemon's
#   sh       every command runs as `sh -c` (Kubernetes.runnerScript)
#   bash     the repository's own hooks — init.sh, before.sh, validation.sh, after.sh
#   tar      how the checkout travels, in both directions
#   nc       the MCP transport; the agent's tools are a socket on the daemon
#   git      how the agent commits and pushes its work
#   kubectl  only when the agent is meant to deploy onto the cluster it is running in — see the
#            note on it below, and the RBAC section of docs/kubernetes.md
#
# On top of that it carries the *package managers* a repository's `init.sh` reaches for — npm,
# elan, uv — but none of the toolchains they install. That line is where the size is: a Lean
# toolchain, a JDK and a CPython are hundreds of megabytes each and only one repository wants any
# given one, while the managers are a few tens of megabytes and every repository that needs a
# toolchain needs one of them first. A repository still names its own image (`execution.image` in
# its .orchestra/config.json) when it needs something this cannot install.
#
# Where what they install *goes* is the other half of the design. `$HOME` is an `emptyDir` the
# kubelet mounts over whatever the image put at that path, so a toolchain baked in here would be
# masked at runtime and one installed at runtime does not survive the pod — unless `home_claim`
# points that mount at a volume, which is exactly what it is for. So these managers are installed
# to /usr/local (outside `$HOME`, never masked) and left to put their content under `$HOME`, where
# a claim makes it persist and `init.sh` gets cheap from the second task onward. It is also where
# `Sandbox.grantsFor` already expects it: `.elan` and `.cache` are home-relative writable grants.

# Pinned by digest; the tag is what the digest was when it was taken (Node 22.24.0, Debian
# bookworm). Move it with `docker buildx imagetools inspect node:22-slim`.
FROM node:22-slim@sha256:c88745c2d38bc82ba20d2bdfdb18423b1d2b8968dbcfc6dbae140044ed14b31e

# Resolved to an exact version by CI before the build (.github/workflows/docker-agent.yml), so the
# image is reproducible and its tag says what is in it. A local `docker build` gets this exact
# version rather than whatever `latest` is that day.
ARG CLAUDE_CODE_VERSION=2.1.352
# Pinned rather than resolved: these move slowly, and a bump should be a commit somebody made
# rather than something a Monday build did. Each tarball is checked against its sha256 — the digest
# GitHub records for the release asset — so a bump changes both lines.
ARG ELAN_VERSION=v4.2.4
ARG ELAN_SHA256=42b94d4244e8353142c456ec0e4ca6528fd898a6c604d4059f494e706e431f63
ARG UV_VERSION=0.12.7
ARG UV_SHA256=788f18abea7c5f55d6216e4f5613fd89d4d59b631efeec117b2b07fe72f1da21
# The kubectl the *agent* runs, which is a different thing from the one the daemon drives this pod
# with — that one is on the daemon and never enters the image. Kubernetes supports a client one
# minor version either side of the server, so this does not have to track any particular cluster;
# it is pinned for the same reason the two above are.
ARG KUBECTL_VERSION=v1.34.9
# A curl newer than Debian's for Lake's artifact cache. Lake uploads with `curl --aws-sigv4`, and
# curl only sends the `x-amz-content-sha256` header S3 servers require (Garage refuses the
# request without it) from 8.x; bookworm has 7.88. Static, and checked against this digest.
ARG STATIC_CURL_VERSION=8.22.0
ARG STATIC_CURL_SHA256=dfb02460ba2abe513087538f12a3cf79b74b64a5ea3787ce8ac0cdb11251f884

# One layer, lists dropped in the same one — a separate `rm` leaves them in the layer below, where
# they still cost what they weigh. `bash` and `tar` come with the base; naming them keeps the
# required list in one place and costs nothing when they are already there. `curl` and `xz-utils`
# are for the two downloads below and stay: `init.sh` scripts use both constantly.
RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      bash \
      ca-certificates \
      curl \
      git \
      netcat-openbsd \
      `# For the Lean cache warmer's master builds, which clone a private repository with a` \
      `# read-only deploy key.` \
      openssh-client \
      tar \
      xz-utils \
      `# Not required by the backend, but by what agents routinely do: jq for JSON (and the Lean` \
      `# cache shim below), ripgrep because agents search code with it, procps for ps/top when a` \
      `# build is slow. A few MB together, and every task that wants one otherwise installs it.` \
      jq \
      procps \
      ripgrep \
      `# Calendars, through kleis's CalDAV extension: khal reads and edits the local copy vdirsyncer` \
      `# keeps (vdirsyncer itself is installed below, from PyPI). Configured by kleis's setup.` \
      khal \
 && rm -rf /var/lib/apt/lists/*

# gh, the GitHub CLI. Agents review and open pull requests with it (`gh pr diff`, `gh pr checkout`,
# `gh pr create`), and the daemon image has carried it all along -- so a task that worked under the
# local backend reached for a tool that was missing as soon as it ran in a pod. It authenticates
# from GH_TOKEN, which is the per-task token orchestra already hands the agent.
RUN curl -fsSL https://cli.github.com/packages/githubcli-archive-keyring.gpg \
      -o /usr/share/keyrings/githubcli-archive-keyring.gpg \
 && chmod go+r /usr/share/keyrings/githubcli-archive-keyring.gpg \
 && echo "deb [arch=$(dpkg --print-architecture) signed-by=/usr/share/keyrings/githubcli-archive-keyring.gpg] https://cli.github.com/packages stable main" \
      > /etc/apt/sources.list.d/github-cli.list \
 && apt-get update \
 && apt-get install -y --no-install-recommends gh \
 && rm -rf /var/lib/apt/lists/* \
 && gh --version

# The agent CLI. npm comes with the base image and stays — a JS repository's `init.sh` wants it,
# and it is how this is installed in the first place.
RUN npm install -g "@anthropic-ai/claude-code@${CLAUDE_CODE_VERSION}" \
 && npm cache clean --force

# elan, the Lean toolchain manager. `elan-init` is the manager binary under its installer name
# (elan is a rustup fork and keeps that property), so it is installed under the name it is *used*
# by rather than run against this filesystem: a normal `elan-init` would build an ELAN_HOME here,
# at a path the pod mounts `$HOME` over, and everything in it would vanish at runtime. Toolchains
# land in $HOME/.elan instead; see the note at the top.
#
# `lean`, `lake` and the rest are shims — copies of elan that dispatch on the name they were
# invoked as — and elan only writes them as part of that self-install. So they are recreated here
# as symlinks, and which names to create is asked of elan (installed into a throwaway ELAN_HOME
# with no toolchain) rather than hardcoded, so a release that adds a shim is picked up by the next
# build instead of going missing.
#
# They point at `lean-cache-shim` rather than at elan directly. With no Lean cache mounted the shim
# is a bare `exec elan`; with one, it first links the toolchain and Mathlib's packages in from it,
# so a task stops downloading 7.5 GB and every pod on a node shares one copy of the oleans. See
# docker/lean-cache-shim.sh and "a shared Lean cache" in docs/kubernetes.md. `lean-cache-warm` is
# the other half -- what fills that cache -- and lives here so the two cannot drift apart.
RUN curl -fsSL -o /tmp/elan.tar.gz \
      "https://github.com/leanprover/elan/releases/download/${ELAN_VERSION}/elan-x86_64-unknown-linux-gnu.tar.gz" \
 && echo "${ELAN_SHA256}  /tmp/elan.tar.gz" | sha256sum --check --status \
 && tar -xzf /tmp/elan.tar.gz -C /tmp \
 && rm -f /tmp/elan.tar.gz \
 && install -m 0755 /tmp/elan-init /usr/local/bin/elan \
 && ELAN_HOME=/tmp/elan-probe /tmp/elan-init -y --no-modify-path --default-toolchain none >/dev/null \
 && for shim in /tmp/elan-probe/bin/*; do \
      name="$(basename "$shim")"; \
      [ "$name" = elan ] || ln -sf lean-cache-shim "/usr/local/bin/$name"; \
    done \
 && rm -rf /tmp/elan-probe /tmp/elan-init \
 && elan --version \
 && test -L /usr/local/bin/lake

# curl for Lake (see STATIC_CURL_VERSION), ahead of Debian's on PATH: installed as
# /usr/local/libexec/curl-real, behind docker/lake-curl.sh as /usr/local/bin/curl (copied below),
# which makes downloads into the node's shared Lake cache atomic and hands the static build Debian's
# CA bundle. And git over HTTP/1.1: from some addresses GitHub answers this git (2.39) with a 401
# to every anonymous upload-pack POST over HTTP/2 -- every clone from a pod on fuxi failed so --
# while HTTP/1.1 works everywhere.
RUN curl -fsSL -o /tmp/curl.tar.xz \
      "https://github.com/stunnel/static-curl/releases/download/${STATIC_CURL_VERSION}/curl-linux-x86_64-musl-${STATIC_CURL_VERSION}.tar.xz" \
 && echo "${STATIC_CURL_SHA256}  /tmp/curl.tar.xz" | sha256sum --check --status \
 && tar -xJf /tmp/curl.tar.xz -C /tmp curl \
 && install -D -m 0755 /tmp/curl /usr/local/libexec/curl-real \
 && rm -f /tmp/curl /tmp/curl.tar.xz \
 && /usr/local/libexec/curl-real --version | head -1 \
 && git config --system http.version HTTP/1.1

# After the download, so editing either script does not re-fetch elan. The links above dangle
# until this layer lands, which nothing in between notices.
COPY --chmod=0755 docker/lean-cache-shim.sh /usr/local/bin/lean-cache-shim
COPY --chmod=0755 docker/lean-cache-warm.sh /usr/local/bin/lean-cache-warm
COPY --chmod=0755 docker/lake-cache-put.sh /usr/local/bin/lake-cache-put
COPY --chmod=0755 docker/lake-curl.sh /usr/local/bin/curl
# The warmer's check of the node cache's artifacts against their names, run with a cached toolchain.
# Into a directory that already exists: `COPY --chmod` gives a directory it creates the same mode
# as the file, and a 0644 directory cannot be entered -- the warmer found no script to run.
COPY --chmod=0644 docker/lake-verify.lean /usr/local/share/lake-verify.lean
# GitHub's published SSH host keys (https://api.github.com/meta, checked against the fingerprints
# GitHub documents under "GitHub's SSH key fingerprints"), the only ones the warmer's deploy-key
# clones accept: see lean-cache-warm.
COPY --chmod=0644 docker/github_known_hosts /etc/ssh/github_known_hosts
# Through the wrapper, over HTTPS: the static curl finds the CA bundle.
RUN curl --version | head -1 && curl -fsS -o /dev/null https://github.com

# uv, the Python package and version manager. A static binary plus its `uvx` runner; the Pythons
# and virtualenvs it installs go under $HOME.
RUN curl -fsSL -o /tmp/uv.tar.gz \
      "https://github.com/astral-sh/uv/releases/download/${UV_VERSION}/uv-x86_64-unknown-linux-gnu.tar.gz" \
 && echo "${UV_SHA256}  /tmp/uv.tar.gz" | sha256sum --check --status \
 && tar -xzf /tmp/uv.tar.gz -C /tmp \
 && rm -f /tmp/uv.tar.gz \
 && install -m 0755 /tmp/uv-x86_64-unknown-linux-gnu/uv /tmp/uv-x86_64-unknown-linux-gnu/uvx /usr/local/bin/ \
 && rm -rf /tmp/uv-x86_64-unknown-linux-gnu \
 && uv --version

# vdirsyncer 0.20, from PyPI rather than Debian: Debian's 0.19.0 opens its aiohttp sessions without
# `trust_env`, so it ignores HTTPS_PROXY and goes to the server directly -- past kleis, with the
# placeholder login kleis's setup writes, and is refused. 0.20 honours the proxy. Installed as a
# uv tool on the system Python into /usr/local/bin, outside $HOME, which is masked at runtime.
ARG VDIRSYNCER_VERSION=0.20.0
RUN UV_TOOL_DIR=/opt/uv-tools UV_TOOL_BIN_DIR=/usr/local/bin \
      uv tool install --python /usr/bin/python3 "vdirsyncer==${VDIRSYNCER_VERSION}" \
 && vdirsyncer --version

# kubectl, for the agent that is meant to deploy something onto the cluster it is running in.
#
# It grants nothing by itself. What a pod may do to the API server is decided by the RBAC bound to
# the ServiceAccount `service_account` names, and the default — the namespace's `default` account —
# can do nothing at all; an operator who wants this has to bind a Role for it. This only means that
# when they have, the tool to use it is present, rather than every such task beginning by
# downloading one.
#
# A static Go binary with no libraries behind it, so the whole cost is the ~50MB it weighs, and it
# goes to /usr/local/bin like the managers above — outside `$HOME`, which the pod mounts over.
#
# The in-cluster credential is mounted at the usual serviceaccount path and found without any
# configuration, so nothing here needs a kubeconfig.
RUN curl -fsSL -o /tmp/kubectl "https://dl.k8s.io/release/${KUBECTL_VERSION}/bin/linux/amd64/kubectl" \
 && curl -fsSL -o /tmp/kubectl.sha256 "https://dl.k8s.io/release/${KUBECTL_VERSION}/bin/linux/amd64/kubectl.sha256" \
 && echo "$(cat /tmp/kubectl.sha256)  /tmp/kubectl" | sha256sum --check --status \
 && install -m 0755 /tmp/kubectl /usr/local/bin/kubectl \
 && rm -f /tmp/kubectl /tmp/kubectl.sha256 \
 && kubectl version --client=true --output=yaml >/dev/null

# Not root. Claude Code refuses `--dangerously-skip-permissions` under uid 0 — which is how
# orchestra runs it — and the pod carries no securityContext, so the image's own USER is the only
# thing that decides who the agent is. See docs/kubernetes.md.
#
# Nothing has to be granted for this to work: every directory orchestra mounts (the checkout,
# $HOME, the control directory) is an emptyDir, which the kubelet creates world-writable.
#
# `/home/agent` matches the `home_path` default, so the mount lands on a directory that already
# exists and belongs to this user. uid 1001 because the base image already spends 1000 on `node`;
# the number is not load-bearing.
RUN useradd --uid 1001 --create-home --home-dir /home/agent --shell /bin/bash agent
USER agent
ENV HOME=/home/agent

# Where the two managers put executables under `$HOME`: elan's own bin if a repository runs a
# self-install, and uv's target for `uv tool install`. Neither directory exists yet — both are
# created under the mounted `$HOME` at runtime — and a PATH entry that does not exist is simply
# skipped, so naming them here saves every repository's `init.sh` from exporting them.
#
# `lean` and `lake` do not depend on this: those are the shims in /usr/local/bin above, which work
# from the moment a toolchain is installed (or, for a repository with a `lean-toolchain` file, are
# what installs it).
ENV PATH="/home/agent/.elan/bin:/home/agent/.local/bin:${PATH}"

# The pod overrides this with the checkout's path; it matters only for a bare `docker run`.
WORKDIR /home/agent
