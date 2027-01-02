# running agents on a Kubernetes cluster

The `kubernetes` execution backend gives each task a pod, and runs everything the task consists of
inside it: the repository's `init.sh` and `before.sh`, the agent, `validation.sh`, the retry the
agent gets when that fails, and `after.sh`. The pod is a container that does nothing on its own;
each of those is a `kubectl exec` into it.

That the pod belongs to the *task* rather than to one agent launch is what makes the rest work:

- **`validation.sh` runs where the work happened.** It is the repository's build, and it decides
  whether the agent is finished — the daemon's own machine has no toolchain to run it with and no
  reason to produce the same answer.
- **A retry resumes.** `--resume <session>` names a file the agent CLI wrote where it ran.
- **The checkout is carried once**, not once per attempt.

The daemon still clones, holds the credentials, mints the tokens, and parses what the agent says —
see [the execution model](execution.md) for how the pieces divide.

```json
{
  "execution": {
    "backend": "kubernetes",
    "options": {
      "image": "ghcr.io/chrisflav/orchestra-agent:claude-2.1.251@sha256:<digest>",
      "namespace": "orchestra",
      "mcp_host": "orchestra.orchestra.svc.cluster.local",
      "service_account": "orchestra-agent",
      "excludes": [".lake", "node_modules"]
    }
  }
}
```

`<digest>` is a placeholder: take the whole reference from the summary of the workflow run that
published the image (see [the image orchestra publishes](#the-image-orchestra-publishes)).

## what a task looks like

```
  open ─► create pod ─► wait Ready ─► stage the run helper and the checkout in
                                              │
       init.sh / before.sh ── run start ──────┤
       the agent ─────────── run start ──────┤   detached in the pod; followed with
       validation.sh ─────── run start ──────┤   `run attach` (stdout and stderr apart)
       after.sh ──────────── run start ──────┘
                                              │
  close ─► copy back ─► finish command ─► delete the pod
```

Every command a queued task runs in its pod is started through a small `sh` script orchestra
stages into the pod's control directory when the pod comes up (`/orchestra/run-1`), rather than
being the far end of a `kubectl exec`: it runs detached, in a process group of its own, with its
output going to files in the control directory, and the daemon follows those files with a second
`kubectl exec`. A dropped connection is picked up from the byte it stopped at, and — the point of
it — the daemon going away does not end the command. See [restarts](#operating-it).

`orchestra interactive` is the same mechanism with a terminal: `kubectl exec -i -t`, with the
daemon's own streams handed straight through, so the agent's TUI behaves as it does locally. A
queued run deliberately gets no TTY — `kubectl exec` merges stdout and stderr as soon as there is
one, and orchestra reads the two for different things.

An interactive **session** — `orchestra chat`, and the dashboard's chat page — is the third shape:
one `kubectl exec -i` held open for as long as the conversation, with each turn written to the
agent's stdin as a line and its events streaming back. The pod lives as long as the session does,
and closing that stdin is how the conversation ends. A session that goes dormant and is later
woken gets a new pod, so waking one needs `task_volumes` for the same reason a continuation does:
the session's volume — tree, build and the agent's home — is kept while it is dormant and handed
back to the new pod. Without it the wake is refused rather than starting the conversation over
behind the transcript.

`orchestra interactive` gets a volume too when `task_volumes` is set, and prints the id to pick
it up again with: `orchestra interactive --resume <id>`. The same flag takes a queued task's id, to
continue that task by hand in its own tree, with its build and its conversation.

Cancelling a task ends the agent in the pod, and the pod is deleted when the task closes. With
`task_volumes` the tree stays on the claim for a continuation, as it does after any other ending.

With `task_volumes` each task's checkout is prepared on the daemon's machine in a directory of its
own before it is copied into the pod. That checkout borrows the repository's cache clone's objects
(`git clone --shared`, recorded in `.git/objects/info/alternates`) rather than holding a copy, so a
large repository's pack is on the daemon's disk once however many tasks run (measured on a 512 MiB
pack: 172 KiB per checkout against 512 MiB). The `alternates` entry is the cache's real path,
links resolved, so a data directory reached through a symlink works too.

The copy into the pod carries the borrowed objects along and leaves the `alternates` file out, so
the repository in the pod is complete and borrows nothing. Which store is copied is never read from
the staged tree: the daemon names the one the checkout was made to borrow, and the copy fails if
the checkout's `alternates` names anything else. Every other staged directory — seeds exported from
an earlier pod, memory, plugin directories — is copied without any `alternates` file at any depth,
and none of them is read for one, so a repository an agent left in a seed cannot point the daemon at
another repository's objects. The exclusion goes by path: any file whose path ends in
`objects/info/alternates` is left out, so a file of that name committed in a repository's work
tree, at any depth, does not reach the pod either.

This is safe because no agent runs on the daemon's machine with this backend and nothing under
`.git` is copied back out of a pod: the daemon's own git is all that writes the checkout's `.git`,
and git never writes into an object store it borrows from. The cache clone is the exception to
watch: `orchestra interactive` and `orchestra run` on the daemon's machine work in it locally, so
on a host where those are used an agent may have written into the cache that later checkouts
borrow. Check it with `git -C <cache clone> fsck --full`, or remove it to have it cloned again.

The cache clone is not fetched again once it exists. A per-task checkout is brought up to the
upstream's default branch by its own fetch, which stores what is newer than the cache in the
checkout's own objects, so a cache that is months old makes each checkout fetch, and the pod
receive, months of history again. Not fetching keeps the cache's objects still: a fetch can
repack or prune the store while checkouts borrow from it. To refresh it, remove the cache clone
while no task is being prepared on that repository; the next task clones it again.

## what you need

**On the daemon:** `kubectl`, configured for the cluster and namespace. The backend checks at the
start of every task that it is there and that it may create pods, and fails the task with one line
if not, rather than dispatching into a cluster that will refuse it. The daemon image
(`docker/Dockerfile`) carries one at `/usr/local/bin/kubectl`; what it needs from you is the
credential, as a kubeconfig named by `KUBECONFIG`.

**In the image:** the agent CLI (`claude`, `vibe`, `pi` or `agy`), `sh`, `bash` (the
repository's scripts are run with it, and the agent's MCP relay needs version 4.3 or later with `/dev/tcp`, which
every distribution builds in), `tar`, `nc`, `git`, and `setsid`, `mkfifo`, `tail`, `head` and `wc` for the run
helper (coreutils, util-linux and busybox all have them; without `setsid` a cancellation reaches the
command but not its children). That is the fixed part — the same
list the daemon's own machine needs, minus `landrun`. What each repository needs on top of it is
the subject of the next section.

The agent image orchestra publishes (`orchestra-agent`) also carries `kubectl`, which is not on that list because nothing the
backend does needs one *in the pod* — the daemon drives the pod with its own. It is there for the
other thing a cluster makes possible: an agent that deploys what it just built onto the cluster it
is running in. It grants nothing by itself. A pod's authority is whatever RBAC is bound to the
ServiceAccount `service_account` names, and a namespace's `default` account can do nothing at all,
so an operator who wants this binds a Role for it — in a namespace of its own rather than the
runners', whose Role above is deliberately confined to pods.

This list is what the image orchestra publishes already satisfies, and that image is the default —
so read the two requirements below as what a *replacement* has to meet, not as work you have to do
before the first task runs.

**And a `USER` that is not root.** This is not a preference. Claude Code refuses
`--dangerously-skip-permissions` under uid 0 — "cannot be used with root/sudo privileges for
security reasons" — and that flag is how orchestra runs it, so an image that leaves the default
root user fails every task at the first launch, before the agent has done anything:

```dockerfile
RUN useradd --create-home agent
USER agent
```

The agent's container has a restrictive `securityContext`: `allowPrivilegeEscalation: false`, every
capability dropped, and the `RuntimeDefault` seccomp profile unless you configure another (see
[a seccomp profile that allows user namespaces](#a-seccomp-profile-that-allows-user-namespaces)).
So `sudo` and other setuid programs do nothing in the pod, and an image whose tasks need them has to install what they need at build time.
It names no uid, deliberately: `runAsUser` in the manifest would be orchestra overriding a decision
the image already makes, and getting it wrong means a uid with no passwd entry, which several
toolchains will not start under. So the image's own `USER` is the only thing that decides, and it is
the image's job to set it. The pod mounts no service account token unless
`execution.options.service_account` names one.

Nothing has to be granted for that to work. Every directory orchestra mounts — the checkout's
parent, `$HOME`, the control directory — is an `emptyDir`, which the kubelet creates
world-writable, so an unprivileged user can write all three without a `fsGroup`. The checkout
itself and, on a task volume, `$HOME` are directories that user creates, so they are its own. A
task volume's root is whatever its storage class makes it, so one root init container
(`open-workspace`) runs `chmod 1777` on it first; that is the only thing orchestra runs as root,
and it names no uid. `$HOME` is empty at the start and the CLI creates its own state directory in it.

The daemon does not have to run as that user, or as anyone in particular. Everything it does to
the pod is a `kubectl exec`, which lands as the image's user whoever the daemon is.

### a seccomp profile that allows user namespaces

The runtime's default seccomp profile (`RuntimeDefault`, which on containerd and k3s is Docker's
default profile) refuses `clone`, `clone3` and `unshare` with `CLONE_NEWUSER` to a process without
`CAP_SYS_ADMIN` — and the agent's container has no capabilities. So a tool that sandboxes itself in
an unprivileged user namespace fails in a task pod; a non-setuid `bwrap` says
`No permissions to create new namespace`. diff-reviewer's `try-suggestion` and `fetch-build` are
two such tools.

`execution.options.seccomp_profile` picks the profile instead:

| value | what the pod gets |
| --- | --- |
| `RuntimeDefault` *(default)* | the runtime's default profile, as before |
| `Localhost:<path>` | the profile file at `<path>` under the kubelet's seccomp root (`/var/lib/kubelet/seccomp`); relative, no `..` |
| `Unconfined` | no seccomp filtering at all — for finding out whether seccomp is the problem, not for running |

`allowPrivilegeEscalation: false` and the dropped capabilities stay whatever the profile is.

It can be narrowed to the images or repositories that need it, under `seccomp_profiles`. An image
key is a reference with a tag or digest, matched exactly, or a prefix ending in `/` matching every
image under it (the longest one wins); a repository key is `owner/name`, matched without regard to
case. A repository's entry beats an image's, and either beats `seccomp_profile`.

An image entry applies only to an image *this configuration* chose for the task: a pin under
`images` (absolute or not) or the default `image`. A task that runs in an image it asked for
itself — a task's `execution_image`, or a repository's `.orchestra/config.json` — gets no image
entry, even when the image matches one; it gets its repository's entry or `seccomp_profile`. So
only this configuration decides which tasks run under which profile, and nothing a repository or
a task writes can move a task to another one. To give a loosened profile to a task image, key it
by the repository (or pin the repository to that image) instead.

```json
"execution": {
  "backend": "kubernetes",
  "options": {
    "mcp_host": "orchestra.orchestra.svc.cluster.local",
    "seccomp_profiles": {
      "images": { "ghcr.io/chrisflav/diff-reviewer/": "Localhost:orchestra/user-namespaces.json" },
      "repositories": { "acme/sandboxed-builds": "Localhost:orchestra/user-namespaces.json" }
    },
    "images": { "acme/reviews": "ghcr.io/chrisflav/diff-reviewer/agent:1.4" }
  }
}
```

Here `acme/reviews` is pinned to the reviewer's image, so its tasks get the image's entry;
`acme/sandboxed-builds` gets the profile whatever image it runs in.

A value that is none of the three, a `Localhost` path that is absolute or climbs out with `..`, an
image key with neither a tag or digest nor a trailing `/` (it would match no image), or a
repository key that is not `owner/name` stops the daemon at start-up with the reason, rather than
failing every pod the API server is asked for, or silently applying to nothing.

**The profile this repository ships**, `docker/seccomp/user-namespaces.json`, is the default
profile resolved for a container with no capabilities on amd64 and arm64, plus exactly what a
non-setuid `bwrap` needs:

- `clone` and `unshare` when the flags include `CLONE_NEWUSER`. The default already allows `clone`
  without namespace flags; without `CAP_SYS_ADMIN` the kernel accepts the other namespace flags
  only together with a new user namespace, so these rules open nothing else.
- `mount`, `umount2`, `pivot_root` and `mount_setattr`, to build the sandbox's root in its new
  mount namespace. The kernel allows them only with `CAP_SYS_ADMIN` over that mount namespace,
  which a capability-less container has only inside a user namespace it made itself.
  `mount_setattr` is what a `bwrap` built with `-Dassume_kernel` 5.12 or later makes bind mounts
  read-only with; one built without that option falls back to `mount` when it is missing.
- `sethostname` and `setdomainname`, for `bwrap --hostname`. Same reasoning: the kernel allows them
  only with `CAP_SYS_ADMIN` over the UTS namespace, which the task has only in one it made inside
  its own user namespace.
- `clone3` stays `ENOSYS`, as in the default: its flags are behind a pointer the filter cannot
  read, and glibc and musl fall back to `clone`, whose flags it can.
- `setns` is not added. `bwrap` uses it only for `--userns`, `--userns2` and `--pidns`, which pass
  in a namespace made elsewhere.

What it does widen is the kernel surface a task can reach — user namespaces are where many
container escapes have started — so give it to the images that need it rather than to everything.
The file is generated from Docker's template (`moby/profiles`, `seccomp/default.json`, vendored
as `docker/seccomp/moby-default.json` at commit `9ee3204f0d0c` of 2026-11-10) by
`docker/seccomp/generate.py`, and the test suite checks the committed file is exactly what the
script makes of it. The script's docstring says how to move to a newer upstream, and why the
template cannot be installed as it is: its
`includes` and `excludes` are resolved by Docker and containerd for their built-in profile, but a
`Localhost` file is handed to the runtime as written, where those keys mean nothing and every
capability-gated rule would apply.

**Installing it on a k3s node.** The kubelet reads `Localhost` profiles from
`/var/lib/kubelet/seccomp` on the node the pod lands on (k3s uses the same path), so copy it to
every node a task can be scheduled on:

```sh
sudo install -D -m 0644 docker/seccomp/user-namespaces.json \
  /var/lib/kubelet/seccomp/orchestra/user-namespaces.json
```

and refer to it as `Localhost:orchestra/user-namespaces.json`. No restart is needed; the file is
read when a container starts. A pod whose profile is missing on its node fails to start
(`CreateContainerError`, `cannot load seccomp profile`), which the startup timeout reports. If
nodes are selected by `node_selector`, the file only has to be on those. Unprivileged user
namespaces also have to be allowed by the node's kernel (`sysctl kernel.unprivileged_userns_clone`
on Debian kernels, `user.max_user_namespaces` above 0, and on Ubuntu 24.04
`kernel.apparmor_restrict_unprivileged_userns=0` or an AppArmor profile for `bwrap`).

To check it from inside a pod: `bwrap --unshare-all --ro-bind / / true` exits 0.

### the image orchestra publishes

You do not have to build one, or name one. CI builds `docker/agent.Dockerfile` and publishes it,
and **it is what `image` defaults to** — so `mcp_host` is the only option a working configuration
has to set:

```
ghcr.io/chrisflav/orchestra-agent:latest                               # the default
ghcr.io/chrisflav/orchestra-agent:claude-2.1.251                       # pin the CLI version
ghcr.io/chrisflav/orchestra-agent:claude-2.1.251@sha256:<digest>       # pin the image itself
```

It carries what the list above requires — the Claude CLI, `sh`, `bash`, `tar`, `nc`, `git` — under
a non-root `agent` user whose home is `/home/agent`, the `home_path` default.

**Set `image` to a `claude-<version>` tag once you are past trying it.** The default has to be a
floating tag — a version pinned in orchestra's source would name an image older than the one the
weekly build published, within a week — so `latest` is a moving target and the default is
convenience rather than the recommendation. Pinning is how a run stays reproducible, and it is a
decision about your deployment rather than one orchestra can make for you.

**And pin it by digest, not by the tag alone.** A tag is a name the registry lets anyone with push
access move: a rebuild for the same CLI version publishes a new image under the same
`claude-<version>`, and a pod started afterwards gets that one. A digest names exactly one image
and cannot be moved. Write `image` as `<name>:<tag>@sha256:<digest>` — the registry pulls by the
digest and ignores the tag, which stays only for whoever reads the configuration. The workflow
that publishes the image prints the reference in that form in its run summary (**Agent image**,
under **Published**); copy it from there rather than reading the digest off the registry, and
change it deliberately when you mean to take a new build. The same goes for every image in
`images` and `allowed_task_images` that your deployment controls the choice of.

**It also carries the package managers, but none of the toolchains** — `npm`, `elan` and `uv`, with
no Node packages, no Lean and no Python installed. That is where the size is: a Lean toolchain is a
few gigabytes and a CPython a few hundred megabytes, each wanted by one repository, while the
managers are tens of megabytes and every repository that needs a toolchain needs one of them first.
So a repository's `init.sh` can say `elan default stable`, `uv sync` or `npm ci` and have it work,
without this image guessing which of those it would be.

Where what they install *goes* is the other half of that. `$HOME` is an `emptyDir` mounted over
whatever the image put at that path, so a toolchain baked in here would be masked and one installed
at runtime is gone with the pod — except on a task volume, where `$HOME` belongs to the task
chain and lasts as long as it does. The managers therefore live in `/usr/local` (never masked) and
put their content under `$HOME`: `~/.elan`, `~/.cache`, `~/.local`. A toolchain installed by one
task is not shared with the next chain, by design — one agent's home is not another's — so a
repository that needs a large toolchain on every task names an image with it, or, for Lean, uses
the shared read-only cache below.

**What it does not carry** is anything a repository needs that a package manager cannot fetch — no
JDK, no browser, no system libraries beyond the base. A repository that needs those names its own
image, or has one pinned for it; see
[what is installed, when repositories disagree](#what-is-installed-when-repositories-disagree).
The other three agent CLIs (`vibe`, `pi`, `agy`) are not in it either — a deployment that runs
those builds its own, and `docker/agent.Dockerfile` is a reasonable thing to copy.

To build it yourself — a private registry, a different CLI version, extra tooling:

```sh
docker build -f docker/agent.Dockerfile \
  --build-arg CLAUDE_CODE_VERSION=2.1.251 \
  -t registry.internal/orchestra-agent:2.1.251 .
```

**RBAC** for the daemon's service account, in the namespace the pods run in:

```yaml
apiVersion: rbac.authorization.k8s.io/v1
kind: Role
metadata:
  name: orchestra-runner
  namespace: orchestra
rules:
  - apiGroups: [""]
    resources: ["pods"]
    verbs: ["create", "get", "list", "watch", "delete", "patch"]
  - apiGroups: [""]
    resources: ["pods/exec"]
    verbs: ["create"]
  - apiGroups: [""]
    resources: ["pods/log"]
    verbs: ["get"]
```

`patch` on pods is optional: the start-up sweep uses it only to count, on a leftover pod it could
not reach, how many sweeps have kept it (see [memory](#memory-continuations-and-series)). Without
it the daemon warns at start, and such a pod is kept until it is `leftover_keep_seconds` old
instead.

### where the daemon runs

The cluster does not have to be the machine the daemon is on, and usually is not. Everything
orchestra does to the cluster goes through `kubectl` and therefore through the API server, so
creating the pod, copying the checkout in and out, running each command and reading its output all
work against a cluster anywhere. What decides the topology is the *other* direction: the pod has to
reach the daemon's MCP server, or the agent has no tools.

**The daemon in the cluster** is the arrangement with nothing to configure. Pods reach it at its
Service address on whatever port each task's server happens to take, so `mcp_host` is that Service
and there is nothing else to do.

**The daemon outside the cluster, with a route in** — a workstation on the same network as an
on-prem cluster, a VM peered with a cloud VPC. Set `mcp_host` to an address of that machine the
pods can route to, and set `mcp_ports` to a range that whatever is in between can be told about:

```json
"options": { "mcp_host": "10.0.4.11", "mcp_ports": [31000, 31015] }
```

Without a range the port is ephemeral and different for every task, which no firewall rule, no
port-forward and no tunnel can be written against. A range that cannot be read as one — reversed,
out of range, not a pair of numbers — is refused when the configuration is read rather than
dropped, since dropping it would silently give you the ephemeral port the setting exists to avoid.
One server runs per task, so the range has to be at least as wide as the queue's parallelism;
orchestra takes the first free port in it and fails the task with a clear message when there is
none left.

**The daemon outside, with no route in** — a laptop behind NAT, a managed cluster with no path back
to it. There is nothing to set here: the agent's tools need an inbound connection. The usual
answers are to run the daemon in the cluster, or to give it one — a reverse tunnel or a VPN that
puts the daemon on a routable address, and then the case above.

Two things cost more the further away the cluster is. The checkout is copied in when a task starts
and out when it ends, over the API server, so `excludes` for build output earns its keep on a
distant cluster. And each command is a single long-lived `kubectl exec` connection, which anything
in between may drop if it goes quiet; see the note on long silences below.

**A route from the pods to the daemon's MCP server.** This is the part that is easy to get wrong
and silent when it is: without it the agent starts, finds no tools, and does the task by hand — it
cannot open a pull request or comment. `mcp_host` is where the pod should look. If
the daemon runs in the cluster, that is a Service in front of it:

```yaml
apiVersion: v1
kind: Service
metadata:
  name: orchestra
  namespace: orchestra
spec:
  selector: { app: orchestra }
  clusterIP: None          # headless: the port is per-task, so only the address matters here
  ports: [{ port: 1, name: placeholder }]
```

The port is not fixed and does not need to be: the daemon starts one MCP server per task on an
ephemeral port and tells that task's agent which one. What has to be reachable is the daemon's pod,
on arbitrary high ports, from the agent pods. If the daemon runs outside the cluster, set
`mcp_host` to an address of that machine the cluster can route to.

**Authentication happens on its own.** Because the agent is off this machine, the MCP server binds
`0.0.0.0` rather than loopback, and a one-task token is minted with it. The agent's MCP client
sends the token as its first line; a connection presenting anything else is closed. The token is
written only into the agent's own configuration inside its pod. There is nothing to configure, and
nothing that turns it off.

## what is installed, when repositories disagree

Build and dev dependencies are a property of the repository, and the tools a kind of work needs are
a property of the task, so `image` is a default rather than the answer. Five sources, settled in
this order:

1. **An absolute pin**, an entry of `images` written as `{"image": "…", "absolute": true}`. The
   operator has said this repository runs in this image whatever the task is.
2. **What the task asked for**, its own `execution_image`, if `allowed_task_images` permits it. Set where the task is described: a task
   file, a listener action (which also covers the steps of the workflow it starts, unless a
   step names its own), a workflow step (`execution-image`), an API client's file, and — bounded by
   their policy's `images` — an agent's `queue_task` and an API client's request.
3. **An operator's pin**, `images` in the options, keyed by `owner/name`. Deliberate, and nothing
   inside the repository can talk it out of it.
4. **What the repository asked for**, `execution.image` in its own `.orchestra/config.json`. The
   repository already writes this down for its own CI, and it is the thing that knows whether its
   tests need a JDK, a browser or a database client. Set `allow_repo_image: false` to ignore it.
5. **`image`**, for everything that has not said otherwise.

```json
{
  "execution": {
    "backend": "kubernetes",
    "options": {
      "image": "ghcr.io/chrisflav/orchestra-agent:latest",
      "images": {
        "acme/widgets": "ghcr.io/acme/widgets-ci:latest",
        "acme/mobile":  "ghcr.io/acme/android-ci:latest",
        "acme/secrets": { "image": "ghcr.io/acme/hardened:3", "absolute": true }
      },
      "allowed_task_images": ["ghcr.io/acme/reviewer:1.4", "ghcr.io/acme/tools/"]
    }
  }
}
```

**Why the task's image beats the pin.** A pin and a repository's request are statements about the
repository: what it takes to build and test this code. A task's image is a statement about the
work: a review that drives a review platform's CLI, a release that needs signing tools. That work
needs its tools on every repository it is done on, and fails without them whatever the repository
is — so letting a pin win would mean a pinned repository can never be reviewed by the tool that
reviews everything else, and the operator would have to fold every kind of work into every pinned
image instead. A listener action for such work names its image once, and the pins stay about
building code:

```json
"action": { "mode": "fork", "tools": ["comment"], "read_only": true,
            "execution_image": "ghcr.io/acme/reviewer:1.4",
            "prompt_template": "Review #{{pr_number}}. …" }
```

The image a task's image is built from is the operator's to choose. It usually starts `FROM` the
image orchestra publishes, or from the repository's own CI image when the work also builds the
code, and adds what the work needs; it must still have what [every image
needs](#what-you-need), a non-root `USER` included.

**Who may name one.** Every source of a task image, and who writes it:

| source | written by | bounded by |
| --- | --- | --- |
| task file (`execution_image`) | the operator | — |
| listener action (`execution_image`), also for its workflow's steps that name none | the operator | — |
| workflow step (`execution-image`) | the operator: since workflows are parsed before an event is filled in, no event text can reach this field ([what an event fills in](workflow.md#what-an-event-fills-in)) | — |
| API client file (`execution_image`) | the operator | — |
| an identity's `resident` block (`execution_image`), for the resident's own pod; not inherited by what it queues. Also `resources` and `node_selector` ([several nodes](#several-nodes)) | the operator | — |
| an API client's request (`POST /api/v1/queue`) | the client | its `queue_policy.images` |
| an agent's `queue_task` | the agent | its `spawn_policy.images` |
| inheritance: a task queued by `queue_task`, or by a client, that names none | — | the parent's own image, onto any repository the policy's `repos` reaches |

The last row is the one to read twice. A task's image travels with what it queues, and the
policy's `repos` decides where that can be: a reviewer running in `ghcr.io/acme/reviewer:1.4` whose
`spawn_policy.repos` lists `acme/secrets` can queue a task onto `acme/secrets` that runs in the
reviewer's image, with no `images` listed anywhere. The same holds for an API client whose file
names an `execution_image` and whose `queue_policy.repos` reaches a repository. A request naming
the image it would inherit anyway passes unlisted, for the same reason.

Every task image, from any row, is also held to **`allowed_task_images`**: image references
matched exactly, or prefixes ending in `/`. Empty — the default — permits any, since every row is
either the operator's configuration or bounded by a policy the operator wrote; it is there for an
operator who would rather state the set once than audit every listener and policy that can name one.
An image outside it fails the task with the list in the message, rather than quietly running in
something else.

Neither `allow_repo_image` nor `allowed_image_prefixes` applies to a task's image: they are about
what a *repository* may ask for.

**Making a pin absolute.** Write the pin as `{"image": "…", "absolute": true}`. It is settled
before the task's image, so no task file, listener, workflow, API client, `queue_task` call
or inherited image can move that repository's tasks into another image. The daemon logs it when a
task asked for something else. To bound task images everywhere rather than per repository, set
`allowed_task_images`.

Pins are matched against `owner/name` without regard to case, as GitHub matches them. They are
read strictly: an entry that is neither an image nor `{"image": …, "absolute": …}`, or names no
usable image, stops the daemon from starting, since an `absolute` pin that silently failed to read
would be a guarantee that does not hold. At startup the daemon also warns about any key no
listener, API client or spawn policy names — a misspelt key pins nothing.

**On landrun and local** there is no image to change. A task that names one says so once, in the
daemon's log, and runs as usual on the host — so the tools its image would carry have to be
installed there, or reachable through `additional_sandbox_paths` under landrun. A pod gets none of
those folders, nor the ones granted to a single resident, which is warned of when its pod is opened.

**Continuations keep the image.** `orchestra queue retry` and a restart resume copy it from entry
to entry. The two continuations built from a *task record* — `orchestra resume <series>` and
`orchestra queue add --resume <series>` — take it from the queue
entry that ran the task being continued, since the record itself does not keep one; when no entry
ran it (a task started directly with `orchestra run`), they say so on stderr and carry none.

**Not yet a source:** an interactive session, a resident and `orchestra prepare` take no image of
their own. Nothing about the order above would change for them; it is a matter of where the field
would be read.

Allowing a repository to name its image grants nothing that is not already granted: the agent runs
that repository's code, with this task's credentials in the environment, either way. It is worth
turning off when the images that may run in the namespace are a decision of their own — an
allowlisted registry, a scanned base — rather than a matter of convenience.

### how a reference is written, and where it is pulled from

An image is a plain OCI reference — `ghcr.io/acme/widgets-ci:latest`,
`registry.internal:5000/team/img@sha256:…` — and it goes into the pod's `image` field exactly as
written. Orchestra never contacts a registry: the kubelet on the node resolves the reference and
pulls it, by the same rules as any other pod. A reference with no registry host is Docker Hub, or
whatever the node's container runtime has been configured to mirror it to; one with a host is that
host.

**Credentials** are the cluster's, not orchestra's. `image_pull_secrets` names `Secret`s that must
already exist in the namespace — orchestra never creates or reads them — and the service account
the pods run under (`service_account`) contributes any `imagePullSecrets` attached to it, as does
whatever node-level credential the platform provides (an instance role for ECR, a metadata-server
token for GCR). If a task fails to start with `ImagePullBackOff`, the reason is in the pod's events
and the fix is a registry credential, not an orchestra setting.

**Pull policy** is unset by default, so Kubernetes' own rule applies: `Always` for a `:latest` or
untagged reference, `IfNotPresent` for everything else. That last one is worth knowing about a
floating tag that is *not* `:latest` — a `:main` rebuilt nightly is served from whatever each node
happened to cache, so two tasks can run different code under one name. Set
`image_pull_policy: "Always"` for that, or refer to images by digest.

**A repository's own choice is checked** before it becomes a manifest, since it is the one
reference that did not come from this daemon's configuration: a name with a space or a quote in it
is refused. `allowed_image_prefixes` narrows it further — a namespace that pulls only from a
scanned mirror sets `["ghcr.io/acme/", "registry.internal/"]` and lets repositories pick within it.
Either refusal fails the task with the reason, rather than quietly falling back to the default: a
repository that asked for a JDK image and silently got one without would fail its validation script
for a reason nothing in the log points at.

**What the image does not have, `init.sh` installs.** Every task starts from a new pod, so the hook
runs on every task rather than once per checkout: the marker it writes lives in the checkout, and
the checkout is exactly what gets carried into a pod that has nothing installed. Repository hooks
that install a toolchain or warm a build cache are already idempotent for their own reasons — they
check before they fetch — and that is what is expected of them here.


## sizing one task's pod

`resources` in the options sizes every task's pod the same. A task whose build needs more memory
than that, or that should take less of the cluster, names its own in its task file — a Kubernetes
container `resources` object, passed through verbatim:

```json
{
  "tasks": [
    {
      "upstream": "acme/widgets", "fork": "acme-bot/widgets",
      "prompt": "Build the whole library and fix what breaks.",
      "resources": {
        "requests": { "cpu": "2", "memory": "8Gi" },
        "limits":   { "cpu": "12", "memory": "28Gi" }
      }
    }
  ]
}
```

**A request above the namespace's `ResourceQuota` hard limit never runs.** Orchestra cannot tell
it from a quota that is only full for now, so the entry is put back to `pending` and tried again,
forever. Keep every task's `resources` within the quota.

- **It replaces the configured `resources` whole.** The two are not merged: a task that names only
  `requests` gets no `limits`, even if the options set some. Write the full object the pod should
  have.
- **Only its shape is checked by orchestra.** `orchestra queue add` refuses a `resources` that is
  not an object. Everything inside it — the keys and the quantities — is the cluster's to judge, and
  a malformed quantity fails the task when its pod is created, with the API server's message.
- **The namespace's `ResourceQuota` still applies.** A pod that asks for more than the quota has
  room for right now is refused at creation and waited on like any other ([a full
  quota](#operating-it)): the entry goes back to `pending` and is tried again. One that asks for
  more than the quota allows at all is put back again and again and never runs (above). A quota that
  covers `limits.cpu` or `limits.memory` also refuses a pod with no limits outright, unless a
  `LimitRange` fills them in. A pod the quota admits but no node can hold right now stays
  `Pending` (unschedulable); it is waited on like a full quota and then put back to `pending`
  ([several nodes](#several-nodes)). One no node could ever hold is put back forever, as for the
  quota's hard limit: the scheduler reports it as `Insufficient …` too, which is all the daemon can
  go by.
- **Continuations keep it**, as they keep the image: `orchestra queue retry`, a restart resume, and
  the two continuations built from a task record (`orchestra resume <series>` and `orchestra queue
  add --resume`), which read it from the entry that ran the task.
- **Task files set it, and so does anything that can reach the daemon's control socket.** Listener
  actions, workflow steps, an agent's `queue_task` and API clients cannot, and a task
  queued with `queue_task` does not inherit its parent's. The control socket's `add_task` takes a
  whole queue entry, `resources` included, and is not authenticated yet, so whoever can open the
  socket can size a pod; it becomes operator-only once the socket is authenticated (PR #224).
  Interactive sessions always get the configured `resources`; a resident gets its block's own
  `resources` when it names them ([several nodes](#several-nodes)).
- **On landrun and local** there is nothing to size: the field is ignored, and the daemon's log
  says so once for the task.

The daemon logs the override when it creates the pod, and the dashboard's queue API shows it on the
entry (`resources`).


## several nodes

One daemon can serve a cluster of several nodes: every node that joins the cluster is somewhere a
task's pod may run, and the daemon needs to know nothing about which nodes there are.

**Placement and load are the scheduler's.** Orchestra creates a pod; Kubernetes puts it on a node.
The scheduler places a pod where its *requests* fit, and spreads pods across the nodes that fit
them — not by how busy a node actually is. How many task pods a node takes is therefore its
allocatable resources (its capacity less what its kubelet reserves, `systemReserved` and
`kubeReserved`) divided by what each task pod requests: with a `requests.cpu` of 4 a node with 16
allocatable cpus takes four tasks, and a node that should keep room for its owner reserves that
room in its kubelet configuration. The namespace's `ResourceQuota` caps the total across all nodes;
`queue.parallel` caps what this daemon runs at once. `node_selector` in the options limits every
task to the nodes it matches (`{"orchestra.dev/worker": "true"}`, say, with that label on the nodes
meant for tasks).

**Pinning one task to a node.** Some tasks must run on one particular node: the Claude accounts they
use belong to that node's owner, or their image exists only in that node's containerd (built
there, never pushed). Such a task names its own `node_selector`, which replaces the configured one
whole for its pod — the two are not merged, so a pin can also drop a label the options require:

```json
{
  "tasks": [
    {
      "upstream": "acme/widgets", "fork": "acme-bot/widgets",
      "prompt": "Rebuild the documentation.",
      "node_selector": { "kubernetes.io/hostname": "attic" }
    }
  ]
}
```

or on the command line, for every task of the file: `orchestra queue add --node attic tasks.json`,
which is shorthand for `--node-selector '{"kubernetes.io/hostname": "attic"}'`. The command line's
replaces the task file's; giving both flags is refused. `orchestra queue add --resume` takes them
too, and otherwise keeps the series' own. It replaces only the node: the continuation still runs
on the accounts the series ran on (its `auth_sources`), so moving a series to another node's owner
with `--resume --node` leaves it on the first owner's accounts — the operator's explicit choice,
which the command does not second-guess. A workflow file refuses them: its steps are queued by
the daemon from the workflow, which has nowhere to put a node, and a flag dropped there would leave
a workflow the caller thinks is pinned running anywhere.

- **It must be an object of strings.** `orchestra queue add` refuses anything else; whether the
  labels name a node that exists is the cluster's to know (below).
- **Continuations keep it**, as they keep `resources`: retries, restart resumes, and the three
  continuations built from a task record.
- **Who may set it**: task files, `orchestra queue add`, an identity's `resident` block, and
  anything that can reach the daemon's control socket, in full; an agent's `queue_task` and an API
  client's request only by node name (`node`), and only a node their policy's `nodes` lists
  ([queue-task.md](queue-task.md)), together with the accounts its `auth_sources` lists.
  Listener actions and workflow steps cannot, and a task queued with `queue_task` does not
  inherit its parent's.
- **A resident** may name `node_selector` and `resources` in its block, for its own pod (not what it
  queues): one whose `execution_image` is only on one node, and one that should not take the large
  cpu request a cluster uses to size its nodes for tasks — a resident mostly waits, and its pod
  lives for hours.
- **On landrun and local** there is one node, this machine: the field is ignored, and the daemon's
  log says so once for the task.

**A pinned task waiting for its node goes back to the queue.** The quota can have room while the one
node a task may run on has none. Its pod is then created and stays `Pending`, with the scheduler's
condition `PodScheduled=False`, reason `Unschedulable`. The daemon treats that as it treats a full
quota: it logs `pod … fits on no node it may run on; waiting for one`, waits up to ten minutes (the
same `SessionSpec.roomWaitSeconds`; none at all for a chat), then deletes the pod, lets go of the
workspace claim, and puts the entry back to `pending`, to be claimed again in its turn — or,
when the node was away rather than busy, after a hold ([operating it](#operating-it)).
A cancel or a stop ends the wait. `startup_timeout_seconds` does not run while the pod waits
for room, and starts afresh once it has a node: a pod that waited nine minutes still gets the full
startup timeout to pull its image and start.

Only a node without room, or one away for now, is waited on. The daemon reads the scheduler's message, which counts the
nodes by why each turned the pod down (`0/2 nodes are available: 1 Insufficient cpu, 1 node(s)
didn't match Pod's node affinity/selector.`), and decides:

- **Some node lacks room** (`Insufficient cpu`, `Insufficient memory`, any other `Insufficient …`,
  `Too many pods`): the pod waits, as above. The scheduler weighs a node's room only once the node
  matches the pod's selector and taints, so such a node is one the pod may run on, merely full —
  the example is this case.
- **Some node is away for now**: cordoned (`node(s) were unschedulable`), or tainted
  `node.kubernetes.io/unreachable` or `node.kubernetes.io/not-ready` because its kubelet stopped
  reporting — a node that is rebooting, or whose agent is restarting. The node exists and matches;
  it is just away, and the pod waits for it as for room. (The scheduler checks these before the
  selector, so an away node may also be one the pod could never use; the wait is then wasted, and
  once the node is back the message says `didn't match` and the task fails as below.) A node that
  was deleted from the cluster is not counted at all, so a pin to it fails.
- **Every node fails to match** the pod's node selector or affinity, or has a `volume node affinity
  conflict` (a continuation pinned away from the node its workspace volume lives on): nothing
  finishing will change that, so the task fails at once with the scheduler's message — a misspelt
  hostname, a node that left the cluster, a pin that contradicts the volume. Before, such an entry
  went back to `pending` for ever.
- **Anything else** — another taint (the operator's statement about who may run there), a claim
  not yet bound, a message the daemon cannot read: it may pass and may not, so the pod gets
  `startup_timeout_seconds` to be placed and start, and the task fails at its end, as a pod that
  cannot pull its image does.

Each change of reason restarts the clock it starts, so a pod whose reasons alternate — full, then a
claim being bound, then full again — would never reach either timeout. A start therefore ends after
the room wait plus twice `startup_timeout_seconds` from the pod's creation in any case (half an hour
with the defaults): put back to `pending` if it is waiting for room at that moment, failed
otherwise.

The daemon logs a task's own selector when it creates the pod, and the dashboard's queue API shows
it on the entry (`nodeSelector`).


## per-task volumes

`task_volumes` gives each task chain a `PersistentVolumeClaim` of its own, holding the checkout and
the agent's `$HOME`, and keeps it after the pod is gone:

```json
"task_volumes": {
  "size": "20Gi",
  "storage_class": "local-path",
  "retention_days": 14,
  "seed_paths": [".lake/build"]
}
```

- **A task that starts fresh** gets a new claim. The daemon makes a checkout for that task alone
  (a `git clone --local --no-hardlinks` from its cache clone, on the up-to-date default branch), copies it onto
  the claim, and removes it again when the task ends. No clone slot is ever prepared.
- **A task that continues another one** — `continues_from`, a series, a retry of either — is handed
  the claim its predecessor used, untouched, in a new pod: the tree with the edits and the branch,
  the build, and the agent's home with its conversation. However many unrelated tasks ran in
  between. The claim is mounted at `mount_path` (`/task` by default); the checkout is `/task/work`
  and `$HOME` is `/task/home`, whatever the checkout is called on the daemon, because the agent
  CLIs key a saved conversation by its working directory. Both are directories the agent's own
  user creates, not mount points: the kubelet makes every mount point root's, and git refuses a
  work tree whose top-level directory another user owns. (Without task volumes the same holds:
  the checkout's `emptyDir` is mounted on the directory above it.)
- **Two tasks never share a claim.** One that continues a task whose claim another task's pod
  holds right now is refused rather than mounted beside it, and `$HOME` is per chain, not per
  daemon: no agent sees another's credentials, history or scratch files.
- **A continuation with no claim to be handed** — its predecessor ran before `task_volumes` was set,
  or its claim went unused for `retention_days` and was deleted — fails at the start and says so.
- **A claim holds a chain, not a task.** It carries the tree as the *last* task on it left it, so
  continuing an earlier task in the chain (or retrying a continuation) resumes that task's
  conversation in the later tree. And while a continuation's predecessor is still running the
  queue holds it back, since its workspace is in use.
- **The repository's hooks are the default branch's**, copied by the daemon when the task starts
  and carried into the pod read-only, as the task's configuration is: a branch that adds or removes
  `.orchestra/validation.sh` takes effect for continuations once it is merged.
- **`seed_paths`** are what a fresh task starts from instead of nothing: when a task ends, those
  paths are copied back to the daemon (`<work>/<owner>/<name>-seed`), and the next fresh claim on
  the repository is filled with them. Build output is the point — a fresh task on a large Lean
  project replays the last build rather than starting from scratch. For Lean, Lake's own artifact
  cache does this better (see [Lake's artifact cache](#lakes-artifact-cache)).
- **`finish_command`** runs in the pod, in the checkout, when a task ends — after the memory
  directories and seeds are copied back, and only while the pod is running — e.g. `lake-cache-put`
  to share the build. It reaches the pod's `sh -c` exactly as written. Its output's last lines go
  to the daemon's log; it never fails the task, and it is stopped after an hour, or sooner when
  less than that is left of the pod's `deadline_seconds` (counted from when the daemon created the
  pod, less two minutes; with under three minutes left it is skipped).

The queue knows about it too. With slots holding no trees, a continuation neither waits for its
predecessor's slot nor prefers it; `parallel_per_repo` is only a count. `orchestra prepare` has
nothing to warm.

Interactive sessions use the same claims: a chat session's claim is keyed by the session and kept
while it is dormant, and `orchestra interactive` gets one too, resumable with
`orchestra interactive --resume <id>` — which also takes a queued task's id.

The daemon's ServiceAccount needs `get`, `list`, `create`, `patch` and `delete` on
`persistentvolumeclaims` in the namespace, on top of what pods need. The claims are
`ReadWriteOnce`; on a cluster of several nodes a continuation's pod is scheduled where its volume
is, which a `WaitForFirstConsumer` class such as k3s's `local-path` does by itself.

## a shared Lean cache

A Mathlib project is the extreme case of the above: each fresh pod downloads and unpacks about
7.5 GB before it can build anything, and with a dozen pods on a node the page cache holds a dozen
copies of the same oleans. A task volume does not help — it is one chain's, and Mathlib is the same
for all of them — and a writable volume shared by every task would let one task change what another
builds against.

The agent image carries both halves of a read-only alternative:

- **`lean-cache-warm`** fills a directory with, per Mathlib revision, the toolchain, Mathlib and the
  packages Mathlib's own manifest pins — built, with the cache archives beside them. It needs only
  Mathlib's public repository, never the repositories the agents work on. Run it on a schedule as
  the cache's only writer; it also warms any revision a pod has asked for, and prunes old ones.
- **`lake`, `lean` and the other elan proxies** are a shim (`docker/lean-cache-shim.sh`). When a
  cache is mounted at `/lean-cache`, each invocation first symlinks into the project whatever the
  cache holds at *exactly* the revision `lake-manifest.json` pins, and points Mathlib's
  `cache get` at the cached archives. Anything not in the cache is left to Lake as usual, and an
  uncached Mathlib revision is written to `/lean-cache-requests` for the warmer to pick up.

Nothing in the repository changes: its `lake exe cache get` becomes a no-op, its `lake build`
replays Mathlib from the shared tree, and only its own modules and its non-Mathlib dependencies are
built in the pod. Measured on a 24-thread node: `cache get` about 10 s instead of a 7.5 GB download, a
pod's `.lake` 35 MB instead of 7.5 GB, and one copy of Mathlib in memory for every pod.

The mounts, with the cache as a read-only claim so that a namespace enforcing the `baseline` Pod
Security Standard (which refuses `hostPath`) can still use it:

```json
"volumes": [
  {"name": "lean-cache", "persistentVolumeClaim": {"claimName": "lean-cache", "readOnly": true}},
  {"name": "lean-cache-requests", "persistentVolumeClaim": {"claimName": "lean-cache-requests"}}
],
"volume_mounts": [
  {"name": "lean-cache", "mountPath": "/lean-cache", "readOnly": true},
  {"name": "lean-cache-requests", "mountPath": "/lean-cache-requests"}
],
"excludes": [".lake/packages"]
```

`excludes` keeps the daemon's own `.lake/packages` out of the pod, so the shim finds nothing there
and links; the project's `.lake/build` still travels, so incremental builds stay incremental. The
cache has to be world-readable, which the warmer ensures. `LEAN_CACHE_DISABLE=1` turns the shim
into plain elan.

Two things bypass it. `lake update` drops every cache link before it runs, since it rewrites
packages in place, so whatever it fetches is the pod's own from then on. And an `elan-init`
self-install puts its own proxies in `~/.elan/bin`, which is first on `PATH`; a repository that
wants the cache should use the image's elan rather than installing another.

## Lake's artifact cache

The Lean cache above shares *dependencies*. The project's own build is shared by Lake's artifact
cache (Lake 5.0, Lean 4.33 on): every module's outputs are stored by a hash of its inputs, so any
checkout — a fresh task, another branch, the other node — reuses every module whose inputs match
one built before, and rebuilds the rest. Two layers:

- **a directory per node**, shared and writable by the pods and the warmer (claim `lake-cache`,
  mounted at `/lake-cache`, `LAKE_CACHE_DIR`). Writable because it has to be: Lake caches a
  package's outputs on first use by writing a `.hash` beside each of them, which fails for a
  dependency linked read-only from the Lean cache. So the warmer copies each Mathlib revision's
  outputs, and those of exactly the packages its manifest pins, into this directory first
  ("seeding", recorded in `.seeded/<rev>@<toolchain>`), and `lean-cache-shim` turns the cache on
  only where every package linked from the Lean cache is one a seed covered — or where nothing is
  linked read-only at all. Everywhere else it sets `LAKE_ARTIFACT_CACHE=false`, overriding one
  inherited from `lake env`.
- **an S3 bucket shared by every node**, configured in Lake's system configuration (a ConfigMap
  at `/etc/lake/config.toml`, `LAKE_CONFIG`; reads unsigned, uploads signed with the key at
  `/etc/lake-key/LAKE_CACHE_KEY`). Lake files a mappings document per git revision. Before a
  checkout's first build at a HEAD the shim runs `lake cache get --mappings-only` for its
  repository (the upstream if there is one); outputs then come down as the build needs them.
  Two writers: `lake-cache-put` as a task's `finish_command`, under the task's HEAD, and the
  warmer, which builds each new upstream master (`LAKE_CACHE_MASTER_REPOS`) — the revision every
  fresh task starts from.

The pods' side, besides the image:

```json
"volumes": [
  { "name": "lake-cache", "persistentVolumeClaim": { "claimName": "lake-cache" } },
  { "name": "lake-config", "configMap": { "name": "lake-config" } },
  { "name": "lake-key", "secret": { "secretName": "lake-cache-key" } }
],
"volume_mounts": [
  { "name": "lake-cache", "mountPath": "/lake-cache" },
  { "name": "lake-config", "mountPath": "/etc/lake", "readOnly": true },
  { "name": "lake-key", "mountPath": "/etc/lake-key", "readOnly": true }
],
"task_volumes": { "finish_command": "lake-cache-put", "seed_paths": [] }
```

How the warmer keeps the node's directory safe for the pods (details in
`docker/lean-cache-warm.sh`):

- **Seeding never writes into a file of the Lean cache.** It runs `lake build --no-build` — it can
  cache outputs that are up to date, never rebuild one — in a scratch copy of the cached trees made
  of hard links, in which every file Lake writes in place (`.hash`, `.trace`) is a copy of its own.
  Only metadata changes: caching an output makes it read-only (`r--r--r--`), and the copy shares
  its inode with the cached file.
- **Pruning never takes what a seed covers.** Files in `/lake-cache` unread for
  `LAKE_NODE_CACHE_DAYS` (14) days are deleted, but before that, on every run, every file a held
  revision's seed covers has its access time set to now; a seed some of whose files went missing
  anyway loses its marker and is redone, and if the refresh fails every marker goes before
  anything is pruned. Setting access times needs the warmer to own the files, which Lake makes
  read-only: **the warmer and the pods must run as the same user** (the image's, uid 1001). The
  warmer also writes with `umask 002`.
- **What Lake writes in place is checked.** Lake itself writes into `/lake-cache` without
  renaming (an artifact copied across volumes, a mapping, a revision's downloaded mappings, which
  it never downloads again). Every run, the warmer checks what was written since its last pass —
  at most `LAKE_NODE_CACHE_VERIFY_MAX` (50000) files, oldest first, none younger than ten minutes:
  each artifact against its name with Lake's own hash (`docker/lake-verify.lean`, run with the
  cached toolchains' Lean), each mapping as JSON. What fails is deleted, and a seed that loses a
  file is redone. If more than a tenth of a pass's artifacts fail, it deletes none.
- **Downloads are atomic.** Lake downloads an artifact with `curl -o` straight to its final name;
  the image's `curl` is a wrapper (`docker/lake-curl.sh`) that, for a download into the shared
  directory, writes to a temporary name and renames it once complete — for single downloads and
  for Lake's parallel `--config` ones alike — so no pod sees a partial file. It also points the
  static curl at Debian's CA bundle.

**Master builds** (`LAKE_CACHE_MASTER_REPOS="owner/name owner/name@branch ..."`, with `LAKE_CONFIG` and
the key): the warmer fetches each repository's default branch -- or, for `owner/name@branch`, that
branch, which is the one to name when the agents work from a branch other than the default (no `/`
in its name) -- and, when it moved, builds it with `-o` and
uploads it under that commit. A build that fails still uploads what it built; its commit is retried no
sooner than six hours later. Only once the Mathlib revision it pins is seeded on the node —
before, the build would be all of Mathlib from source; the revision is requested meanwhile. The
checkouts live in the Lean cache (`/lean-cache/master/<owner>/<name>[@<branch>]`), which only the warmer can
write: the build runs code from the repository (its lakefile) with the deploy keys, the upload key
and write access to the Lean cache, so no pod may edit it. Pods can read it, private sources
included — as they can read any output in `/lake-cache`. A private repository is cloned over SSH
with a read-only deploy key at `/etc/lake-deploy/<owner>_<name>` (a Secret), and only GitHub's
host keys as pinned in the image (`/etc/ssh/github_known_hosts`) are accepted. Each build may take
`LAKE_CACHE_MASTER_TIMEOUT` (3600) seconds.

**`lake-cache-put`** uploads only what a task adds: nothing for a HEAD already on upstream's
default branch or on a branch the warmer builds (`owner/name@branch` lines in `/etc/lake/warmed-branches`,
a key of Lake's ConfigMap kept in step with `LAKE_CACHE_MASTER_REPOS`, or `$LAKE_CACHE_WARMED`) (`lake cache put` replaces a revision's mappings, and `lake cache get` stops at the
first revision that has any — a task's few modules must not replace the warmer's full list), and
nothing from a checkout with uncommitted changes to tracked Lean sources or Lake configuration
(untracked files do not count). What is already filed under the same commit — an earlier task
that ended there — is fetched first and merged in, rather than replaced. It
names the modules `+Module` (a bare name is resolved as a package or library first), finds their
sources under any `srcDir`, and says so when the artifact cache is off in the checkout.

Lake's hashes are not cryptographic and a mapping is taken on trust, so everything that can
write — every agent — is trusted with every later build that reads it. CI that builds from scratch
is the check. Three requirements of the S3 server: it must accept unsigned reads, answer `404` (not
`403`) for a missing object — Lake's search back through a HEAD's ancestors, and `lake-cache-put`,
take a 404 as "nothing filed here" and anything else as an error — and the image's curl must send
`x-amz-content-sha256` (8.x does; the image ships one).

With kleis or another proxy in `HTTPS_PROXY`/`HTTP_PROXY`, the bucket's host may have to be in
`NO_PROXY`/`no_proxy`: Lake's uploads and downloads are plain `curl`, which honours both.

## memory, continuations and series

**Memory directories travel with the task.** Orchestra's memory system is a directory on the
daemon's disk — one global, one per upstream repository — that the agent is told about and writes
files into. Each is copied into the pod when the task starts, mounted at the same absolute path,
and merged back when it ends. Merged, not swapped: several tasks hold a copy at once, and the
repository-per-file convention the agent is instructed to follow (one new file per memory, never
appending to another run's) is what makes those merges disjoint.

Two differences from a daemon that runs its agents locally, both consequences of the copy:

- a memory written by a task while another is already running is **not** visible to that other
  task; it sees the snapshot taken when it started, and picks the new file up on its next task;
- a file the agent *deletes* comes back, since a merge never deletes. Correcting a memory by adding
  a file that supersedes it — which is what the agent is told to do — works; deleting one does not.

**A merge never makes the daemon's copy older.** It deletes nothing, and it replaces a file only
with a copy from the pod that is newer by modification time, compared to the nanosecond (the times
travel into the pod and back with the files, in POSIX-format archives, which keep sub-second
times). So a pod whose memory directory is empty, or was copied in days ago, brings back what its
agent wrote and nothing else: a file written on the daemon's side since — by another task, or by
an earlier sync of the same resident — is kept. Two copies of one file changed on both sides are
settled by the later time; the convention of one new file per memory is what keeps that from
happening. Clocks are trusted to agree to within the time between two writes of one file.

The finer rules:

- **Equal times, different contents: the pod's copy wins.** The host's copy is what the pod
  started from, so the agent wrote last. Equal times and equal contents change nothing.
- **A directory on one side and a file (or symlink) of the same name on the other: the daemon's
  stays,** whichever is newer, and a warning is logged. Replacing a directory would delete what is
  under it, and replacing a file with a directory would delete the file.
- **A copy cut off half way leaves every file whole.** The pod's tree is unpacked beside the
  daemon's memory directory and checked (no symlink may lead out of it), and each file that wins
  is then renamed into place. A daemon killed during a merge leaves each file as it was or as the
  pod had it, never truncated. The merge holds a `flock` on the directory, so two tasks closing at
  once take turns. What a merge cut off this way leaves beside or inside the directory (the pod's
  unpacked tree `<dir>.orchestra-incoming-<tag>`, its archive `<dir>.orchestra-<tag>.tar`, a copy
  on its way into place `<file>.orchestra-new-<tag>`, each `<tag>` eight lowercase hex digits) is
  removed when the daemon starts, holding the same lock, and is never carried into a pod or back
  out of one. Only names of exactly these forms are matched, and a directory that is itself a
  memory directory is never removed: a repository's name may contain dots, so an unpacked tree
  beside a repository's memory directory stays (no merge reads it). A checkout's own files of such
  names are copied as any other.
- **A tree with a symlink leading outside it, or nowhere, is refused whole.** Nothing of it is
  merged, and it stays refused at every copy until the link is fixed or removed in the pod. A
  resident's periodic copy logs that once (and once more when it comes back), not at every sync.
  Links on the daemon's side that lead outside the directory are removed before and after the
  merge.
- **FIFOs, sockets and devices are not memory,** and do not come back, also when they are inside
  a directory the daemon does not have yet.

**When memory comes back.** At the end of a task, and for an interactive session or a resident when
its pod is closed. A resident's pod can live for days, so its memory also comes back at each warm
sleep and each cycle, every `residents.memory_sync_interval` (`"15m"`) while it is awake, and for
every live session as soon as the daemon is asked to stop, alongside the drain (each copy bounded
by `residents.memory_sync_timeout`, `"2m"`, which bounds the timer's, sleep's and cycle's copies
too). A timer copy that fails is tried again after a minute, then two, four, up to ten minutes,
never later than the interval, rather than at every pass of the reaper. A daemon killed
anyway leaves its pods to the next one, whose start-up sweep brings each pod's memory back before
deleting it: every pod is annotated with `orchestra.dev/memory`, which names its memory
directories, and the sweep writes only into paths that are this daemon's memory directories. The
sweep copies from all pods at once, within one budget. A pod that is gone or no longer running is
logged as a warning, and the daemon's own copy is kept. A pod the sweep cannot reach — a
connection failure that persists through retries, or a copy that does not finish in time — is not
deleted: it is left for the next start's sweep, and a warning says so. A resident's pod has no
`deadline_seconds`, so this is bounded by count and time instead: each sweep that keeps a pod
counts itself in the pod's `orchestra.dev/kept-by-sweeps` annotation (and the first one notes when
in `orchestra.dev/kept-since`), and once `leftover_keep_sweeps` (`3`) have, and at least
`leftover_keep_seconds` (`21600`, six hours) have passed since the first, the next sweep deletes
it, memory and all, with a warning. Restarts in quick succession therefore do not use the bound up
in minutes. Counting needs `patch` on pods; when the count cannot be read or written, the pod's age
decides instead: it is deleted once it is `leftover_keep_seconds` old. A count that cannot be read
is not written over.

Memories are copied back even when `sync_back` is off. That setting is about the checkout, for the
case where the agent pushes its work and nothing local reads the tree afterwards; it is not a
statement about what the agent learned.

**Continuations and series are the same mechanism.** A series resolves to the latest task in it and
runs the next one with `continues_from` pointing at it, so both need the agent's earlier
conversation — which lives under the agent's `$HOME`, in the pod that ran it. With a scratch home
that pod is gone and the task is refused at the start, naming the setting that keeps it. With
`task_volumes` the home outlives the pod and both work — and so does the tree, which is on the same
claim (see [per-task volumes](#per-task-volumes)). Without it, the daemon hands a continuation its
predecessor's clone slot when that slot still holds its tree, which an unrelated task can have
reset in between.

## what a pod's lifetime covers

**One pod per task, reused for everything in it.** `init.sh`, `before.sh`, the agent, the
validation script, the agent again on a retry, `after.sh` — all of it is a `kubectl exec` into the
same container. Nothing is reused *between* tasks: the pod is created when the task starts and
deleted when it ends, including when it fails or is cancelled.

**The agent's conversation lives as long as its `$HOME`.** A session id is a file the agent CLI
wrote there, and `--resume <id>` is a request to read it back. Within a task that always works: the
retry after a failed validation runs in the same pod as the attempt before it. Across tasks it
depends on `task_volumes`:

| | scratch home (default) | `task_volumes` set |
| --- | --- | --- |
| retry after failed validation | resumes | resumes |
| `continues_from` / a series | **refused** | resumes |
| waking a dormant chat session | **refused** | resumes |
| memory directories | copied back | copied back |
| the tree and its build, for a continuation | the slot's, if not reset | kept on the claim |
| toolchain `init.sh` installed | reinstalled each task | kept within a chain |

A task that continues another one, in an environment that cannot have its conversation, fails at
the start and says which setting keeps it. Running anyway is the worse outcome: a follow-up prompt
— "now also handle the timeout case" — answered by a model that has never seen what came before,
which reads as a plausible pull request and is not one.

**If the pod goes away mid-task** — `deadline_seconds` expiring, an eviction, a node lost — the
`kubectl exec` carrying whatever was running dies with it, and the task fails. The checkout is
*not* brought back, since there is nothing left to copy it from; the daemon says so plainly rather
than reporting a failed transfer, because the difference matters: the work is not there to retry,
only to run again. `deadline_seconds` counts the whole task, hooks and retries included, so a
repository whose build is slow wants it raised rather than discovered.

**If a session id no longer resolves** for any other reason — the agent CLI expired it, a claim was
wiped — the CLI is what says so, on the run it was passed to. Orchestra records that as the task's
failure; it does not silently start a fresh conversation in its place.

## the checkout, and what comes back

The daemon prepares the checkout as it always has — a clone slot per concurrent task — and the
backend copies it into the pod when the session opens. Plugin and memory directories go the same
way, since they too live on the daemon's disk and in no image.

When the task ends:

- the **checkout** is replaced wholesale, so that a file the agent deleted is gone. The new tree is
  assembled beside the old one and swapped in, so a transfer that fails leaves the checkout as it
  was;
- **memory directories** are merged, because other tasks may be writing to them at the same time. A
  file the agent deleted survives, which is the lesser mistake;
- **read-only paths**, such as plugin directories, are not copied back at all.

What comes back is not trusted: everything in the pod is the agent's, `tar` included. The checkout's
own **`.git` never comes back** — a hook, a `core.fsmonitor` or a filter driver planted in the pod's
`.git/config` would otherwise run on this machine the next time the daemon runs `git` in the slot.
The daemon's `.git` is moved across into the new tree instead, so the slot keeps the daemon's
repository and takes the pod's working tree; what the agent committed, it pushed. Every archive
(checkout, memories, seeds) is written to a file, unpacked into a fresh directory with GNU `tar`
(which refuses `..` and absolute members), and refused whole if it leaves a symlink leading outside
itself, or nowhere; a merge into a memory directory first removes any such link already there, so
nothing is written through one.

`excludes` keeps build output off the wire in both directions (`.lake`, `target`, `node_modules`).
It costs a rebuild in the pod and saves copying hundreds of megabytes twice. It does not cost you
the daemon's copy: an excluded path is not transferred, but the checkout is replaced wholesale on
the way back, so what the old tree had is moved across into the new one before the swap. A warmed
`.lake` that `orchestra prepare` built survives every task that excludes it. Patterns are matched
as globs against the checkout root, so they have to be paths or globs — a leading `/` or a `..` is
refused when the configuration is read. `sync_back: false` turns the
return trip off entirely — reasonable when the agent pushes and nothing local reads the result,
since with the hooks and validation now running in the pod, the daemon's copy is mostly there for
the next task and for anyone looking.

## credentials

Nothing sensitive is passed on a command line or written into the pod's spec — the first is visible
in the cluster's audit log and in `/proc` inside the pod, the second to anything that can list
pods. The environment for each command is written to a file inside the pod, over the same channel
the checkout travels on, and sourced there. Values are quoted, so one containing a quote or a
newline cannot end its own assignment.

## operating it

**Orphans.** The pod is deleted when the task ends, including when it fails or is cancelled. A
daemon that dies mid-task — a deploy that outlasts the drain and ends in `SIGKILL`, a crash —
leaves one behind: its PID 1 is a sleep loop, so nothing in it ever ends on its own. The daemon that
starts next removes them — except the pods of tasks a stopping daemon handed over, which it picks
up instead (see restarts, below). At startup — after the queue's own sweeps and before any worker or
interactive session exists — it lists every pod labelled `app.kubernetes.io/managed-by=orchestra`
in the namespace and removes those whose `orchestra.dev/task` label names a task or interactive
session **its own database knows and does not have running**, logging each one
(`[k8s] removing N pod(s) left over from a previous daemon`). Pods of another daemon (another
database), of an `orchestra run` in the foreground (its record is still `running`), and pods without
a task label are left alone; pods from versions that set no instance label are judged the same way
as any other. With `task_volumes` it waits for them to be gone (up to
two minutes), because the continuations it is about to queue need their claims, and a claim whose
holder's pod is still terminating is refused as in use. Interactive sessions' pods go too: their
agents died with the old daemon's streams, the sessions come back dormant, and the next message
starts a new pod on the same claim. Every `kubectl` call this makes carries a 30-second request
timeout, so an API server that does not answer cannot hold up the start.

Pods also carry `orchestra.dev/instance=<instance>` (the `instance` option, `default` unless set).
It is informational — for listing one daemon's pods by hand — and not what the startup cleanup
decides by. **Two daemons must never run against the same database at once** — not two
deployments, and not an old and a new one overlapping during a rollout. The startup sweep marks
every run the database calls `running` as interrupted, so a daemon starting while another is still
working would declare that one's tasks dead, remove their pods and queue resumes of them beside
the agents still running. `orchestra queue start` refuses a second daemon over the same data
directory, but nothing checks a second deployment pointed at the same database. Restart by
stopping the old daemon and only then starting the new one: the production setup — one container
under systemd — does exactly that. A Kubernetes `Deployment` running the daemon needs
`strategy: Recreate`; the default `RollingUpdate` starts the new pod before the old one has
stopped.

`activeDeadlineSeconds` (`deadline_seconds`, four hours by default, counted over the whole task)
remains the backstop when no daemon starts again, and everything this backend creates carries
`app.kubernetes.io/managed-by=orchestra`:

```sh
kubectl -n orchestra get pod -l app.kubernetes.io/managed-by=orchestra,orchestra.dev/instance=default
kubectl -n orchestra delete pod -l orchestra.dev/task=<task id>
```

Pods are also labelled `orchestra.dev/task=<task id>`, so a running task can be found from its id
in the dashboard — and `kubectl exec` into for a look around while it works.

**Restarts: running tasks carry on.** With `task_volumes` set and the `queue` block's
`reattach_after_restart` on (the default; `"queue": { "reattach_after_restart": false }` turns it
off), a daemon restart does not interrupt the tasks that are running: their pods keep
going, and the next daemon carries each one on from exactly where it is — the same agent mid-turn,
the same `validation.sh` mid-build — rather than resuming it in a new pod.

- **A signal hands over instead of draining.** On `SIGTERM`/`SIGINT` (what `docker stop` and a
  systemd restart send) or `orchestra queue shutdown --hand-off`, the daemon stops claiming, as
  before; then, as soon as every task still running is one the next daemon can carry on, it exits —
  without waiting for them and without touching their pods, claims or tokens (`Handing N running
  task(s) over to the next daemon`). From that moment no new task is claimed and the control socket
  is closed; tool calls already running are let finish (up to a minute), and new ones are answered
  with "orchestra is restarting, try again in a minute". A task that cannot be handed over yet —
  one still creating or staging its pod, one being cancelled, one whose pod is being deleted, a
  concert step, any task on a backend whose runs die with the daemon — holds the hand-off until it
  can be or is done, and until then the stop is the drain it always was. A plain `orchestra queue
  shutdown` always drains. A second signal, or `--force`, still cancels everything.
- **Starting picks them up.** Before the startup sweep marks running entries interrupted, the daemon
  looks at each one: its task record still `running`, where it had got to on record (the
  `task_run_state` table: the step, the attempt, the pod and its claim, the namespace, MCP host,
  port range, port and token), the same execution configuration, and the pod `Running` with its
  run helper in it (all pods are asked at once). Each such entry is picked up (`Picking up entry …
  where it was: attempt 2`); it keeps its slot, its claim and its pod, `reclaim` leaves the pod
  alone (its record is still `running`), and its worker re-opens the session on that pod and
  resumes the task loop at the recorded attempt. Every step of the loop has a fixed run id
  (`agent-1`, `validate-1`, `after`), and starting one that exists only attaches to it — so the
  agent that was running is followed again, re-read from its first byte (which rebuilds the session
  id, the result and any usage limit; the part already printed is kept out of the log), and a
  validation that finished while no daemon was there is simply read back. Cancelling, the budget,
  `deadline_seconds`, the finish command and the close all work for it as for any other task. A
  cluster that does not answer at startup is not taken to mean the pod is gone: the entry is picked
  up anyway and its pod looked for again.
- **The agent keeps its tools.** The agent's MCP client is a small `bash` relay that dials the
  daemon again when the connection drops, holding back whatever the agent asks meanwhile; the next
  daemon serves the task on the same port with the same token (its port is set aside at startup, so
  no new task can take it). A request that went out on a connection that then ended without an
  answer is answered by the relay itself with an error ("the connection was interrupted … call the
  tool again") rather than sent twice, and the agent runs with `MCP_TOOL_TIMEOUT` of ten minutes as
  a last resort. This needs `mcp_host` to reach the new daemon the way it reached the old one; a
  daemon whose namespace, `mcp_host` or `mcp_ports` changed across the restart does not pick the
  tasks up.
- **What falls back.** An entry that cannot be picked up — its pod gone, nothing on record (it was
  still being set up, or ran on a version before this), a different execution configuration, a
  concert step, a changed namespace or MCP address — is swept and resumed exactly as described next,
  and what it had on record is forgotten (its kleis token revoked first). So is one that fails
  anywhere before it is running again (its pod or checkout gone, its MCP port taken, a GitHub token
  that cannot be minted after a few tries): its pod is removed, its port and token let go of, and it
  is resumed from its conversation in a new pod. Interactive sessions do not take part: they still
  go dormant across a restart and wake on a new pod.
- **A run that went missing is not a run that finished.** The daemon's connection following a
  run's output reconnects for up to fifteen minutes of an unreachable cluster; if it gives up, or
  the run's processes were killed from outside (the run helper then records exit 255), the daemon
  asks the pod how the run ended, and a run it cannot confirm as over is killed and fails its step —
  it never reads as an agent that finished, with validation started beside it.

The MCP token and, with kleis, the task's kleis token are in `task_run_state` for as long as the task
runs — the agent holds them, so the next daemon has to accept them — and the row is deleted when the
task ends.

**Rolling back** past this version: the older daemon refuses to start on a database that records a
migration it does not know (`0004_task_run_state`). Turn `reattach_after_restart` off and stop the
daemon with a plain `orchestra queue shutdown` (so nothing is handed over), then delete the record of
the migration — the table itself can stay, nothing older reads it:

```sql
DELETE FROM db_migrations WHERE name = '0004_task_run_state';
```

**Restarts: tasks that were interrupted.** A task the restart interrupted — one that could not be
carried on as above, or any task when a daemon was killed rather than stopped — is picked up again by
itself when `task_volumes` is set
and the `queue` block's `resume_after_restart` is on (the default). The task record holds the
agent's session id from the moment the agent announces it, not only from when the task ends, so a
killed run is resumable. The startup sweep records the entries it interrupted (in
`<data>/queue/interrupted`, so a daemon that dies during startup leaves the list to the next one),
and the daemon queues a continuation of each — same repository, model, identity, issue, requested
authentication source and settings, `continues_from` the killed task — whose prompt tells the agent
the daemon restarted mid-task and to check the working tree before carrying on. The interrupted
entry stays `unfinished`, and `orchestra queue retry` offers only the newest link of a chain: an
entry is skipped while a continuation of it is pending, running, done or itself `unfinished`
(only a cancelled or failed one leaves it to be retried). Each skip is logged with its reason, and
an entry whose decision failed with an error is kept for the next start. Not resumed:

- a task whose agent never started a conversation — except that a resume killed before its agent
  started falls back to the conversation it was itself resuming (and to that run's workspace, if
  it never reached its own);
- one something already continues (a series follow-up, a continuation queued by hand) that is
  pending, running or done;
- one that started more than 24 hours ago;
- one whose `config_path` selects a different execution configuration than the daemon's;
- concert steps, whose workflow died with the daemon;
- a chain already resumed three times in a row; a task killed by that many restarts is left
  `unfinished` for someone to look at.

Without `task_volumes` nothing is resumed automatically: the tree the conversation was about is not
guaranteed to be there.

A continuation of a run that is over — its task record no longer `running`, as after the sweep —
takes the workspace as soon as no pod of that run is up. This applies to these resumes and equally
to a series follow-up or hand-queued continuation that was waiting before the restart. A holder
that is still running keeps the few minutes' grace a pod that is still being created gets.

**A full quota.** A pod the namespace's `ResourceQuota` has no room for is not a failed task. The
task logs `namespace … is at its quota; waiting for room` and retries every 15 seconds for up to ten
minutes; if there is still no room, or the task is cancelled, or the daemon is asked to stop, it
gives up and the entry goes back to `pending` (`put back to pending: no room for the task yet` in
the log) to be claimed again in its turn, at once. Interactive sessions do not wait: a full cluster
is reported at once.
Size `queue.parallel` so that the daemon's own tasks fit; what fills a quota beyond that is pods
nobody is running any more — orphans, above — and they are the thing to clear. A pod that could
never fit (its own request above the quota's limit) is put back again and again; the log says so.
A pod the quota admits but no node has room for is waited on and put back the same way; one no
node matches fails ([several nodes](#several-nodes)).

**An entry whose node is away waits its turn.** An entry put back because a node it may run on
is away — unreachable, not ready or cordoned ([several nodes](#several-nodes)) — is not claimed
again at once: it is held for 5 minutes, then 10, 20, 40 and at most 60 on each further such
put-back in a row (`queue_entry.not_before`, `put_backs`; the log says `put back to pending, not
claimed again for 5 min (its node away 1 time(s) in a row)`), and the daemon gives the slots to the
entries behind it meanwhile. Without the hold it would be first in line again the moment a slot
freed, being as old and as urgent as before: while a node is away, every entry pinned to it would
take a slot, mint its credentials, wait out the room wait and come back, over and over, and work
another node could run would wait behind it.

An entry put back because its node is only busy, or the quota full, is not held — also when
another node is away at the same time: a node turned down for room is one the pod may run on, so
castor's work is not held up because lana is away. Those free up as
tasks finish, the room wait was the pause, and the entry takes the next room in its turn, by
priority and age. Such a put-back also clears a hold and the count an earlier away put-back left,
so a node that came back busy does not keep the hour's backoff. The hold is the last attempt's:
`orchestra queue retry` starts a new entry without one, and a daemon stopping mid-wait puts the
entry back as it was. `orchestra queue list` and `orchestra status` show it after a held entry
(`put back; not before …`), and the queue API as `notBefore` and `putBacks`; the entry is
`pending` throughout.

**Long silences.** Some load balancers and API-server configurations drop `kubectl exec` streams
that go idle. For a queued task that costs nothing: the agent and the scripts run detached in the
pod, and what drops is only the daemon's connection following their output, which reconnects and
carries on from the byte it had reached (it gives up only after fifteen minutes of not reaching the
pod at all, or at once if the pod is gone — and then the step fails rather than reading as finished;
see restarts, above). An interactive session's agent is still a plain
`kubectl exec`; if that connection drops, the agent process in the pod outlives it, and the next
launch kills whatever the last one left behind before starting, so two agents never share a
checkout.

**A connection that stalls or drops while a task starts.** Starting a task writes into its pod
through `kubectl exec`: the run helper, each command's environment, kleis's files, the directories,
the checkout and the other staged directories. Each of those goes over the API server's connection
to the node's kubelet, which can drop (`error dialing backend: EOF`, `unable to upgrade
connection`) or stall without failing. These writes, and every other `kubectl` call except the
copies back out of the pod and the connections that follow a running command, are therefore
killed, with the `tar` feeding them, once they have run for `kubectl_timeout_seconds` (60 by
default). A call that waits by design gets that much on top of its own wait (`kubectl wait`, a
delete that waits for the pod). A copy of a directory gets its size on top, at
`copy_bytes_per_second` (256 KiB/s by default) with 1 KiB more for each file, directory and link:
a 300 MiB checkout of 20,000 files may take about 22 minutes before it counts as stalled. A call
that exited successfully as its time ran out counts as a success.

A write that failed for its connection, a stall included, is tried twice more, 2 and 4 seconds
later. Killing the local `kubectl` does not stop what it started in the pod, and a stalled stream
can deliver the rest of its input after the next attempt has finished; a `tar` left to read it
would replace files that attempt wrote with cut-off ones. So each attempt leaves a marker in
`/orchestra`, and before it writes anything it stops every earlier attempt of the same write that
is still running in the pod, or gives up if a later one has started. With that, writing again is
safe: a file is written whole again, an archive is extracted again over what the attempt before
left, and `mkdir -p` of a directory already there does nothing. A write that fails for a reason
of the pod's own (`Permission denied`, a container that is gone) is not tried again. If it still
fails, the task fails with what `kubectl` said (`could not write …`, `could not copy …`, with
`did not finish within …s; killed` for a stall), the pod is deleted and the slot is free for the
next task. A pod or workspace claim whose create stalled is deleted by name, at once and again a
`kubectl_timeout_seconds` later, in case the create was carried out after all.

**Every task failing the same way at the first launch** is almost always the image running as
root — see "what you need". Two symptoms, depending on how far it gets:
`--dangerously-skip-permissions cannot be used with root/sudo privileges` from the agent, or
`tar: .: Cannot change mode` while the checkout is being staged, if something else in the image
has dropped privileges. Both are the image's `USER`, not the cluster.

**`--debug`** prints the pod manifest and the exec command, which is the quickest way to see what
the cluster was actually asked for.

## all options

| key | default | what it does |
| --- | --- | --- |
| `image` | `ghcr.io/chrisflav/orchestra-agent:latest` | image tasks run in, unless something more specific applies |
| `images` | `{}` | image per repository, by `owner/name`: a string beats what the repository asks for, `{"image": …, "absolute": true}` beats the task's own image too |
| `allow_repo_image` | `true` | whether a repository's own `execution.image` is honoured |
| `mcp_host` | *required* | where the pod reaches this daemon's MCP server; a hostname or IP, refused otherwise |
| `namespace` | `default` | namespace the pod is created in |
| `kubectl` | `kubectl` | path to the binary |
| `service_account` | *(namespace default)* | `serviceAccountName` for the pod |
| `image_pull_secrets` | `[]` | `imagePullSecrets` names; the Secrets must already exist in the namespace |
| `image_pull_policy` | *(cluster default)* | `Always`, `IfNotPresent` or `Never` |
| `allowed_image_prefixes` | `[]` | prefixes a repository-declared image must start with; empty allows any |
| `allowed_task_images` | `[]` | images a task's `execution_image` must be (exact, or under a prefix ending in `/`); empty allows any |
| `node_selector` | *(none)* | `nodeSelector`, verbatim; a task file's own `node_selector` (or `orchestra queue add --node`) replaces it for that task ([several nodes](#several-nodes)) |
| `resources` | *(none)* | `resources` for the container, verbatim; a task file's own `resources` replaces it for that task ([sizing one task's pod](#sizing-one-tasks-pod)) |
| `volumes` / `volume_mounts` | `[]` | extra volumes and mounts, verbatim — a build cache, most usefully |
| `home_path` | `/home/agent` | where the agent's `$HOME` is in the pod |
| `task_volumes` | *(none)* | a claim per task chain for the checkout and `$HOME`, kept for continuations; see [per-task volumes](#per-task-volumes). Also `seed_paths` and `finish_command` |
| `mcp_bind` | `0.0.0.0` | address the daemon's MCP server binds |
| `mcp_ports` | *(any free port)* | `[from, to]` the MCP server may listen on, for a daemon something has to route to |
| `deadline_seconds` | `14400` | `activeDeadlineSeconds` on the pod; a resident's pod has none |
| `startup_timeout_seconds` | `600` | how long to wait for the pod to be ready; time spent waiting for a node with room does not count, up to a cap of the room wait plus twice this ([several nodes](#several-nodes)) |
| `kubectl_timeout_seconds` | `60` | how long one `kubectl` call may run before it is killed; a call that waits by design gets its own wait on top ([operating it](#operating-it)) |
| `copy_bytes_per_second` | `262144` | the slowest rate a directory is expected to reach the pod at: a copy gets `kubectl_timeout_seconds` plus its size, with 1 KiB for each entry, at this rate before it counts as stalled |
| `sync_back` | `true` | whether the *checkout* is copied back out; memory directories always are |
| `leftover_keep_sweeps` | `3` | how many start-up sweeps may keep a leftover pod whose memory could not be copied for a connection reason before one deletes it anyway; `0` never keeps one ([memory](#memory-continuations-and-series)) |
| `leftover_keep_seconds` | `21600` | how long, at least, since the first sweep kept it, before such a pod is deleted; when the sweeps cannot be counted (no `patch` on pods), how old the pod must be instead ([memory](#memory-continuations-and-series)) |
| `excludes` | `[]` | `tar --exclude` patterns, applied in both directions; excluded paths stay as they are in the daemon's checkout |
| `seccomp_profile` | `RuntimeDefault` | the agent container's seccomp profile: `RuntimeDefault`, `Unconfined` or `Localhost:<path under /var/lib/kubelet/seccomp>` ([user namespaces](#a-seccomp-profile-that-allows-user-namespaces)) |
| `seccomp_profiles` | `{}` | per-image (`images`, exact with a tag or digest, or a prefix ending in `/`; only for an image this configuration chose) and per-repository (`repositories`, `owner/name`) overrides of `seccomp_profile`; a repository's beats an image's |
| `instance` | `default` | value of the `orchestra.dev/instance` label on every pod, for selecting one daemon's pods by hand; informational — the startup cleanup decides by the daemon's own database, not by this. 1–63 of letters, digits, `.`, `_`, `-` |

## keeping the MCP server to one namespace

`mcp_bind` and the firewall decide which *machines* can reach the daemon's MCP server. They cannot
decide which *namespace* can: every pod's traffic leaves the cluster behind the node's address, so
a rule written on the daemon's host sees one source for the whole cluster.

That matters because the server is not a small thing to expose. It hands out the authority of the
PAT the daemon holds — opening pull requests, commenting — and the per-task token
is the only thing in front of it. A pod in some unrelated namespace should not be able to try.

Inside the cluster it is a `NetworkPolicy`, and the useful shape is the inverse of the obvious one:
egress is default-allow, so the restriction is written in the namespaces that should *not* reach
the daemon, as "everywhere except the networks the cluster sits on".

```yaml
apiVersion: networking.k8s.io/v1
kind: NetworkPolicy
metadata:
  name: default-egress
  namespace: default          # every namespace that is not the runners'
spec:
  podSelector: {}
  policyTypes: [Egress]
  egress:
    - to:
        - ipBlock:
            cidr: 0.0.0.0/0
            except: ["10.0.0.0/8", "172.16.0.0/12", "192.168.0.0/16", "169.254.0.0/16"]
    - to: [{ namespaceSelector: { matchLabels: { kubernetes.io/metadata.name: kube-system } } }]
      ports: [{ port: 53, protocol: UDP }, { port: 53, protocol: TCP }]
```

Excluding the private ranges wholesale rather than the daemon's address alone is worth doing: it
covers the API server, the kubelet and the cloud metadata service in the same breath, and it does
not have to be revisited when the daemon moves.

Two things this does not do, both worth knowing before relying on it:

- **It has to be repeated per namespace.** There is no cluster-wide `NetworkPolicy`; a namespace
  created later starts default-allow and can reach the daemon until it is given one of these. If
  that is not a property you want to maintain by hand, an admission policy that requires it, or a
  CNI with cluster-scoped policies, is the thing to reach for.
- **It needs a CNI that enforces policy.** k3s does, through its embedded kube-router; plain
  flannel elsewhere does not, and a policy no one enforces reads exactly like one that works. Check
  before trusting it: apply a deny-all-egress policy in a scratch namespace and confirm a pod there
  loses the network.

Leave `kube-system` alone. It is cluster infrastructure rather than anywhere tasks run, and an
egress policy there buys nothing against a threat model where the agent is the thing being confined.

## testing it against a real cluster

`OrchestraTest/KubernetesTest.lean` checks what the pod spec *says*, which needs no cluster.
`OrchestraTest/KubernetesLiveTest.lean` checks what a pod *does* — that a session opens, the
checkout arrives and comes back, memories merge, `excludes` costs a transfer and not the daemon's
copy, and that a cancelled task and an evicted pod leave the disk in the state this document
claims. It opts in through the environment and skips itself otherwise, so the suite stays green on
a machine with no cluster:

```sh
ORCHESTRA_TEST_K8S_IMAGE=debian:stable-slim \
ORCHESTRA_TEST_K8S_NAMESPACE=orchestra-runners \
lake test
```

The image needs only `sh`, `bash` and `tar` — the whole of what the session lifecycle uses. `git`
and `nc` are the agent's own requirements and no test there launches an agent, since that needs the
pod to reach the daemon's MCP server, which is a fact about a particular network rather than about
this code. `ORCHESTRA_TEST_K8S_KUBECTL` names the binary when it is not on `PATH`.

Give the tests a namespace of their own, with the RBAC above and nothing else. Each test deletes
its pod, but a namespace is the cheap way to be sure of what a failing run left behind.
