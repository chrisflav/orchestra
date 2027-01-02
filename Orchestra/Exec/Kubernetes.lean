import Orchestra.Effects.Process
import Orchestra.Exec.Backend
import Orchestra.Exec.Runner
import Orchestra.Utils.Tree
import Std.Data.HashSet

/-!
# The Kubernetes backend: one pod per task

Each task gets a pod, and everything the task does happens inside it: the repository's `init.sh`
and `before.sh`, the agent, `validation.sh`, the retry the agent gets when that fails, and
`after.sh`. The pod is a long-lived container that does nothing on its own; each of those is
started in it through the run helper orchestra stages into the pod (`Exec.Runner`) — detached, so
that it outlives the daemon — and followed from here with `kubectl exec`.

That the pod belongs to the *task* rather than to one agent launch is what makes the rest work:

* **`validation.sh` runs where the work happened.** It decides whether the agent is finished, and
  it is the repository's build — on the daemon's own machine there is no toolchain to run it with,
  and no reason to think a tree copied out would build the same way.
* **A retry resumes.** `--resume <session>` names a file the agent CLI wrote where it ran, so a
  second attempt has to run in the same place as the first.
* **The checkout is carried once**, not once per attempt.
* **A restart is survived.** The pod, and everything running in it, does not depend on the daemon
  that created it: a daemon that stops hands its tasks over, and the next one reopens the same pod
  (`reopenSession`) and follows the same runs (`Exec.tryHandOff`, `TaskRunner`).

An interactive session is the same mechanism with a terminal: `kubectl exec -it`, the daemon's own
streams handed straight through.

```
  open ─► create pod ─► wait Ready ─► stage the run helper and the checkout in
                                              │
       init.sh / before.sh ── run start ──────┤
       the agent ─────────── run start ──────┤    (followed with `run attach`,
       validation.sh ─────── run start ──────┤     stdout and stderr apart)
       after.sh ──────────── run start ──────┘
                                              │
  close ─► copy back, finish command ─► delete the pod
```

Cancelling a task deletes the pod, which ends whatever was running in it.

## what the image has to have

`sh`, `bash` (the repository's scripts are run with it, and the agent's MCP relay needs 4.3 or
later, `McpEndpoint.relayScript`), `tar`, `git`, the agent CLI, what the run helper uses
(`setsid`, `mkfifo`, `tail`, `head`, `wc` — `Exec.Runner`), and whatever the repositories being
worked on need to build. The same list the daemon's own machine needs, minus `landrun`.

And a `USER` that is not root: Claude Code refuses `--dangerously-skip-permissions` under uid 0,
which is how orchestra runs it, so a root image fails every task before the agent starts. The
container's `securityContext` (`agentSecurityContext`) drops every capability, forbids privilege
escalation and asks for the runtime's default seccomp profile unless the operator configured
another (`seccompFor`), but names no uid — the image's own `USER` is
what decides, and the volumes mounted
below are `emptyDir`s, which the kubelet creates world-writable, so an unprivileged user needs
nothing granted to write the checkout, its home, or the control directory. `docs/kubernetes.md`
has the reasoning.

## credentials

Nothing sensitive is passed on a command line or written into the pod's spec, both of which are
readable by anything that can watch the cluster. The environment for each command is written to a
file inside the pod — over the same `tar` channel the checkout travels on — and sourced there.
-/

namespace Orchestra.Exec.Kubernetes

open Lean (Json fromJson?)
open Orchestra.Exec

/-- The image a task runs in when the configuration names none: the one this repository builds and
    publishes (`docker/agent.Dockerfile`, `.github/workflows/docker-agent.yml`). It carries the
    agent CLI and the six tools the backend invokes, plus `npm`, `elan` and `uv` so a repository's
    `init.sh` can install a toolchain — and none of the toolchains themselves.

    A floating tag, deliberately. Pinning a version here would be a lie within a week: the CLI
    inside is rebuilt weekly and this file is not, so the pin would name an image older than the
    one every other part of the deployment is using. An operator who wants a fixed image says so
    (`execution.options.image`, or a `claude-<version>` tag) — which `docs/kubernetes.md`
    recommends, because that is a decision about a deployment rather than a default orchestra can
    make on its behalf. -/
def defaultImage : String := "ghcr.io/chrisflav/orchestra-agent:latest"

/-! ## Configuration -/

/-- Per-task volumes: the checkout and the agent's `$HOME` on a claim of their own, kept after the
    task so that a continuation can pick up exactly where it stopped.

    Without them every pod starts from a copy of a checkout on the daemon's disk and a home that
    dies with it. A continuation then needs two things the pod no longer has: the conversation,
    which the agent CLI wrote under `$HOME`, and the tree that conversation is about — the edits,
    the branch, the build. The daemon's clone slots can hold the second only until an unrelated
    task takes the slot and resets it, which with a busy queue is within a few tasks.

    With them, a task that starts fresh gets a new claim, filled from the checkout the daemon
    prepared for it; a task that continues another one is handed its predecessor's claim, untouched,
    in a new pod. The claim is found by a label naming the last task that used it, so a chain of
    continuations — a series — keeps one volume for as long as it runs. Agents stay isolated from
    one another: no two chains share a claim, and `$HOME` is per chain rather than per daemon.

    The claim is mounted at `mountPath`; the checkout is `<mountPath>/work` and `$HOME` is
    `<mountPath>/home`, whatever the checkout is called on the daemon. So a continuation runs in the
    same directory as its predecessor — which is what the agent CLIs key their saved sessions by —
    even though each task's daemon-side checkout is a new one. Both are created by the agent's own
    user rather than being mount points, which the kubelet would make root's: git refuses a work
    tree whose top-level directory another user owns. -/
structure TaskVolumes where
  /-- `storageClassName` for the claims; unset means the cluster's default class. -/
  storageClass : Option String := none
  /-- The size each claim requests. -/
  size : String := "20Gi"
  /-- A claim no task has used for this many days is deleted, the next time a task starts. -/
  retentionDays : Nat := 14
  /-- Where the claim is mounted in the pod. The checkout is `work` and `$HOME` is `home` under it. -/
  mountPath : String := "/task"
  /-- Paths inside the checkout carried *between chains*: copied into a fresh claim from the
      daemon's seed directory for the repository, and copied back there when a task ends. Build
      output is the point — `.lake/build`, `target` — so a task that starts fresh does not rebuild
      the project from nothing. Never applied to a continuation, which has its own. -/
  seedPaths : Array String := #[]
  /-- A shell command run in the pod, in the checkout, when a task ends and its pod is still
      there — after the memory directories and seed paths have been copied back, so that however
      long it takes it cannot cost those. For handing the task's work to whatever outlives it
      that is not the claim: the agent image's `lake-cache-put` uploads the build to a shared Lake
      cache this way. Best effort, like the seeds: its exit status and output are logged, and a
      task never fails because of it. It gets at most an hour, and never more than what is
      left of the pod's `deadline_seconds`. -/
  finishCommand : Option String := none
deriving Repr, Inhabited

/-- An operator's image for one repository (`execution.options.images`), written as the image
    alone or as `{"image": "…", "absolute": true}`.

    An ordinary pin beats what the repository asks for and loses to what the task asks for, since
    a task's image says what kind of work it is (`imageFor`). An `absolute` pin beats that too:
    for the repository whose tasks must run in one image whatever they are — a namespace's only
    scanned image, a repository that must never be checked out next to another tool. -/
structure RepoPin where
  image    : String
  absolute : Bool := false
deriving Repr, Inhabited, BEq

/-- The seccomp profile the agent's container runs under (`execution.options.seccomp_profile`),
    written `RuntimeDefault`, `Unconfined` or `Localhost:<path>`.

    `RuntimeDefault` is the default, and it blocks one thing a task may need: containerd's and
    Docker's profiles refuse `clone`, `clone3` and `unshare` with `CLONE_NEWUSER` to a process
    without `CAP_SYS_ADMIN`, so a tool that sandboxes itself with an unprivileged user namespace —
    a non-setuid `bwrap` — fails with "No permissions to create new namespace". `Localhost` names a
    profile file under the kubelet's seccomp root (`/var/lib/kubelet/seccomp`) that allows exactly
    that; the repository ships one (`docker/seccomp/user-namespaces.json`, `docs/kubernetes.md`).
    `Unconfined` turns filtering off and is there for diagnosing, not for running.

    Whatever the profile, the container keeps `allowPrivilegeEscalation: false` and drops every
    capability (`agentSecurityContext`). -/
inductive SeccompProfile where
  | runtimeDefault
  | unconfined
  /-- A path relative to the kubelet's seccomp root, checked by `SeccompProfile.parse`. -/
  | localhost (path : String)
deriving Repr, Inhabited, DecidableEq

/-- Read a seccomp profile as written in the configuration. A `Localhost` path has to be relative
    (the kubelet resolves it under its seccomp root, and refuses an absolute one only when the pod
    is created — once per task), must not climb out with `..`, and is held to the characters a
    file name is spelled with. -/
def SeccompProfile.parse (s : String) : Except String SeccompProfile :=
  match s with
  | "RuntimeDefault" => .ok .runtimeDefault
  | "Unconfined"     => .ok .unconfined
  | _ =>
    if s.startsWith "Localhost:" then
      let p := (s.drop "Localhost:".length).toString
      if p.isEmpty then
        .error "'Localhost:' needs a path to a profile, relative to the kubelet's seccomp root \
(e.g. 'Localhost:orchestra/user-namespaces.json')"
      else if p.startsWith "/" then
        .error s!"'{s}' names an absolute path; a Localhost profile is relative to the kubelet's \
seccomp root (/var/lib/kubelet/seccomp), e.g. 'Localhost:orchestra/user-namespaces.json'"
      else if (p.splitOn "/").any (fun c => c == ".." || c == "." || c.isEmpty) then
        .error s!"'{s}' is not a plain path below the kubelet's seccomp root ('..', '.' and empty \
components are refused)"
      else if !p.all (fun c => c.isAlphanum || "._-/".any (· == c)) then
        .error s!"'{s}' has characters a profile path cannot have (letters, digits, '.', '_', '-' \
and '/' only)"
      else .ok (.localhost p)
    else
      .error s!"'{s}' is not a seccomp profile; use RuntimeDefault, Unconfined or Localhost:<path \
relative to the kubelet's seccomp root>"

/-- The profile as the configuration writes it. -/
def SeccompProfile.render : SeccompProfile → String
  | .runtimeDefault => "RuntimeDefault"
  | .unconfined     => "Unconfined"
  | .localhost p    => s!"Localhost:{p}"

/-- The profile as a `securityContext.seccompProfile`. -/
def SeccompProfile.toJson : SeccompProfile → Json
  | .runtimeDefault => Json.mkObj [("type", .str "RuntimeDefault")]
  | .unconfined     => Json.mkObj [("type", .str "Unconfined")]
  | .localhost p    => Json.mkObj [("type", .str "Localhost"), ("localhostProfile", .str p)]

/-- Why `k` cannot be a key of `seccomp_profiles.images`, if it cannot. A key is an image
    reference matched exactly, so it needs the tag or digest every image `imageFor` returns
    carries, or a prefix ending in `/`; `ghcr.io/acme/tool` is neither and would match nothing. -/
def seccompImageKeyError? (k : String) : Option String :=
  if let some e := imageRefError? k then some e
  else if k.endsWith "/" then none
  else
    let last := (k.splitOn "/").getLast!
    if last.contains ':' || last.contains '@' then none
    else some s!"'{k}' is neither an image with a tag or digest ('{k}:<tag>', '{k}@sha256:…'), \
matched exactly, nor a prefix ending in '/' ('{k}/'), so it would match no image"

/-- Why `k` cannot be a key of `seccomp_profiles.repositories`, if it cannot: it has to be a
    repository's `owner/name`. -/
def seccompRepoKeyError? (k : String) : Option String :=
  let ok (c : Char) := c.isAlphanum || c == '-' || c == '_' || c == '.'
  match k.splitOn "/" with
  | [o, n] =>
    if !o.isEmpty && !n.isEmpty && o.all ok && n.all ok then none
    else some s!"'{k}' is not a repository's owner/name"
  | _ => some s!"'{k}' is not a repository's owner/name (e.g. 'acme/widgets')"

/-- Where orchestra keeps its own files in the pod: the environment for each command. An
    `emptyDir`, so nothing survives the task. -/
def controlPath : String := "/orchestra"

/-- What this backend needs from `execution.options`.

    `mcp_host` is the only one without a default — nothing can guess where a pod reaches this
    daemon, and a wrong answer is an agent that runs with no tools and says nothing about it:

    ```json
    "execution": {
      "backend": "kubernetes",
      "options": { "mcp_host": "orchestra.orchestra.svc.cluster.local" }
    }
    ```

    A deployment past its first task usually names more — the image pinned to a version, the
    namespace, and per-task volumes so a continuation finds the tree and the conversation it left:

    ```json
    "execution": {
      "backend": "kubernetes",
      "options": {
        "image": "ghcr.io/chrisflav/orchestra-agent:claude-2.1.251",
        "namespace": "orchestra",
        "mcp_host": "orchestra.orchestra.svc.cluster.local",
        "task_volumes": { "size": "20Gi", "retention_days": 14 }
      }
    }
    ```
-/
structure Config where
  /-- The `kubectl` binary. Everything this backend does goes through it: implementing the API
      directly would mean implementing `exec`'s stream protocol, and `kubectl` is on every machine
      that already talks to a cluster. -/
  kubectl : String := "kubectl"
  /-- Namespace the task's pod is created in. -/
  ns : String := "default"
  /-- Image a task runs in when nothing more specific applies. Defaults to `defaultImage`.

      This was required, on the reasoning that guessing would mean a pod that starts and cannot run
      anything. That was true while there was no image to guess: an operator's first act was to
      work out what "the agent CLI, sh, bash, tar, nc and git" means as a Dockerfile, and to
      discover the non-root requirement by watching every task fail at launch. Now that orchestra
      publishes one, the default is an image that does run something, and the failure it used to
      prevent is a configuration error nobody has to hit first.

      Which build and dev dependencies a task needs varies by repository, so this is the last of
      three answers, not the only one. See `imageFor`. -/
  image : String := defaultImage
  /-- Image per repository, by `owner/name`, for an operator who would rather decide centrally than
      take what a repository asks for. Beats the repository's own choice; an `absolute` one beats
      the task's own image as well (`RepoPin`). -/
  repoImages : Array (String × RepoPin) := #[]
  /-- The images a task may name for itself (`SessionSpec.taskImage`), whichever path it came by:
      a task file, a listener action, a workflow step, an API client, `queue_task`. Each
      entry is an image reference matched exactly, or a prefix ending in `/` that matches every
      image under it (`"ghcr.io/acme/tools/"`).

      Empty — the default — means any. That is the right default because every source of a task
      image is either the operator's own configuration or bounded by a policy's `images`, which
      the operator wrote too; this list is for the operator who would rather hold all of them to
      one registry or one set of images in a single place than audit every policy that
      could name one. A task image outside it fails the task, naming the list, rather than being
      quietly replaced: the task would otherwise run without the tools it was configured for. -/
  allowedTaskImages : Array String := #[]
  /-- Whether a repository may name its own image in its `.orchestra/config.json`.

      On by default, because the repository is what knows what it needs to build, and because
      allowing it grants nothing that is not already granted: the agent runs that repository's code
      with its own credentials in the environment either way. Turn it off to pin every task to what
      this configuration names — a fork whose `.orchestra/config.json` was edited then changes
      nothing about where its task runs. -/
  allowRepoImage : Bool := true
  /-- Service account for the pod. Omitted means the namespace's default. -/
  serviceAccount : Option String := none
  /-- `imagePullSecrets` names. The Secrets have to exist in the namespace already; orchestra never
      creates or reads them, and never talks to a registry itself. -/
  imagePullSecrets : Array String := #[]
  /-- `imagePullPolicy` for the container: `Always`, `IfNotPresent` or `Never`.

      Left unset by default, which means Kubernetes' own rule applies: `Always` for a `:latest` or
      untagged reference, `IfNotPresent` for anything else. Worth setting to `Always` on a floating
      tag that is not `:latest` — a `:main` that is rebuilt nightly is otherwise served from
      whatever each node happened to cache, so two tasks can run different code under one name. -/
  imagePullPolicy : Option String := none
  /-- Prefixes a *repository-declared* image has to start with, when the operator would rather
      allow the choice than the registry.

      Empty means any reference is accepted, which is the default and is what
      `allow_repo_image: false` is the other end of. A namespace that pulls only from a scanned
      mirror sets `["ghcr.io/acme/", "registry.internal/"]` and lets repositories pick within it.
      Never applied to a pin or to `image`: those are the operator's own. -/
  allowedImagePrefixes : Array String := #[]
  /-- `nodeSelector`, verbatim. A task that names its own (`SessionSpec.nodeSelector`) gets that
      instead, whole (`nodeSelectorFor`). -/
  nodeSelector : Option Json := none
  /-- `resources` for the container, verbatim. A task that names its own (`SessionSpec.resources`)
      gets those instead, whole (`resourcesFor`). -/
  resources : Option Json := none
  /-- Extra `volumes`, verbatim — a PVC for a build cache, most usefully. -/
  extraVolumes : Array Json := #[]
  /-- Extra `volumeMounts`, verbatim. -/
  extraMounts : Array Json := #[]
  /-- Where the pod reaches the daemon's MCP server. Required, and required to be routable *from
      the cluster*: a Service that fronts the daemon, or the address of the machine it runs on.
      Without it the agent has no tools — it cannot open a pull request, comment, or claim an
      issue — and nothing about the run says so. -/
  mcpHost : String
  /-- Address the daemon's MCP server binds so the cluster can reach it. `0.0.0.0` because the
      daemon is usually itself in a pod, where the interface it should bind is not knowable by
      name. Every connection is authenticated with a per-task token whatever this is set to. -/
  mcpBind : String := "0.0.0.0"
  /-- Ports the daemon's MCP server may listen on, as `[from, to]` inclusive.

      Only needed when something between the pods and the daemon has to be told the port before the
      task that uses it exists — a firewall rule, a port-forward, an SSH tunnel — which is the case
      for a daemon that runs outside the cluster its pods are in. A daemon inside the cluster needs
      nothing here: pods reach its address on any port.

      One server is started per task, so the range has to be at least as wide as the queue's
      parallelism. Unset means any free port, which is what orchestra has always done. -/
  mcpPorts : Option (UInt16 × UInt16) := none
  /-- `activeDeadlineSeconds`: the cluster kills the pod after this, whatever the daemon is doing.
      The backstop for a daemon that dies mid-task and leaves a pod holding a checkout. Counted
      over the whole task, hooks and retries included. -/
  deadlineSeconds : Nat := 14400
  /-- How long to wait for the pod to be ready before giving up on the task. Image pulls on a cold
      node are the reason this is minutes rather than seconds. -/
  startupTimeoutSeconds : Nat := 600
  /-- How long one `kubectl` call may take before it is killed, with everything it started: a
      request to the API server, or a `kubectl exec` that makes a directory or writes a file in the
      pod. A connection to the API server or to a node's kubelet can stall without failing, and a
      call left waiting on one holds its task, and the task's slot, for ever. A call that waits by
      design (`kubectl wait`, a delete that waits for the pod to go) is given its own wait on top of
      this, and a copy of a directory its size at `copyBytesPerSecond` (`copyBoundSeconds`). -/
  kubectlTimeoutSeconds : Nat := 60
  /-- The slowest rate a directory is expected to reach the pod at. Only a bound: a copy still
      going after `kubectlTimeoutSeconds` plus its size at this rate (`copyBoundSeconds`) is
      taken to have stalled. Cautious, at 256 KiB/s: a copy killed for a bound that was too tight
      is tried again under the same bound, and a copy that would have finished fails three times
      over. -/
  copyBytesPerSecond : Nat := 262144
  /-- The wait before a write into the pod whose connection failed is tried again, doubled before
      each further attempt (`retryOnConnection`). Not read from the configuration: tests shorten
      it. -/
  connectionRetryMs : Nat := 2000
  /-- Where the attempts of a write into the pod leave their markers (`supersedeScript`):
      `controlPath`, which every pod has. Not read from the configuration: in tests the stand-in
      pod is a directory on this machine. -/
  markerDir : String := controlPath
  /-- Whether the *checkout* is copied back out when the task ends. Off means the daemon's copy
      stays as the agent found it — which is only right when nothing local reads it afterwards.

      Memory directories are not covered by this and always come back: they are the record of what
      earlier tasks learned, and a memory that does not outlive its pod is not one. -/
  syncBack : Bool := true
  /-- How many start-up sweeps may keep a leftover pod whose memory directories could not be
      copied for a connection reason (`salvageMemory`) before one removes it anyway, memory and
      all. A resident's pod has no `activeDeadlineSeconds`, so without this a pod the cluster
      never lets the daemon copy from would be kept for ever. `0` never keeps one. -/
  leftoverKeepSweeps : Nat := 3
  /-- How long, in seconds, a leftover pod is kept at least (`keepLeftover`): since the first sweep
      that kept it, and so many sweeps that come in quick succession do not use up
      `leftoverKeepSweeps` in minutes; and, when the sweeps cannot be counted on the pod (no
      `patch` on pods), since the pod was created, which then bounds it alone. -/
  leftoverKeepSeconds : Nat := 21600
  /-- Paths not carried in either direction, as `tar --exclude` patterns. Build output is the usual
      candidate: `.lake`, `target`, `node_modules`. -/
  excludes : Array String := #[]
  /-- Where the agent's `$HOME` is in the pod. An `emptyDir` by default, so the agent's own state
      directories are writable without the image having to make them so, and so that everything it
      writes is there for the whole task and gone after it. -/
  homePath : String := "/home/agent"
  /-- Give each task chain a `PersistentVolumeClaim` of its own, holding its checkout and its
      `$HOME`, and keep it after the pod is gone. See `TaskVolumes`. -/
  taskVolumes : Option TaskVolumes := none
  /-- Which daemon's pods these are: the value of `instanceLabel` on every pod this backend
      creates. Informational — for an operator listing one daemon's pods by hand
      (`instanceSelector`), or a dashboard grouping them — and deliberately *not* what `reclaim`
      decides by: a label every unconfigured daemon sets to the same `default` would let one
      daemon's start remove another's working pods. `reclaim` asks the daemon's own database
      instead, which knows exactly which ids are its own.

      `default` unless configured. Not derived from anything on the daemon's machine — a
      containerised daemon's paths and hostname are the same in every container, or new in every
      one, and neither is what "the same daemon" means across a restart. Two daemons sharing a
      namespace are best told apart here, though nothing depends on it. -/
  inst : String := "default"
  /-- The agent container's seccomp profile when no override applies (`seccomp_profile`).
      `RuntimeDefault` unless configured; see `SeccompProfile` and `seccompFor`. -/
  seccompProfile : SeccompProfile := .runtimeDefault
  /-- Profiles per image (`seccomp_profiles.images`): keyed by an image reference with a tag or
      digest, matched exactly and with regard to case, or by a prefix ending in `/` matching every
      image under it, as `allowed_task_images` is. Applies only to an image the operator's
      configuration chose (`seccompFor`). -/
  imageSeccompProfiles : Array (String × SeccompProfile) := #[]
  /-- Profiles per repository (`seccomp_profiles.repositories`), keyed by `owner/name` and matched
      without regard to case, as the repository pins under `images` are (`Config.pinFor`). -/
  repoSeccompProfiles : Array (String × SeccompProfile) := #[]
deriving Inhabited

/-- Whether `s` is a Kubernetes label value as one this backend selects on: 1–63 characters of
    `[A-Za-z0-9._-]`, starting and ending alphanumeric. Kubernetes itself also allows the empty
    value; a selector `key=` matching every unlabelled pod is not something to configure by
    accident, so it is refused here. -/
def validLabelValue (s : String) : Bool :=
  !s.isEmpty && s.length ≤ 63
    && s.all (fun c => c.isAlphanum || c == '.' || c == '_' || c == '-')
    && s.front.isAlphanum && s.back.isAlphanum

/-- The label naming the daemon a pod belongs to (`Config.inst`). -/
def instanceLabel : String := "orchestra.dev/instance"

/-- The selector for every pod this daemon's configuration created, tasks and interactive sessions
    alike, for looking them up by hand. Both halves, because `managed-by` alone is every orchestra
    in the namespace and `instance` alone is a label someone else may use too. Not what `reclaim`
    removes by; see `Config.inst`. -/
def instanceSelector (cfg : Config) : String :=
  s!"app.kubernetes.io/managed-by=orchestra,{instanceLabel}={cfg.inst}"

private def jsonArr? (j : Json) (key : String) : Array Json :=
  match j.getObjVal? key with
  | .ok (.arr a) => a
  | _            => #[]

private def jsonStr? (j : Json) (key : String) : Option String :=
  j.getObjValAs? String key |>.toOption

/-- Read the backend's settings out of `execution.options`.

    Strict about the settings that cannot be guessed and loose about the rest: a missing `image` or
    `mcp_host`, or an `mcp_ports` that cannot be read, is a configuration that cannot work, and
    finding that out at the first dispatched task — as a pod that runs an agent with no tools — is
    exactly the failure this refuses to allow. -/
def Config.fromJson (j : Json) : Except String Config := do
  -- Absent means the image orchestra publishes, which is a working answer rather than a guess.
  -- Present-and-unreadable is still an error: a number or an object here is somebody trying to
  -- name an image, and quietly running a different one is the failure this whole field is about.
  let image ← match j.getObjVal? "image" with
    | .error _      => pure defaultImage
    | .ok (.str i)  => pure i
    | .ok other     => throw s!"kubernetes: execution.options.image must be an image reference, \
not {other.compress}"
  let mcpHost ← match jsonStr? j "mcp_host" with
    | some h => pure h
    | none   => throw "kubernetes: execution.options.mcp_host is required — the address the pod \
reaches this daemon's MCP server at (a Service name, or the daemon's host). Without it the agent \
runs with no tools at all"
  -- Checked here, where the key can be named, rather than trusted at the two places it is
  -- rendered: this string goes into a shell pipeline (`McpEndpoint.stdioCommand`) and into the
  -- agent's own configuration file in JSON and in TOML.
  let mcpHost ← match Exec.McpEndpoint.validHost? mcpHost with
    | .ok h    => pure h
    | .error e => throw s!"kubernetes: execution.options.mcp_host {e}"
  -- A malformed range is refused rather than dropped. Dropping it means an ephemeral port, which
  -- is the one outcome the setting exists to prevent — whatever routes the pods to this daemon
  -- was told a fixed range in advance, and a task on a port outside it reaches nothing.
  let mcpPorts ← match j.getObjVal? "mcp_ports" with
    | .error _ => pure none
    | .ok (.arr #[lo, hi]) =>
      match (fromJson? lo : Except String Nat), (fromJson? hi : Except String Nat) with
      | .ok l, .ok h =>
        if l == 0 || h < l || h > 65535 then
          throw s!"kubernetes: execution.options.mcp_ports is [{l}, {h}], which is not a port \
range — it must be [from, to] with 0 < from ≤ to ≤ 65535"
        else pure (some (UInt16.ofNat l, UInt16.ofNat h))
      | _, _ => throw "kubernetes: execution.options.mcp_ports must be two port numbers, \
[from, to]"
    | .ok _ => throw "kubernetes: execution.options.mcp_ports must be an array of two port \
numbers, [from, to]"
  -- These reach a shell as globs rather than as quoted words — `syncOut` matches them against the
  -- old checkout to carry the excluded paths across a wholesale swap — so the pattern language is
  -- pinned to what a path and a glob are spelled with. A leading `/` or a `..` is refused as well:
  -- both name something outside the checkout, which `tar --exclude` would ignore and the preserve
  -- loop would not.
  let excludes ← (jsonArr? j "excludes").filterMap (fun v =>
      match v with | .str s => some s | _ => none)
    |>.mapM fun p =>
      if p.isEmpty || p.startsWith "/" || (p.splitOn "..").length > 1 then
        throw s!"kubernetes: execution.options.excludes has '{p}', which is not a path inside the \
checkout"
      else if p.all (fun c => c.isAlphanum || "._-*?/[]".any (· == c)) then
        pure p
      else
        throw s!"kubernetes: execution.options.excludes has '{p}', which is not a path or a glob \
(letters, digits, '.', '_', '-', '/', '*', '?' and '[]' only)"
  let nat (key : String) (dflt : Nat) : Nat :=
    j.getObjValAs? Nat key |>.toOption |>.getD dflt
  -- Present means wanted, so a value that cannot be read is refused rather than quietly turned
  -- into "no volumes": that would be every continuation failing for a reason the log never names.
  let taskVolumes ← match j.getObjVal? "task_volumes" with
    | .error _ => pure none
    | .ok (.obj _) =>
      let tv := (j.getObjVal? "task_volumes").toOption.getD Json.null
      let seedPaths ← (jsonArr? tv "seed_paths").filterMap (fun v =>
          match v with | .str s => some s | _ => none)
        |>.mapM fun p =>
          -- Same rules as `excludes`, for the same reason: these become paths under the
          -- checkout on both sides, and a `..` or a leading `/` would name something else.
          if p.isEmpty || p.startsWith "/" || (p.splitOn "..").length > 1
              || !p.all (fun c => c.isAlphanum || "._-/".any (· == c)) then
            throw s!"kubernetes: execution.options.task_volumes.seed_paths has '{p}', which is not \
a plain path inside the checkout"
          else pure p
      let mountPath := (jsonStr? tv "mount_path").getD "/task"
      unless mountPath.startsWith "/" do
        throw s!"kubernetes: execution.options.task_volumes.mount_path must be absolute, not \
'{mountPath}'"
      pure (some {
        storageClass := jsonStr? tv "storage_class"
        size := (jsonStr? tv "size").getD "20Gi"
        -- At least a day: zero would delete every other chain's claim at the next task start.
        retentionDays := max 1 (tv.getObjValAs? Nat "retention_days" |>.toOption |>.getD 14)
        mountPath
        seedPaths
        finishCommand := (jsonStr? tv "finish_command").filter (!·.trimAscii.isEmpty) : TaskVolumes })
    | .ok other => throw s!"kubernetes: execution.options.task_volumes must be an object, not \
{other.compress}"
  -- Validated rather than passed through `labelValue`: two daemons configured with `a/b` and
  -- `a.b` would otherwise both label their pods `a.b`, and a value that is not the one written
  -- in the configuration is no use to an operator selecting by it.
  let inst ← match j.getObjVal? "instance" with
    | .error _      => pure "default"
    | .ok (.str s)  =>
      if validLabelValue s then pure s
      else throw s!"kubernetes: execution.options.instance is '{s}', which is not a Kubernetes \
label value (1–63 of letters, digits, '.', '_' and '-', starting and ending with a letter or digit)"
    | .ok other     => throw s!"kubernetes: execution.options.instance must be a string, not \
{other.compress}"
  -- Strict, unlike the lists around it: a pin that failed to read would be a repository running
  -- in whatever its tasks or its own config ask for, which for an `absolute` pin is exactly the
  -- thing it was written to prevent.
  let repoImages ← match j.getObjVal? "images" with
    | .error _ | .ok .null => pure #[]
    | .ok (.obj kvs) => kvs.toArray.mapM fun (repo, v) => do
        let pin ← match v with
          | .str i => pure ({ image := i } : RepoPin)
          | .obj _ =>
            let some i := (v.getObjValAs? String "image").toOption
              | throw s!"kubernetes: execution.options.images.{repo} has no 'image'"
            let absolute ← match v.getObjVal? "absolute" with
              | .error _ | .ok .null => pure false
              | .ok (.bool b) => pure b
              | .ok _ => throw s!"kubernetes: execution.options.images.{repo}.absolute must be \
true or false"
            pure { image := i, absolute }
          | other => throw s!"kubernetes: execution.options.images.{repo} must be an image or \
{"{"}\"image\": …, \"absolute\": true}, not {other.compress}"
        if let some e := imageRefError? pin.image then
          throw s!"kubernetes: execution.options.images.{repo}: {e}"
        pure (repo, pin)
    | .ok other => throw s!"kubernetes: execution.options.images must be an object keyed by \
owner/name, not {other.compress}"
  let allowedTaskImages ← match j.getObjVal? "allowed_task_images" with
    | .error _ | .ok .null => pure #[]
    | .ok (.arr vs) => vs.mapM fun v => match v with
      | .str s =>
        if s.isEmpty then throw "kubernetes: execution.options.allowed_task_images has an empty \
entry, which would match nothing"
        else pure s
      | other => throw s!"kubernetes: execution.options.allowed_task_images must list image \
references or prefixes ending in '/', not {other.compress}"
    | .ok other => throw s!"kubernetes: execution.options.allowed_task_images must be a list, not \
{other.compress}"
  -- Strict: a profile that failed to read would be a task running under a different filter than
  -- the one written down — either the tool it was loosened for fails in every task, or the
  -- loosening reaches pods it was not meant for.
  let seccomp (key : String) (v : Json) : Except String SeccompProfile :=
    match v with
    | .str s => match SeccompProfile.parse s with
      | .ok p    => pure p
      | .error e => throw s!"kubernetes: execution.options.{key}: {e}"
    | other => throw s!"kubernetes: execution.options.{key} must be a string (RuntimeDefault, \
Unconfined or Localhost:<path>), not {other.compress}"
  let seccompProfile ← match j.getObjVal? "seccomp_profile" with
    | .error _ | .ok .null => pure .runtimeDefault
    | .ok v => seccomp "seccomp_profile" v
  -- A key that can never match would be an override that silently applies to nothing.
  let keyError (key k : String) : Option String :=
    if key == "images" then seccompImageKeyError? k else seccompRepoKeyError? k
  let seccompMap (key : String) (sub : Json) : Except String (Array (String × SeccompProfile)) :=
    match sub.getObjVal? key with
    | .error _ | .ok .null => pure #[]
    | .ok (.obj kvs) => kvs.toArray.mapM fun (k, v) => do
        if k.isEmpty then
          throw s!"kubernetes: execution.options.seccomp_profiles.{key} has an empty key"
        if let some e := keyError key k then
          throw s!"kubernetes: execution.options.seccomp_profiles.{key}: {e}"
        pure (k, ← seccomp s!"seccomp_profiles.{key}.{k}" v)
    | .ok other => throw s!"kubernetes: execution.options.seccomp_profiles.{key} must be an \
object, not {other.compress}"
  let (imageSeccompProfiles, repoSeccompProfiles) ← match j.getObjVal? "seccomp_profiles" with
    | .error _ | .ok .null => pure (#[], #[])
    | .ok sub@(.obj kvs) => do
      if let some (k, _) := kvs.toArray.find? (fun (k, _) => k != "images" && k != "repositories")
      then
        throw s!"kubernetes: execution.options.seccomp_profiles has '{k}'; only 'images' and \
'repositories' are understood"
      pure (← seccompMap "images" sub, ← seccompMap "repositories" sub)
    | .ok other => throw s!"kubernetes: execution.options.seccomp_profiles must be an object with \
'images' and/or 'repositories', not {other.compress}"
  if j.getObjVal? "home_claim" |>.toOption |>.isSome then
    throw "kubernetes: execution.options.home_claim is gone: it gave every agent one shared \
$HOME. Use task_volumes, which gives each task chain its own checkout and home"
  return {
    kubectl := (jsonStr? j "kubectl").getD "kubectl"
    ns := (jsonStr? j "namespace").getD "default"
    image
    serviceAccount := jsonStr? j "service_account"
    imagePullSecrets := (jsonArr? j "image_pull_secrets").filterMap fun v =>
      match v with | .str s => some s | _ => none
    imagePullPolicy := jsonStr? j "image_pull_policy"
    allowedImagePrefixes := (jsonArr? j "allowed_image_prefixes").filterMap fun v =>
      match v with | .str s => some s | _ => none
    nodeSelector := j.getObjVal? "node_selector" |>.toOption
    resources := j.getObjVal? "resources" |>.toOption
    extraVolumes := jsonArr? j "volumes"
    extraMounts := jsonArr? j "volume_mounts"
    mcpHost
    mcpBind := (jsonStr? j "mcp_bind").getD "0.0.0.0"
    mcpPorts
    deadlineSeconds := nat "deadline_seconds" 14400
    startupTimeoutSeconds := nat "startup_timeout_seconds" 600
    kubectlTimeoutSeconds := max 1 (nat "kubectl_timeout_seconds" 60)
    copyBytesPerSecond := max 1 (nat "copy_bytes_per_second" 262144)
    syncBack := j.getObjValAs? Bool "sync_back" |>.toOption |>.getD true
    leftoverKeepSweeps := nat "leftover_keep_sweeps" 3
    leftoverKeepSeconds := nat "leftover_keep_seconds" 21600
    excludes
    homePath := (jsonStr? j "home_path").getD "/home/agent"
    taskVolumes
    repoImages
    allowedTaskImages
    allowRepoImage := j.getObjValAs? Bool "allow_repo_image" |>.toOption |>.getD true
    inst
    seccompProfile
    imageSeccompProfiles
    repoSeccompProfiles
  }

/-- Whether `ref` is something that can be an image reference at all (`Exec.imageRefError?`). -/
def validImageRef (ref : String) : Bool :=
  (imageRefError? ref).isNone

/-- The operator's pin for repository `repo` (`owner/name`), matched without regard to case.

    GitHub treats `Acme/Widgets` and `acme/widgets` as one repository, and so do the URLs a task is
    cloned from; a pin keyed by one spelling and a task naming the other must not slip past each
    other, least of all an `absolute` one. -/
def Config.pinFor (cfg : Config) (repo : String) : Option RepoPin :=
  cfg.repoImages.find? (·.1.toLower == repo.toLower) |>.map (·.2)

/-- The keys of `images` that name no repository in `known` (compared without regard to case):
    almost always a typo, and a pin that never matches pins nothing. -/
def Config.unmatchedPins (cfg : Config) (known : List String) : List String :=
  let lower := known.map (·.toLower)
  cfg.repoImages.toList.map (·.1) |>.filter (!lower.contains ·.toLower)

/-- Whether `image` is one `allowed_task_images` permits: listed exactly, or under a listed prefix
    ending in `/`. An empty list permits any. -/
def taskImageAllowed (cfg : Config) (image : String) : Bool :=
  cfg.allowedTaskImages.isEmpty ||
    cfg.allowedTaskImages.any fun a => a == image || (a.endsWith "/" && image.startsWith a)

/-- The image a task runs in (`imageFor`, which explains the order), and whether it came from the
    operator's configuration — a pin, absolute or ordinary, or the configured default — rather than
    from the task (`taskImage`) or the repository's `.orchestra/config.json`. `seccompFor` applies
    an image's profile only in the first case, so that naming an image is not a way to choose a
    profile. -/
def imageChoice (cfg : Config) (spec : SessionSpec) : Except String (String × Bool) :=
  let pin := spec.repo.bind (cfg.pinFor ·)
  match pin with
  | some p =>
    if p.absolute then .ok (p.image, true) else fromTask (some p.image)
  | none => fromTask none
where
  fromTask (pinned : Option String) : Except String (String × Bool) :=
    match spec.taskImage with
    | some image =>
      match imageRefError? image with
      | some e => .error s!"the task asks to run in an unusable image: {e}"
      | none =>
        if taskImageAllowed cfg image then .ok (image, false)
        else .error s!"the task asks to run in '{image}', which is not one of the task images \
this daemon allows ({String.intercalate ", " cfg.allowedTaskImages.toList}); widen \
execution.options.allowed_task_images, or name an image it lists"
    | none =>
      match pinned with
      | some p => .ok (p, true)
      | none =>
        match (if cfg.allowRepoImage then spec.image else none) with
        | none          => .ok (cfg.image, true)
        | some declared =>
          if !validImageRef declared then
            .error s!"the repository's .orchestra/config.json asks to run in '{declared}', which is not a usable image reference"
          else if cfg.allowedImagePrefixes.isEmpty
                  || cfg.allowedImagePrefixes.any (fun p => declared.startsWith p) then
            .ok (declared, false)
          else
            .error s!"the repository's .orchestra/config.json asks to run in '{declared}', which is not under any of the image prefixes this daemon allows a repository to name ({String.intercalate ", " cfg.allowedImagePrefixes.toList}). Pin the repository under execution.options.images instead, or widen allowed_image_prefixes."

/-- The image a task runs in, or why the one it asked for cannot be used.

    Five answers, in this order:

    1. **An absolute pin** for the repository (`RepoPin.absolute`). The operator has said this
       repository runs in this image whatever the task is, and nothing else may talk it out of
       that — not the repository, and not the task.
    2. **The task's own image** (`SessionSpec.taskImage`), because it says what kind of work this
       is — a review driving a review platform's CLI, a release that needs signing tools — and the
       tools that work needs do not change with the repository it is done on. A task that needs
       them fails without them whatever the repository is. It is held to `allowed_task_images`,
       and refused when outside it.
    3. **An ordinary pin** for the repository: a statement about the repository, chosen
       deliberately, which nothing *in* the repository can override.
    4. **What the repository asked for**, which is where the answer usually belongs — the
       repository is what knows whether its tests need a JDK or a browser — held to
       `allow_repo_image` and `allowed_image_prefixes`.
    5. **The configured default**, for everything that has not said otherwise.

    `allow_repo_image` and `allowed_image_prefixes` are about the repository's request and nothing
    else; `allowed_task_images` is the task's counterpart.

    A refusal is never quietly replaced by the default: a task that asked for a reviewer's image,
    or a repository that asked for a JDK one, and silently got one without would fail for a reason
    nothing in the log points at.

    The task's image is checked again for being an image reference at all, and that check is
    load-bearing rather than belt and braces. Every place a task is *described* checks it when it
    is read, but an entry reaches the daemon by other ways too — `add_task` over the control socket
    and a row of the queue table are read leniently (`FromJson QueueEntry`, `QueueEntry.ofRow?`),
    since orchestra wrote them — and what is returned here goes into the pod manifest verbatim. -/
def imageFor (cfg : Config) (spec : SessionSpec) : Except String String :=
  (·.1) <$> imageChoice cfg spec

/-! ## The pod

Rendering is pure, and tested that way (`OrchestraTest/KubernetesTest.lean`). What a pod is allowed
to do is the same kind of statement as what a landrun ruleset is allowed to do, and checking it
should not need a cluster. -/

/-- The container's command: stay up and do nothing, so that everything the task consists of can be
    `exec`ed into it. Ends when the pod is deleted, which is what closing the session does. -/
def idleScript : String := "while true; do sleep 5; done\n"

/-- A volume name for the `i`th staged path. Kubernetes names have to be a DNS label, and a
    filesystem path is not one. -/
def stageVolumeName (i : Nat) : String := s!"stage-{i}"

/-- One path orchestra carries into the pod, and what has to happen to it afterwards. -/
structure StagedPath where
  /-- Where it is on the daemon's disk. -/
  hostPath : String
  /-- Where it is mounted in the pod. The same string unless the grant was home-relative, since a
      checkout at `/var/lib/orchestra/work/...` mounted at that same path keeps every log line,
      message and prompt that mentions it true. -/
  podPath : String
  /-- Whether the agent may write to it, and so whether anything has to come back. -/
  writable : Bool
  /-- Whether this is the task's checkout. It is the one path replaced wholesale on the way back
      rather than merged; see `syncOut`. -/
  isWorkspace : Bool
  /-- Whether it is a single file rather than a directory: kleis's CA bundle, say. A file cannot
      be a mount point of its own — an `emptyDir` is a directory — so it is carried into one
      mounted on the directory above it, and it never comes back. -/
  isFile : Bool := false
deriving Repr, BEq, Inhabited

/-- The paths orchestra has to carry into the pod: the checkout, any plugin or memory directory
    the task was granted, and files of orchestra's own such as kleis's CA bundle (see
    `markFiles`). Everything else a session names is the image's to provide. -/
def stagedPaths (cfg : Config) (hostHome : String) (spec : SessionSpec)
    (workspaceMount : Option String := none) : Array StagedPath :=
  spec.grants.filter (·.from_ == .orchestra) |>.map fun g =>
    let hostPath := g.hostPath.getD (PathGrant.resolve hostHome g).path
    let podPath  := (PathGrant.resolve cfg.homePath g).path
    let isWorkspace := podPath == spec.workdir.toString
    -- On a task volume the checkout lives at one fixed path, whatever it is called here: see
    -- `TaskVolumes`.
    let podPath := if isWorkspace then workspaceMount.getD podPath else podPath
    { hostPath, podPath
      writable := g.access == .rw || g.access == .rwx
      isWorkspace }

/-- Mark the staged paths that are files on the daemon's disk. `stagedPaths` reads only the grants,
    and a grant does not say whether its path is a file; the disk does. A path that does not exist is
    left as a directory, which `stageIn` already skips. -/
def markFiles (staged : Array StagedPath) : IO (Array StagedPath) :=
  staged.mapM fun st => do
    let p := System.FilePath.mk st.hostPath
    if (← p.pathExists) && !(← p.isDir) then return { st with isFile := true }
    return st

/-- Whether `st` is a memory directory: writable, a directory, and not the checkout. -/
def StagedPath.isMemoryDir (st : StagedPath) : Bool :=
  st.writable && !st.isFile && !st.isWorkspace

/-- The staged paths that come back from the pod merged: the memory directories. Writable, a
    directory, and not the checkout. -/
def memoryDirsOf (staged : Array StagedPath) : Array StagedPath :=
  staged.filter (·.isMemoryDir)

/-- The pod annotation naming the pod's memory directories, where they are on the daemon's disk and
    in the pod: what lets the start-up sweep (`reclaim`) bring them back from a pod the daemon that
    opened it never closed. -/
def memoryAnnotation : String := "orchestra.dev/memory"

/-- `memoryAnnotation`'s value for a pod staged with `staged`, or `none` when it has no memory
    directory: a JSON array of `{"host": ..., "pod": ...}`. -/
def memoryAnnotationValue (staged : Array StagedPath) : Option String :=
  let dirs := memoryDirsOf staged
  if dirs.isEmpty then none
  else some (Json.arr (dirs.map fun st =>
    Json.mkObj [("host", .str st.hostPath), ("pod", .str st.podPath)])).compress

/-- The memory directories `memoryAnnotation` names, as `(host, pod)` pairs. Anything that is not
    one is dropped; what is kept is still only a claim, which `reclaim` checks before it writes. -/
def parseMemoryAnnotation (value : String) : Array (String × String) :=
  match Json.parse value.trimAscii.toString with
  | .ok (.arr items) => items.filterMap fun j =>
    match j.getObjValAs? String "host", j.getObjValAs? String "pod" with
    | .ok h, .ok p => if h.isEmpty || p.isEmpty then none else some (h, p)
    | _, _ => none
  | _ => #[]

/-- `path` as the pod sees it. The identity unless the checkout is on a task volume, where anything
    under the daemon's checkout is under `workspaceMount` instead — the agent's working directory,
    a hook's path, an argument naming a file in the tree. -/
def podPathOf (spec : SessionSpec) (workspaceMount : Option String) (path : String) : String :=
  match workspaceMount with
  | none => path
  | some m =>
    let w := spec.workdir.toString
    if path == w then m
    else if path.startsWith (w ++ "/") then m ++ path.drop w.length
    else path

/-- The name of the volume the task's claim is mounted from. -/
def workspaceVolumeName : String := "workspace"

/-- A string as a Kubernetes label value or name part: at most `max` characters of
    `[A-Za-z0-9._-]`, starting and ending alphanumeric. Task ids already are one; this is the guard
    for anything that is not. Never empty, since an empty name part is not a valid key. -/
def labelValue (s : String) (max : Nat := 63) : String :=
  let kept := s.toList.filter (fun c => c.isAlphanum || c == '.' || c == '_' || c == '-')
  let trimmed := (kept.drop (kept.length - max)).dropWhile (!·.isAlphanum)
  let v := String.ofList (trimmed.reverse.dropWhile (!·.isAlphanum)).reverse
  if v.isEmpty then "unnamed" else v

/-- The container `resources` a task's pod asks for: the task's own (`SessionSpec.resources`) when
    it names them, otherwise the configured `resources`, otherwise none.

    The task's replace the configured ones whole rather than being merged into them, so what the
    pod asks for is exactly what one document says — the task file's, or the operator's. Nothing
    bounds them here: an agent's `queue_task` and an API client cannot name them, only a task file
    and what can reach the daemon's control socket (`add_task`), which is operator-only once that
    socket is authenticated (PR #224).
    The namespace's `ResourceQuota` still applies, as to every pod; one that asks for more than it
    leaves room for is waited on and put back like any other (`openSession`).

    Only an object is used. Every place a task is described checks that when it is read, but an
    entry read back from the queue is read leniently, and what is returned here goes into the pod
    manifest verbatim. -/
def resourcesFor (cfg : Config) (spec : SessionSpec) : Option Json :=
  match spec.resources with
  | some r@(.obj _) => some r
  | _ => cfg.resources

/-- The `nodeSelector` a task's pod is placed by: the task's own (`SessionSpec.nodeSelector`) when
    it names one, otherwise the configured `node_selector`, otherwise none.

    The task's replaces the configured one whole, as its `resources` do (`resourcesFor`), and for
    the same reason: what the pod asks for is what one document says. Merging would also make a
    pin impossible to loosen — a task could add labels to the configured selector but never drop
    one. Who may name one is who may name `resources`: a task file, `orchestra queue add --node`,
    a resident's block, and what can reach the daemon's control socket.

    Placement is otherwise the scheduler's: among the nodes the selector allows, it puts the pod
    where its requests fit. A pinned task whose node has no room stays unscheduled, and is put back
    to `pending` once it has waited `SessionSpec.roomWaitSeconds` for it (`awaitPodReady`).

    Only an object is used, as for `resourcesFor`: an entry read back from the queue is read
    leniently, and what is returned here goes into the pod manifest verbatim. -/
def nodeSelectorFor (cfg : Config) (spec : SessionSpec) : Option Json :=
  match spec.nodeSelector with
  | some n@(.obj _) => some n
  | _ => cfg.nodeSelector

/-- The seccomp profile a task's agent container runs under, `image` being the one `imageFor`
    chose. Three answers, most specific first:

    1. **The repository's** (`seccomp_profiles.repositories`), matched without regard to case.
    2. **The image's** (`seccomp_profiles.images`): an exact reference, else the longest prefix
       ending in `/` that matches. The tool that needs a user namespace usually comes with the
       image — a reviewer's image running `bwrap` — whatever repository it is pointed at. Only an
       image the operator's configuration chose counts (`imageChoice`): a pin or the default
       image. An image a task (`taskImage`) or a repository's `.orchestra/config.json` named gets
       no image entry, even one that matches, since otherwise naming an image would be a way to
       pick a profile.
    3. **`seccomp_profile`**, `RuntimeDefault` unless configured.

    So only the operator's configuration chooses a profile, and only it decides who gets one:
    nothing a task or a repository writes can move a task from one profile to another. -/
def seccompFor (cfg : Config) (spec : SessionSpec) (image : String) : SeccompProfile :=
  let byRepo := spec.repo.bind fun r =>
    cfg.repoSeccompProfiles.find? (·.1.toLower == r.toLower) |>.map (·.2)
  let operatorImage := match imageChoice cfg spec with
    | .ok (chosen, fromOperator) => fromOperator && chosen == image
    | .error _ => false
  let byImage := if !operatorImage then none else
    match cfg.imageSeccompProfiles.find? (·.1 == image) with
    | some (_, p) => some p
    | none =>
      let prefixes := cfg.imageSeccompProfiles.filter fun (k, _) =>
        k.endsWith "/" && image.startsWith k
      let longest : Option (String × SeccompProfile) :=
        prefixes.foldl (init := none) fun best (k, p) =>
          match best with
          | some (bk, _) => if k.length > bk.length then some (k, p) else best
          | none         => some (k, p)
      longest.map (·.2)
  (byRepo <|> byImage).getD cfg.seccompProfile

/-- The agent container's `securityContext`: no privilege escalation (`setuid` binaries such as
    `sudo` do nothing), no capabilities, and the seccomp profile `seccompFor` chose — the runtime's
    default unless the operator configured another. The first two hold whatever the profile is: a
    profile that allows user namespaces lets a process create one, not gain anything outside it.
    It names no uid: the image's own `USER` decides that (`docs/kubernetes.md`), and a uid the
    image does not know breaks toolchains that look themselves up. -/
def agentSecurityContext (seccomp : SeccompProfile := .runtimeDefault) : Json := Json.mkObj [
  ("allowPrivilegeEscalation", .bool false),
  ("capabilities", Json.mkObj [("drop", .arr #[.str "ALL"])]),
  ("seccompProfile", seccomp.toJson)]

/-- The pod manifest for a task. -/
def podManifest (cfg : Config) (spec : SessionSpec) (podName image : String)
    (staged : Array StagedPath) (workspaceClaim : Option String := none) : Json :=
  -- Every directory the agent works in has to be the agent's own, mount point included: git refuses
  -- a work tree whose top-level directory another user owns, and the kubelet creates every mount
  -- point as root. So the checkout is never a mount point itself. It is a directory the agent
  -- creates (see `openSession`) inside one: inside the claim's root with task volumes, where
  -- `$HOME` lives too, and otherwise inside an `emptyDir` mounted on the directory above it.
  -- The directory above the checkout, unless that is `/` (mounting over the root filesystem is not
  -- an option): there the checkout itself is the mount point, and a root-owned one.
  let parentOf (p : String) : String :=
    match (System.FilePath.mk p).parent.map (·.toString) with
    | some q => if q == "/" || q.isEmpty then p else q
    | none   => p
  -- Where each staged path's `emptyDir` goes, if it gets one. A file goes into one on the directory
  -- above it, the way the checkout does; two files in one directory share the first one's, since
  -- a pod with two volumes on one mount path is refused.
  let wanted : Array (Option String) := staged.map fun st =>
    if st.isWorkspace then
      if workspaceClaim.isSome then none else some (parentOf st.podPath)
    else if st.isFile then some (parentOf st.podPath)
    else some st.podPath
  let mountAt : Array (Option String) := wanted.mapIdx fun i w =>
    w.bind fun p =>
      if (wanted.extract 0 i).any (· == some p) then none else some p
  let stageMounts : Array Json := (mountAt.mapIdx fun i m =>
    m.map fun p => Json.mkObj [("name", .str (stageVolumeName i)), ("mountPath", .str p)])
    |>.filterMap id
  let stageVolumes : Array Json := (mountAt.mapIdx fun i m =>
    m.map fun _ => Json.mkObj [("name", .str (stageVolumeName i)), ("emptyDir", Json.mkObj [])])
    |>.filterMap id
  -- The claim, mounted whole: the checkout and `$HOME` are directories in it, made by the agent.
  -- Without one, `$HOME` is a scratch `emptyDir` of its own.
  let (homeVolumes, homeMounts) := match workspaceClaim, cfg.taskVolumes with
    | some claim, some tv =>
      (#[Json.mkObj [("name", .str workspaceVolumeName),
          ("persistentVolumeClaim", Json.mkObj [("claimName", .str claim)])]],
       #[Json.mkObj [("name", .str workspaceVolumeName), ("mountPath", .str tv.mountPath)]])
    | _, _ =>
      (#[Json.mkObj [("name", .str "home"), ("emptyDir", Json.mkObj [])]],
       #[Json.mkObj [("name", .str "home"), ("mountPath", .str cfg.homePath)]])
  let volumes : Array Json :=
    stageVolumes
      ++ #[Json.mkObj [("name", .str "control"), ("emptyDir", Json.mkObj [])]] ++ homeVolumes
      ++ cfg.extraVolumes
  let mounts : Array Json :=
    stageMounts
      ++ #[Json.mkObj [("name", .str "control"), ("mountPath", .str controlPath)]] ++ homeMounts
      ++ cfg.extraMounts
  -- `HOME` is set here rather than passed through: the image's idea of home is not orchestra's,
  -- and every home-relative path the agent backend declared was resolved against `homePath`.
  -- Nothing else is set on the pod. Credentials reach each command through a file (see
  -- `envFilePath`), because a pod's spec is readable by anything that can list pods.
  --
  -- The working directory is the control directory, not the checkout: a container runtime creates
  -- a missing working directory itself, as root, which is exactly the ownership this avoids. Every
  -- command `cd`s to the checkout anyway (`runnerScript`).
  let container := Json.mkObj ([
    ("name", .str "agent"),
    ("image", .str image),
    ("command", .arr #[.str "/bin/sh", .str "-c", .str idleScript]),
    ("workingDir", .str controlPath),
    ("securityContext", agentSecurityContext (seccompFor cfg spec image)),
    ("env", .arr #[Json.mkObj [("name", .str "HOME"), ("value", .str cfg.homePath)]]),
    ("volumeMounts", .arr mounts)
  ] ++ (match cfg.imagePullPolicy with
        | some p => [("imagePullPolicy", Json.str p)] | none => [])
     ++ (match resourcesFor cfg spec with | some r => [("resources", r)] | none => []))
  -- A claim's root is whatever its storage class makes it: k3s's `local-path` hands out a
  -- world-writable directory, a block-backed class an ext4 root that only root may write. The agent
  -- has to create `work` and `home` in it as its own user, so a root init container opens the
  -- root up first — sticky, like `/tmp`, so no agent could remove what another made. It needs no
  -- uid to be named; only the claim, and only once per pod.
  let initContainers : List (String × Json) := match workspaceClaim, cfg.taskVolumes with
    | some _, some tv =>
      [("initContainers", .arr #[Json.mkObj ([
        ("name", .str "open-workspace"),
        ("image", .str image),
        ("command", .arr #[.str "/bin/sh", .str "-c", .str s!"chmod 1777 {shellEscape tv.mountPath}"]),
        -- Always the runtime's default profile: this runs one `chmod` as root, and nothing in
        -- it needs a namespace.
        ("securityContext", Json.mkObj [("runAsUser", .num 0),
          ("allowPrivilegeEscalation", .bool false),
          ("seccompProfile", Json.mkObj [("type", .str "RuntimeDefault")])]),
        ("volumeMounts", .arr #[Json.mkObj [("name", .str workspaceVolumeName),
                                            ("mountPath", .str tv.mountPath)]])
      ] ++ (match cfg.imagePullPolicy with
            | some p => [("imagePullPolicy", Json.str p)] | none => []))])]
    | _, _ => []
  -- A resident's pod has no deadline: warm sleep keeps it for hours on purpose, and it is
  -- deleted when the resident goes cold rather than when a clock runs out.
  let deadline : List (String × Json) :=
    if spec.resident.isSome then [] else [("activeDeadlineSeconds", .num cfg.deadlineSeconds)]
  let podSpec := Json.mkObj ([
    ("restartPolicy", .str "Never")] ++ deadline ++ [
    -- No API credentials for the agent unless the operator named a service account for it: the
    -- namespace's default one is not orchestra's to hand to a task.
    ("automountServiceAccountToken", .bool cfg.serviceAccount.isSome),
    ("containers", .arr #[container]),
    ("volumes", .arr volumes)
  ] ++ initContainers ++ (match cfg.serviceAccount with
        | some sa => [("serviceAccountName", Json.str sa)] | none => [])
     ++ (match nodeSelectorFor cfg spec with | some n => [("nodeSelector", n)] | none => [])
     ++ (if cfg.imagePullSecrets.isEmpty then [] else
          [("imagePullSecrets", .arr (cfg.imagePullSecrets.map fun n =>
            Json.mkObj [("name", .str n)]))]))
  Json.mkObj [
    ("apiVersion", .str "v1"),
    ("kind", .str "Pod"),
    ("metadata", Json.mkObj ([
      ("name", .str podName),
      ("namespace", .str cfg.ns),
      ("labels", Json.mkObj ([
        ("app.kubernetes.io/managed-by", .str "orchestra"),
        (instanceLabel, .str cfg.inst),
        ("orchestra.dev/task", .str (labelValue spec.label))]
        -- A label value cannot hold a `/`, so `owner/name` is written the way Kubernetes writes
        -- its own two-part names.
        ++ (match spec.repo with
            | some r => [("orchestra.dev/repo", Json.str (r.replace "/" "."))]
            | none   => [])))]
      ++ (match memoryAnnotationValue staged with
          | some v => [("annotations", Json.mkObj [(memoryAnnotation, .str v)])]
          | none   => []))),
    ("spec", podSpec)]

/-- `tar` flags for the excluded paths, in the order they were configured. -/
def excludeArgs (cfg : Config) : Array String :=
  cfg.excludes.flatMap fun p => #["--exclude", p]

/-- What a memory merge leaves behind when it is cut off — a daemon killed half way through
    (`syncOutReporting`, `installByRename`): the pod's tree unpacked beside the host directory
    (`{dir}.orchestra-incoming-{tag}`), the archive it came in (`{dir}.orchestra-{tag}.tar`), and a
    copy on its way into place (`{file}.orchestra-new-{tag}`), each `tag` eight lowercase hex digits
    (`randomHex 4`). The last is written inside the memory tree, and would be carried into every
    pod staged from it; and a pod's tree may hold any of them, which must not come back. As
    `tar --exclude` globs, of exactly those forms. -/
def mergeLeftoverPatterns : Array String :=
  let hex := String.join (List.replicate 8 "[0-9a-f]")
  #[s!"*.orchestra-incoming-{hex}", s!"*.orchestra-{hex}.tar", s!"*.orchestra-new-{hex}"]

/-- `mergeLeftoverPatterns` as `tar` flags: never carried in either direction. -/
def mergeLeftoverExcludeArgs : Array String :=
  mergeLeftoverPatterns.flatMap fun p => #["--exclude", p]

/-- Whether `s` is a merge's tag: eight lowercase hex digits. -/
private def isMergeTag (s : String) : Bool :=
  s.length == 8 && s.all fun c => c.isDigit || ('a' ≤ c && c ≤ 'f')

/-- Whether `name` is `{stem}{part}{tag}{suffix}` for a non-empty `stem` and a merge tag. -/
private def isTagged (name part suffix : String) : Bool :=
  if !name.endsWith suffix then false
  else
    let body := (name.dropEnd suffix.length).toString
    body.length > part.length + 8
      && isMergeTag (body.drop (body.length - 8)).toString
      && ((body.dropEnd 8).toString).endsWith part

/-- Whether `name` is exactly one of the forms `mergeLeftoverPatterns` names. -/
def isMergeLeftover (name : String) : Bool :=
  isTagged name ".orchestra-incoming-" "" || isTagged name ".orchestra-" ".tar"
    || isTagged name ".orchestra-new-" ""

/-- Whether `path` is a directory `isMemoryDir` accepts, read without following a link. -/
private def isMemoryDirAt (isMemoryDir : System.FilePath → Bool) (path : System.FilePath) :
    IO Bool := do
  return isMemoryDir path && (← Utils.pathKind path) == some .dir

/-- Remove every `isMergeLeftover` under `dir`, following no link, except a directory
    `isMemoryDir` accepts; answers what went. -/
private partial def removeMergeLeftoversUnder (dir : System.FilePath)
    (isMemoryDir : System.FilePath → Bool) : IO (Array System.FilePath) := do
  let mut gone := #[]
  for e in ← dir.readDir do
    if ← isMemoryDirAt isMemoryDir e.path then continue
    if isMergeLeftover e.fileName then
      Utils.removeTree e.path
      gone := gone.push e.path
    else if (← Utils.pathKind e.path) == some .dir then
      gone := gone ++ (← removeMergeLeftoversUnder e.path isMemoryDir)
  return gone

/-- Remove what memory merges cut off half way left (`mergeLeftoverPatterns`) beside and under
    `dir`, one of the daemon's memory directories, holding the `flock` on it that a merge into it
    holds (`syncOutReporting`). For the daemon's start, before any merge of its own. Never removes
    a directory `isMemoryDir` accepts: a repository's name may contain dots, so a sibling
    repository's memory directory can be spelt like a leftover. Which also means that what is
    unpacked beside a repository's memory directory stays, as a directory no merge reads; the
    archive, a file, still goes. Answers what it removed. -/
def removeMergeLeftovers (dir : System.FilePath) (isMemoryDir : System.FilePath → Bool) :
    IO (Array System.FilePath) := do
  unless (← Utils.pathKind dir) == some .dir do return #[]
  let h ← IO.FS.Handle.mk dir .read
  h.lock
  try
    let mut gone := #[]
    if let (some parent, some name) := (dir.parent, dir.fileName) then
      for e in ← parent.readDir do
        -- `{name}{pre}{tag}{suf}`, exactly.
        let f := e.fileName
        let tagged (pre suf : String) := f.startsWith s!"{name}{pre}" && f.endsWith suf
          && f.length == name.length + pre.length + 8 + suf.length
          && isMergeTag ((f.drop (name.length + pre.length)).take 8).toString
        let beside := tagged ".orchestra-incoming-" "" || tagged ".orchestra-" ".tar"
        if beside && !(← isMemoryDirAt isMemoryDir e.path) then
          Utils.removeTree e.path
          gone := gone.push e.path
    return gone ++ (← removeMergeLeftoversUnder dir isMemoryDir)
  finally
    h.unlock

/-- Where the environment for the command called `name` in a session is written inside the pod:
    the run id, for a detached run (`Exec.Runner`), so each run has a file of its own. -/
def envFilePath (name : String) : String := s!"{controlPath}/env-{name}"

/-- A command's environment as a file to be sourced.

    A file rather than `kubectl exec -- env K=V ...` or an exported prefix, because the
    installation token and the agent's API key are in here: a command line is visible in the
    cluster's audit log and to anything reading `/proc` in the pod. Quoted with `shellEscape`, so a
    value containing a quote or a newline cannot end the assignment early. -/
def envFileContents (env : Array (String × String)) : String :=
  String.join (env.toList.map fun (k, v) => s!"export {k}={shellEscape v}\n")

/-- Where a running agent records its process id in the pod. -/
def agentPidPath : String := s!"{controlPath}/agent.pid"

/-- The shell a command runs under in the pod: source the environment, go to the checkout, and
    become the command — `exec`, so that the process the pod holds is the command itself and not a
    shell wrapping it.

    `guard` is for the agent, and for nothing else. A `kubectl exec` connection can die without the
    process at the far end dying with it — the kubelet does not kill it, and the daemon cannot tell
    that from the agent having exited. The next attempt would then start a second agent in the same
    checkout as the first, both editing it. So each agent records its process id and shoots
    whatever the last one left behind, which costs nothing when there is nothing there. -/
def runnerScript (envFile : String) (workdir : String) (guard : Bool := false) : String :=
  let guardLines :=
    if guard then
      s!"if [ -f {agentPidPath} ]; then kill -9 \"$(cat {agentPidPath} 2>/dev/null)\" 2>/dev/null || true; fi\necho $$ > {agentPidPath}\n"
    else ""
  -- `$HOME/.local/bin` on `PATH`: the image puts its own home's there, but `HOME` here is
  -- `homePath` — on a task volume, not the image's — and that is where kleis's setup installs a
  -- client such as `kleis-mail`.
  let pathLine := "case \":$PATH:\" in *\":$HOME/.local/bin:\"*) ;; *) PATH=\"$HOME/.local/bin:$PATH\"; export PATH ;; esac\n"
  s!". {envFile}\n{pathLine}cd {shellEscape workdir}\n{guardLines}exec \"$@\"\n"

/-! ## Talking to the cluster -/

/-- The exit code of a call that was killed for its time (`runBounded`), as `timeout(1)` has it. -/
def timedOutCode : UInt32 := 124

/-- Run `cmd` to its end, for at most `seconds` when given, and collect what it said. In a process
    group of its own, so that one still running at the end is killed with everything it started —
    a shell's whole pipeline, not the shell alone — and answers `timedOutCode`, with a standard
    error that says so. `input`, when given, is its standard input; otherwise it reads none.

    One that exited 0 as its time ran out succeeded, and says so: the kill came too late to undo
    anything, and answering `timedOutCode` would have its caller undo it (`openSession` deletes a
    pod whose create timed out). -/
def runBounded (cmd : String) (args : Array String) (seconds : Option Nat)
    (input : Option String := none) : IO (UInt32 × String × String) := do
  let out ← Process.runProcessIO
    { cmd, args, setsid := true, stdin := if input.isSome then .piped else .null }
    (input.getD "") (seconds.map (· * 1000))
  if out.timedOut && out.exitCode != 0 then
    let said := out.stderr.trimAscii.toString
    return (timedOutCode, out.stdout, s!"{said}{if said.isEmpty then "" else "\n"}\
did not finish within {seconds.getD 0}s; killed")
  return (out.exitCode, out.stdout, out.stderr)

/-- Run `kubectl` and collect what it said. For at most `cfg.kubectlTimeoutSeconds`, and `extra`
    seconds more for a call that waits by design (its own `--timeout`): see
    `Config.kubectlTimeoutSeconds`. -/
private def kube (cfg : Config) (args : Array String) (extra : Nat := 0) :
    IO (UInt32 × String × String) :=
  runBounded cfg.kubectl (#["-n", cfg.ns] ++ args) (some (cfg.kubectlTimeoutSeconds + extra))

/-- Run a shell pipeline, for the places one is genuinely needed: `tar` into `kubectl exec` and
    back out again. Every interpolated path goes through `shellEscape`. For at most `seconds`
    when given (`runBounded`). -/
private def shell (script : String) (seconds : Option Nat := none) :
    IO (UInt32 × String × String) :=
  runBounded "/bin/sh" #["-c", script] seconds

/-- Whether `kubectl` failed for its connection rather than for what ran in the pod: the API
    server could not reach the node's kubelet (`error dialing backend`), the stream could not be
    set up (`unable to upgrade connection`) or broke (`: EOF`, a reset, an HTTP/2 `GOAWAY`), the API
    server was not there to answer (`503`, a deadline), or the call stalled and was killed
    (`runBounded`). Each is the network's, and a second attempt can go through; a pod or a container
    that is not there is not, though it can come with the same words
    (`unable to upgrade connection: container not found`), and neither is anything a command in
    the pod said — `tar: Unexpected EOF in archive` included, which is a `tar` reading a cut
    stream, and says nothing about why it was cut. Go's own `EOF` is matched as the end of an error
    (`: EOF`) or as `unexpected EOF`, which `tar`'s capital `Unexpected` is not. -/
def connectionFailure (err : String) : Bool :=
  let refusals := ["not found", "NotFound", "Forbidden", "forbidden"]
  let markers := ["error dialing backend", "unable to upgrade connection", ": EOF",
    "unexpected EOF", "connection reset by peer", "connection refused", "connection timed out",
    "i/o timeout", "TLS handshake timeout", "http2: client connection lost", "GOAWAY",
    "use of closed network connection", "context deadline exceeded", "Service Unavailable",
    "ServiceUnavailable", "the server is currently unable to handle the request",
    "did not finish within"]
  !refusals.any (err.contains ·) && markers.any (err.contains ·)

/-- How many times a write into the pod is tried when its connection fails. -/
def connectionAttempts : Nat := 3

/-- Run `attempt`, a write into the pod that can be repeated, and run it again while it fails
    for its connection (`connectionFailure`): up to `connectionAttempts` times in all, after
    `cfg.connectionRetryMs` and then twice that. `attempt` is told which attempt it is, from 1, for
    `supersedeScript`. What the last attempt answered is the answer, so a write that never gets
    through fails with the connection's error, and one that fails for a real reason fails at once
    with its own. `what` names the write in the log. -/
def retryOnConnection (cfg : Config) (what : String)
    (attempt : Nat → IO (UInt32 × String × String)) : IO (UInt32 × String × String) := do
  let mut result ← attempt 1
  for i in [1:connectionAttempts] do
    if result.1 == 0 || !connectionFailure result.2.2 then return result
    let waitMs := cfg.connectionRetryMs * 2 ^ (i - 1)
    IO.eprintln s!"  [k8s] {what}: the connection to the pod failed; trying again in \
{waitMs} ms ({i + 1} of {connectionAttempts}): {result.2.2.trimAscii}"
    IO.sleep (UInt32.ofNat waitMs)
    result ← attempt (i + 1)
  return result

/-- What each attempt of a repeatable write runs in the pod, in front of the write itself:
    `sh -c supersedeScript orchestra <dir> <key> <n> <command...>`, for attempt `n` of the write
    called `key`, with its markers in `dir` (`Config.markerDir`).

    Killing the local `kubectl` of an attempt that stalled does not stop what it started in the
    pod. A stream that stalled can still deliver the rest of its input once the next attempt has
    written everything — and a `tar` that goes on then unlinks the files that attempt wrote and
    leaves the last one it reaches cut off where its stream ends. So every attempt writes its
    process id to `<dir>/.write-<key>.<n>` before it starts, and then:

    - gives up, without writing anything, if a later attempt's marker is there;
    - otherwise kills each earlier attempt's process and waits (up to ten seconds) for it to be
      gone, and only then runs the write, `exec`'d so that its process id is the one in its
      marker.

    Whatever order two attempts' scripts run in, the earlier one never writes after the later one
    has begun: each writes its marker before it looks for the other's, so of two that overlap the
    later one sees the earlier's marker and kills it, or the earlier one sees the later's and stops.
    -/
def supersedeScript : String := "\n".intercalate [
  "m=$1/.write-$2; n=$3; shift 3",
  "echo $$ > \"$m.$n\"",
  "for f in \"$m\".*; do",
  "  [ -e \"$f\" ] || continue",
  "  if [ \"${f##*.}\" -gt \"$n\" ]; then echo \"superseded by attempt ${f##*.}\" >&2; exit 75; fi",
  "done",
  "for f in \"$m\".*; do",
  "  [ -e \"$f\" ] || continue",
  "  [ \"${f##*.}\" -lt \"$n\" ] || continue",
  "  p=$(cat \"$f\" 2>/dev/null); rm -f \"$f\"",
  "  [ -n \"$p\" ] || continue",
  "  kill -9 \"$p\" 2>/dev/null",
  "  i=0",
  "  while kill -0 \"$p\" 2>/dev/null && [ $i -lt 100 ]; do sleep 0.1; i=$((i + 1)); done",
  "done",
  "exec \"$@\""]

/-- The arguments that run `command` in the pod as attempt `n` of the write `key`
    (`supersedeScript`). -/
def supersededArgs (cfg : Config) (key : String) (n : Nat) (command : Array String) :
    Array String :=
  #["/bin/sh", "-c", supersedeScript, "orchestra", cfg.markerDir, key, toString n] ++ command

/-- `supersededArgs` as words of a shell command line on this machine. -/
def supersededLine (cfg : Config) (key : String) (n : Nat) (command : Array String) : String :=
  String.intercalate " " ((supersededArgs cfg key n command).toList.map shellEscape)

/-- What one entry of a copy costs on top of its contents, in bytes: its `tar` header, and the
    creating, writing and closing of a file at the far end, which for many small files is most of
    the time a copy takes. -/
def entryCostBytes : Nat := 1024

/-- How long a copy of `bytes` in `entries` files, directories and links into the pod may take:
    `kubectlTimeoutSeconds`, and the bytes with `entryCostBytes` for each entry at
    `copyBytesPerSecond`. -/
def copyBoundSeconds (cfg : Config) (bytes : Nat) (entries : Nat := 1) : Nat :=
  cfg.kubectlTimeoutSeconds + (bytes + entries * entryCostBytes) / max 1 cfg.copyBytesPerSecond

/-- The bytes in the regular files under `root`, and the number of entries (files, directories,
    links), following no link, leaving out an entry whose name, or path from `root` as `./name`,
    is in `skip`. What `stageIn` is about to copy, near enough for a bound: an exclude that is a
    glob rather than a name is not matched here, and what it leaves out is counted; a directory
    that cannot be read counts for nothing, and is the copy's to fail on. -/
partial def treeSize (root : System.FilePath) (skip : Array String) (rel : String := ".") :
    IO (Nat × Nat) := do
  let mut bytes := 0
  let mut entries := 0
  for e in ← (try root.readDir catch _ => pure #[]) do
    let r := s!"{rel}/{e.fileName}"
    if skip.contains e.fileName || skip.contains r then continue
    entries := entries + 1
    match ← e.path.symlinkMetadata.toBaseIO with
    | .ok md =>
      match md.type with
      | .dir =>
        let (b, n) ← treeSize e.path skip r
        bytes := bytes + b
        entries := entries + n
      | .file => bytes := bytes + md.byteSize.toNat
      | _ => pure ()
    | .error _ => pure ()
  return (bytes, entries)

/-- The `kubectl exec` argument vector for running `command` with `args` in the pod.

    `-i -t` only for an interactive session, where a terminal is the point; a queued run wants the
    opposite, since `kubectl exec` merges stdout and stderr as soon as there is a TTY and orchestra
    reads the two for different things. -/
def execArgs (cfg : Config) (podName : String) (interactive : Bool)
    (script : String) (command : String) (args : Array String)
    (stdinOpen : Bool := false) : Array String :=
  let flags := (if stdinOpen || interactive then #["-i"] else #[]) ++
               (if interactive then #["-t"] else #[])
  #["-n", cfg.ns, "exec"] ++ flags
    ++ #[podName, "--", "/bin/sh", "-c", script, "orchestra", command] ++ args

/-- `tar` flags for every extraction that happens *inside* the pod.

    The agent does not run as root there — it cannot, since the CLIs refuse
    `--dangerously-skip-permissions` under uid 0, and the pod's `securityContext` names no uid for
    orchestra to say otherwise with. So the user extracting owns neither the mount points nor the
    archive's recorded ownership, and plain `tar -x` fails on the first of the three:

      * `--no-overwrite-dir` leaves the metadata of directories that already exist alone. Without
        it the archive's own `./` entry makes `tar` try to `chmod` and `utime` the mount point,
        which belongs to root, and the whole extraction fails there.
      * `--no-same-owner` and `--no-same-permissions` are what an unprivileged `tar` does by
        default; named anyway, because it is the *daemon's* `tar` on the other side of the pipe
        that decides what is recorded, and this end should not depend on who runs it. -/
def extractFlags : String := "--no-overwrite-dir --no-same-owner --no-same-permissions"

/-- The staged paths that sit strictly inside `hostPath`, as names relative to it (`./name`).

    A task granted `memory: both` is granted two memory directories, and the project one lives
    *inside* the global one (`<data>/memory` and `<data>/memory/<project>`, see
    `TaskRunner.resolveMemoryDirs`). Each staged path becomes an `emptyDir` of its own, so in the
    pod the second mount point sits inside the first — and the kubelet creates it root-owned and
    world-writable, like every other one.

    That is what makes the outer copy fail. `--no-overwrite-dir` preserves the metadata of
    directories that already exist: `tar` records the mount point's mode before extracting and
    `chmod`s it back afterwards, which the unprivileged user extracting does not own and may not
    do. The flag that protects the extraction root breaks on a mount point *below* it:

      tar: ./<project>: Cannot change mode to rwxrwxrwx: Operation not permitted

    So the inner path is left out of the outer archive. Nothing is lost by it: the nested path is
    staged in its own right, into the mount that is its actual home, and copying it twice was only
    ever writing the same bytes through a second door. -/
def nestedUnder (hostPath : String) (paths : Array String) : Array String :=
  let root := if hostPath.endsWith "/" then (hostPath.dropEnd 1).toString else hostPath
  paths.filterMap fun p =>
    if p.startsWith (root ++ "/") then some ("." ++ p.drop root.length) else none

/-- Create a directory in the pod, and everything above it. Tried again when the connection
    fails: `mkdir -p` of what is there already is nothing. -/
def mkdirInPod (cfg : Config) (podName dir : String) : IO Unit := do
  let (code, _, err) ← retryOnConnection cfg s!"creating {dir} in pod {podName}"
    fun _ => kube cfg #["exec", podName, "--", "mkdir", "-p", dir]
  if code != 0 then
    throw (IO.userError s!"kubernetes: could not create {dir} in the pod: {err.trimAscii}")

/-- The `tar` pattern for every `alternates` file of a repository in a staged tree, at any depth
    (an unanchored `--exclude` matches after any `/`). No staged tree carries one into a pod: a
    seed exported from a pod, a memory directory or a plugin directory may hold a repository an
    agent made, and its `alternates` could name any object store on this machine. The one store a
    workspace checkout borrows is copied in by `stageIn` instead, from the path the daemon names.
    The pattern matches by path, not by what the file is: a file a repository's tree holds at
    `objects/info/alternates` (at any depth of the work tree too) is left out of the pod as well. -/
def alternatesPattern : String := "objects/info/alternates"

/-- The object store the workspace checkout at `hostPath` borrows, checked against `expected`: the
    one the daemon named when it made the checkout (`Exec.SessionSpec.borrowedObjects`). A per-task
    checkout is cloned `--shared` from the cache clone (`Repo.ensureTaskCheckout`), and the cache's
    path means nothing in the pod, so its objects are copied in.

    The path copied is `expected`, never one read from the file: the file only has to agree with
    it. Every entry in it must be exactly `expected`; anything else — an entry when none is
    expected, another path, the same store by another spelling — fails the staging, rather than
    leaving the pod a repository that names objects it does not have. A file that is not a regular
    file (a link, a directory) fails it too. -/
def borrowedObjectDirs (hostPath : System.FilePath) (expected : Option System.FilePath) :
    IO (Array System.FilePath) := do
  let file := hostPath / ".git" / "objects" / "info" / "alternates"
  match ← Utils.pathKind file with
  | none => return #[]
  | some .file => pure ()
  | some _ => throw (IO.userError s!"kubernetes: {file} is not a regular file; refusing to stage \
the checkout")
  let entries := ((← IO.FS.readFile file).splitOn "\n").map (·.trimAscii.toString)
    |>.filter fun e => !e.isEmpty && !e.startsWith "#"
  if entries.isEmpty then return #[]
  let some exp := expected
    | throw (IO.userError s!"kubernetes: {file} names {String.intercalate ", " entries}, and the \
checkout was not made to borrow any object store; refusing to stage it")
  for e in entries do
    unless e == exp.toString do
      throw (IO.userError s!"kubernetes: {file} names {e}, not the object store the checkout was \
made to borrow ({exp}); refusing to stage it")
  unless (← Utils.pathKind exp) == some .dir do
    throw (IO.userError s!"kubernetes: the object store the checkout borrows, {exp}, is not a \
directory; refusing to stage it")
  return #[exp]

/-- Copy a directory into the pod. Skipped, not failed, when the source is not there: an agent
    backend may declare a plugin directory this machine does not have, exactly as with landrun.

    The archive holds the directory's *entries*, not the directory. `tar -cf - .` would record a
    `./` member, and restoring that member means `chmod` and `utime` on the extraction root — which
    here is a mount point owned by root, under a `tar` that is not root, so the whole extraction
    fails on the first thing it does. Nothing wants that member: the mount point already exists,
    and its mode is the kubelet's business rather than the daemon's.

    The workspace checkout (`workspace`) may borrow objects: `borrow` is the object store the
    daemon made it borrow, and `borrowedObjectDirs` checks its `alternates` against it. That store
    is copied in first, into its `.git/objects` in the pod: the pod's repository holds every object
    itself, as a copied checkout's would, while the daemon's disk holds them once. No other
    staged tree has its `alternates` read, and none — the workspace included — carries an
    `alternates` file into the pod (`alternatesPattern`). `excludes` (the configured ones) are not
    applied to the borrowed objects, which are git's. -/
partial def stageIn (cfg : Config) (podName hostPath podPath : String)
    (alsoStaged : Array String := #[]) (memory : Bool := false) (objects : Bool := false)
    (workspace : Bool := false) (borrow : Option System.FilePath := none) :
    IO Unit := do
  unless ← System.FilePath.pathExists (System.FilePath.mk hostPath) do return ()
  -- An empty directory has no entries to list, and `tar` refuses to create an empty archive.
  -- There is also nothing to carry: the mount point is already there.
  if (← (System.FilePath.mk hostPath).readDir).isEmpty then return ()
  let borrowed ← if workspace then borrowedObjectDirs (System.FilePath.mk hostPath) borrow
    else pure #[]
  unless borrowed.isEmpty do
    let into := s!"{podPath}/.git/objects"
    mkdirInPod cfg podName into
    for dir in borrowed do
      stageIn cfg podName dir.toString into (objects := true)
  -- The configured excludes, plus any staged path nested under this one: see `nestedUnder`. And,
  -- for a memory directory, what a cut-off merge left in it; a checkout's own files are its own.
  -- Every repository's `alternates` is left out, and a borrowed object store's own
  -- `info/alternates`, if it has one, as well: the pod's repositories are to borrow nothing.
  let nested := (nestedUnder hostPath alsoStaged).flatMap fun n => #["--exclude", shellEscape n]
  let leftovers := if memory then mergeLeftoverExcludeArgs.map shellEscape else #[]
  let unborrow := if objects then #["--exclude", "./info/alternates"]
    else #["--exclude", alternatesPattern]
  let configured := if objects then #[] else excludeArgs cfg
  let excludes := String.intercalate " " (configured ++ leftovers ++ nested ++ unborrow).toList
  -- `--exclude` before `-T`, not after: it applies only to names that come after it on the
  -- command line, so the other order silently carries everything `excludes` names. The POSIX
  -- format keeps modification times to the nanosecond, which the memory merge compares on the
  -- way back (`syncOutReporting`); the default format cuts them to the second.
  let key ← randomHex 6
  let script (n : Nat) := s!"cd {shellEscape hostPath} && \
find . -mindepth 1 -maxdepth 1 -print0 | \
tar {excludes} --null -T - --format=posix -cf - | \
{shellEscape cfg.kubectl} -n {shellEscape cfg.ns} exec -i {shellEscape podName} -- \
{supersededLine cfg key n #["tar", "-C", podPath]} \
{extractFlags} -xf -"
  -- Bounded by its size, and tried again when the connection fails. Extracting the same archive
  -- into the same directory again writes every file of it again, over whatever half of it the
  -- attempt before left, and adds nothing else — once that attempt's `tar` in the pod is stopped,
  -- which `supersedeScript` sees to: one left running could go on after this one, over its files.
  let (bytes, entries) ← treeSize (System.FilePath.mk hostPath)
    ((if objects then #[] else cfg.excludes) ++ nestedUnder hostPath alsoStaged)
  let seconds := copyBoundSeconds cfg bytes entries
  let (code, _, err) ← retryOnConnection cfg s!"copying {hostPath} into pod {podName}"
    fun n => shell (script n) seconds
  if code != 0 then
    throw (IO.userError s!"kubernetes: could not copy {hostPath} into the pod: {err.trimAscii}")

/-- Write a small file into the pod, without it ever appearing on a command line. Tried again when
    the connection fails: the file is written whole each time, once the attempt before is stopped
    in the pod (`supersedeScript`). -/
def putFile (cfg : Config) (podName path contents : String) : IO Unit := do
  let dir := System.FilePath.mk s!"/tmp/orchestra-k8s-{← randomHex 8}"
  IO.FS.createDirAll dir
  -- Narrowed before anything is written: what goes through here is an environment file, and the
  -- installation token is in it.
  let _ ← IO.Process.output { cmd := "chmod", args := #["700", dir.toString] }
  let name := (System.FilePath.mk path).fileName.getD "file"
  IO.FS.writeFile (dir / name) contents
  let podDir := (System.FilePath.mk path).parent.map (·.toString) |>.getD "/"
  let key ← randomHex 6
  let script (n : Nat) := s!"tar -C {shellEscape dir.toString} -cf - {shellEscape name} | \
{shellEscape cfg.kubectl} -n {shellEscape cfg.ns} exec -i {shellEscape podName} -- \
{supersededLine cfg key n #["tar", "-C", podDir]} \
{extractFlags} -xf -"
  let (code, _, err) ← try
      retryOnConnection cfg s!"writing {path} in pod {podName}"
        fun n => shell (script n) (copyBoundSeconds cfg contents.utf8ByteSize)
    finally
      try IO.FS.removeDirAll dir catch _ => pure ()
  if code != 0 then
    throw (IO.userError s!"kubernetes: could not write {path} in the pod: {err.trimAscii}")

/-- Carry one path into a pod that is already running, whether it is a file or a directory.

    `stageIn` handles the directories the session was opened with, all of which exist by the time
    the pod does and all of which are mounted, so their mount point is already there. This is for
    what arrives afterwards — the agent's MCP configuration, which is often a single file under a
    directory the image never had a reason to create — so the destination is made first. -/
private def stagePath (cfg : Config) (podName hostPath podPath : String) : IO Unit := do
  let host := System.FilePath.mk hostPath
  -- Missing is not an error, on the same terms as `stageIn`: an agent backend can declare a path
  -- it only writes under some conditions.
  unless ← host.pathExists do return ()
  if ← host.isDir then
    mkdirInPod cfg podName podPath
    stageIn cfg podName hostPath podPath
  else
    mkdirInPod cfg podName ((System.FilePath.mk podPath).parent.map (·.toString) |>.getD "/")
    putFile cfg podName podPath (← IO.FS.readFile host)

/-- The script `putHomeFile` runs in the pod: `Exec.writeUnderHome`, in `sh`. Takes the home, the
    relative path and the mode as `$1`–`$3` and the content on stdin; walks the path one directory
    at a time, refusing a link or a non-directory and creating what is missing, and then writes
    beside the destination and renames over it, so a link left at the destination is replaced
    rather than written through. A pod's home can carry what an earlier task in the chain left. -/
def putHomeFileScript : String := "\n".intercalate [
  "set -eu",
  "home=$1; rel=$2; mode=$3",
  "cur=$home; rest=$rel",
  "while :; do",
  "  case $rest in",
  "    */*) seg=${rest%%/*}; rest=${rest#*/}; cur=$cur/$seg",
  "         if [ -L \"$cur\" ]; then echo \"$cur is a symbolic link\" >&2; exit 3; fi",
  "         if [ ! -e \"$cur\" ]; then mkdir \"$cur\"",
  "         elif [ ! -d \"$cur\" ]; then echo \"$cur is not a directory\" >&2; exit 3; fi ;;",
  "    *) break ;;",
  "  esac",
  "done",
  "dest=$cur/$rest",
  "if [ -L \"$dest\" ]; then rm -f \"$dest\"; fi",
  "if [ -d \"$dest\" ]; then echo \"$dest is a directory\" >&2; exit 3; fi",
  "tmp=$(mktemp \"$cur/.orchestra-setup.XXXXXX\")",
  "cat > \"$tmp\"",
  "chmod \"$mode\" \"$tmp\"",
  "mv -f \"$tmp\" \"$dest\""]

/-- Write a file under the pod's home (`Session.putHomeFile`). The path is checked here as well as
    by the caller, since it is about to be handed to a shell in the pod.

    `kubectl` is run directly, with the content on its stdin, rather than through a shell on this
    machine: the path comes from kleis, and `shellEscape` quotes only the characters it lists — a
    `>` in a path left unquoted would be a redirection on the daemon's host. In the pod the path
    is `$2` of a fixed script, so it is never parsed as shell there either.

    Tried again when the connection fails: the script writes beside the destination and renames,
    so an attempt cut off half way leaves the destination as it was, or whole, and at worst a
    temporary file beside it. An attempt before is stopped in the pod first (`supersedeScript`):
    one that went on with the end of its input cut off would rename its half of the file over the
    whole one. -/
private def putHomeFileInPod (cfg : Config) (podName home rel mode content : String) : IO Unit := do
  if let some e := homePathError? rel then
    throw (IO.userError s!"kubernetes: refusing to write {e}")
  if (fileModeOf? mode).isNone then
    throw (IO.userError s!"kubernetes: refusing to write {rel}: '{mode}' is not a file mode")
  let key ← randomHex 6
  let args (n : Nat) := #["-n", cfg.ns, "exec", "-i", podName, "--"] ++
    supersededArgs cfg key n #["/bin/sh", "-c", putHomeFileScript, "orchestra", home, rel, mode]
  let (code, _, err) ← retryOnConnection cfg s!"writing ~/{rel} in pod {podName}"
    fun n => runBounded cfg.kubectl (args n) (some (copyBoundSeconds cfg content.utf8ByteSize))
      (input := some content)
  if code != 0 then
    throw (IO.userError s!"kubernetes: could not write ~/{rel} in the pod: {err.trimAscii}")

/-- The `tar` flag that leaves a checkout's own `.git` out of what the pod's `tar` sends: only the
    top-level one, which is the only one the daemon's git ever reads. A request to the pod's `tar`,
    which is the agent's to replace, so not what keeps `.git` out: `unpackFromPod` removes it. -/
def gitExcludeArgs : Array String := #["--exclude=./.git"]

/-- `unpackFromPod`, answering the links that make it refuse the tree rather than throwing for
    them (`dest` is removed all the same), for a caller that says so its own way. -/
def unpackFromPodChecked (archive dest : System.FilePath) (what : String)
    (dropGit : Bool := false) : IO (Array System.FilePath) := do
  Utils.removeTree dest
  IO.FS.createDirAll dest
  try
    let out ← IO.Process.output {
      cmd := "tar"
      args := #["-C", dest.toString, "--no-same-owner", "-xf", archive.toString] }
    unless out.exitCode == 0 do
      throw (IO.userError s!"unpacking {what}: {out.stderr.trimAscii}")
    -- `removeTree` follows no link: a `.git` that is one goes, and its target stays.
    if dropGit then Utils.removeTree (dest / ".git")
    let bad ← Utils.escapingSymlinks dest
    unless bad.isEmpty do Utils.removeTree dest
    return bad
  catch e =>
    try Utils.removeTree dest catch _ => pure ()
    throw e

/-- Unpack `archive`, a tree that came out of a pod, into `dest`, which is emptied first, and check
    what came out before anything uses it. With `dropGit`, a top-level `.git` is removed once it is
    unpacked — whichever way the archive spelt its members (`./.git/...`, `.git/...`,
    `././.git/...`, `.//.git/...`, `/.git/...`), which no list of `--exclude` patterns is sure to
    catch. A `.git` further down (a nested repository among the build output) stays.

    Everything in a pod is the agent's, `tar` included, so the archive is not trusted to be what
    `tar -cf` would make. It is unpacked into a fresh directory, never over a tree that is already
    there: GNU `tar` refuses members with `..` and strips a leading `/`, and holds back a symlink
    with an absolute or `..` target until everything else is out, so nothing in the archive is
    written outside `dest`. What it cannot refuse is a link that is *left behind* pointing outside —
    and the daemon's next write into the tree, or the next unpack merged over it, would follow
    that. So a tree holding a symlink that leads outside `dest`, or nowhere, is refused whole
    (`Utils.refuseEscapingSymlinks`), and `dest` removed. -/
def unpackFromPod (archive dest : System.FilePath) (what : String) (dropGit : Bool := false) :
    IO Unit := do
  let bad ← unpackFromPodChecked archive dest what dropGit
  unless bad.isEmpty do
    throw (.userError s!"{what} holds symlinks leading outside it, or nowhere: \
{bad.toList.map (·.toString)}; refusing to use it")

/-- Whether modification time `a` is later than `b`, to the nanosecond. -/
def mtimeNewer (a b : IO.FS.SystemTime) : Bool := compare a b == .gt

/-- Whether two regular files hold the same bytes. -/
private def sameContent (a b : System.FilePath) : IO Bool := do
  if (← a.symlinkMetadata).byteSize != (← b.symlinkMetadata).byteSize then return false
  return (← IO.FS.readBinFile a) == (← IO.FS.readBinFile b)

/-- Put `src` at `dst` in one step, replacing whatever non-directory is there without writing
    through it: a rename, so `dst` is at every moment either what it was or all of `src`, however
    the daemon is stopped, and a hard link or a symlink at `dst` is replaced rather than written
    into. `src` is on the same filesystem (`syncOutReporting` unpacks beside the host directory);
    if a rename is refused all the same for crossing filesystems (`EXDEV`), `src` is copied beside
    `dst` first, with its modification time, and that copy renamed over it — and removed again if
    that fails. Any other failure of the rename is thrown as it is. -/
private def installByRename (src dst : System.FilePath) : IO Unit := do
  match ← (IO.FS.rename src dst).toBaseIO with
  | .ok () => return
  -- `EXDEV` is 18 on Linux, which is where the daemon runs.
  | .error (.unsupportedOperation 18 _) => pure ()
  | .error e => throw e
  let tmp := System.FilePath.mk s!"{dst}.orchestra-new-{← randomHex 4}"
  let out ← IO.Process.output { cmd := "cp", args := #["-R", "-P",
    "--preserve=mode,timestamps", "--", src.toString, tmp.toString] }
  unless out.exitCode == 0 do
    try Utils.removeTree tmp catch _ => pure ()
    throw (IO.userError s!"could not put {dst} in place: {out.stderr.trimAscii}")
  match ← (IO.FS.rename tmp dst).toBaseIO with
  | .ok () => pure ()
  | .error e =>
    try Utils.removeTree tmp catch _ => pure ()
    throw e

/-- Remove everything under `root` that is neither a regular file, a directory nor a symlink — a
    FIFO, a socket, a device — following no link. None of them is memory, and a directory the
    merge renames into place whole (`mergeNewer`) would otherwise bring them along. -/
partial def dropSpecialFiles (root : System.FilePath) : IO Unit := do
  for e in ← root.readDir do
    match ← Utils.pathKind e.path with
    | some .dir => dropSpecialFiles e.path
    | some .file | some .symlink | none => pure ()
    | some _ => IO.FS.removeFile e.path

/-- Remove every symlink under `dir` that leads outside it, or nowhere (`Utils.escapingSymlinks`),
    each with a warning. Answers whether `dir` could be checked at all. -/
private def removeEscapingLinks (dir : System.FilePath) : IO Bool := do
  try
    for l in ← Utils.escapingSymlinks dir do
      IO.eprintln s!"  [k8s] warning: removing {l}, a symlink leading outside {dir}, or nowhere"
      IO.FS.removeFile l
    return true
  catch e =>
    IO.eprintln s!"  [k8s] warning: could not check {dir} for symlinks: {e}"
    return false

/-- Merge `incoming`, a checked tree unpacked from a pod (`unpackFromPod`), into `host` by the
    memory merge's rule (`syncOutReporting`), taking from `incoming` what it installs. Answers the
    paths that were left as the host has them because the two sides disagree on what they are.

    For each name, symlinks never followed on either side:
    - not on the host: the pod's file, link or whole directory is renamed into place (the
      caller has dropped FIFOs, sockets and devices from `incoming` first, `dropSpecialFiles`, so
      a directory renamed whole holds none);
    - a directory on both sides: merged the same way, one level down;
    - a file or link on both sides: the pod's replaces the host's if its modification time is
      later, to the nanosecond, or if the times are equal and the contents differ — the agent
      wrote last; a host file at least as new as the pod's, or the same bytes, stays;
    - a directory on one side and not on the other: the host's stays, whichever is newer, since
      replacing a directory would delete what is under it and replacing a file with one would
      delete the file;
    - anything else the pod has (a FIFO, a device) is not memory, and is left out.

    Every replacement is a rename (`installByRename`), so a merge cut off at any point leaves each
    host file whole, old or new — never a truncated file with a fresh time that no later merge
    would replace. Nothing on the host is deleted, and no directory's mode or time is touched. -/
partial def mergeNewer (incoming host : System.FilePath) : IO (Array String) := do
  let mut conflicts := #[]
  for e in ← incoming.readDir do
    let src := e.path
    let dst := host / e.fileName
    let .ok s ← src.symlinkMetadata.toBaseIO | continue
    let d? := match ← dst.symlinkMetadata.toBaseIO with
      | .ok d => some d
      | .error _ => none
    match s.type, d? with
    | .dir, none | .file, none | .symlink, none => installByRename src dst
    | .dir, some d =>
      if d.type == .dir then conflicts := conflicts ++ (← mergeNewer src dst)
      else conflicts := conflicts.push dst.toString
    | .file, some d | .symlink, some d =>
      if d.type == .dir then
        conflicts := conflicts.push dst.toString
      else if mtimeNewer s.modified d.modified then
        installByRename src dst
      else if s.modified == d.modified then
        let same ← if s.type == .file && d.type == .file then sameContent src dst else pure false
        unless same do installByRename src dst
    | _, _ => pure ()
  return conflicts

/-- How a copy out of a pod went (`syncOutReporting`). -/
inductive SyncOutcome where
  /-- The directory came back (or, for a merge, was merged in). -/
  | done
  /-- The pod could not be reached, or did not answer in time (`connectionFailure`): a later
      attempt may get through, and the pod still holds what it held. -/
  | unreachable
  /-- The pod's tree holds these symlinks, which lead outside it or nowhere, so none of it was
      used (`unpackFromPod`). It stays refused at every attempt until the agent fixes or removes
      them in the pod. -/
  | refused (links : Array String)
  /-- Anything else: the pod's `tar` failed, the host side could not be written. Trying again is
      not expected to help. -/
  | failed
  deriving BEq, Repr, Inhabited

/-- Copy one directory back out of the pod.

    The checkout is swapped rather than extracted over: `tar` never deletes, so extracting on top
    of the old tree would resurrect every file the agent removed. The new tree is assembled beside
    the old one and moved into place, so a transfer that fails leaves the checkout as it was. Its
    `.git` does not come back: the pod's is the agent's, and a hook or a `core.fsmonitor` planted in
    it would run on this machine the next time the daemon runs `git` in the slot. The host's own
    `.git` is moved across into the new tree instead, so the slot keeps the daemon's repository and
    takes the pod's working tree; what the agent committed, it pushed.

    `merge` is for the paths where a swap would be wrong — memory directories, which other tasks
    may be writing to at the same time. There, a file the agent deleted survives, which is the
    lesser mistake. Every name this uses beside `hostPath` is the call's own, and a merge holds a
    `flock` on `hostPath` while it checks and copies, so two tasks closing at once each merge their
    own checked tree.

    Either way the pod's archive is unpacked into a fresh directory and checked first
    (`unpackFromPod`); a merge then removes any link in the directory on this side that leads
    outside it before copying over, so nothing is written through one.

    `alsoStaged` are the pod paths of the other staged directories. One nested under `podPath`
    (a project's memory directory inside the global one) is left out of the archive, as `stageIn`
    leaves it out on the way in (`nestedUnder`): it comes back on its own, under its own lock, and
    copying it twice would merge it into the same directory through two doors at once.

    A merge never makes the host's copy older. It deletes nothing — a file the pod lacks stays —
    and it replaces a file only with the pod's copy when that one is newer, by modification time
    to the nanosecond: `stageIn` carries the times into the pod and the pod's `tar` carries them
    back, both in the POSIX format, which keeps the nanoseconds a plain archive would cut to the
    second. When the times are equal and the contents are not — two writes within the same tick
    of the clock — the pod's wins: the agent wrote last, since the host's copy is what the pod
    started from. A file that is a directory on one side and not on the other stays as the host
    has it (`mergeNewer`, which has the whole rule). So an empty pod directory changes nothing,
    and a pod that started from an old copy of the memory brings back what its agent wrote
    without undoing what was written here since. Each file is put in place by a rename, from a
    tree unpacked beside the host directory, so a daemon killed half way through leaves every
    host file whole: the old one or the new one.

    `seconds` bounds each attempt to copy out of the pod; `none` leaves it unbounded, as it always
    was. With `retry`, the copy out is tried again while it fails for its connection
    (`retryOnConnection`). Answers how it went (`SyncOutcome`), where `syncOut` only warns.

    `noted`, for a caller that syncs the same directory again and again (`Session.syncBack`), is
    what it has already been warned of: a tree refused for its links and a directory-against-file
    conflict are then said once, when they appear, and once more when they are gone — not at every
    sync while they last. -/
def syncOutReporting (cfg : Config) (podName hostPath podPath : String) (merge : Bool)
    (alsoStaged : Array String := #[]) (seconds : Option Nat := none) (retry : Bool := false)
    (noted : Option (IO.Ref (Std.HashSet String)) := none) : IO SyncOutcome := do
  -- `msg` for `key`, unless `noted` has it already.
  let once (key msg : String) : IO Unit := do
    match noted with
    | none => IO.eprintln msg
    | some r => unless ← r.modifyGet (fun s => (s.contains key, s.insert key)) do IO.eprintln msg
  -- Forget the keys `drop` picks, and answer them: what is no longer the case.
  let forget (drop : String → Bool) : IO (Array String) := do
    match noted with
    | none => return #[]
    | some r => r.modifyGet fun s =>
      let gone := s.toArray.filter drop
      (gone, gone.foldl (·.erase ·) s)
  let refusedKey := s!"refused {hostPath}"
  let nested := (nestedUnder podPath alsoStaged).flatMap fun n => #["--exclude", n]
  -- A merge is a memory directory's, and only there are merge leftovers not the tree's own files.
  let excludes := (if merge then mergeLeftoverExcludeArgs else gitExcludeArgs) ++ excludeArgs cfg
    ++ nested
  let kubectlTar := s!"{shellEscape cfg.kubectl} -n {shellEscape cfg.ns} exec {shellEscape podName} \
-- tar -C {shellEscape podPath} {String.intercalate " " (excludes.map shellEscape).toList} \
--format=posix -cf - ."
  -- Named per call: a memory directory is merged into by every task that has it, and two of them
  -- closing at once would otherwise unpack into, check and remove the same directory. Beside the
  -- host directory, so on its filesystem: what `mergeNewer` installs, it renames.
  let tag ← randomHex 4
  let incoming := System.FilePath.mk s!"{hostPath}.orchestra-incoming-{tag}"
  let archive := System.FilePath.mk s!"{hostPath}.orchestra-{tag}.tar"
  if merge then
    unless ← System.FilePath.pathExists (System.FilePath.mk hostPath) do return .failed
  -- Fetched to a file and unpacked from there, so a stream that breaks half way installs nothing.
  -- Each attempt writes the archive afresh.
  let fetch : Nat → IO (UInt32 × String × String) := fun _ =>
    shell s!"{kubectlTar} > {shellEscape archive.toString}" seconds
  let fetched ← try
      let (code, _, err) ← if retry then
          retryOnConnection cfg s!"copying {podPath} out of pod {podName}" fetch
        else fetch 1
      if code != 0 then
        IO.eprintln s!"  [k8s] warning: could not copy {podPath} back out of the pod, so \
{hostPath} still holds what it held before: {err.trimAscii}"
        pure (if connectionFailure err then SyncOutcome.unreachable else .failed)
      else
        let bad ← unpackFromPodChecked archive incoming
          s!"{podPath} from pod {podName}" (dropGit := !merge)
        if bad.isEmpty then pure .done
        else
          once refusedKey s!"  [k8s] WARNING: {podPath} in pod {podName} holds symlinks leading \
outside it, or nowhere ({bad.toList.map (·.toString)}), so none of it is copied back and \
{hostPath} keeps what it held. It stays refused, at every copy, until those links are fixed or \
removed in the pod"
          pure (SyncOutcome.refused (bad.map (·.toString)))
    catch e => do
      IO.eprintln s!"  [k8s] warning: could not copy {podPath} back out of the pod, so {hostPath} \
still holds what it held before: {e}"
      pure .failed
  try IO.FS.removeFile archive catch _ => pure ()
  unless fetched == .done do return fetched
  unless (← forget (· == refusedKey)).isEmpty do
    IO.eprintln s!"  [k8s] {podPath} in pod {podName} no longer holds a symlink leading out of \
it, and comes back into {hostPath} again"
  if merge then
    let mut merged := SyncOutcome.failed
    -- Checked, then merged into: a link made in between would be followed. Only the daemon
    -- writes the host's memory directories (no agent runs on this machine with this backend), so
    -- nothing makes one but another task's merge — which is why the check and the merge hold an
    -- exclusive `flock` on the directory itself, as `exportSeed` holds one on the seeds. On the
    -- directory, not on a lock file beside it: a project's memory directory is inside the global
    -- one, and a file left beside it would be in every pod's memory from then on.
    try
      let dir ← IO.FS.Handle.mk hostPath .read
      dir.lock
      try
        if ← removeEscapingLinks (System.FilePath.mk hostPath) then
          -- Never older (see above). By hand rather than with `tar --keep-newer-files`, which
          -- GNU tar 1.35 fails on every directory that already exists ("Unexpected inconsistency
          -- when making directory"), and which extracts over a file in place.
          -- Matched rather than caught: a `catch` here would be taken for the outer `try`'s.
          let merging := do
            dropSpecialFiles incoming
            mergeNewer incoming (System.FilePath.mk hostPath)
          match ← merging.toBaseIO with
          | .ok conflicts =>
            let keys := conflicts.map (s!"conflict {·}")
            for (c, k) in conflicts.zip keys do
              once k s!"  [k8s] warning: {c} is a directory on one side and not on the other; \
kept as it is here, and the pod's left out (said once while it lasts)"
            discard <| forget fun k => k.startsWith s!"conflict {hostPath}/" && !keys.contains k
            -- Checked again now that it is merged: a link that resolved inside the pod's tree
            -- can lead nowhere here, where a name it goes through stayed the host's.
            discard <| removeEscapingLinks (System.FilePath.mk hostPath)
            merged := .done
          | .error e =>
            IO.eprintln s!"  [k8s] warning: could not copy {podPath} back out of the pod: {e}"
      finally
        dir.unlock
    catch e =>
      IO.eprintln s!"  [k8s] warning: could not lock {hostPath} to copy {podPath} back into it: {e}"
    try Utils.removeTree incoming catch _ => pure ()
    return merged
  let previous := s!"{hostPath}.orchestra-previous-{tag}"
  -- `excludes` means "not carried in either direction". On a tree that is replaced wholesale that
  -- would read as "deleted here", which is the opposite of what the setting is for: what people
  -- put in it is build output, and `orchestra prepare` exists to warm exactly that. The old tree
  -- still has it, so it is moved across into the new one before the swap. Nothing crosses the
  -- network and nothing is lost. The same for the host's `.git`, which never left.
  --
  -- Whatever `.git` the archive held is removed before that (`unpackFromPod` already removes it;
  -- this does not depend on it), so the one in the new tree is always the host's or none.
  --
  -- Unescaped on purpose — these are globs, and `Config.fromJson` has already refused any pattern
  -- with a character that could be anything but one.
  let preserve := String.join ((".git" :: cfg.excludes.toList).map fun pat =>
    s!"for src in \"$prev\"/{pat}; do\n\
  [ -e \"$src\" ] || [ -L \"$src\" ] || continue\n\
  dst=\"$inc/$\{src#\"$prev\"/}\"\n\
  mkdir -p \"$(dirname \"$dst\")\"\n\
  rm -rf \"$dst\"\n\
  mv \"$src\" \"$dst\"\n\
done\n")
  let script := s!"set -e\n\
inc={shellEscape incoming.toString}\n\
prev={shellEscape previous}\n\
rm -rf \"$prev\"\n\
rm -rf \"$inc/.git\"\n\
if [ -d {shellEscape hostPath} ]; then mv {shellEscape hostPath} \"$prev\"; fi\n\
{preserve}\
mv \"$inc\" {shellEscape hostPath}\n\
rm -rf \"$prev\"\n"
  let (code, _, err) ← shell script
  if code != 0 then
    -- Put the checkout back if the failure landed between the two moves. There, `hostPath` does
    -- not exist at all, and the tree the agent started from is sitting intact under `previous` —
    -- so restoring it is both possible and the only thing that leaves the slot usable.
    let recovery := s!"if [ ! -e {shellEscape hostPath} ] && [ -d {shellEscape previous} ]; then \
mv {shellEscape previous} {shellEscape hostPath}; fi\n\
rm -rf {shellEscape incoming.toString} {shellEscape previous}\n"
    let _ ← shell recovery
    if ← System.FilePath.pathExists (System.FilePath.mk hostPath) then
      IO.eprintln s!"  [k8s] warning: could not copy the checkout back out of the pod, so \
{hostPath} still holds what the agent started from: {err.trimAscii}"
    else
      IO.eprintln s!"  [k8s] error: could not copy the checkout back out of the pod, and \
{hostPath} could not be restored either — the slot has to be prepared again before it is used: \
{err.trimAscii}"
    return .failed
  return .done

/-- `syncOutReporting`, for the callers that only need the warning it logs when it cannot. -/
def syncOut (cfg : Config) (podName hostPath podPath : String) (merge : Bool)
    (alsoStaged : Array String := #[]) (seconds : Option Nat := none) : IO Unit :=
  discard <| syncOutReporting cfg podName hostPath podPath merge alsoStaged seconds

/-- Why a pod never became ready, in as much detail as the cluster will give. What a person needs
    here is the image pull error or the unschedulable message, not "timed out". -/
private def startupDiagnosis (cfg : Config) (podName : String) : IO String := do
  let (_, phase, _) ← kube cfg #["get", "pod", podName, "-o",
    "jsonpath={.status.phase} {.status.containerStatuses[*].state.waiting.reason} \
{.status.containerStatuses[*].state.waiting.message} \
{.status.conditions[?(@.type=='PodScheduled')].message}"]
  return phase.trimAscii.toString

/-- The `kubectl get pod` output `podUnschedulable` reads: the status, reason and message of the
    pod's `PodScheduled` condition, tab-separated. -/
def schedulingJsonPath : String :=
  "jsonpath={.status.conditions[?(@.type=='PodScheduled')].status}{\"\\t\"}\
{.status.conditions[?(@.type=='PodScheduled')].reason}{\"\\t\"}\
{.status.conditions[?(@.type=='PodScheduled')].message}"

/-- Whether `out` — a pod's `PodScheduled` condition, as `schedulingJsonPath` prints it — says the
    scheduler found no node for the pod: status `False`, reason `Unschedulable`. With the
    scheduler's message, which says why (`0/3 nodes are available: 1 Insufficient cpu, 2 node(s)
    didn't match Pod's node affinity/selector`), when it is.

    Only that reason. A pod that is scheduled and then fails to pull its image, or whose container
    will not start, has `PodScheduled=True` and is the task's problem, not the cluster's; it fails
    as it always did. -/
def podUnschedulable (out : String) : Option String :=
  match out.trimAscii.toString.splitOn "\t" with
  | status :: reason :: rest =>
    if status.trimAscii == "False" && reason.trimAscii == "Unschedulable" then
      some ("\t".intercalate rest).trimAscii.toString
    else none
  | _ => none

/-- What an unschedulable pod's scheduler message (`podUnschedulable`) says stands in its way
    (`unschedulableCause`). -/
inductive Unschedulable where
  /-- A node the pod may run on lacks room for it, or is away for now (unreachable, not ready,
      cordoned): that passes as tasks finish there, or as the node comes back. `away` when any
      node was turned down for being away (`awayReason`): a busy node frees up in minutes, an away
      one may stay away for hours, and the daemon holds such a task back longer before it tries
      again (`Queue.QueueEntry.putBackFor`). -/
  | noRoom (away : Bool)
  /-- No node will take it as things are: none matches its node selector or affinity, or the one
      its volume lives on is not among those it may run on. -/
  | noMatch
  /-- Something else, or a message not read: another taint, a claim not yet bound. -/
  | other
  deriving BEq, Repr

/-- A reason group of the scheduler's message, its count dropped, that says a node lacks room for
    the pod. -/
private def roomReason (group : String) : Bool :=
  group.startsWith "Insufficient " || group.startsWith "Too many pods"

/-- A reason group of the scheduler's message, its count dropped, that says a node is away for
    now: cordoned (`were unschedulable`), or tainted by the node controller because its kubelet
    stopped reporting (`node.kubernetes.io/unreachable`) or is not ready
    (`node.kubernetes.io/not-ready`). The node exists and still carries its labels; it is merely
    not taking pods — a rebooting laptop, an agent restarting, a drain. Current schedulers write
    `had untolerated taint {key: }`, older ones `had taint {key: }, that the pod didn't tolerate`
    (whose tail `unschedulableCause` drops before splitting at `, `). Other taints are an
    operator's statement about who may run there, and are not waited out. -/
private def awayReason (group : String) : Bool :=
  let taints := ["node(s) had untolerated taint {", "node(s) had taint {"]
  let keys := ["node.kubernetes.io/unreachable:", "node.kubernetes.io/not-ready:"]
  group.startsWith "node(s) were unschedulable"
    || taints.any fun t => keys.any fun k => group.startsWith (t ++ k)

/-- A reason group of the scheduler's message, its count dropped, that says a node can never take
    the pod as things are. Older schedulers say `didn't match node selector`, current ones
    `didn't match Pod's node affinity/selector`. -/
private def matchReason (group : String) : Bool :=
  group.startsWith "node(s) didn't match node selector"
    || group.startsWith "node(s) didn't match Pod's node affinity"
    || group.startsWith "node(s) had volume node affinity conflict"

/-- What stands in the way of a pod the scheduler found no node for, read from its message (`why`,
    as `podUnschedulable` returns it). The message counts the nodes by the reason each was turned
    down for: `0/2 nodes are available: 1 Insufficient cpu, 1 node(s) didn't match Pod's node
    affinity/selector. preemption: …`.

    The rule, conservative in both directions:
    - `noRoom` when any node was turned down for room: `Insufficient <resource>` or `Too many
      pods`. The scheduler weighs a node's room only once the node has passed the pod's selector,
      affinity and the node's taints, so such a node is one the pod may run on and is merely full.
      The example above is this case: the one node that matches is busy. Waiting is the answer.
    - `noRoom` when any node is away for now (`awayReason`): cordoned, unreachable or not ready.
      The node exists and matches, it is just away, and waiting for it is what the room wait is
      for; a pinned task should not fail because its node rebooted. It is marked `away`, and its
      entry held for longer each time, only when no node was turned down for room: a node that is
      merely full is one the pod may run on, and the entry goes back at once, so that castor's
      work is not held up because lana is away. The scheduler checks these before the pod's
      selector, so an away node might also be one the pod could never run on; the wait is then
      spent for nothing, and once the node is back the message says
      `didn't match` and the task fails as below. A Node that was deleted is not counted at all,
      so a pin to it is `noMatch`. In the same way, while one node is away every unschedulable
      pod's message names it, so any pod no other node takes waits for room — even one whose own
      reason, alone, would fail it at once. That costs at most the room wait per attempt, and the
      put-back entry is then held for longer each time (`Queue.putBackDelaySeconds`), so it is
      bounded rather than a slot taken for ever.
    - `noMatch` when there is no such node and every node was turned down because it does not match
      the pod's node selector or affinity, or because the pod's volume lives on another node
      (`volume node affinity conflict`: a continuation pinned away from the node its workspace
      volume is on). Nothing finishing changes that — a misspelt node, a node that is gone, a pin
      that contradicts the volume — and waiting for room would put the task back to `pending` and
      pick it up again for ever. So it fails, with the scheduler's message.
    - `other` for everything else: another taint, a claim not yet bound, a message not of this
      shape. That may pass and may not; the pod gets the startup timeout, as every unschedulable
      pod did before there was waiting for room, and fails at its end.

    Only the part before `preemption:` is read: the rest says what evicting other pods would do,
    which this daemon does not ask for. The groups are split at `, `, which can also split a
    taint's `{key: value}` list; such a fragment is no kind of reason, so it makes the whole
    `other` — the safe side. The older taint wording's `, that the pod didn't tolerate` is dropped
    first, so that it is not such a fragment. -/
def unschedulableCause (why : String) : Unschedulable :=
  let placement := (why.splitOn "preemption:").headD why
  let placement := placement.replace "}, that the pod didn't tolerate" "}"
  match placement.splitOn "nodes are available:" with
  | [_, groups] =>
    let reasons := (groups.splitOn ", ").map fun g =>
      -- `1 Insufficient cpu`, the last one with a full stop: the count and the stop go.
      let g := g.trimAscii.toString
      let g := if g.endsWith "." then (g.dropEnd 1).toString else g
      (g.dropWhile Char.isDigit).trimAscii.toString
    let reasons := reasons.filter (!·.isEmpty)
    if reasons.any (fun r => roomReason r || awayReason r) then .noRoom (!reasons.any roomReason)
    else if !reasons.isEmpty && reasons.all matchReason then .noMatch
    else .other
  | _ => .other

/-- Whether `kubectl wait` gave up because its own `--timeout` ran out, rather than because the pod
    is gone or the API server did not answer. -/
def waitTimedOut (err : String) : Bool :=
  (err.splitOn "timed out waiting").length > 1

/-- How a pod's start ended (`awaitPodReady`). -/
inductive PodStart where
  /-- Ready: its container is running. -/
  | ready
  /-- Never placed: no node the pod may run on had room for it (or was back), for as long as the
      task may wait for room. With the scheduler's message, and whether a node was away at the
      last look (`Unschedulable.noRoom`). -/
  | noNode (why : String) (away : Bool)
  /-- Never placed, and never will be as things are: no node matches its selector or affinity, or
      its volume's node is not one it may run on (`Unschedulable.noMatch`). With the scheduler's
      message. -/
  | unplaceable (why : String)
  /-- Cancelled, or the daemon is stopping, while it waited for a node. -/
  | gaveUp
  /-- Anything else: it did not become ready in time, or could not be asked about. With
      `kubectl wait`'s error. -/
  | failed (waitErr : String)
  deriving BEq, Repr

/-- Where a pod's start stands between two looks at it (`podStartPoll`). -/
structure StartClock where
  /-- When the startup timeout began to count: when the pod was made, or when it last stopped
      waiting for room. Time spent waiting for a node with room is the room wait's, not the
      startup's: a pod that waited nine minutes for one still gets its full startup timeout once
      it has one, to pull its image and start. -/
  since : Nat
  /-- When the pod was made: what the overall cap counts from (`podStartPoll`). -/
  created : Nat
  /-- When the pod was first seen waiting for room, in the unbroken stretch it has been so. -/
  roomSince : Option Nat := none
  deriving BEq, Repr

/-- The longest a pod's start may take altogether, in ms (`podStartPoll`): one room wait and two
    startup timeouts. That is the longest an orderly course needs — not placed for a reason the
    startup timeout covers (a claim being bound) for up to one startup's worth, then a full room
    wait, then a startup's worth to pull and start — and it is what keeps a pod whose reasons
    alternate from holding its slot for ever: each change of reason restarts a clock, and without
    a cap a pod that is full, then tainted, then full again would never reach either timeout. -/
def startCapMs (startupMs roomWaitMs : Nat) : Nat := roomWaitMs + 2 * startupMs

/-- What to do after a look at a starting pod (`podStartPoll`). -/
inductive StartPoll where
  /-- Look again: it is starting, or not placed for a reason the startup timeout covers. -/
  | wait
  /-- Look again: it waits for a node with room, since `first` was false. With the scheduler's
      message. -/
  | waitForRoom (why : String) (first : Bool)
  /-- Stop: this is how it ended. -/
  | done (how : PodStart)
  deriving BEq, Repr

/-- One look at a pod that is not ready yet, at monotonic time `now` (ms): its `PodScheduled`
    condition (`scheduling`, as `schedulingJsonPath` prints it) and the error of the `kubectl wait`
    that just ran out (`waitErr`). Kept apart from `awaitPodReady` so that how the two clocks run
    can be checked without a cluster.

    Two clocks, one at a time: while the pod waits for room (`Unschedulable.noRoom`) only
    `roomWaitMs` counts, from when it was first seen so; otherwise `startupMs` counts, from the
    pod's creation or from when it stopped waiting for room (`StartClock.since`). A pod that can
    never be placed as things are (`Unschedulable.noMatch`) ends at once.

    And a cap over both (`startCapMs`), from the pod's creation: past it, the pod ends the way
    the phase it is in ends on its own timeout — `noNode` while it waits for room, `failed`
    otherwise. -/
def podStartPoll (startupMs roomWaitMs : Nat) (clock : StartClock) (now : Nat)
    (scheduling waitErr : String) : StartClock × StartPoll :=
  let capped := now - clock.created ≥ startCapMs startupMs roomWaitMs
  -- Not waiting for room (any more): the startup clock runs, restarted if room was just found.
  let starting : StartClock × StartPoll :=
    let c := if clock.roomSince.isSome then { clock with since := now, roomSince := none }
      else clock
    (c, if capped || now - c.since ≥ startupMs then .done (.failed waitErr) else .wait)
  match podUnschedulable scheduling with
  | some why =>
    match unschedulableCause why with
    | .noRoom away =>
      let since := clock.roomSince.getD now
      let c := { clock with roomSince := some since }
      if capped || now - since ≥ roomWaitMs then (c, .done (.noNode why away))
      else (c, .waitForRoom why clock.roomSince.isNone)
    | .noMatch => (clock, .done (.unplaceable why))
    | .other => starting
  | none => starting

/-- What the cluster says about a pod's existence, as the three answers that call for three
    different things.

    Kept apart because `kubectl` exits non-zero for "no such pod" and for "the API server did not
    answer" alike, and those are opposite situations: the first means the task's environment is
    gone and there is nothing to copy back, the second means we do not know, and treating not
    knowing as the first silently discards the work of a run that finished. -/
inductive PodState where
  /-- The pod is there, in this phase. -/
  | present (phase : String)
  /-- The cluster answered, and there is no such pod. -/
  | gone
  /-- The cluster could not be asked. -/
  | unknown (why : String)

/-- Ask whether the pod is still there.

    `--ignore-not-found` is what makes the distinction possible at all: with it, a pod that does
    not exist is exit 0 and empty output, so a non-zero exit means the query itself failed. -/
private def podState (cfg : Config) (podName : String) : IO PodState := do
  let (code, out, err) ← kube cfg
    #["get", "pod", podName, "--ignore-not-found", "-o", "jsonpath={.status.phase}"]
  if code != 0 then
    return .unknown err.trimAscii.toString
  else if out.trimAscii.isEmpty then
    return .gone
  else
    return .present out.trimAscii.toString

/-- Whether the process the agent's guard recorded is still running in the pod.

    Asked only once the local `kubectl exec` has exited, and only to tell its two meanings apart:
    the agent finished, or the connection to it dropped. `runnerScript`'s guard writes the pid for
    exactly this. A pod that cannot be reached at all answers `false` — the run is not observably
    alive, and reporting it as running forever would hang the caller. -/
private def agentAlive (cfg : Config) (podName : String) : IO Bool := do
  let script := s!"[ -f {agentPidPath} ] || exit 1\n\
kill -0 \"$(cat {agentPidPath} 2>/dev/null)\" 2>/dev/null\n"
  try
    let (code, _, _) ← kube cfg #["exec", podName, "--", "/bin/sh", "-c", script]
    return code == 0
  catch _ => return false

/-- End the run inside the pod, leaving the pod itself alone.

    Cancelling a task is not the same as ending its environment. `after.sh` still has to run, the
    checkout still has to come back, and the task still has to record that it was cancelled — all
    of which are `kubectl exec`s into a pod that has to still be there. So this kills the process
    the guard recorded and lets `close` take the pod down, which is where every other way a task
    can end already takes it down.

    The local `kubectl` is killed too: its connection would otherwise stay open reading from a
    process that is gone, and the supervisor is waiting on that. -/
private def killAgent (cfg : Config) (podName : String) (localPid : UInt32) : IO Unit := do
  let script := s!"if [ -f {agentPidPath} ]; then\n\
  pid=\"$(cat {agentPidPath} 2>/dev/null)\"\n\
  kill -TERM \"$pid\" 2>/dev/null || true\n\
  for _ in 1 2 3 4 5; do kill -0 \"$pid\" 2>/dev/null || exit 0; sleep 1; done\n\
  kill -9 \"$pid\" 2>/dev/null || true\n\
fi\n"
  try discard <| kube cfg #["exec", podName, "--", "/bin/sh", "-c", script]
  catch _ => pure ()
  Handle.killPid localPid

/-- `localTryWait` corrected for the one thing it cannot see.

    `Handle.tryWait` is specified to answer for the run, and a `kubectl exec` child answers for the
    connection to it — which can die on its own while the agent keeps going. Taking that as "the
    run is over" is how an interactive conversation gets reaped mid-turn, which is the failure the
    field's own documentation describes.

    So a local exit is a question rather than an answer, and the pod is asked. The result is
    remembered: once the agent is known to be gone it stays gone, and the poll costs one `exec`
    rather than one per call forever. -/
private def guardedTryWait (cfg : Config) (podName : String) (settled : IO.Ref Bool)
    (localTryWait : IO (Option UInt32)) : IO (Option UInt32) := do
  match ← localTryWait with
  | none      => return none
  | some code =>
    if ← settled.get then return some code
    if ← agentAlive cfg podName then
      return none
    settled.set true
    return some code

/-! ## Task volumes

A claim per task chain (`TaskVolumes`). Each task that works on a claim adds a label naming itself,
which is how a continuation — of any task in the chain, including a retry of one that failed —
finds it. While a pod holds the claim it is annotated with that task, so a second continuation of
the same task is refused rather than mounted beside the first. The last-use time is an annotation
in epoch seconds, which is what retention reads. -/

/-- The label marking a workspace claim as used by `taskId`. The name part of a label key is at most
    63 characters, two of which are the `t-`. -/
def taskLabel (taskId : String) : String := s!"orchestra.dev/t-{labelValue taskId 61}"

/-- The annotation naming the task whose pod holds a workspace claim right now, and since when:
    `<task>@<epoch seconds>`. The time matters for the window between taking the claim and the pod
    existing, when the holder has no pod to show for it yet. -/
def inUseAnnotation : String := "orchestra.dev/in-use"

/-- The annotation recording when a workspace claim was last used, in epoch seconds. -/
def lastUsedAnnotation : String := "orchestra.dev/last-used"

/-- The value of `inUseAnnotation` for `taskId`, taken at `now`. -/
def inUseValue (taskId : String) (now : Nat) : String := s!"{labelValue taskId}@{now}"

/-- The label marking a workspace claim as a resident's: kept whatever its age, because a resident's
    conversation is meant to outlive any retention window (`docs/design/resident-sessions.md` §9). -/
def residentLabel : String := "orchestra.dev/resident"

/-- The selector `sweepWorkspaceClaims` deletes from: every workspace claim but a resident's. -/
def retentionSelector : String :=
  s!"app.kubernetes.io/managed-by=orchestra,orchestra.dev/kind=workspace,!{residentLabel}"

/-- The claim a new task chain is given: labelled for the task that made it, and marked in use by it
    from the moment it exists, so there is no instant at which another task could take it. -/
def workspaceClaimManifest (cfg : Config) (tv : TaskVolumes) (spec : SessionSpec)
    (name taskId : String) (now : Nat) : Json :=
  Json.mkObj [
    ("apiVersion", .str "v1"),
    ("kind", .str "PersistentVolumeClaim"),
    ("metadata", Json.mkObj [
      ("name", .str name),
      ("namespace", .str cfg.ns),
      ("labels", Json.mkObj ([
        ("app.kubernetes.io/managed-by", .str "orchestra"),
        ("orchestra.dev/kind", .str "workspace"),
        (taskLabel taskId, .str "1")]
        ++ (match spec.repo with
            | some r => [("orchestra.dev/repo", Json.str (labelValue (r.replace "/" ".")))]
            | none   => [])
        ++ (match spec.resident with
            | some n => [(residentLabel, Json.str (labelValue n))]
            | none   => []))),
      ("annotations", Json.mkObj [(lastUsedAnnotation, .str (toString now)),
        (inUseAnnotation, .str (inUseValue taskId now))])]),
    ("spec", Json.mkObj ([
      ("accessModes", .arr #[.str "ReadWriteOnce"]),
      ("resources", Json.mkObj [("requests", Json.mkObj [("storage", .str (spec.volumeSize.getD tv.size))])])]
      ++ (match tv.storageClass with
          | some c => [("storageClassName", Json.str c)] | none => [])))]

/-- The wall clock, in epoch seconds. `date` rather than a Lean API: the standard library's clocks
    are monotonic, and this is compared against a timestamp another daemon run wrote. -/
private def epochNow : IO Nat := do
  let out ← IO.Process.output { cmd := "date", args := #["+%s"] }
  return out.stdout.trimAscii.toNat?.getD 0

/-- One workspace claim as the cluster reports it. -/
structure ClaimRow where
  name : String
  resourceVersion : String
  /-- `inUseAnnotation`, empty when nobody holds it. -/
  inUse : String
  /-- `lastUsedAnnotation`. -/
  lastUsed : Option Nat
  /-- Set once the claim is being deleted; such a claim is never handed out. -/
  terminating : Bool

/-- The workspace claims matching `selector`. -/
private def listClaims (cfg : Config) (selector : String) : IO (Except String (List ClaimRow)) := do
  let (code, out, err) ← kube cfg #["get", "pvc", "-l", selector, "-o",
    "jsonpath={range .items[*]}{.metadata.name}{\"\\t\"}{.metadata.resourceVersion}{\"\\t\"}\
{.metadata.annotations.orchestra\\.dev/in-use}{\"\\t\"}{.metadata.annotations.orchestra\\.dev/last-used}\
{\"\\t\"}{.metadata.deletionTimestamp}{\"\\n\"}{end}"]
  if code != 0 then return .error err.trimAscii.toString
  return .ok <| (out.splitOn "\n").filterMap fun line =>
    match line.splitOn "\t" with
    | [n, rv, use, used, del] =>
      if n.trimAscii.isEmpty then none
      else some { name := n.trimAscii.toString, resourceVersion := rv.trimAscii.toString
                  inUse := use.trimAscii.toString, lastUsed := used.trimAscii.toString.toNat?
                  terminating := !del.trimAscii.isEmpty }
    | _ => none

/-- The task named in an in-use mark (`inUseValue`), and when it took the claim. A mark that cannot
    be read names itself, taken at the epoch — so it is judged by its pods alone. -/
def parseInUse (inUse : String) : String × Nat :=
  match inUse.splitOn "@" with
  | [h, t] => (h, t.toNat?.getD 0)
  | _      => (inUse, 0)

/-- Whether the holder named in an in-use mark is still working, as a decision over what is known.

    `podsAlive` is the answer from the cluster — `some true` when the holder has a pod that is up
    (not finished, not failed), `some false` when it has none, `none` when the cluster could not
    be asked; not knowing is not the same as knowing it is gone, so that counts as alive, since an
    API hiccup must not hand one tree to two agents. Before that, a holder that took the claim
    less than `grace` seconds ago is alive whatever its pods say: its pod may simply not exist yet.

    `deadTasks` are tasks the caller knows to be over (`SessionSpec.predecessorDead`): a
    continuation's predecessor whose record is no longer `running` — landed, or swept and
    reclaimed at startup — and the run its workspace may be found under
    (`SessionSpec.workspaceFallback`). When the mark names one of them, the grace
    is skipped and only live pods count — the grace exists for a holder that might be about to
    have a pod, and this one never will. Without that, a task killed within its first few minutes
    could never be resumed. The pods still decide: a live one refuses, as always. -/
def holderStillWorking (inUse : String) (now grace : Nat) (podsAlive : Option Bool)
    (deadTasks : List String := []) : Bool :=
  if inUse.isEmpty then false
  else
    let (holder, since) := parseInUse inUse
    let knownDead := deadTasks.any (labelValue · == holder)
    if !knownDead && now < since + grace then true
    else podsAlive.getD true

/-- How long after taking a claim a holder counts as alive without a pod: long enough for its pod
    to be created and become ready. -/
def holderGraceSeconds (cfg : Config) : Nat := cfg.startupTimeoutSeconds + 120

/-- Whether the holder named in an in-use annotation is still working (`holderStillWorking`), asking
    the cluster for its pods only when the decision needs them. A holder whose daemon died has no
    pod up and, once the grace is past, its claim can be taken over. -/
private def holderAlive (cfg : Config) (inUse : String) (now : Nat)
    (deadTasks : List String := []) : IO Bool := do
  if inUse.isEmpty then return false
  -- Decided without the cluster when it can be: within the grace the pods are not consulted.
  -- (Asked with "no pods", a `true` can only have come from the grace.)
  if holderStillWorking inUse now (holderGraceSeconds cfg) (some false) deadTasks then
    return true
  let (holder, _) := parseInUse inUse
  let (code, pods, _) ← kube cfg #["get", "pods", "-l",
    s!"app.kubernetes.io/managed-by=orchestra,orchestra.dev/task={labelValue holder}",
    "--field-selector=status.phase!=Failed,status.phase!=Succeeded", "-o", "name"]
  let podsAlive := if code != 0 then none else some !pods.trimAscii.isEmpty
  return holderStillWorking inUse now (holderGraceSeconds cfg) podsAlive deadTasks

/-- Delete workspace claims nobody has used for `retentionDays`. Best effort, and quiet about it:
    a sweep that fails costs disk, not a task. A claim whose holder is still working is skipped
    however old its last-use stamp, and so is one already on its way out. -/
private def sweepWorkspaceClaims (cfg : Config) (tv : TaskVolumes) : IO Unit := do
  try
    let .ok rows ← listClaims cfg retentionSelector | return
    let now ← epochNow
    let cutoff := max 1 tv.retentionDays * 86400
    for r in rows do
      if r.terminating then continue
      let some t := r.lastUsed | continue
      if now ≤ t + cutoff then continue
      if ← holderAlive cfg r.inUse now then continue
      IO.println s!"  [k8s] deleting workspace claim {r.name}: unused for over {tv.retentionDays} days"
      -- Marked first, by the same compare-and-swap a task takes a claim with, so a continuation that
      -- took it a moment ago keeps it: the delete only follows if nobody changed it since the read.
      let (mc, _, _) ← kube cfg #["annotate", "pvc", r.name, "--overwrite",
        s!"--resource-version={r.resourceVersion}", s!"{inUseAnnotation}=retention@{now}"]
      if mc == 0 then
        let _ ← kube cfg #["delete", "pvc", r.name, "--wait=false", "--ignore-not-found"]
  catch _ => pure ()

/-- Take a claim for `taskId`: one compare-and-swap on the in-use annotation, against the version
    the caller read, so two tasks reading "free" at once cannot both win. Then the label a
    continuation of this task will look it up by. -/
private def takeClaim (cfg : Config) (row : ClaimRow) (taskId : String) : IO Bool := do
  let now ← epochNow
  let (code, _, _) ← kube cfg #["annotate", "pvc", row.name, "--overwrite",
    s!"--resource-version={row.resourceVersion}",
    s!"{inUseAnnotation}={inUseValue taskId now}", s!"{lastUsedAnnotation}={now}"]
  if code != 0 then return false
  let (lcode, _, lerr) ← kube cfg #["label", "pvc", row.name, "--overwrite", s!"{taskLabel taskId}=1"]
  if lcode != 0 then
    throw (IO.userError s!"kubernetes: could not label workspace claim {row.name}: {lerr.trimAscii}")
  return true

/-- Let go of a claim once the task's pod is gone — if it is still this task's to let go of. Another
    task may have taken it over in the meantime (`holderAlive` judged this one gone), and clearing
    *its* mark would let a third mount the claim beside it; so the mark is removed only if it still
    names `taskId`, as a compare-and-swap on the version just read. Best effort. -/
private def releaseWorkspace (cfg : Config) (name taskId : String) : IO Unit := do
  try
    let (code, out, _) ← kube cfg #["get", "pvc", name, "-o",
      "jsonpath={.metadata.resourceVersion}{\"\\t\"}{.metadata.annotations.orchestra\\.dev/in-use}"]
    if code != 0 then return
    match out.splitOn "\t" with
    | [rv, inUse] =>
      unless inUse.trimAscii.toString.startsWith s!"{labelValue taskId}@" do return
      let now ← epochNow
      let _ ← kube cfg #["annotate", "pvc", name, "--overwrite",
        s!"--resource-version={rv.trimAscii}", s!"{lastUsedAnnotation}={now}", s!"{inUseAnnotation}-"]
    | _ => pure ()
  catch _ => pure ()

/-- Re-stamp this task's in-use mark with the time now, if the mark is still its own: for a task
    that holds a claim while it waits for a pod, which `holderAlive` would otherwise judge gone once
    the startup window passed with no pod to show for it. The same compare-and-swap as
    `releaseWorkspace`. Best effort. -/
private def renewWorkspace (cfg : Config) (name taskId : String) : IO Unit := do
  try
    let (code, out, _) ← kube cfg #["get", "pvc", name, "-o",
      "jsonpath={.metadata.resourceVersion}{\"\\t\"}{.metadata.annotations.orchestra\\.dev/in-use}"]
    if code != 0 then return
    match out.splitOn "\t" with
    | [rv, inUse] =>
      unless inUse.trimAscii.toString.startsWith s!"{labelValue taskId}@" do return
      let _ ← kube cfg #["annotate", "pvc", name, "--overwrite",
        s!"--resource-version={rv.trimAscii}", s!"{inUseAnnotation}={inUseValue taskId (← epochNow)}"]
    | _ => pure ()
  catch _ => pure ()

/-- Whether `kubectl create` was refused for want of room in the namespace's `ResourceQuota`: a
    state that passes as pods finish, unlike a manifest the API will never accept. -/
def quotaExceeded (err : String) : Bool :=
  (err.splitOn "exceeded quota").length > 1

/-- How often a task waiting for room in the namespace looks again. How long it waits is
    `SessionSpec.roomWaitSeconds`. -/
def quotaPollSeconds : Nat := 15

/-- Delete `kind` `name`, which a `kubectl create` that was killed for its time may have made all
    the same, only its answer lost: now, and once more after `kubectlTimeoutSeconds` in the
    background, for a create the API server carries out only after the first delete found nothing.
    By name, which the create chose at random, so nothing else is touched. -/
private def deleteAfterStalledCreate (cfg : Config) (kind name : String) : IO Unit := do
  let delete : IO Unit := do
    try discard <| kube cfg #["delete", kind, name, "--wait=false", "--ignore-not-found"]
    catch _ => pure ()
  delete
  discard <| IO.asTask (prio := .dedicated) do
    IO.sleep (UInt32.ofNat (cfg.kubectlTimeoutSeconds * 1000))
    delete

/-- Make a new claim for `taskId`, already marked in use by it. -/
private def createClaim (cfg : Config) (tv : TaskVolumes) (spec : SessionSpec) (taskId : String)
    : IO String := do
  let name := s!"orchestra-ws-{← randomHex 8}"
  let dir := System.FilePath.mk s!"/tmp/orchestra-k8s-{← randomHex 8}"
  IO.FS.createDirAll dir
  let path := dir / "pvc.json"
  IO.FS.writeFile path (workspaceClaimManifest cfg tv spec name taskId (← epochNow)).compress
  let (code, _, err) ← kube cfg #["create", "-f", path.toString]
  try IO.FS.removeDirAll dir catch _ => pure ()
  if code != 0 then
    if code == timedOutCode then deleteAfterStalledCreate cfg "pvc" name
    throw (IO.userError s!"kubernetes: could not create workspace claim {name}: {err.trimAscii}")
  return name

/-- The claim this task works on, and whether it is one a predecessor left (so its tree is already
    there and must not be overwritten).

    A continuation is handed the claim its predecessor used, or refused: starting it on a fresh
    tree would answer a follow-up prompt with a model whose context describes edits that are not
    there — unless the caller said a fresh one will do (`SessionSpec.continuationOptional`, for a
    chat session whose agent never got as far as starting). A claim another task is still working
    in is refused too: two agents in one tree is how each undoes the other's work. Anything that
    continues nothing gets a new claim. -/
private def acquireWorkspaceClaim (cfg : Config) (tv : TaskVolumes) (spec : SessionSpec)
    (taskId : String) : IO (String × Bool) := do
  sweepWorkspaceClaims cfg tv
  let some prev := spec.continuesFrom | return (← createClaim cfg tv spec taskId, false)
  -- A few rounds, for the case where another task changes the claim between our read and our
  -- swap: that one is either taking it (and the next read says so) or letting it go.
  for _ in [0:3] do
    let lookup (t : String) : IO (List ClaimRow) := do
      match ← listClaims cfg s!"app.kubernetes.io/managed-by=orchestra,{taskLabel t}" with
      | .ok rs   => pure (rs.filter (!·.terminating))
      | .error e => throw (IO.userError s!"kubernetes: could not look up the workspace of {t}: {e}")
    let rows ← lookup prev
    -- A predecessor that never reached its workspace — a restart resume killed early — labelled
    -- nothing; the run whose conversation this resumes did (`SessionSpec.workspaceFallback`).
    let rows ← match rows, spec.workspaceFallback with
      | [], some fb => lookup fb
      | rs, _       => pure rs
    match rows with
    | [] =>
      if spec.continuationOptional then return (← createClaim cfg tv spec taskId, false)
      throw (IO.userError s!"kubernetes: {taskId} continues {prev}, but no workspace volume is \
left for {prev} — it ran before task volumes were enabled, or went unused for more than \
{tv.retentionDays} days and was deleted. Queue the work as a task of its own.")
    | [row] =>
      let now ← epochNow
      let ownHold := row.inUse.startsWith s!"{labelValue taskId}@"
      -- A predecessor that is over (`SessionSpec.predecessorDead`) — and the earlier run the
      -- workspace may be found under — is judged by live pods alone, without the startup grace;
      -- any other holder, including some third task that took the claim since, keeps the grace.
      let deadTasks := if spec.predecessorDead then prev :: spec.workspaceFallback.toList else []
      if !ownHold && (← holderAlive cfg row.inUse now deadTasks) then
        throw (IO.userError s!"kubernetes: {taskId} continues {prev}, whose workspace volume \
{row.name} is in use by {(row.inUse.splitOn "@").headD row.inUse} right now. Two agents in one \
tree would undo each other's work; continue that task instead, or wait for it to finish.")
      -- Its own mark is a waking session whose last pod may have outlived a daemon that died:
      -- that pod's agent can still be running, and a second one in the same tree would undo the
      -- first's work. So whatever of its own is left is removed before the claim is taken back.
      if ownHold then
        let (dc, _, derr) ← kube cfg #["delete", "pods", "-l",
          s!"app.kubernetes.io/managed-by=orchestra,orchestra.dev/task={labelValue taskId}",
          "--now", "--ignore-not-found", "--timeout=120s"] (extra := 120)
        if dc != 0 then
          throw (IO.userError s!"kubernetes: {taskId} has a pod left over from before that could \
not be removed ({derr.trimAscii}); refusing to start a second agent in its workspace")
      if ← takeClaim cfg row taskId then return (row.name, true)
    | many =>
      throw (IO.userError s!"kubernetes: more than one workspace volume is labelled as used by \
{prev} ({String.intercalate ", " (many.map (·.name))}); refusing to guess which one {taskId} continues")
  throw (IO.userError s!"kubernetes: the workspace volume of {prev} kept changing while {taskId} \
tried to take it; another task is contending for it")

/-- Copy the seed paths (`TaskVolumes.seedPaths`) the daemon holds for this repository into a fresh
    workspace. Missing ones are skipped — the first task on a repository has nothing to seed from —
    and a failed copy is a warning, not a failed task: a seed is a head start, not a result. -/
private def stageSeeds (cfg : Config) (tv : TaskVolumes) (podName : String)
    (seedDir : System.FilePath) (mount : String) : IO Unit := do
  for p in tv.seedPaths do
    let src := seedDir / p
    try
      if ← src.isDir then
        mkdirInPod cfg podName s!"{mount}/{p}"
        stageIn cfg podName src.toString s!"{mount}/{p}"
    catch e =>
      IO.eprintln s!"  [k8s] warning: could not seed {p} into the new workspace: {e}"

/-- `s` as one single-quoted shell word, always. `shellEscape` quotes only what contains one of the
    characters it knows to be special, which is right for display but leaves a glob (`*`, `?`, `[`),
    a redirection, a `~` or a `#` bare -- and an operator's `finish_command` must reach the pod's
    `sh -c` exactly as written. -/
def singleQuote (s : String) : String :=
  "'" ++ s.replace "'" "'\\''" ++ "'"

/-- The `sh -c` script `runFinishCommand` runs in the pod: into the checkout, then the command
    under `timeout`, so the pod ends it even if the connection to it is gone. -/
def finishScript (mount command : String) (seconds : Nat) : String :=
  s!"cd {singleQuote mount} && exec timeout {seconds} sh -c {singleQuote command}"

/-! ## Detached runs

Everything a queued task runs in its pod — the agent, the repository's scripts, the finish command —
is started through the run helper (`Exec.Runner`) rather than being the far end of a `kubectl exec`,
so that it outlives the daemon. The two halves are here: `startRun` asks the helper to start a
command (or finds it already started), and `detachedHandle` follows its output from the daemon's
side, across dropped connections, as an ordinary `Handle`. -/

/-- Where the run helper is in every pod. -/
def runnerPath : String := Runner.runnerPath controlPath

/-- Start `argv` as run `id` in the pod, or find that it is already there (`Runner.StartReply`).

    Tried three times: `start` is idempotent per id, so a retry after a `kubectl` that failed —
    an API server hiccup, a connection that dropped before the reply — either starts the run or
    finds the one the failed attempt started, and never a second. -/
private def startRun (cfg : Config) (podName id : String) (argv : Array String) :
    IO Runner.StartReply := do
  unless Runner.validRunId id do
    throw (IO.userError s!"kubernetes: '{id}' cannot name a run")
  let mut lastErr := ""
  for attempt in [0:3] do
    if attempt > 0 then IO.sleep (UInt32.ofNat (attempt * 3000))
    let args := #["exec", podName, "--", "sh", runnerPath] ++ Runner.startArgs id argv
    let (code, out, err) ← (try kube cfg args catch e => pure (1, "", toString e))
    if code == 0 then
      match Runner.parseStartReply out with
      | some r => return r
      | none => lastErr := s!"the run helper said '{out.trimAscii}'"
    else
      lastErr := (err ++ out).trimAscii.toString
  throw (IO.userError s!"kubernetes: could not start {id} in pod {podName}: {lastErr}")

/-- One of the helper's control verbs (`kill`, `term`) for run `id`. Best effort: a run that cannot
    be reached to be stopped is stopped by the pod going, which `close` sees to. -/
private def runControl (cfg : Config) (podName : String) (args : Array String) : IO Unit := do
  try discard <| kube cfg (#["exec", podName, "--", "sh", runnerPath] ++ args)
  catch _ => pure ()

/-- What the pod says about run `id`, or `none` if it could not be asked. -/
private def runStatus (cfg : Config) (podName id : String) : IO (Option Runner.RunStatus) := do
  try
    let (code, out, _) ← kube cfg (#["--request-timeout=30s", "exec", podName, "--", "sh",
      runnerPath] ++ Runner.statusArgs id)
    return if code == 0 then Runner.parseStatus out else none
  catch _ => return none

/-- A follower's exit status, made trustworthy. Anything but 255 is the run's own (the follower
    only exits with a status the pod reported). 255 is ambiguous — the command's, or the follower
    giving up (`Runner.followScript`) — so the pod is asked: a run that is over answers with its
    own status. A run that cannot be confirmed over is *lost*: it is killed, as far as the pod can
    still be reached, and the step fails with an error rather than reading as finished — so nothing
    goes on to validate or close beside an agent that may still be writing. -/
private def confirmExit (cfg : Config) (podName id : String) (code : UInt32) : IO UInt32 := do
  if code != 255 then return code
  for attempt in [0:3] do
    if attempt > 0 then IO.sleep 5000
    match ← runStatus cfg podName id with
    | some (.exited c _ _) => return c
    | _ => pure ()
  runControl cfg podName #["kill", id, "5"]
  throw (IO.userError s!"kubernetes: lost track of {id} in pod {podName}: the pod could not be \
followed or asked how the run ended (see the follower's message above)")

/-- Follow one of run `id`'s streams with `Runner.followScript`. Its stdout is the stream; its exit
    status is the run's, or 255 when it gave up (`confirmExit`). -/
private def spawnFollower (cfg : Config) (podName id stream : String) (offset : Nat := 0) :
    IO (IO.Process.Child { stdin := .null, stdout := .piped, stderr := .inherit }) :=
  IO.Process.spawn {
    cmd := "/bin/sh"
    args := Runner.followArgs cfg.kubectl cfg.ns podName runnerPath id stream offset
    stdin := .null, stdout := .piped, stderr := .inherit }

/-- A handle over run `id`, followed from its beginning.

    From the beginning even for a run that was already going (`replayBytes` says how much of it
    was read once before): see `Exec.Runner` for why a daemon picking a run up re-reads it rather
    than continuing from where its predecessor stopped.

    `kill` and `terminate` go to the run's process group in the pod; the followers are not touched,
    and end on their own once the run's exit status is on disk and its output drained — so a
    cancelled agent's last words still reach the log. -/
private def detachedHandle (cfg : Config) (podName id : String) (replayBytes : Nat) :
    IO Handle := do
  let out ← spawnFollower cfg podName id "out"
  let err ← spawnFollower cfg podName id "err"
  return {
    stdout := some out.stdout
    stderr := some err.stdout
    wait := do
      let code ← out.wait
      discard err.wait
      confirmExit cfg podName id code
    tryWait := out.tryWait
    terminate := runControl cfg podName #["term", id]
    kill := runControl cfg podName #["kill", id, "5"]
    id := s!"pod {cfg.ns}/{podName} run {id}"
    replayBytes }

/-- Both streams of a detached run read to the end, and its exit status — or `none` if it had not
    finished within `seconds`, when the followers are let go of (the run itself is left to its own
    `timeout`, and to the pod being deleted). Both streams at once, for the reason `runScript`
    gives. -/
private def collectRun (cfg : Config) (podName id : String) (seconds : Option Nat := none) :
    IO (Option (UInt32 × String × String)) := do
  let out ← spawnFollower cfg podName id "out"
  let err ← spawnFollower cfg podName id "err"
  let outTask ← IO.asTask (prio := .dedicated) out.stdout.readToEnd
  let errTask ← IO.asTask (prio := .dedicated) err.stdout.readToEnd
  -- The status `tryWait` returned, if it did: it has reaped the follower, so a `wait` after it
  -- finds no child (ECHILD) -- which failed every finish command's report until 2026-10-16.
  let mut reaped : Option UInt32 := none
  if let some s := seconds then
    let deadline := (← IO.monoMsNow) + s * 1000
    while reaped.isNone && (← IO.monoMsNow) < deadline do
      reaped ← out.tryWait
      if reaped.isNone then IO.sleep 1000
    if reaped.isNone then
      try out.kill catch _ => pure ()
      try err.kill catch _ => pure ()
      discard out.wait; discard err.wait
      return none
  let code ← match reaped with
    | some c => pure c
    | none => out.wait
  discard err.wait
  let code ← confirmExit cfg podName id code
  let o ← IO.ofExcept (← IO.wait outTask)
  let e ← IO.ofExcept (← IO.wait errTask)
  return some (code, o, e)

/-- How long the finish command may run: an hour at most, and never into the last minutes of the
    pod's `activeDeadlineSeconds`, past which the cluster kills it mid-upload. The deadline counts
    from the pod's start, which is no earlier than `createdMs` -- when the daemon's `create`
    returned -- so measuring from there errs on the short side. `none` when there is too little
    left to be worth starting. -/
def finishBudget (deadlineSeconds : Nat) (createdMs nowMs : Nat) : Option Nat :=
  let elapsed := (nowMs - createdMs) / 1000
  let left := deadlineSeconds - elapsed
  -- Two minutes spare: for the `exec` to connect, and for `close` to delete the pod after.
  if left < 120 + 60 then none else some (min 3600 (left - 120))

/-- Run `TaskVolumes.finishCommand` in the pod, in the checkout, and log what it said. Bounded by
    `timeout` in the pod and by the daemon giving up following it, to `seconds` (see
    `finishBudget`); best effort, so nothing it does fails the task.

    A detached run like any other, under the one id `finish`: a daemon that is handed the task while
    the command is uploading (`Exec.tryHandOff`) follows that upload to its end rather than starting
    a second one beside it. -/
private def runFinishCommand (cfg : Config) (podName command mount : String) (seconds : Nat) :
    IO Unit := do
  try
    let script := finishScript mount command seconds
    discard <| startRun cfg podName "finish" #["sh", "-c", script]
    let some (code, out, err) ← collectRun cfg podName "finish" (some (seconds + 60))
      | IO.eprintln s!"  [k8s] warning: finish command did not return within {seconds + 60}s; \
abandoned"
    let said := (out ++ err).trimAscii.toString
    -- The command's own summary, not kubectl's container chatter.
    let lines := (said.splitOn "\n").filter (fun l => !l.startsWith "Defaulted container")
    let tail := String.intercalate "\n    " (lines.drop (lines.length - 5))
    IO.println s!"  [k8s] finish command exited {code}{if tail.isEmpty then "" else s!":\n    {tail}"}"
  catch e =>
    IO.eprintln s!"  [k8s] warning: finish command could not run: {e}"

/-- Copy seed path `p` back out of the pod into the daemon's seed directory, replacing what was
    there (`exportSeeds`). -/
private def exportSeed (cfg : Config) (podName : String) (seedDir : System.FilePath)
    (mount p : String) : IO Unit := do
  let target := (seedDir / p).toString
  let tag ← randomHex 4
  let incoming := s!"{target}.orchestra-incoming-{tag}"
  let previous := s!"{target}.orchestra-previous-{tag}"
  let archive := s!"{target}.orchestra-{tag}.tar"
  let kubectl := s!"{shellEscape cfg.kubectl} -n {shellEscape cfg.ns} exec {shellEscape podName} --"
  let fetch := s!"set -e\n\
mkdir -p {shellEscape seedDir.toString} \"$(dirname {shellEscape target})\"\n\
{kubectl} test -d {shellEscape s!"{mount}/{p}"} || exit 3\n\
{kubectl} tar -C {shellEscape s!"{mount}/{p}"} -cf - . > {shellEscape archive}\n"
  try
    let (code, _, err) ← shell fetch
    -- 3: the pod has no such directory, and there is nothing to keep.
    if code == 3 then return ()
    if code != 0 then throw (IO.userError err.trimAscii.toString)
    unpackFromPod archive incoming s!"the seed {p} from pod {podName}"
    let swap := s!"set -e\n\
exec 9> {shellEscape (seedDir / ".lock").toString}\n\
flock 9\n\
if [ -e {shellEscape target} ] || [ -L {shellEscape target} ]; then \
mv -T {shellEscape target} {shellEscape previous}; fi\n\
mv -T {shellEscape incoming} {shellEscape target}\n\
rm -rf {shellEscape previous}\n"
    let (code, _, err) ← shell swap
    if code != 0 then
      let _ ← shell s!"if [ ! -e {shellEscape target} ] && [ -d {shellEscape previous} ]; then \
mv -T {shellEscape previous} {shellEscape target}; fi"
      throw (IO.userError err.trimAscii.toString)
  catch e =>
    IO.eprintln s!"  [k8s] warning: could not keep {p} as the seed for the next task: {e}"
  finally
    try IO.FS.removeFile archive catch _ => pure ()
    try Utils.removeTree incoming catch _ => pure ()

/-- Copy the seed paths back out of the pod into the daemon's seed directory, each replacing what
    was there. Best effort, like staging them. The archive is written to a file and unpacked into a
    fresh directory and checked (`unpackFromPod`) before anything is moved, so a broken stream, or
    a tree holding a link that leads outside it, leaves the previous seed whole rather than
    installing it. The swap is serialised per repository with `flock`, so two tasks ending at once
    cannot interleave their swaps. -/
private def exportSeeds (cfg : Config) (tv : TaskVolumes) (podName : String)
    (seedDir : System.FilePath) (mount : String) : IO Unit := do
  for p in tv.seedPaths do
    exportSeed cfg podName seedDir mount p

/-! ## The session -/

/-- What `Session.snapshot` holds for this backend: enough for another daemon to find the pod
    again and close it the way this one would have (`reopenSession`). The claim is named rather
    than looked up again — the in-use mark on it names the task, and nothing about the pod could
    say which claim it mounts more cheaply than this. -/
structure Snapshot where
  /-- The pod's name. -/
  pod : String
  /-- The image it runs, for log lines. -/
  image : String
  /-- The task volume it mounts, and whether that was a predecessor's (`acquireWorkspaceClaim`). -/
  claim : Option (String × Bool) := none
  /-- When it was created, in epoch seconds: what `finishBudget` measures the deadline from. -/
  created : Nat
  /-- The namespace it is in, and where its agent reaches the MCP server — host and the configured
      port range. A daemon whose configuration says otherwise cannot carry the task on: it would
      look for the pod in the wrong place, or bring the task's server back somewhere its agent's
      relay is not dialling (`compatible`). -/
  ns : String := "default"
  mcpHost : String := ""
  mcpPorts : Option (UInt16 × UInt16) := none
deriving Repr, BEq, Inhabited

def Snapshot.toJson (s : Snapshot) : Json :=
  Json.mkObj ([("pod", .str s.pod), ("image", .str s.image), ("created", Lean.toJson s.created),
               ("runner", .str runnerPath), ("namespace", .str s.ns), ("mcp_host", .str s.mcpHost)]
    ++ (match s.claim with
       | some (c, reused) => [("claim", .str c), ("reused", .bool reused)]
       | none => [])
    ++ (match s.mcpPorts with
       | some (lo, hi) => [("mcp_ports", Json.arr #[Lean.toJson lo.toNat, Lean.toJson hi.toNat])]
       | none => []))

/-- Read a snapshot back. Strict: a snapshot that does not say where the pod is, or names a
    different run helper than this daemon stages (`Runner.protocol`), is one this daemon cannot
    pick up. -/
def Snapshot.fromJson? (j : Json) : Except String Snapshot := do
  let pod ← j.getObjValAs? String "pod"
  let image := (j.getObjValAs? String "image").toOption.getD "?"
  let created ← j.getObjValAs? Nat "created"
  let runner ← j.getObjValAs? String "runner"
  unless runner == runnerPath do
    throw s!"the pod was set up with run helper {runner}, and this daemon speaks {runnerPath}"
  let ns ← j.getObjValAs? String "namespace"
  let mcpHost ← j.getObjValAs? String "mcp_host"
  let mcpPorts := match j.getObjValAs? (Array Nat) "mcp_ports" with
    | .ok #[lo, hi] => some (UInt16.ofNat lo, UInt16.ofNat hi)
    | _ => none
  let claim := match j.getObjValAs? String "claim" with
    | .ok c => some (c, (j.getObjValAs? Bool "reused").toOption.getD true)
    | .error _ => none
  return { pod, image, claim, created, ns, mcpHost, mcpPorts }

/-- Whether this daemon's configuration can carry on a task whose pod a snapshot describes: same
    namespace, same MCP host, same MCP port range — what changing any of them across a deploy
    would break is said in the error. -/
def Snapshot.compatible (s : Snapshot) (cfg : Config) : Except String Unit := do
  unless s.ns == cfg.ns do
    throw s!"its pod is in namespace {s.ns}, and this daemon runs in {cfg.ns}"
  unless s.mcpHost == cfg.mcpHost do
    throw s!"its agent reaches the MCP server at {s.mcpHost}, and this daemon is configured with \
mcp_host {cfg.mcpHost}"
  unless s.mcpPorts == cfg.mcpPorts do
    throw "the mcp_ports range changed since it started"

/-- Everything a session's operations need about the pod they run in, whether this daemon created
    it or picked it up from the one before. -/
private structure PodContext where
  podName : String
  image : String
  /-- The configuration with `homePath` pointing at the claim, on a task volume. -/
  ecfg : Config
  volume : Option (TaskVolumes × String × Bool)
  staged : Array StagedPath
  workspaceMount : Option String
  /-- When the pod came to be, on this process's monotonic clock (see `finishBudget`). -/
  createdMs : Nat
  createdEpoch : Nat
  /-- The manifest, for `--debug`; `none` for a pod this daemon did not create. -/
  manifest : Option Json

/-- Let go of the task's claim, once its pod is gone — if it is still the task's to let go of. -/
private def releaseClaimOf (cfg : Config) (spec : SessionSpec)
    (volume : Option (TaskVolumes × String × Bool)) : IO Unit :=
  match volume with
  | some (_, claim, _) => releaseWorkspace cfg claim (spec.taskId.getD "")
  | none => pure ()

/-- Delete the pod, and say whether it is known to be gone. On a task volume it is waited for
    before the claim is let go of: a continuation that mounted it while a cancelled agent was still
    writing would be two agents in one tree. If the delete did not finish in time, the claim is
    left marked: `holderAlive` frees it once the pod really is gone. -/
private def removePodOf (cfg : Config) (podName : String)
    (volume : Option (TaskVolumes × String × Bool)) : IO Bool := do
  let (code, _, _) ← try kube cfg #["delete", "pod", podName, "--now", "--ignore-not-found",
                         if volume.isSome then "--timeout=120s" else "--wait=false"] (extra := 120)
          catch _ => pure (1, "", "")
  return code == 0

/-- Wait for a pod just created to become ready, and say how that ended.

    Ready, not merely created: the next thing `openSession` does is copy a repository through
    `kubectl exec`, which needs a container that has actually started. Up to
    `startup_timeout_seconds` for that, as one `kubectl wait` used to; in steps of
    `quotaPollSeconds`, so that between them it can ask whether the scheduler has placed the pod
    at all.

    A pod the namespace's quota admitted can still find no node with room: most often one pinned to
    a node (`nodeSelectorFor`) that is busy while the others are not. That is the full quota's case
    again — not the task's fault, and gone once tasks finish — so it is answered the same way: the
    pod is waited on for up to `SessionSpec.roomWaitSeconds` from when it was first seen without
    room, and then the task is `noNode`, which `openSession` turns into `noRoom` and the daemon
    into a `pending` entry. Cancellation and a stop end that wait as they end the quota's.

    The startup timeout does not run while the pod waits for room, and starts afresh when it stops
    waiting (`StartClock.since`): it is the time a placed pod gets to pull its image and start, and
    a pod that found a node after nine minutes needs that as much as one that found it at once.

    Only `Unschedulable` counts as unplaced (`podUnschedulable`), and of that only a node without
    room, or one away for now (unreachable, not ready, cordoned), is waited on as such
    (`unschedulableCause`). A pod no node will ever take as things are — a selector no node
    matches, a volume on a node it may not run on — fails at once with the scheduler's message,
    rather than going back to `pending` for ever. Anything else — an image that cannot be pulled,
    a container that will not start, another taint — waits out the startup timeout and fails, as
    before. Altogether a start takes at most `startCapMs`, however its reasons alternate.
    `podStartPoll` has the rule.

    `keepClaim` is called while it waits for a node, to keep the task's workspace claim marked as
    its own, as the quota loop does. -/
private def awaitPodReady (cfg : Config) (spec : SessionSpec) (podName : String)
    (keepClaim : IO Unit) : IO PodStart := do
  let startupMs := cfg.startupTimeoutSeconds * 1000
  let createdMs ← IO.monoMsNow
  let mut clock : StartClock := { since := createdMs, created := createdMs }
  repeat
    -- Waiting for room, the room wait's step; otherwise no further than the startup deadline.
    let left := (startupMs - ((← IO.monoMsNow) - clock.since)) / 1000
    let step := if clock.roomSince.isSome then quotaPollSeconds
      else max 1 (min quotaPollSeconds left)
    let (code, _, err) ← kube cfg #["wait", "--for=condition=Ready", s!"pod/{podName}",
      s!"--timeout={step}s"] (extra := step)
    if code == 0 then return .ready
    -- Not found, or no answer: nothing waiting longer would change.
    -- A `kubectl wait` killed for its time (`runBounded`) is a wait that ran out as well: the
    -- startup deadline (`podStartPoll`) is what ends the looking, not one stalled request.
    unless waitTimedOut err || code == timedOutCode do return .failed err
    let (_, scheduling, _) ← kube cfg #["get", "pod", podName, "-o", schedulingJsonPath]
    let (next, poll) := podStartPoll startupMs (spec.roomWaitSeconds * 1000) clock
      (← IO.monoMsNow) scheduling err
    clock := next
    match poll with
    | .wait => pure ()
    | .waitForRoom why first =>
      if first then
        IO.println s!"  [k8s] pod {podName} fits on no node it may run on; waiting for one \
(up to {spec.roomWaitSeconds}s): {why}"
      if (← spec.cancelled) || (← Exec.stopRequested) then return .gaveUp
      keepClaim
    | .done how@(.noNode _ _) =>
      if (← spec.cancelled) || (← Exec.stopRequested) then return .gaveUp
      return how
    | .done how => return how
  return .failed "the wait for the pod ended without an answer"

/-- The session over a pod that exists and is set up: the run helper staged, the checkout in.
    Shared by `openSession`, which has just made it so, and `reopenSession`, which finds it so. -/
private def sessionOf (cfg : Config) (spec : SessionSpec) (home : String) (ctx : PodContext) :
    IO Session := do
  let podName := ctx.podName
  let ecfg := ctx.ecfg
  let volume := ctx.volume
  let staged := ctx.staged
  let toPod := podPathOf spec ctx.workspaceMount
  let deletePod : IO Unit := do
    -- The last moment the task could still be picked up by another daemon: see
    -- `SessionSpec.beforeRelease`.
    spec.beforeRelease
    if ← removePodOf cfg podName volume then releaseClaimOf cfg spec volume
    else IO.eprintln s!"  [k8s] pod {podName} did not go away in time; its workspace claim stays \
marked until it does"
  -- The run id for a command nobody named: unique, and never one a task step would pick.
  let freshId (prefix_ : String) : IO String := return s!"{prefix_}-{← randomHex 4}"
  -- Each command gets its own environment file, so a later one cannot be handed an earlier one's
  -- variables by accident. Named after the run for a detached one.
  let putEnvFile (name : String) (env : Array (String × String)) : IO String := do
    let path := envFilePath name
    putFile cfg podName path (envFileContents env)
    return path
  -- What `syncBack` has warned of already, so a resident synced every few minutes says each
  -- refused tree and each conflict once rather than at every sync.
  let noted ← IO.mkRef ({} : Std.HashSet String)
  let snapshot : Snapshot := {
    pod := podName, image := ctx.image, created := ctx.createdEpoch
    claim := volume.map fun (_, c, reused) => (c, reused)
    ns := cfg.ns, mcpHost := cfg.mcpHost, mcpPorts := cfg.mcpPorts }
  return {
    id := s!"pod {cfg.ns}/{podName} ({ctx.image})"
    -- Every task starts from a new pod, so the repository's `init.sh` cannot rely on what a
    -- previous one installed — and the marker it leaves in the checkout, which is carried in here,
    -- would otherwise say it can.
    freshEnvironment := true
    -- The agent's conversation is a file under its `$HOME`. With an `emptyDir` home that is gone
    -- when the pod is, so a task cannot continue one an earlier task started; on a task volume,
    -- home is the chain's own and outlives the pod.
    carriesAgentState := volume.isSome
    workspaceReused := match volume with | some (_, _, reused) => reused | none => false
    -- Only a task on a task volume is worth coming back to: its tree and conversation are on the
    -- claim, and so is everything the next daemon's `close` has to finish with. A pod without one
    -- has nothing a new daemon could copy back to the slot it came from (see `docs/kubernetes.md`).
    snapshot := if volume.isSome && spec.taskId.isSome then some snapshot.toJson else none
    mcpEndpoint := fun e => pure { e with host := cfg.mcpHost }
    describe := fun run => do
      let envFile := envFilePath (run.runId.getD "agent")
      let rendered := String.intercalate " "
        ((#[cfg.kubectl] ++ execArgs cfg podName (run.stdio == .inherit)
           (runnerScript envFile (toPod run.workdir.toString)) run.command (run.args.map toPod)).toList.map shellEscape)
      let created := match ctx.manifest with
        | some m => s!"[debug] {cfg.kubectl} -n {cfg.ns} create -f - <<'EOF'\n{m.pretty}\nEOF\n"
        | none => s!"[debug] (pod {podName} was created by an earlier daemon)\n"
      return s!"{created}[debug] {rendered}\n[debug] (queued runs go through {runnerPath} start)"
    start := fun run => do
      -- Cancellation ends the agent, not the pod: `close` is the only thing that takes the pod
      -- down, because everything that has to happen after a cancelled task — `after.sh`, the
      -- checkout coming back, the status being written — is another `exec` into it.
      let settled ← IO.mkRef false
      match run.stdio with
      | .piped =>
        -- A queued agent: started detached through the run helper (`Exec.Runner`), so that it
        -- outlives this daemon, and followed from here. The id is the task's own for this step
        -- (`agent-<attempt>`), so a daemon that comes back to the task finds this agent rather
        -- than starting a second one in the same tree.
        let runId ← match run.runId with
          | some r => pure r
          | none => freshId "agent"
        let envFile ← putEnvFile runId run.env
        let argv := #["/bin/sh", "-c", runnerScript envFile (toPod run.workdir.toString) (guard := true),
          "orchestra", run.command] ++ run.args.map toPod
        let reply ← startRun cfg podName runId argv
        let replay ← match reply with
          | .existing n => do
            IO.println s!"  [k8s] {runId} was already running in pod {podName}; following it \
from the start ({n} bytes read before)"
            pure n
          | .started => pure 0
        detachedHandle cfg podName runId replay
      | .inherit =>
        -- An interactive session: `kubectl exec -i -t` puts a terminal on the connection, and the
        -- daemon's own streams go straight through, so the agent's TUI behaves as it does locally.
        let envFile ← putEnvFile s!"c{← randomHex 4}" run.env
        let args := execArgs cfg podName (interactive := true) (stdinOpen := true)
          (runnerScript envFile (toPod run.workdir.toString) (guard := true)) run.command (run.args.map toPod)
        let child ← IO.Process.spawn {
          cmd := cfg.kubectl, args
          stdin := .inherit, stdout := .inherit, stderr := .inherit }
        return { Handle.ofInheritChild child with
                 id := s!"pod {cfg.ns}/{podName}"
                 tryWait := guardedTryWait cfg podName settled child.tryWait
                 kill := killAgent cfg podName child.pid }
      | .stream =>
        -- An interactive session's agent: up for hours, one turn written in at a time. `-i`
        -- without `-t` is what carries a pipe rather than a terminal, so closing our end reaches
        -- the agent's stdin as the EOF that tells it there are no more turns — and stdout and
        -- stderr still arrive apart, which a TTY would merge.
        --
        -- Still a plain exec rather than a detached run: an interactive session that loses its
        -- daemon is put to sleep and woken on a new pod (`Interactive.reconcile`), and nothing
        -- would come back to a detached one. The run helper's `--stdin` is what that would use.
        let envFile ← putEnvFile s!"c{← randomHex 4}" run.env
        let args := execArgs cfg podName (interactive := false) (stdinOpen := true)
          (runnerScript envFile (toPod run.workdir.toString) (guard := true)) run.command (run.args.map toPod)
        let child ← IO.Process.spawn {
          cmd := cfg.kubectl, args
          stdin := .piped, stdout := .piped, stderr := .piped }
        let localPid := child.pid
        let handle ← Handle.ofStreamChild child
        return { handle with
                 id := s!"pod {cfg.ns}/{podName}"
                 tryWait := guardedTryWait cfg podName settled handle.tryWait
                 kill := killAgent cfg podName localPid }
    provide := fun grants => do
      -- Only orchestra's own content travels; a grant naming something the image supplies has
      -- nothing to carry, exactly as when the session was opened.
      for g in grants do
        -- From where orchestra wrote it, when that is not the same place in this machine's home:
        -- a file one run alone reads at a fixed path in its home (`PathGrant.hostPath`).
        if g.from_ == .orchestra then
          stagePath cfg podName (g.hostPath.getD (PathGrant.resolve home g).path)
            (PathGrant.resolve ecfg.homePath g).path
    -- Into the pod's own home, which is the run's alone (on a task volume, the chain's).
    putHomeFile := fun rel mode content =>
      putHomeFileInPod cfg podName ecfg.homePath rel mode content
    agentHome := some ecfg.homePath
    -- The memory directories, as `close` brings them back, with the pod kept: for a resident whose
    -- pod outlives many agent processes, at each warm sleep and cycle and on a timer. Each copy
    -- out of the pod bounded by `seconds`. Never throws: `syncOutReporting` warns, and the answer
    -- is whether every directory came back.
    syncBack := fun seconds => do
      let mut ok := true
      for st in memoryDirsOf staged do
        -- Nothing on this side to merge into, and nothing staged from it: nothing to bring back.
        unless ← System.FilePath.pathExists (System.FilePath.mk st.hostPath) do continue
        let outcome ← try
            syncOutReporting cfg podName st.hostPath st.podPath (merge := true)
              (alsoStaged := staged.map (·.podPath)) (seconds := seconds) (noted := some noted)
          catch e => do
            IO.eprintln s!"  [k8s] could not bring {st.hostPath} back from {podName}: {e}"
            pure .failed
        if outcome != .done then ok := false
      return ok
    runScript := fun script => do
      -- The repository's own scripts, run where the agent works. `bash` because that is what the
      -- daemon used when it ran them itself, and repositories were written against it. Detached,
      -- like the agent: a `validation.sh` half way through a build when the daemon restarts is
      -- picked up by the next one (`validate-<attempt>`), not started over.
      let runId ← match script.runId with
        | some r => pure r
        | none => freshId "script"
      let envFile ← putEnvFile runId #[]
      let argv := #["/bin/sh", "-c", runnerScript envFile (toPod script.workdir.toString),
        "orchestra", "bash", toPod script.path]
      discard <| startRun cfg podName runId argv
      -- Cancelled, the run is killed in the pod as an agent's is; the followers then see it end.
      let retire ← killOnCancel script.cancel (runControl cfg podName #["kill", runId, "5"])
      try
        match script.stdio with
        -- A hook's output belongs in the daemon log as it happens: the followers write straight
        -- into it.
        | .inherit =>
          let follow (stream : String) := IO.Process.spawn {
            cmd := "/bin/sh"
            args := Runner.followArgs cfg.kubectl cfg.ns podName runnerPath runId stream
            stdin := .null, stdout := .inherit, stderr := .inherit }
          let out ← follow "out"
          let err ← follow "err"
          let exitCode ← confirmExit cfg podName runId (← out.wait)
          discard err.wait
          return { exitCode }
        -- A repository's script is run, not conversed with; `.stream` is captured like `.piped`.
        | .piped | .stream =>
          let some (exitCode, stdout, stderr) ← collectRun cfg podName runId
            | throw (IO.userError s!"kubernetes: lost {runId} in pod {podName}")
          return { exitCode, output := (stdout ++ stderr).trimAscii.toString }
      finally retire
    close := do
      -- A pod that is already gone is the interesting case: it means something outside this daemon
      -- ended the task's environment — `deadline_seconds` expiring, an eviction, a node going
      -- away — and the difference between that and a transfer that failed is the difference
      -- between "retry it" and "the work is not there to retry".
      --
      -- Which is why "gone" and "could not ask" are not the same answer. A `kubectl` that fails
      -- for an API-server hiccup or an expired credential says nothing about whether the pod is
      -- there, and taking it as "gone" throws away a completed run's checkout and memories
      -- without ever attempting the copy. So the copy is attempted whenever the pod was not
      -- positively reported absent; `syncOut` already warns rather than throws if it cannot.
      let state ← podState cfg podName
      match state with
      | .gone =>
        IO.eprintln s!"  [k8s] pod {podName} is gone before the task finished with it — deleted, \
evicted, or past its {cfg.deadlineSeconds}s deadline_seconds. Nothing was copied back, so \
{spec.workdir} still holds what the agent started from, and anything the agent wrote to a memory \
directory is lost."
      | .unknown why =>
        IO.eprintln s!"  [k8s] could not ask the cluster whether pod {podName} is still there \
({why}) — trying to copy the task's work back anyway, on the chance that it is."
      | .present _ => pure ()
      unless state matches .gone do
        -- The finish command, if there is one, and the checkout it runs in: kept for after the
        -- loop, so that the memory directories and seeds are back before it starts.
        let mut finish : Option (String × String) := none
        for st in staged do
          -- A file is something orchestra handed the agent, never something it hands back.
          if st.writable && !st.isFile then
            if st.isWorkspace then
              match volume with
              | some (tv, _, _) =>
                -- The tree stays where it is, on the claim, for whatever continues this task: the
                -- daemon's checkout was only what a fresh workspace was filled from, and nothing
                -- reads it afterwards. What does come back is the build, as the head start for the
                -- next task that starts fresh on this repository.
                if let some command := tv.finishCommand then
                  finish := some (command, st.podPath)
                if let some seedDir := spec.seedDir then
                  exportSeeds cfg tv podName seedDir st.podPath
              | none =>
                -- `sync_back` is about the checkout, and only the checkout: an operator turns it
                -- off because the agent pushes its work and nothing local reads the tree afterwards.
                if cfg.syncBack then
                  syncOut cfg podName st.hostPath st.podPath (merge := false)
                    (alsoStaged := staged.map (·.podPath))
            else
              -- Memory directories come back either way. "The agent pushes its code" is not a
              -- reason to throw away what it learned, and a memory that does not outlive the pod
              -- is not a memory.
              syncOut cfg podName st.hostPath st.podPath (merge := true)
                (alsoStaged := staged.map (·.podPath))
        -- Last, and only in a pod that is still running: everything the task owes the daemon is
        -- back by now, so the most a slow or hung command can cost is its own result.
        if let some (command, mount) := finish then
          if state matches .present "Running" | .unknown _ then
            match finishBudget cfg.deadlineSeconds ctx.createdMs (← IO.monoMsNow) with
            | some seconds => runFinishCommand cfg podName command mount seconds
            | none => IO.eprintln s!"  [k8s] finish command skipped: pod {podName} is within \
minutes of its {cfg.deadlineSeconds}s deadline_seconds"
        if state matches .present "Failed" then
          IO.eprintln s!"  [k8s] pod {podName} ended in Failed — if the task itself looked fine, \
check whether it ran past deadline_seconds ({cfg.deadlineSeconds}s)."
      deletePod }

/-- Open a pod for one task, and hand back the handle on it. -/
def openSession (cfg : Config) (spec : SessionSpec) : IO Session := do
  spec.noteFoldersUnkept "kubernetes" "runs agents in pods without this machine's folders, so it \
does not get them"
  let home ← hostHome
  let image ← match imageFor cfg spec with
    | .ok i    => pure i
    | .error e => throw (IO.userError s!"kubernetes: {e}")
  -- Said once, so the pod running something other than what the task asked for is explained in
  -- the log rather than discovered when the task's first command is missing.
  if let some asked := spec.taskImage then
    if asked != image then
      IO.eprintln s!"  [k8s] {spec.label} asks to run in {asked}; {spec.repo.getD "its repository"} \
is pinned absolutely to {image} (execution.options.images), which wins"
  -- Likewise a pod sized other than the configured default: what it asked for is in the log, for
  -- the task that then waits on the quota or stays unscheduled.
  -- Only when they are used: something that is not an object falls back (`resourcesFor`).
  if let some r@(.obj _) := spec.resources then
    IO.println s!"  [k8s] {spec.label} asks for its own resources {r.compress}, in place of \
execution.options.resources"
  -- And a pod pinned other than the configured default: for the task that then waits for its node
  -- while the rest of the cluster has room (`nodeSelectorFor`).
  if let some n@(.obj _) := spec.nodeSelector then
    IO.println s!"  [k8s] {spec.label} asks for its own node selector {n.compress}, in place of \
execution.options.node_selector"
  -- A task volume only for what asks for one (`taskId`): `prepare` has nothing
  -- to continue and nothing worth keeping, and get the throwaway pod they always had.
  let volume : Option (TaskVolumes × String × Bool) ← match cfg.taskVolumes, spec.taskId with
    | some tv, some tid =>
      let (claim, reused) ← acquireWorkspaceClaim cfg tv spec tid
      if reused then
        IO.println s!"  [k8s] continuing on workspace volume {claim} ({spec.continuesFrom.getD "?"}'s)"
      else
        IO.println s!"  [k8s] new workspace volume {claim}"
      pure (some (tv, claim, reused))
    | _, _ => pure none
  -- On a task volume the checkout and `$HOME` are directories on the claim (see `TaskVolumes`);
  -- `ecfg` is the configuration with `homePath` pointing there, so every home-relative path the
  -- agent backend declared lands on the claim as well.
  let ecfg : Config := match volume with
    | some (tv, _, _) => { cfg with homePath := s!"{tv.mountPath}/home" }
    | none            => cfg
  let workspaceMount := volume.map (fun (tv, _, _) => s!"{tv.mountPath}/work")
  let staged ← markFiles (stagedPaths ecfg home spec workspaceMount)
  let podName := s!"orchestra-{← randomHex 6}"
  let manifest := podManifest ecfg spec podName image staged (volume.map (·.2.1))
  let dir := System.FilePath.mk s!"/tmp/orchestra-k8s-{← randomHex 8}"
  IO.FS.createDirAll dir
  let manifestPath := dir / "pod.json"
  IO.FS.writeFile manifestPath manifest.compress
  -- The claim is let go of whenever the pod is: when the task is done with it, and on every way
  -- of failing to start one. A claim made for this task and never used is deleted rather than kept:
  -- it holds an empty or half-copied tree, and a start that keeps failing would otherwise leave one
  -- behind per attempt.
  let abandonClaim : IO Unit := match volume with
    | some (_, claim, false) =>
      discard <| (try kube cfg #["delete", "pvc", claim, "--wait=false", "--ignore-not-found"]
                  catch _ => pure (0, "", ""))
    | _ => releaseClaimOf cfg spec volume
  -- A full quota is not the task's fault. It fills when something other than this daemon's own
  -- tasks holds pods there — a previous daemon's, an operator's — and failing every entry the
  -- queue reaches meanwhile empties the queue in seconds: on 2026-10-10 three hundred entries were
  -- spent that way in a quarter of an hour. So it is waited on, briefly, and then answered with
  -- `noRoom`, which puts the entry back to `pending`. Briefly because the task's credentials
  -- were minted before this and are ticking, and because a stop must not wait on it: a task with
  -- no pod yet is not one a drain should finish.
  let gaveUp : IO Bool := do return (← spec.cancelled) || (← Exec.stopRequested)
  let result ← try
      let mut waited := 0
      let mut announced := false
      let mut result ← kube cfg #["create", "-f", manifestPath.toString]
      while result.1 != 0 && quotaExceeded result.2.2 && waited < spec.roomWaitSeconds do
        unless announced do
          announced := true
          IO.println s!"  [k8s] namespace {cfg.ns} is at its quota; waiting for room \
(up to {spec.roomWaitSeconds}s): {result.2.2.trimAscii}"
        for _ in [0:quotaPollSeconds] do
          if ← gaveUp then break
          IO.sleep 1000
        if ← gaveUp then break
        waited := waited + quotaPollSeconds
        if let some (_, claim, _) := volume then renewWorkspace cfg claim (spec.taskId.getD "")
        result ← kube cfg #["create", "-f", manifestPath.toString]
      if announced && result.1 == 0 then
        IO.println s!"  [k8s] room in {cfg.ns} after {waited}s; pod {podName} created"
      pure result
    catch e =>
      try IO.FS.removeDirAll dir catch _ => pure ()
      abandonClaim
      throw e
  try IO.FS.removeDirAll dir catch _ => pure ()
  let (code, _, err) := result
  if code != 0 then
    -- A create that stalled may have been made all the same, and only its answer lost: the pod
    -- is removed in case, before its claim is let go of.
    if code == timedOutCode then deleteAfterStalledCreate cfg "pod" podName
    abandonClaim
    if ← spec.cancelled then
      throw (IO.userError s!"kubernetes: cancelled while waiting for room in namespace {cfg.ns}")
    if quotaExceeded err then
      throw (Exec.noRoom s!"namespace {cfg.ns} is at its quota: {err.trimAscii}")
    throw (IO.userError s!"kubernetes: could not create pod {podName}: {err.trimAscii}")
  -- When the pod came to be, near enough: its `activeDeadlineSeconds` counts from its start, which
  -- is no earlier, so a finish command budgeted from here cannot run into it (see `finishBudget`).
  let createdMs ← IO.monoMsNow
  let createdEpoch ← epochNow
  let failPod : IO Unit := do
    if ← removePodOf cfg podName volume then abandonClaim
  -- Ready, or the reason it is not (`awaitPodReady`). A pod no node has room for is deleted and
  -- its claim let go of like any other that failed to start, and the task put back as for a full
  -- quota — or, cancelled while it waited, told so as there.
  let keepClaim : IO Unit := match volume with
    | some (_, claim, _) => renewWorkspace cfg claim (spec.taskId.getD "")
    | none => pure ()
  match ← awaitPodReady cfg spec podName keepClaim with
  | .ready => pure ()
  | .noNode why away =>
    failPod
    -- Saying whether a node was away, which decides how long the daemon holds the entry back.
    throw (Exec.noRoom s!"no node has room for pod {podName}: {why}" (away := away))
  | .unplaceable why =>
    -- Not `noRoom`: put back, it would come back to the same answer for ever.
    failPod
    throw (IO.userError s!"kubernetes: pod {podName} can run on no node as things are \
(a node selector no node matches, or a workspace volume on a node the pod may not run on): {why}")
  | .gaveUp =>
    failPod
    if ← spec.cancelled then
      throw (IO.userError s!"kubernetes: cancelled while pod {podName} waited for a node")
    throw (Exec.noRoom s!"stopping while pod {podName} waited for a node")
  | .failed waitErr =>
    let why ← startupDiagnosis cfg podName
    failPod
    throw (IO.userError s!"kubernetes: pod {podName} did not become ready within \
{cfg.startupTimeoutSeconds}s ({why}): {waitErr.trimAscii}")
  try
    -- The run helper first: everything a queued task runs here goes through it (`Exec.Runner`).
    putFile cfg podName runnerPath Runner.runnerScript
    -- The directories the agent works in, made by the agent's own user (every `exec` runs as the
    -- image's user) before anything lands in them, so that they are its own and not root's — the
    -- checkout and, on a claim, `$HOME`. A no-op on a claim a predecessor left, where they exist.
    if let some ws := staged.find? (·.isWorkspace) then
      mkdirInPod cfg podName ws.podPath
    if volume.isSome then
      mkdirInPod cfg podName ecfg.homePath
    for st in staged do
      -- A file is written into the `emptyDir` above it; `stageIn` carries a directory's entries.
      if st.isFile then
        putFile cfg podName st.podPath (← IO.FS.readFile st.hostPath)
        continue
      match volume with
      | some (tv, _, reused) =>
        if st.isWorkspace then
          -- A continuation's tree is already on the claim, exactly as its predecessor left it;
          -- copying the daemon's checkout over it would undo the very thing it was kept for.
          unless reused do
            stageIn cfg podName st.hostPath st.podPath (staged.map (·.hostPath))
              (memory := st.isMemoryDir) (workspace := true) (borrow := spec.borrowedObjects)
            if let some seedDir := spec.seedDir then
              stageSeeds cfg tv podName seedDir st.podPath
        else
          stageIn cfg podName st.hostPath st.podPath (staged.map (·.hostPath))
            (memory := st.isMemoryDir)
      | none =>
        stageIn cfg podName st.hostPath st.podPath (staged.map (·.hostPath))
          (memory := st.isMemoryDir) (workspace := st.isWorkspace)
          (borrow := spec.borrowedObjects)
  catch e =>
    failPod
    throw e
  sessionOf cfg spec home {
    podName, image, ecfg, volume, staged, workspaceMount, createdMs, createdEpoch
    manifest := some manifest }

/-- Whether the pod and the run helper a snapshot names are there to be picked up: the pod
    `Running`, the helper of this daemon's protocol staged in it, and this daemon configured to reach
    it the same way (`Snapshot.compatible`). The cluster not answering is `unknown`, never `gone`:
    the pod may well be there, and treating it as gone would sweep up a task that is still running. -/
def probe (cfg : Config) (snapshot : Json) : IO ProbeResult := do
  let snap ← match Snapshot.fromJson? snapshot with
    | .ok s => pure s
    | .error e => return .gone s!"its pod snapshot cannot be used: {e}"
  if let .error e := snap.compatible cfg then return .gone e
  match ← podState cfg snap.pod with
  | .gone => return .gone s!"pod {snap.pod} is gone"
  | .present "Running" => pure ()
  | .present phase => return .gone s!"pod {snap.pod} is {phase}"
  | .unknown why => return .unknown why
  try
    let (code, _, err) ← kube cfg #["--request-timeout=30s", "exec", snap.pod, "--", "test", "-f",
      runnerPath]
    -- `test` answering no is the pod saying it has no helper; anything else is not knowing.
    if code == 0 then return .alive
    if code == 1 && err.trimAscii.isEmpty then return .gone s!"pod {snap.pod} has no run helper"
    return .unknown err.trimAscii.toString
  catch e => return .unknown (toString e)

/-- Open again the pod a previous daemon opened for this task (`Backend.reattach`).

    `spec` is what the task was opened with, rebuilt by the task runner the same way; from it and
    the snapshot this recovers everything `openSession` worked out — the staged paths and where they
    are in the pod, the claim, the configuration with `$HOME` on it — without creating or copying
    anything. The session it hands back closes the pod exactly as the original would have: the
    memories and seeds come back, the finish command runs (or is followed, if the last daemon had
    started it), the pod goes and the claim is let go of. -/
def reopenSession (cfg : Config) (snapshot : Json) (spec : SessionSpec) : IO Session := do
  let home ← hostHome
  let snap ← match Snapshot.fromJson? snapshot with
    | .ok s => pure s
    | .error e => throw (IO.userError s!"kubernetes: cannot read the task's pod snapshot: {e}")
  let volume : Option (TaskVolumes × String × Bool) ← match cfg.taskVolumes, snap.claim with
    | some tv, some (claim, reused) => pure (some (tv, claim, reused))
    | none, some (claim, _) =>
      throw (IO.userError s!"kubernetes: the task's pod mounts workspace volume {claim}, and this \
daemon's configuration has no task_volumes")
    | _, none => pure none
  let ecfg : Config := match volume with
    | some (tv, _, _) => { cfg with homePath := s!"{tv.mountPath}/home" }
    | none            => cfg
  let workspaceMount := volume.map (fun (tv, _, _) => s!"{tv.mountPath}/work")
  let staged ← markFiles (stagedPaths ecfg home spec workspaceMount)
  if let .error e := snap.compatible cfg then
    throw (IO.userError s!"kubernetes: cannot carry the task on: {e}")
  -- Asked again for four minutes: the startup check may have found the cluster not answering, and
  -- the pod is not to be given up on for an API server that is slow to come back.
  let mut state ← podState cfg snap.pod
  for _ in [0:24] do
    if state matches .unknown _ then
      IO.sleep 10000
      state ← podState cfg snap.pod
  match state with
  | .present "Running" => pure ()
  | .present phase =>
    throw (IO.userError s!"kubernetes: pod {snap.pod} is {phase}, not Running")
  | .gone => throw (IO.userError s!"kubernetes: pod {snap.pod} is gone")
  | .unknown why => throw (IO.userError s!"kubernetes: could not ask for pod {snap.pod}: {why}")
  let (code, _, err) ← kube cfg #["exec", snap.pod, "--", "test", "-f", runnerPath]
  if code != 0 then
    throw (IO.userError s!"kubernetes: pod {snap.pod} has no run helper at {runnerPath} \
({err.trimAscii})")
  -- The pod's age, carried over to this process's monotonic clock, for `finishBudget`.
  let nowMs ← IO.monoMsNow
  let ageMs := ((← epochNow) - snap.created) * 1000
  IO.println s!"  [k8s] picked up pod {cfg.ns}/{snap.pod} again{match snap.claim with
    | some (c, _) => s!" (workspace volume {c})" | none => ""}"
  sessionOf cfg spec home {
    podName := snap.pod, image := snap.image, ecfg, volume, staged, workspaceMount
    createdMs := nowMs - ageMs, createdEpoch := snap.created, manifest := none }

/-- Check that `kubectl` is here and that it may do what this backend does.

    The permission check is `create pods` alone, which is the one that fails first and the one an
    operator most often forgets; the rest of the verbs are named in the error so that fixing it is
    a single edit to a Role rather than a sequence of failed tasks. -/
def preflight (cfg : Config) : IO (Except String Unit) := do
  if let some p := cfg.imagePullPolicy then
    unless ["Always", "IfNotPresent", "Never"].contains p do
      return .error s!"execution.options.image_pull_policy is '{p}'; Kubernetes accepts only \
Always, IfNotPresent or Never"
  try
    let version ← IO.Process.output { cmd := cfg.kubectl, args := #["version", "--client=true"] }
    if version.exitCode != 0 then
      return .error s!"'{cfg.kubectl}' could not be run: {version.stderr.trimAscii}"
  catch _ =>
    return .error s!"'{cfg.kubectl}' is not on PATH. This backend drives the cluster through it."
  let (code, out, err) ← kube cfg #["auth", "can-i", "create", "pods"]
  if code != 0 || out.trimAscii.toString != "yes" then
    return .error s!"this daemon may not create pods in namespace '{cfg.ns}' \
({(out ++ err).trimAscii}). It needs create/get/list/watch/delete on pods, create on pods/exec, \
and get on pods/log; patch on pods is optional (without it a leftover pod that cannot be reached \
is kept by its age, leftover_keep_seconds, rather than by counted start-up sweeps)."
  -- `patch` is only for counting the sweeps that keep a leftover pod (`keepLeftover`), which fall
  -- back to the pod's age without it; worth a warning, not a refusal.
  let (pc, pout, _) ← kube cfg #["auth", "can-i", "patch", "pods"]
  if pc != 0 || pout.trimAscii.toString != "yes" then
    IO.eprintln s!"  [k8s] warning: this daemon may not patch pods in namespace '{cfg.ns}'. \
Without it a leftover pod that cannot be reached is kept until it is \
{cfg.leftoverKeepSeconds}s old (leftover_keep_seconds) instead of for leftover_keep_sweeps \
start-up sweeps; grant patch on pods to count them."
  -- Task volumes need their own verbs, and a Role written for the pods alone is the usual way to
  -- be missing them: every task would then fail at its first `kubectl create pvc`.
  if cfg.taskVolumes.isSome then
    for verb in ["get", "list", "create", "patch", "delete"] do
      let (code, out, err) ← kube cfg #["auth", "can-i", verb, "persistentvolumeclaims"]
      if code != 0 || out.trimAscii.toString != "yes" then
        return .error s!"task_volumes is set, but this daemon may not {verb} \
persistentvolumeclaims in namespace '{cfg.ns}' ({(out ++ err).trimAscii}). It needs \
get/list/create/patch/delete on persistentvolumeclaims as well as what pods need."
  return .ok ()

/-- Pods as `reclaim` lists them: `<name>\t<orchestra.dev/task>\t<creationTimestamp>` per line,
    the second empty for a pod without the label; the third may be missing. Lines that are none of
    these are dropped. -/
def parsePodRows (out : String) : List (String × String × String) :=
  (out.splitOn "\n").filterMap fun line =>
    let row (n t c : String) :=
      let n := n.trimAscii.toString
      if n.isEmpty then none else some (n, t.trimAscii.toString, c.trimAscii.toString)
    match line.splitOn "\t" with
    | [n, t] => row n t ""
    | [n, t, c] => row n t c
    | _ => none

/-- `parsePodRows` without the creation times. -/
def parsePodTasks (out : String) : List (String × String) :=
  (parsePodRows out).map fun (n, t, _) => (n, t)

/-- How long `salvageMemory` gives each attempt to copy one memory directory out of a pod. -/
def salvageSeconds : Nat := 120

/-- How long the start-up sweep waits for all of its `salvageMemory` copies together, which run at
    once: the daemon's start waits on them. A pod whose copy is not done by then is kept. -/
def salvageBudgetSeconds : Nat := 600

/-- The annotation counting the start-up sweeps that have kept a leftover pod (`keepLeftover`). -/
def keptAnnotation : String := "orchestra.dev/kept-by-sweeps"

/-- The annotation holding when (epoch seconds) the first sweep kept a leftover pod
    (`keepLeftover`). -/
def keptSinceAnnotation : String := "orchestra.dev/kept-since"

/-- A `metadata.creationTimestamp` (RFC 3339) in epoch seconds, by `date`; `none` when it is not
    one. -/
def epochOfTimestamp (stamp : String) : IO (Option Nat) := do
  if stamp.isEmpty then return none
  try
    let out ← IO.Process.output { cmd := "date", args := #["-u", "-d", stamp, "+%s"] }
    if out.exitCode != 0 then return none
    return out.stdout.trimAscii.toString.toNat?
  catch _ => return none

/-- Keep `podName`, a leftover whose memory directories did not come back for `why`, to the next
    start's sweep — unless it has been kept long enough already: then it is given up, memory and
    all, and that is said. Nothing else bounds a kept pod: a resident's has no
    `activeDeadlineSeconds`. Answers whether the pod may be removed. Never throws.

    Long enough is both `Config.leftoverKeepSweeps` sweeps, counted in the pod's `keptAnnotation`,
    and `Config.leftoverKeepSeconds` since the first of them (`keptSinceAnnotation`), so that
    restarts in quick succession do not use the bound up in minutes. Counting needs `patch` on
    pods, which a Role may not grant: when the count cannot be read or written, the pod's age
    (`created`, from the listing, or its own `metadata.creationTimestamp`) against
    `Config.leftoverKeepSeconds` decides instead, so a pod that cannot be reached is never kept
    for ever. A count that could not be read is not written either, rather than started again from
    nothing. -/
def keepLeftover (cfg : Config) (podName why : String) (created : String := "") : IO Bool := do
  let giveUp (because : String) : IO Bool := do
    IO.eprintln s!"  [k8s] WARNING: removing pod {podName}, left over from a previous daemon, \
although {why}: {because}. The daemon keeps its older copy of its memory directories, and \
anything written there since the last sync is lost"
    return true
  let keep (more : String) : IO Bool := do
    IO.eprintln s!"  [k8s] WARNING: keeping pod {podName}, left over from a previous daemon: \
{why}. Its memory directories have not come back. The next start's sweep tries again; {more}"
    return false
  -- The fallback: the pod's age alone.
  let byAge (stamp : String) (because : String) : IO Bool := do
    match ← epochOfTimestamp stamp with
    | none => keep s!"{because}, and its age is not known either, so nothing bounds this"
    | some born =>
      let age := (← epochNow) - born
      if age ≥ cfg.leftoverKeepSeconds then
        giveUp s!"{because}, and it is {age}s old (leftover_keep_seconds is \
{cfg.leftoverKeepSeconds})"
      else
        keep s!"{because}, so it is removed once it is {cfg.leftoverKeepSeconds}s old \
(leftover_keep_seconds), whether its memory came back or not; it is {age}s old"
  if cfg.leftoverKeepSweeps == 0 then
    return ← giveUp "leftover_keep_sweeps is 0"
  try
    let (code, out, err) ← kube cfg #["--request-timeout=30s", "get", "pod", podName, "-o",
      "jsonpath={.metadata.creationTimestamp}{\"\\t\"}\
{.metadata.annotations.orchestra\\.dev/kept-by-sweeps}{\"\\t\"}\
{.metadata.annotations.orchestra\\.dev/kept-since}"]
    let fields := (out.trimAscii.toString.splitOn "\t").map (·.trimAscii.toString)
    let field (i : Nat) := fields.getD i ""
    let count? : Option Nat := if field 1 == "" then some 0 else (field 1).toNat?
    match code == 0, count? with
    | true, some kept =>
      let stamp := if field 0 == "" then created else field 0
      let now ← epochNow
      let since := (field 2).toNat?.getD now
      if kept ≥ cfg.leftoverKeepSweeps && now - since ≥ cfg.leftoverKeepSeconds then
        return ← giveUp s!"{kept} start-up sweep(s) have kept it already, over {now - since}s \
(leftover_keep_sweeps is {cfg.leftoverKeepSweeps}, leftover_keep_seconds is \
{cfg.leftoverKeepSeconds})"
      let (ac, _, aerr) ← kube cfg #["--request-timeout=30s", "annotate", "--overwrite", "pod",
        podName, s!"{keptAnnotation}={kept + 1}", s!"{keptSinceAnnotation}={since}"]
      if ac != 0 then
        return ← byAge stamp s!"this sweep could not be counted on it ({aerr.trimAscii})"
      keep s!"it is kept by at least {cfg.leftoverKeepSweeps} sweep(s) (leftover_keep_sweeps) over \
at least {cfg.leftoverKeepSeconds}s (leftover_keep_seconds), this is {kept + 1}, and removed after \
that whether its memory came back or not"
    | _, _ =>
      byAge created s!"the sweeps that kept it could not be read ({(err ++ out).trimAscii})"
  catch e =>
    byAge created s!"the sweeps that kept it could not be read: {e}"

/-- Bring the memory directories of `podName`, a pod a previous daemon left behind, back to the
    daemon's disk before `reclaim` removes it — merged, as `close` merges them (`syncOutReporting`),
    so the host's copy is never made older by it. Answers whether the pod may be removed now.

    Where they are comes from the pod's `memoryAnnotation`, which the daemon wrote when it created
    the pod; but anyone who may edit pods in the namespace may edit it too, so a host path is
    written to only if `mayBringBack` says it is one of the daemon's memory directories.

    The pod is the only copy of what its agent wrote since the last sync, so it may go only when
    that is safe or hopeless: every directory came back, it has none, it is gone or no longer
    running, or the copy failed for a reason a second try would not change (said loudly: the
    daemon keeps its older copy). When the cluster could not be reached, even after the attempts
    `retryOnConnection` makes, the pod is kept to the next start's sweep, by at most
    `Config.leftoverKeepSweeps` sweeps (`keepLeftover`), and that is said loudly too. Never
    throws. -/
def salvageMemory (cfg : Config) (podName : String) (mayBringBack : String → IO Bool)
    (created : String := "") : IO Bool := do
  let keepIt (why : String) : IO Bool := keepLeftover cfg podName why created
  try
    let (code, out, err) ← retryOnConnection cfg s!"reading pod {podName}'s memory directories"
      fun _ => kube cfg #["--request-timeout=30s", "get", "pod", podName, "-o",
        "jsonpath={.metadata.annotations.orchestra\\.dev/memory}"]
    if code != 0 then
      if connectionFailure err then
        return ← keepIt s!"the cluster could not be asked which memory directories it holds \
({err.trimAscii})"
      IO.eprintln s!"  [k8s] WARNING: could not read which memory directories pod {podName} holds \
({err.trimAscii}); removing it without bringing them back, so the daemon keeps its older copy"
      return true
    let dirs := parseMemoryAnnotation out
    if dirs.isEmpty then return true
    match ← podState cfg podName with
    | .present "Running" | .unknown _ => pure ()
    | state =>
      let what := match state with
        | .present phase => s!"is {phase}"
        | _ => "is gone"
      IO.eprintln s!"  [k8s] WARNING: pod {podName} {what}, so its memory directories \
({String.intercalate ", " (dirs.toList.map (·.1))}) cannot be brought back; the daemon keeps its \
older copy, and anything written there since the last sync is lost"
      return true
    let mut unreachable : Array String := #[]
    for (host, pod) in dirs do
      unless ← mayBringBack host do
        IO.eprintln s!"  [k8s] warning: pod {podName} names {host} as a memory directory, which \
is not one of this daemon's; not copied"
        continue
      let outcome ← try
          syncOutReporting cfg podName host pod (merge := true)
            (alsoStaged := dirs.map (·.2)) (seconds := some salvageSeconds) (retry := true)
        catch e => do
          IO.eprintln s!"  [k8s] warning: {e}"
          pure .failed
      match outcome with
      | .done => IO.println s!"  [k8s] brought {host} back from pod {podName} before removing it"
      | .unreachable => unreachable := unreachable.push host
      -- A refused tree was said already, with its links; no agent is left to fix them.
      | .refused _ | .failed =>
        IO.eprintln s!"  [k8s] WARNING: could not bring {host} back from pod {podName} before \
removing it; the daemon keeps its older copy, and anything written there since the last sync is lost"
    if unreachable.isEmpty then return true
    keepIt s!"the copy of {String.intercalate ", " unreachable.toList} could not reach it"
  catch e =>
    keepIt s!"bringing its memory directories back failed: {e}"

/-- Run `salvageMemory` for every pod in `pods` at once, and answer the ones that may be removed:
    those whose salvage said so within `budgetSeconds` all told. One still copying then is kept
    (`keepLeftover`, so by a bounded number of sweeps), with a warning; its copy carries on and
    merges as any other would. `created` is each pod's `metadata.creationTimestamp`, as listed. -/
def salvageAll (cfg : Config) (pods : Array String) (mayBringBack : String → IO Bool)
    (budgetSeconds : Nat := salvageBudgetSeconds) (created : String → String := fun _ => "") :
    IO (Array String) := do
  let deadline := (← IO.monoMsNow) + budgetSeconds * 1000
  let tasks ← pods.mapM fun pod => do
    return (pod, ← IO.asTask (prio := .dedicated) (salvageMemory cfg pod mayBringBack (created pod)))
  let mut removable := #[]
  for (pod, t) in tasks do
    while !(← IO.hasFinished t) && (← IO.monoMsNow) < deadline do IO.sleep 100
    if !(← IO.hasFinished t) then
      if ← keepLeftover cfg pod s!"its memory directories did not come back within {budgetSeconds}s"
        (created pod)
      then removable := removable.push pod
      continue
    match t.get with
    | .ok true => removable := removable.push pod
    | _ => pure ()
  return removable

/-- Remove every pod a previous daemon left behind (`Backend.reclaim`).

    Every pod `app.kubernetes.io/managed-by=orchestra` in the namespace is a candidate, whatever
    its `orchestra.dev/instance` — or none, for pods a version that did not set it created — and
    `isLeftover` decides each one by its `orchestra.dev/task` label: removed only if this daemon's
    own database knows that task or session and does not have it running. So the instance label
    is not what protects another daemon's pods; their ids are not in this database. A pod without
    a task label is never removed.

    What this removes, then: queued tasks whose agents died with their `kubectl exec` streams,
    and interactive sessions — which `Interactive.reconcile` has just put to sleep, and whose next
    turn opens a new pod on the same claim (and would remove a leftover of its own anyway: see the
    `ownHold` case of `acquireWorkspaceClaim`). Nothing in them is lost by removing them. With task
    volumes the tree and the conversation are on the claim, not in the pod; without them the pod's
    `emptyDir` held the only copy of what the agent did since the last sync, and no daemon can
    reach it again either way.

    Waited for with task volumes, as `removePod` waits: the pod's agent may outlive the stream
    that started it, and the continuations the daemon is about to queue (`Queue.resumeEntryFor`)
    and the sessions about to wake take over these very claims. `holderAlive` judges a pod that is
    still terminating to be alive, so a continuation that came too soon would be refused the
    workspace it exists to continue in. Without task volumes nothing waits on them, and the
    delete is fire-and-forget.

    The listing carries a request timeout and the delete its own `--timeout` (or a request timeout,
    when it does not wait), so an API server that does not answer cannot hold the start for long.
    Best effort, like the retention sweep: a cluster that cannot be reached here
    is logged, and the pods fall back to `activeDeadlineSeconds` (a resident's has none: it waits
    for the next start).

    Before a pod is removed its memory directories are brought back (`salvageMemory`, every pod at
    once within one budget, `salvageAll`), as `close` would have: a daemon killed at the end of its
    drain never closed its residents' pods, and without this whatever they had learned since their
    last sync went with them. A pod whose copy could not reach it is kept for the next start, by
    at most `Config.leftoverKeepSweeps` sweeps (`keepLeftover`). -/
def reclaim (cfg : Config) (isLeftover : String → IO Bool)
    (mayBringBack : String → IO Bool := fun _ => pure false) : IO Unit := do
  try
    let (code, out, err) ← kube cfg #["--request-timeout=30s", "get", "pods", "-l",
      "app.kubernetes.io/managed-by=orchestra", "-o",
      "jsonpath={range .items[*]}{.metadata.name}{\"\\t\"}{.metadata.labels.orchestra\\.dev/task}{\"\\t\"}{.metadata.creationTimestamp}{\"\\n\"}{end}"]
    if code != 0 then
      IO.eprintln s!"  [k8s] could not list orchestra's pods: {err.trimAscii}"
      return
    let mut leftovers : Array (String × String) := #[]
    let rows := parsePodRows out
    for (pod, task, _) in rows do
      if task.isEmpty then continue
      if ← isLeftover task then leftovers := leftovers.push (pod, task)
    if leftovers.isEmpty then
      IO.println "  [k8s] no pods left over from a previous daemon"
      return
    IO.println s!"  [k8s] found {leftovers.size} pod(s) left over from a previous daemon: \
{String.intercalate ", " (leftovers.toList.map fun (p, t) => s!"{p} ({t})")}"
    let created (pod : String) : String :=
      (rows.find? (·.1 == pod)).map (·.2.2) |>.getD ""
    let removable ← salvageAll cfg (leftovers.map (·.1)) mayBringBack (created := created)
    if removable.isEmpty then return
    IO.println s!"  [k8s] removing {String.intercalate ", " removable.toList}"
    let waitArgs := if cfg.taskVolumes.isSome then #["--timeout=120s"]
      else #["--wait=false", "--request-timeout=30s"]
    -- No `--request-timeout` on the waiting delete: it bounds every request kubectl makes, the
    -- watch `--timeout` waits on included, and would end that wait at thirty seconds; `--timeout`
    -- bounds it instead. The one that does not wait has only the delete request to bound.
    let (dc, _, derr) ← kube cfg (#["delete", "pod"]
      ++ removable ++ #["--now", "--ignore-not-found"] ++ waitArgs) (extra := 120)
    if dc != 0 then
      IO.eprintln s!"  [k8s] could not remove every leftover pod: {derr.trimAscii}"
  catch e =>
    IO.eprintln s!"  [k8s] could not remove leftover pods: {e}"


/-- Remove every pod opened for task `taskId`, and say whether they are confirmed gone
    (`Backend.removeTask`). Unlike `reclaim`, which is best effort, this answers: `false` whenever
    the cluster could not be asked, the delete did not finish, or a pod is still listed after it. -/
def removeTask (cfg : Config) (taskId : String) : IO Bool := do
  let selector := s!"app.kubernetes.io/managed-by=orchestra,orchestra.dev/task={labelValue taskId}"
  for attempt in [0:3] do
    if attempt > 0 then IO.sleep 10000
    try
      let (dc, _, derr) ← kube cfg #["delete", "pods", "-l", selector, "--now",
        "--ignore-not-found", "--timeout=120s"] (extra := 120)
      if dc != 0 then
        IO.eprintln s!"  [k8s] could not delete the pods of {taskId}: {derr.trimAscii}"
        continue
      let (lc, out, lerr) ← kube cfg #["--request-timeout=30s", "get", "pods", "-l", selector,
        "-o", "name"]
      if lc != 0 then
        IO.eprintln s!"  [k8s] could not confirm the pods of {taskId} are gone: {lerr.trimAscii}"
        continue
      if out.trimAscii.isEmpty then return true
    catch e => IO.eprintln s!"  [k8s] could not remove the pods of {taskId}: {e}"
  return false

/-- Kubernetes as an execution backend. -/
def factory : BackendFactory where
  name := "kubernetes"
  summary := "one pod per task, on a cluster reached through kubectl"
  make options := do
    let cfg ← Config.fromJson options
    return {
      name := "kubernetes"
      -- The agent is off this machine, so the MCP server has to listen somewhere it can reach —
      -- and every connection to it then carries a per-run token, minted with the server.
      exposure := .network cfg.mcpBind cfg.mcpPorts
      mcpEndpoint := fun e => pure { e with host := cfg.mcpHost }
      preflight := preflight cfg
      persistentWorkspaces := cfg.taskVolumes.isSome
      reclaim := fun isLeftover mayBringBack => reclaim cfg isLeftover mayBringBack
      removeTask := removeTask cfg
      openSession := openSession cfg
      reattach := some (reopenSession cfg)
      probe := probe cfg }

end Orchestra.Exec.Kubernetes
