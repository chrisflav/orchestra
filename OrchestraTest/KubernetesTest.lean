import OrchestraTest.TestM
import Orchestra

open Lean (Json)
open Orchestra
open Orchestra.Exec

/-!
# The Kubernetes execution backend

A pod spec is this backend's ruleset, exactly as an argument vector is landrun's, and it is checked
here the same way: by rendering it, without a cluster to send it to. What the tests hold onto is
that the pod says what the task asked for — the checkout mounted where the daemon has it, a
container that stays up so everything the task consists of can run in it, no credential anywhere a
cluster reader could find one — and that the shell each command runs under does what it claims,
which is checked by running it.

What cannot be checked without a cluster is `kubectl` itself: creating the pod, the copies in and
out, the exec streams. Those are IO against a real API server; what stands in for a test of them is
that each has one job and says so.
-/

namespace OrchestraTest.Kubernetes

open Orchestra.Exec.Kubernetes

private def options (extra : List (String × Json) := []) : Json :=
  Json.mkObj ([("image", .str "ghcr.io/example/agent:1"),
               ("mcp_host", .str "orchestra.orchestra.svc.cluster.local")] ++ extra)

private def config (extra : List (String × Json) := []) : Config :=
  match Config.fromJson (options extra) with
  | .ok c    => c
  | .error _ => { image := "unparsed", mcpHost := "unparsed" }

/-- What a task's session is opened with: the checkout it runs on, and every path it was granted.
    The grants are what `Sandbox.grantsFor` produces for a task with plugins and memories. -/
private def sampleSession : SessionSpec := {
  workdir := System.FilePath.mk "/var/lib/orchestra/work/acme-widgets-slot0"
  label   := "t-1234"
  grants  := #[
    { path := "/var/lib/orchestra/work/acme-widgets-slot0", access := .rwx, required := true
    , from_ := .orchestra },
    { path := "/tmp", access := .rw, required := true },
    { path := "/usr", access := .rox },
    { path := ".claude", access := .rw, scope := .home, required := true },
    { path := "/opt/orchestra/plugins", access := .rox, from_ := .orchestra },
    { path := "/var/lib/orchestra/memories/acme", access := .rw, from_ := .orchestra }]
}

private def staged : Array StagedPath := stagedPaths (config) "/home/daemon" sampleSession

private def imageOf (cfg : Config) (spec : SessionSpec) : String :=
  match imageFor cfg spec with | .ok i => i | .error _ => "<refused>"

private def manifest : Json :=
  podManifest (config) sampleSession "orchestra-abc123" (imageOf (config) sampleSession) staged

private def container : Option Json :=
  match manifest.getObjVal? "spec" |>.toOption |>.bind (·.getObjVal? "containers" |>.toOption) with
  | some (.arr cs) => cs[0]?
  | _              => none

private def mountPaths : List String :=
  match container.bind (·.getObjVal? "volumeMounts" |>.toOption) with
  | some (.arr ms) => ms.toList.filterMap (·.getObjValAs? String "mountPath" |>.toOption)
  | _              => []

/-! ## Configuration -/

@[test]
def theSettingThatCannotBeGuessedIsRequired : Test := do
  -- `mcp_host` is the quiet one: nothing can guess where a pod reaches this daemon, and a wrong
  -- answer is a pod that starts, an agent that finds no tools, and a task done by hand. So it is
  -- refused before a task can depend on it.
  match Config.fromJson (Json.mkObj [("image", .str "i")]) with
  | .ok _    => TestM.fail "a config with no mcp_host was accepted"
  | .error e =>
    TestM.assert (AgentDef.containsCI e "mcp_host") "the error names the missing mcp_host"
    TestM.assert (AgentDef.containsCI e "no tools") "and says what it costs to leave it out"

@[test]
def anAbsentImageMeansTheOneOrchestraPublishes : Test := do
  -- `image` used to be required for the same reason, on the grounds that a guess would be a pod
  -- that starts and cannot run anything. There is now an image to guess, built and published by
  -- this repository, so the guess runs.
  match Config.fromJson (Json.mkObj [("mcp_host", .str "h")]) with
  | .error e => TestM.fail s!"a config with no image was refused: {e}"
  | .ok c    =>
    TestM.assertEqual c.image defaultImage (msg := "an absent image is the published one")
    TestM.assert (AgentDef.containsCI c.image "orchestra-agent")
      "and that is orchestra's own agent image"
  -- Naming one still wins — the default is a fallback, not an override.
  match Config.fromJson (Json.mkObj [("mcp_host", .str "h"), ("image", .str "registry/mine:1")]) with
  | .error e => TestM.fail s!"an explicit image was refused: {e}"
  | .ok c    => TestM.assertEqual c.image "registry/mine:1" (msg := "an explicit image is kept")
  -- Present-and-unreadable is not "absent". Somebody writing `"image": 3` is trying to name an
  -- image, and silently running a different one is the failure this field exists to prevent.
  for bad in [Json.num 3, Json.mkObj [], Json.arr #[.str "i"]] do
    match Config.fromJson (Json.mkObj [("mcp_host", .str "h"), ("image", bad)]) with
    | .ok c    => TestM.fail s!"image {bad.compress} was accepted as {c.image}"
    | .error e => TestM.assert (AgentDef.containsCI e "image") "the error names the key"

@[test]
def defaultsAreTheOnesAClusterUsuallyWants : Test := do
  let c := config
  TestM.assertEqual c.ns "default" (msg := "namespace")
  TestM.assertEqual c.kubectl "kubectl" (msg := "kubectl binary")
  TestM.assertEqual c.mcpBind "0.0.0.0" (msg := "the daemon binds where a pod can reach it")
  TestM.assert c.syncBack "the checkout comes back by default"
  TestM.assertEqual c.leftoverKeepSweeps 3 (msg := "an unreachable leftover is kept by three sweeps")
  TestM.assertEqual c.leftoverKeepSeconds 21600 (msg := "and for six hours")
  TestM.assertEqual c.homePath "/home/agent" (msg := "home")

@[test]
def clusterSpecificSettingsAreReadThrough : Test := do
  let c := config [("namespace", .str "orchestra"),
                   ("service_account", .str "orchestra-runner"),
                   ("sync_back", .bool false),
                   ("leftover_keep_sweeps", .num 0),
                   ("leftover_keep_seconds", .num 600),
                   ("excludes", .arr #[.str ".lake"]),
                   ("image_pull_secrets", .arr #[.str "ghcr"])]
  TestM.assertEqual c.ns "orchestra" (msg := "namespace")
  TestM.assertEqual c.serviceAccount (some "orchestra-runner") (msg := "service account")
  TestM.assert (!c.syncBack) "sync_back can be turned off"
  TestM.assertEqual c.leftoverKeepSweeps 0 (msg := "leftover_keep_sweeps")
  TestM.assertEqual c.leftoverKeepSeconds 600 (msg := "leftover_keep_seconds")
  TestM.assertEqual (excludeArgs c) #["--exclude", ".lake"] (msg := "excludes become tar flags")
  TestM.assertEqual c.imagePullSecrets #["ghcr"] (msg := "pull secrets")

@[test]
def anMcpHostHasToBeAHost : Test := do
  -- It is interpolated into the shell pipeline the agent's MCP client runs, and rendered into
  -- that client's config in JSON and in TOML. Refused here, where the key can be named.
  for bad in ["orchestra.svc; id", "orchestra svc", "orchestra\"svc", "$(id)"] do
    match Config.fromJson (Json.mkObj [("image", .str "i"), ("mcp_host", .str bad)]) with
    | .ok _    => TestM.fail s!"mcp_host '{bad}' was accepted"
    | .error e => TestM.assert (AgentDef.containsCI e "mcp_host") "the error names the key"

@[test]
def anExcludeHasToBeAPathOrAGlob : Test := do
  -- `syncOut` matches these against the old checkout as globs, unquoted, to carry the excluded
  -- paths across the wholesale swap. What may appear in one is pinned for that reason.
  for good in [".lake", "target", "node_modules", "build/*", "*.log"] do
    match Config.fromJson (options [("excludes", .arr #[.str good])]) with
    | .ok c    => TestM.assertEqual c.excludes #[good] (msg := s!"'{good}' is a pattern")
    | .error e => TestM.fail s!"'{good}' was rejected: {e}"
  for bad in ["/etc", "../../etc", "a; rm -rf /", "$(id)", "a`id`", ""] do
    match Config.fromJson (options [("excludes", .arr #[.str bad])]) with
    | .ok _    => TestM.fail s!"exclude '{bad}' was accepted"
    | .error e => TestM.assert (AgentDef.containsCI e "excludes") "the error names the key"

/-! ## What the daemon has to carry -/

@[test]
def onlyOrchestrasOwnPathsAreStaged : Test := do
  -- `/usr` and `~/.claude` come from the image; the checkout, the plugins and the memories exist
  -- on the daemon's disk and nowhere else.
  TestM.assertEqual (staged.map (·.hostPath))
    #["/var/lib/orchestra/work/acme-widgets-slot0", "/opt/orchestra/plugins",
      "/var/lib/orchestra/memories/acme"]
    (msg := "staged paths")

-- Orchestra.Exec.Kubernetes.nestedUnder

/-- The real shape of `memory: both`: the project memory directory lives inside the global one,
    so one staged path is an ancestor of another and the pod gets a mount point inside a mount
    point. The fixture above deliberately has a single memory directory, which is why this needs
    its own. -/
private def nestedMemoryPaths : Array String :=
  #["/var/lib/orchestra/work/acme-widgets-slot0", "/opt/orchestra/plugins",
    "/var/lib/orchestra/memory", "/var/lib/orchestra/memory/acme-widgets"]

@[test]
def nested_innerMountIsLeftOutOfTheOuterArchive : Test := do
  -- Without this the outer copy carries `./acme-widgets`, and restoring that directory's metadata
  -- is a `chmod` on a root-owned mount point by a `tar` that is not root: the whole extraction
  -- fails with "Cannot change mode to rwxrwxrwx".
  TestM.assertEqual (nestedUnder "/var/lib/orchestra/memory" nestedMemoryPaths)
    #["./acme-widgets"] (msg := "the nested memory directory is excluded, by its relative name")

@[test]
def nested_onlyStrictlyInsidePathsCount : Test := do
  -- A path is not nested under itself — excluding it would empty the archive it is the subject of.
  TestM.assertEqual (nestedUnder "/var/lib/orchestra/memory" #["/var/lib/orchestra/memory"])
    #[] (msg := "a path is not nested under itself")
  -- A sibling whose name merely starts with the same characters is not inside it. Comparing
  -- without the separator would exclude `/var/lib/orchestra/memory-backup` from `.../memory`.
  TestM.assertEqual
    (nestedUnder "/var/lib/orchestra/memory" #["/var/lib/orchestra/memory-backup"])
    #[] (msg := "a name-prefix sibling is not nested")
  -- Deeper nesting keeps its whole relative path, since that is what `--exclude` matches on.
  TestM.assertEqual
    (nestedUnder "/var/lib/orchestra/memory" #["/var/lib/orchestra/memory/a/b"])
    #["./a/b"] (msg := "a deeper path keeps its relative name")

@[test]
def nested_unrelatedPathsAreUntouched : Test := do
  -- The checkout and the plugin directory are staged too, and neither is under the memory root.
  TestM.assertEqual (nestedUnder "/opt/orchestra/plugins" nestedMemoryPaths) #[]
    (msg := "paths elsewhere on disk are not excluded")

@[test]
def stagedPathsKeepTheirAbsolutePosition : Test := do
  -- Mounted where the daemon has them, so every log line, prompt and error message that names the
  -- checkout is as true inside the pod as outside it.
  TestM.assert (staged.all fun st => st.hostPath == st.podPath)
    "an absolute path means the same thing on both sides"

@[test]
def aFileOfOneRunIsCarriedFromWhereItWasWritten : Test := do
  -- agy reads its MCP servers from one path in its home. Written there in the daemon's home, two
  -- tasks' pods would be handed one file; written in a run's own directory instead, it has to be
  -- carried from there to that path in the pod's home.
  let g : PathGrant := { path := ".gemini/config/mcp_config.json", access := .ro, scope := .home
                         from_ := .orchestra, hostPath := some "/tmp/run-1/mcp_config.json" }
  let st := stagedPaths (config) "/home/daemon" { sampleSession with grants := #[g] }
  TestM.assertEqual (st.map (·.hostPath)) #["/tmp/run-1/mcp_config.json"]
    (msg := "from the run's own file, not the daemon's home")
  TestM.assertEqual (st.map (·.podPath))
    #[(PathGrant.resolve (config).homePath g).path] (msg := "to the path in the pod's home")

@[test]
def aMemoryDirectoryComesBackWhateverSyncBackSays : Test := do
  -- `sync_back` is about the checkout: an operator turns it off because the agent pushes its work
  -- and nothing local reads the tree afterwards. That is not a reason to throw away what the agent
  -- learned, and a memory that does not outlive its pod is not a memory. The staging plan is the
  -- same either way; what differs is what `close` copies, which the two flags below select.
  let memories := staged.find? (·.hostPath == "/var/lib/orchestra/memories/acme")
  let checkout := staged.find? (·.isWorkspace)
  match memories, checkout with
  | some m, some c =>
    TestM.assert (m.writable && !m.isWorkspace)
      "a memory directory is writable and is not the checkout — which is what close keys on"
    TestM.assert c.isWorkspace "and the checkout is the one path sync_back speaks for"
  | _, _ => TestM.fail "the staging plan is missing the checkout or the memories"

@[test]
def whatComesBackIsWhatCouldBeWritten : Test := do
  let byPath (p : String) : Option StagedPath := staged.find? (·.hostPath == p)
  match byPath "/var/lib/orchestra/work/acme-widgets-slot0" with
  | none    => TestM.fail "the checkout is not staged"
  | some st =>
    TestM.assert st.writable "the checkout is writable, so it has to come back"
    TestM.assert st.isWorkspace "and it is the one path replaced wholesale rather than merged"
  match byPath "/opt/orchestra/plugins" with
  | none    => TestM.fail "plugins are not staged"
  | some st => TestM.assert (!st.writable) "a plugin directory is read-only, so nothing comes back"
  match byPath "/var/lib/orchestra/memories/acme" with
  | none    => TestM.fail "memories are not staged"
  | some st =>
    TestM.assert st.writable "memories are written by the agent"
    TestM.assert (!st.isWorkspace) "but merged back, since other tasks share them"

/-- The mount paths of a manifest's one container, and how many volumes it declares. -/
private def mountsOf (m : Json) : List String :=
  let c := match m.getObjVal? "spec" |>.toOption |>.bind (·.getObjVal? "containers" |>.toOption) with
    | some (.arr cs) => cs[0]?
    | _              => none
  match c.bind (·.getObjVal? "volumeMounts" |>.toOption) with
  | some (.arr ms) => ms.toList.filterMap (·.getObjValAs? String "mountPath" |>.toOption)
  | _              => []

private def volumesOf (m : Json) : Nat :=
  match m.getObjVal? "spec" |>.toOption |>.bind (·.getObjVal? "volumes" |>.toOption) with
  | some (.arr vs) => vs.size
  | _              => 0

/-- The sample session with kleis's CA bundle granted as well, and a second file beside it. -/
private def withFiles : Array StagedPath :=
  staged ++ #[
    { hostPath := "/var/lib/orchestra/kleis/ca-bundle-1.pem"
      podPath := "/var/lib/orchestra/kleis/ca-bundle-1.pem"
      writable := false, isWorkspace := false, isFile := true },
    { hostPath := "/var/lib/orchestra/kleis/ca-bundle-2.pem"
      podPath := "/var/lib/orchestra/kleis/ca-bundle-2.pem"
      writable := false, isWorkspace := false, isFile := true }]

@[test]
def aFileIsCarriedInTheDirectoryAboveIt : Test := do
  -- An `emptyDir` is a directory, so one mounted on the bundle's own path would put a directory
  -- where `SSL_CERT_FILE` expects a file. It goes on the directory above instead, once however many
  -- files are in it: a pod with two volumes on one path is refused outright.
  let m := podManifest (config) sampleSession "orchestra-abc123" (imageOf (config) sampleSession)
    withFiles
  let paths := mountsOf m
  TestM.assert (paths.contains "/var/lib/orchestra/kleis") "the bundle's directory is a mount point"
  TestM.assert (!paths.any (·.endsWith ".pem")) "the bundle itself is not"
  TestM.assertEqual (paths.filter (· == "/var/lib/orchestra/kleis")).length 1
    (msg := "and two files in it share one mount")
  TestM.assertEqual paths.length paths.eraseDups.length (msg := "no mount path appears twice")
  TestM.assertEqual (volumesOf m) paths.length (msg := "every volume is mounted, and only once")

@[test]
def markFilesAsksTheDisk : Test := do
  let dir := System.FilePath.mk s!"/tmp/orchestra-test-k8s-files-{← IO.monoNanosNow}"
  IO.FS.createDirAll (dir / "sub")
  IO.FS.writeFile (dir / "bundle.pem") "pem\n"
  let mk (p : System.FilePath) : StagedPath :=
    { hostPath := p.toString, podPath := p.toString, writable := false, isWorkspace := false }
  let marked ← markFiles #[mk (dir / "bundle.pem"), mk (dir / "sub"), mk (dir / "absent")]
  IO.FS.removeDirAll dir
  TestM.assertEqual (marked.map (·.isFile)) #[true, false, false]
    (msg := "a file is marked; a directory and a missing path are not")

/-! ## The pod -/

@[test]
def thePodIsAPlaceToRunThingsRatherThanOneCommand : Test := do
  -- The task is `init.sh`, `before.sh`, the agent, `validation.sh`, the agent again, `after.sh`.
  -- The container has to be there for all of it, so it runs nothing of its own and everything is
  -- `kubectl exec`ed into it.
  match container with
  | none   => TestM.fail "the pod has no container"
  | some c =>
    let cmd : List String := match c.getObjVal? "command" |>.toOption with
      | some (.arr a) => a.toList.filterMap fun v =>
          match v with | Json.str s => some s | _ => none
      | _             => []
    TestM.assertEqual (cmd.take 2) ["/bin/sh", "-c"] (msg := "it runs a shell")
    TestM.assert (AgentDef.containsCI (cmd.getD 2 "") "sleep") "that does nothing but wait"
    TestM.assertEqual (c.getObjValAs? String "workingDir" |>.toOption) (some controlPath)
      (msg := "started in the control directory: the runtime would make a missing checkout root's")

    TestM.assertEqual (c.getObjValAs? String "image" |>.toOption)
      (some "ghcr.io/example/agent:1") (msg := "image")

@[test]
def theCheckoutIsMountedWhereTheDaemonHasIt : Test := do
  -- The checkout is never a mount point (the kubelet makes those root's, and git refuses a work tree
  -- another user owns): the directory above it is, and the agent makes the checkout inside it.
  TestM.assert (mountPaths.contains "/var/lib/orchestra/work") "the directory the checkout goes in"
  TestM.assert (!mountPaths.contains "/var/lib/orchestra/work/acme-widgets-slot0")
    "but not the checkout itself"
  TestM.assert (mountPaths.contains "/opt/orchestra/plugins") "the plugin directory"
  TestM.assert (mountPaths.contains "/var/lib/orchestra/memories/acme") "the memories"
  TestM.assert (mountPaths.contains "/home/agent") "a writable home"
  TestM.assert (mountPaths.contains "/orchestra") "and orchestra's own control directory"

@[test]
def theAgentsHomeIsPodLocalAndLastsTheTask : Test := do
  -- Everything the agent CLI writes about itself — its session above all, which a validation retry
  -- resumes — lives here. It survives every command in the task because the pod does, and nothing
  -- of it survives the task.
  let volumes := match manifest.getObjVal? "spec" |>.toOption
                       |>.bind (·.getObjVal? "volumes" |>.toOption) with
    | some (.arr vs) => vs.toList
    | _              => []
  match volumes.find? fun v => (v.getObjValAs? String "name" |>.toOption) == some "home" with
  | none   => TestM.fail "the pod has no home volume"
  | some v => TestM.assert (AgentDef.containsCI v.compress "emptyDir") "home is pod-local scratch"
  match container.bind (·.getObjVal? "env" |>.toOption) with
  | some (.arr env) =>
    TestM.assert (env.any fun e => (e.getObjValAs? String "value" |>.toOption) == some "/home/agent")
      "and HOME points at it, since the image's idea of home is not orchestra's"
  | _ => TestM.fail "the container has no environment"

@[test]
def thePodIsNotAllowedToOutliveTheTask : Test := do
  match manifest.getObjVal? "spec" |>.toOption with
  | none => TestM.fail "the manifest has no spec"
  | some spec =>
    TestM.assertEqual (spec.getObjValAs? String "restartPolicy" |>.toOption) (some "Never")
      (msg := "nothing restarts behind the daemon's back")
    -- The backstop for a daemon that dies mid-task: without it the pod would hold a checkout until
    -- someone noticed.
    TestM.assertEqual (spec.getObjValAs? Nat "activeDeadlineSeconds" |>.toOption) (some 14400)
      (msg := "the cluster ends it eventually, whatever the daemon is doing")

/-! ## Which image a task runs in

What a task needs installed — a Lean toolchain, a JDK, a browser, a database client — is a property
of the repository, so one image for the whole daemon is not an answer. Three sources, in the order
a conflict between them should be settled. -/

private def repoAsked : SessionSpec :=
  { sampleSession with repo := some "acme/widgets", image := some "ghcr.io/acme/widgets-ci:2" }

@[test]
def aRepositorySaysWhatItNeedsInstalled : Test := do
  -- The repository already writes this down for its own CI, and it is the thing that knows.
  TestM.assertEqual (imageOf (config) repoAsked) "ghcr.io/acme/widgets-ci:2"
    (msg := "the repository's own image is used")
  TestM.assertEqual (imageOf (config) sampleSession) "ghcr.io/example/agent:1"
    (msg := "and the configured default covers everything that has not said otherwise")

@[test]
def anOperatorCanPinARepositoryAndCanRefuseTheWholeIdea : Test := do
  -- A pin beats what the repository asked for: it is the choice someone made deliberately for that
  -- repository, and nothing inside the repository should be able to talk them out of it.
  let pinned := config [("images", Json.mkObj [("acme/widgets", .str "ghcr.io/ops/pinned:1")])]
  TestM.assertEqual (imageOf pinned repoAsked) "ghcr.io/ops/pinned:1"
    (msg := "the operator's pin wins")
  TestM.assertEqual (imageOf pinned { sampleSession with repo := some "acme/other" })
    "ghcr.io/example/agent:1" (msg := "and applies to the repository it names, not the rest")
  -- Or the whole mechanism can be turned off, and every task runs in what the configuration says.
  let fixed := config [("allow_repo_image", .bool false)]
  TestM.assertEqual (imageOf fixed repoAsked) "ghcr.io/example/agent:1"
    (msg := "a repository cannot choose when it is not allowed to")

@[test]
def whatARepositoryNamesIsCheckedBeforeItBecomesAManifest : Test := do
  -- This is the one image reference that did not come from the daemon's own configuration: it is
  -- read out of a file in the repository, so a name with a space or a quote in it is refused here
  -- rather than turned into a pod spec.
  TestM.assert (validImageRef "ghcr.io/acme/widgets-ci:2") "an ordinary reference is fine"
  TestM.assert (validImageRef "registry.internal:5000/team/img@sha256:abc123")
    "so is a port and a digest"
  TestM.assert (!validImageRef "") "an empty one is not"
  TestM.assert (!validImageRef "ghcr.io/acme/img:1 --privileged") "nor is one with a space in it"
  TestM.assert (!validImageRef "img\";echo") "nor one carrying a quote"
  let malformed : SessionSpec :=
    { sampleSession with repo := some "acme/widgets", image := some "not a reference" }
  match imageFor (config) malformed with
  | .ok _    => TestM.fail "a malformed reference was accepted"
  | .error e =>
    -- Refused, not quietly replaced by the default: a repository that asked for a JDK image and
    -- silently got one without would fail its validation script for a reason nothing points at.
    TestM.assert (AgentDef.containsCI e "not a usable image reference") "and says why"

@[test]
def anOperatorCanAllowTheChoiceWithoutAllowingTheRegistry : Test := do
  -- The middle ground between "any image a repository names" and "no repository chooses": a
  -- namespace that pulls from a scanned mirror lets repositories pick within it.
  let allowlisted := config [("allowed_image_prefixes", .arr #[.str "ghcr.io/acme/"])]
  TestM.assertEqual (imageOf allowlisted repoAsked) "ghcr.io/acme/widgets-ci:2"
    (msg := "a repository may pick inside the allowed prefixes")
  let outside : SessionSpec :=
    { sampleSession with
      repo := some "acme/widgets", image := some "docker.io/library/ubuntu:24.04" }
  match imageFor allowlisted outside with
  | .ok _    => TestM.fail "an image outside the allowed prefixes was accepted"
  | .error e =>
    TestM.assert (AgentDef.containsCI e "ghcr.io/acme/") "the error names what is allowed"
    TestM.assert (AgentDef.containsCI e "images") "and how to pin it instead"
  -- The operator's own two answers are never checked against it; they are the operator's.
  TestM.assertEqual (imageOf allowlisted sampleSession) "ghcr.io/example/agent:1"
    (msg := "the configured default is exempt")

@[test]
def thePullPolicyIsTheClustersUnlessItIsSet : Test := do
  -- Unset means Kubernetes' own rule: `Always` for `:latest` or no tag, `IfNotPresent` otherwise.
  -- Which is the wrong one for a floating tag that is not `:latest` — a `:main` rebuilt nightly is
  -- otherwise served from whatever each node cached.
  TestM.assert (!AgentDef.containsCI manifest.compress "imagePullPolicy")
    "nothing is said by default"
  let always := config [("image_pull_policy", .str "Always")]
  let m := podManifest always sampleSession "orchestra-abc123" (imageOf always sampleSession) staged
  TestM.assert (AgentDef.containsCI m.compress "\"imagePullPolicy\":\"Always\"")
    "and what is set reaches the container"
  -- A typo here would otherwise be a pod the API server rejects, once per task.
  match ← (Kubernetes.preflight (config [("image_pull_policy", .str "always")])) with
  | .ok _    => TestM.fail "an invalid pull policy was accepted"
  | .error e => TestM.assert (AgentDef.containsCI e "IfNotPresent") "the error names the valid ones"

@[test]
def theImageReachesThePodAndTheLogLine : Test := do
  let m := podManifest (config) repoAsked "orchestra-abc123" (imageOf (config) repoAsked) staged
  TestM.assert (AgentDef.containsCI m.compress "ghcr.io/acme/widgets-ci:2")
    "the container runs the image the repository asked for"
  -- The repository is on the pod too, so a running task can be found from what the dashboard
  -- shows. A label value cannot hold a `/`.
  TestM.assert (AgentDef.containsCI m.compress "acme.widgets") "and the pod is labelled with it"

@[test]
def aFreshEnvironmentRunsTheInitHookEveryTime : Test := do
  -- `init.sh` is what installs the toolchain, and it records that it has run in a marker inside
  -- the checkout — which is precisely the thing carried into a pod that has nothing installed. The
  -- marker would then skip the install in an environment that needs it.
  match Kubernetes.factory.make (options) with
  | .error e => TestM.fail s!"a valid config was rejected: {e}"
  | .ok _ =>
    -- The backend says its environments are new each task; `RepoConfig.runInitIfNeeded` reads that.
    TestM.assert (!Landrun.session.freshEnvironment)
      "a machine keeps what a previous task installed, so the marker means what it says"
    TestM.assert (!Local.session.freshEnvironment) "and so does this one"

@[test]
def aScratchHomeIsTheDefault : Test := do
  -- Every pod starts with an empty `$HOME` unless task volumes are configured: nothing the agent
  -- wrote about itself outlives the task, and nothing is shared with any other task.
  let volumes (j : Json) : List Json :=
    match j.getObjVal? "spec" |>.toOption |>.bind (·.getObjVal? "volumes" |>.toOption) with
    | some (.arr vs) => vs.toList
    | _              => []
  let home (j : Json) : Option Json :=
    (volumes j).find? fun v => (v.getObjValAs? String "name" |>.toOption) == some "home"
  match home manifest with
  | none   => TestM.fail "the pod has no home volume"
  | some v =>
    TestM.assert (AgentDef.containsCI v.compress "emptyDir")
      "by default it is scratch, and every task installs from nothing"

/-- The task-volumes configuration the tests below use. -/
private def tvConfig : Config :=
  config [("task_volumes", Json.mkObj [("size", .str "30Gi"), ("storage_class", .str "local-path"),
    ("seed_paths", .arr #[.str ".lake/build"])])]

@[test]
def aSharedHomeClaimIsRefused : Test := do
  -- `home_claim` gave every agent one `$HOME`: one task's credentials, history and installed
  -- toolchains visible to every other. It is gone, and a configuration still naming it says so
  -- rather than silently running with a scratch home.
  match Config.fromJson (options [("home_claim", .str "orchestra-agent-home")]) with
  | .ok _    => TestM.fail "a config naming home_claim was accepted"
  | .error e => TestM.assert (AgentDef.containsCI e "task_volumes") "and the error names the replacement"

@[test]
def aFinishCommandIsReadAndABlankOneIsNone : Test := do
  let with_ (v : Json) : Config :=
    config [("task_volumes", Json.mkObj [("finish_command", v)])]
  TestM.assertEqual ((with_ (.str "lake-cache-put")).taskVolumes.bind (·.finishCommand))
    (some "lake-cache-put")
  TestM.assertEqual ((with_ (.str "  ")).taskVolumes.bind (·.finishCommand)) none
    (msg := "a blank command runs nothing")
  TestM.assertEqual (tvConfig.taskVolumes.bind (·.finishCommand)) none
    (msg := "and absent is none")

@[test]
def aFinishCommandReachesThePodsShellAsWritten : Test := do
  -- Run by `/bin/sh` here as it is in the pod: a checkout whose path has a space and a quote in
  -- it, and a command with quotes, a `$`, a glob and a redirection that are the command's own
  -- business -- none of which the daemon's side may expand or split.
  let dir := System.FilePath.mk s!"/tmp/orchestra-k8s-test-{← Exec.randomHex 6}/it's here"
  IO.FS.createDirAll dir
  IO.FS.writeFile (dir / "x.txt") ""
  let command := "echo \"$(basename \"$PWD\")\" 'a  b' \"it's\" *.txt 2>/dev/null"
  let out ← IO.Process.output {
    cmd := "/bin/sh", args := #["-c", finishScript dir.toString command 30] }
  try IO.FS.removeDirAll (dir.parent.getD dir) catch _ => pure ()
  TestM.assertEqual out.stdout.trimAscii.toString "it's here a  b it's x.txt"
    (msg := "the command ran in the checkout, as written")
  TestM.assertEqual out.exitCode 0

@[test]
def aFinishCommandGetsAnHourAndNeverThePodsLastMinutes : Test := do
  TestM.assertEqual (finishBudget 14400 0 (600 * 1000)) (some 3600)
    (msg := "an hour when there is time")
  TestM.assertEqual (finishBudget 14400 0 ((14400 - 1000) * 1000)) (some 880)
    (msg := "what is left, less two minutes, near the deadline")
  TestM.assertEqual (finishBudget 14400 0 ((14400 - 100) * 1000)) none
    (msg := "and nothing at all in the last minutes")
  TestM.assertEqual (finishBudget 14400 0 (20000 * 1000)) none
    (msg := "or past the deadline")

@[test]
def taskVolumesAreReadAndChecked : Test := do
  match tvConfig.taskVolumes with
  | none => TestM.fail "task_volumes was not read"
  | some tv =>
    TestM.assertEqual tv.size "30Gi"
    TestM.assertEqual tv.storageClass (some "local-path")
    TestM.assertEqual tv.mountPath "/task"
    TestM.assertEqual tv.retentionDays 14
    TestM.assertEqual tv.seedPaths #[".lake/build"]
  -- A seed path is a path under the checkout on both sides; anything that could name something
  -- else is refused.
  for bad in ["../x", "/etc", "a b"] do
    match Config.fromJson (options [("task_volumes",
        Json.mkObj [("seed_paths", .arr #[.str bad])])]) with
    | .ok _    => TestM.fail s!"seed path '{bad}' was accepted"
    | .error _ => pure ()
  match Kubernetes.factory.make (options [("task_volumes", Json.mkObj [])]) with
  | .ok b    => TestM.assert b.persistentWorkspaces "a backend with task volumes keeps workspaces"
  | .error e => TestM.fail s!"task_volumes with defaults was rejected: {e}"
  match Kubernetes.factory.make (options) with
  | .ok b    => TestM.assert (!b.persistentWorkspaces) "and one without does not"
  | .error e => TestM.fail s!"a valid config was rejected: {e}"

@[test]
def onATaskVolumeTheCheckoutAndHomeLiveOnTheClaim : Test := do
  -- The claim is mounted whole, and the checkout and `$HOME` are directories in it rather than
  -- mount points: the agent creates them, so they are its own, and git accepts the work tree. The
  -- checkout's path is fixed whatever it is called on the daemon, so a continuation runs in the
  -- directory its predecessor did — which is what the agent CLIs key a saved conversation by.
  let tv := tvConfig.taskVolumes.getD {}
  let ecfg := { tvConfig with homePath := s!"{tv.mountPath}/home" }
  let st := stagedPaths ecfg "/home/daemon" sampleSession (some s!"{tv.mountPath}/work")
  let m := podManifest ecfg sampleSession "orchestra-abc123" (imageOf ecfg sampleSession) st
    (some "orchestra-ws-0123abcd")
  let c := match m.getObjVal? "spec" |>.toOption |>.bind (·.getObjVal? "containers" |>.toOption) with
    | some (.arr cs) => cs[0]?
    | _              => none
  let mounts := match c.bind (·.getObjVal? "volumeMounts" |>.toOption) with
    | some (.arr ms) => ms.toList
    | _              => []
  let mountedAt (path : String) : Bool :=
    mounts.any (fun j => (j.getObjValAs? String "mountPath" |>.toOption) == some path)
  match mounts.find? (fun j => (j.getObjValAs? String "mountPath" |>.toOption) == some "/task") with
  | some j =>
    TestM.assertEqual (j.getObjValAs? String "name" |>.toOption) (some workspaceVolumeName)
    TestM.assert (j.getObjVal? "subPath" |>.toOption).isNone "mounted whole, not by subPath"
  | none => TestM.fail "the claim is not mounted at /task"
  TestM.assert (!mountedAt "/task/work" && !mountedAt "/task/home")
    "neither the checkout nor home is a (root-owned) mount point of its own"
  TestM.assert (!mountedAt sampleSession.workdir.toString)
    "nothing is mounted at the daemon's own path for the checkout"
  TestM.assertEqual ((st.find? (·.isWorkspace)).map (·.podPath)) (some "/task/work")
  TestM.assert (AgentDef.containsCI m.compress "\"value\":\"/task/home\"") "HOME is on the claim"
  TestM.assert (AgentDef.containsCI m.compress "orchestra-ws-0123abcd") "the claim is the volume"
  -- A claim's root may be root's and 0755 (block-backed classes): one root init container opens it
  -- up so the agent can make its directories, and it is the only thing that runs as root.
  TestM.assert (AgentDef.containsCI m.compress "\"initContainers\"") "the claim is opened by an init container"
  TestM.assert (AgentDef.containsCI m.compress "chmod 1777 /task") "which makes its root writable, sticky"
  TestM.assert (!AgentDef.containsCI manifest.compress "initContainers") "and only when there is a claim"
  -- Memories and plugins are still carried as before.
  TestM.assert (mountedAt "/var/lib/orchestra/memories/acme") "the memory directory is still staged"

@[test]
def pathsUnderTheCheckoutAreTranslated : Test := do
  let w := sampleSession.workdir.toString
  TestM.assertEqual (podPathOf sampleSession (some "/task/work") w) "/task/work"
  TestM.assertEqual (podPathOf sampleSession (some "/task/work") s!"{w}/.orchestra/validation.sh")
    "/task/work/.orchestra/validation.sh"
  -- A sibling whose name merely starts the same is not under the checkout.
  TestM.assertEqual (podPathOf sampleSession (some "/task/work") s!"{w}-other/x") s!"{w}-other/x"
  TestM.assertEqual (podPathOf sampleSession (some "/task/work") "/tmp/agent-mcp.json")
    "/tmp/agent-mcp.json"
  TestM.assertEqual (podPathOf sampleSession none s!"{w}/x") s!"{w}/x"

@[test]
def aWorkspaceClaimIsLabelledForWhatContinuesIt : Test := do
  let tv := tvConfig.taskVolumes.getD {}
  let pvc := workspaceClaimManifest tvConfig tv { sampleSession with repo := some "acme/widgets" }
    "orchestra-ws-0123abcd" "34627810420982140000" 1700000000
  let s := pvc.compress
  TestM.assert (AgentDef.containsCI s "\"kind\":\"PersistentVolumeClaim\"") "it is a claim"
  TestM.assert (AgentDef.containsCI s s!"\"{taskLabel "34627810420982140000"}\":\"1\"")
    "labelled with the task that made it, so a continuation finds it"
  TestM.assert (AgentDef.containsCI s "\"storage\":\"30Gi\"") "with the configured size"
  TestM.assert (AgentDef.containsCI s "\"storageClassName\":\"local-path\"") "and class"
  TestM.assert (AgentDef.containsCI s "\"orchestra.dev/last-used\":\"1700000000\"")
    "dated, which is what retention reads"
  -- Label values and key names have a grammar; anything a task id could be is forced into it.
  TestM.assertEqual (labelValue "interactive-ab12") "interactive-ab12"
  TestM.assertEqual (labelValue "-a/b c_") "abc"
  TestM.assert ((labelValue (String.ofList (List.replicate 80 'x'))).length ≤ 63) "and kept short"
  TestM.assert ((taskLabel (String.ofList (List.replicate 80 'x'))).length ≤ 16 + 61)
    "a task label's name part fits too"

@[test]
def aFullQuotaIsWaitedOutAndAnythingElseIsNot : Test := do
  -- What the API server answered on kuafu while another daemon's pods held the namespace.
  TestM.assert (quotaExceeded "Error from server (Forbidden): error when creating \"pod.json\": \
pods \"orchestra-fb2b6436a854\" is forbidden: exceeded quota: quota, requested: count/pods=1, \
used: count/pods=16, limited: count/pods=16") "a full quota is a wait"
  TestM.assert (!quotaExceeded "Error from server (Forbidden): pods \"x\" is forbidden: violates \
PodSecurity \"baseline:latest\": privileged") "a refused manifest is not: it will never fit"
  TestM.assert (!quotaExceeded "Unable to connect to the server: dial tcp: i/o timeout")
    "nor is an unreachable server"
  -- And what the daemon is told when the wait runs out, which it reads as "put it back".
  TestM.assert (Orchestra.Exec.isNoRoom (Orchestra.Exec.noRoom "namespace x is at its quota"))
    "a wait that ran out is recognised"
  TestM.assert (!Orchestra.Exec.isNoRoom (IO.userError "kubernetes: could not create pod p: denied"))
    "any other failure is not"

@[test]
def aConversationOnlyOutlivesThePodOnATaskVolume : Test := do
  -- The backends that run on this machine always can: every task shares one home.
  TestM.assert Landrun.session.carriesAgentState "a landrun session carries the agent's state"
  TestM.assert Local.session.carriesAgentState "and so does an unconfined local one"

/-! ## Running something in the pod -/

@[test]
def credentialsAreNeitherInThePodNorOnACommandLine : Test := do
  -- A pod's spec is readable by anything that can list pods, and a command line shows up in the
  -- cluster's audit log and in `/proc` inside the pod. The environment goes in a file instead,
  -- copied in over the same channel as the checkout.
  TestM.assert (!AgentDef.containsCI manifest.compress "ghs_")
    "the pod carries no environment of its own beyond HOME"
  let env := envFileContents #[("GH_TOKEN", "ghs_averysecrettoken"), ("EMPTY", "")]
  TestM.assert (AgentDef.containsCI env "export GH_TOKEN=") "the file exports what was asked for"
  TestM.assert (AgentDef.containsCI env "ghs_averysecrettoken") "with the value"
  let args := execArgs (config) "orchestra-abc123" false "script" "claude" #["-p", "do it"]
  TestM.assert (!args.any fun a => AgentDef.containsCI a "ghs_")
    "and no credential reaches the command line"

@[test]
def anInteractiveRunAsksForATerminal : Test := do
  -- This is what makes `orchestra interactive` work on a cluster: the same exec, with a TTY, and
  -- the daemon's own streams handed through.
  let plain := execArgs (config) "pod-1" false "script" "claude" #["-p", "x"]
  let tty   := execArgs (config) "pod-1" true  "script" "claude" #[]
  TestM.assert (!plain.contains "-t") "a queued run has no terminal to give"
  TestM.assert (tty.contains "-t" && tty.contains "-i") "an interactive one asks for both"
  -- The agent's own argv survives intact in either case, after the `--` that ends kubectl's flags.
  TestM.assertEqual (plain.toList.drop (plain.toList.length - 3)) ["claude", "-p", "x"]
    (msg := "the command and its arguments")
  TestM.assert (plain.contains "--") "separated from kubectl's own flags"

@[test]
def theRunnerScriptSourcesTheEnvironmentAndBecomesTheCommand : Test := do
  -- Run for real, by the same `/bin/sh` that runs it in the pod: an environment file it sources, a
  -- directory it has to change to, and a command it must `exec` rather than wrap — so that what
  -- the container kills is the agent.
  let dir := System.FilePath.mk s!"/tmp/orchestra-k8s-test-{← Exec.randomHex 6}"
  IO.FS.createDirAll (dir / "work")
  let envFile := dir / "env"
  IO.FS.writeFile envFile (envFileContents #[("GREETING", "hello from the env file")])
  let child ← IO.Process.spawn {
    cmd := "/bin/sh"
    args := #["-c", runnerScript envFile.toString (dir / "work").toString, "orchestra",
              "/bin/sh", "-c", "echo \"$GREETING from $(pwd)\"; exit 7"]
    stdin := .null, stdout := .piped, stderr := .piped }
  let line ← child.stdout.getLine
  let exitCode ← child.wait
  try IO.FS.removeDirAll dir catch _ => pure ()
  TestM.assert (AgentDef.containsCI line "hello from the env file")
    "the environment file was sourced"
  TestM.assert (AgentDef.containsCI line (dir / "work").toString)
    "and the command ran in the checkout"
  TestM.assertEqual exitCode 7 (msg := "its exit code is the one the caller sees")

@[test]
def anAgentShootsWhateverTheLastOneLeftBehind : Test := do
  -- A `kubectl exec` connection can die without the process at the far end dying with it, and the
  -- daemon cannot tell that from the agent having exited. Without this, the retry after a failed
  -- validation would put a second agent in the same checkout as the first.
  let script := runnerScript "/orchestra/env-1" "/work" (guard := true)
  TestM.assert (AgentDef.containsCI script "kill -9") "the previous agent is killed"
  TestM.assert (AgentDef.containsCI script agentPidPath) "by the id it recorded"
  TestM.assert (AgentDef.containsCI script "echo $$") "and this one records its own"
  -- Only the agent: a hook or the validation script killing the agent would be a bug of its own.
  let plain := runnerScript "/orchestra/env-2" "/work"
  TestM.assert (!AgentDef.containsCI plain "kill") "the repository's own scripts kill nothing"

@[test]
def theRunnerPutsHomeLocalBinOnPath : Test := do
  -- A pod's `HOME` is orchestra's, on a task volume, not the image's; a client kleis's setup
  -- installs in `~/.local/bin` (kleis-mail) has to be found there all the same.
  let dir := System.FilePath.mk s!"/tmp/orchestra-k8s-test-{← Exec.randomHex 6}"
  IO.FS.createDirAll (dir / ".local" / "bin")
  IO.FS.writeFile (dir / "env") (envFileContents #[])
  IO.FS.writeFile (dir / ".local" / "bin" / "hello-client") "#!/bin/sh\necho found\n"
  let _ ← IO.Process.output { cmd := "chmod", args := #["0755", (dir / ".local" / "bin" / "hello-client").toString] }
  let run (path : String) : IO String := do
    let out ← IO.Process.output {
      cmd := "/bin/sh"
      args := #["-c", runnerScript (dir / "env").toString dir.toString, "orchestra",
                "/bin/sh", "-c", "hello-client; printf '%s' \"$PATH\""]
      env := #[("HOME", some dir.toString), ("PATH", some path)] }
    return out.stdout
  let out ← run "/usr/bin:/bin"
  let again ← run s!"{dir}/.local/bin:/usr/bin:/bin"
  try IO.FS.removeDirAll dir catch _ => pure ()
  TestM.assert (AgentDef.containsCI out "found") "a client in ~/.local/bin is found"
  TestM.assert (AgentDef.containsCI out "/usr/bin:/bin") "and the rest of PATH is kept"
  TestM.assertEqual (again.splitOn s!"{dir}/.local/bin").length 2
    (msg := "a PATH that has it already is left as it is")

@[test]
def anEnvironmentValueCannotEndItsOwnAssignment : Test := do
  -- The values here are a GitHub token and an API key, but also a system prompt and a model name;
  -- one of them containing a quote must not turn into a second command.
  let env := envFileContents #[("EVIL", "'; touch /tmp/orchestra-pwned; echo '")]
  let dir := System.FilePath.mk s!"/tmp/orchestra-k8s-test-{← Exec.randomHex 6}"
  IO.FS.createDirAll dir
  IO.FS.writeFile (dir / "env") env
  let child ← IO.Process.spawn {
    cmd := "/bin/sh"
    args := #["-c", runnerScript (dir / "env").toString dir.toString, "orchestra",
              "/bin/sh", "-c", "printf '%s' \"$EVIL\""]
    stdin := .null, stdout := .piped, stderr := .piped }
  let out ← child.stdout.readToEnd
  let _ ← child.wait
  try IO.FS.removeDirAll dir catch _ => pure ()
  TestM.assertEqual out "'; touch /tmp/orchestra-pwned; echo '"
    (msg := "the value arrives as itself")
  TestM.assert (!(← System.FilePath.pathExists (System.FilePath.mk "/tmp/orchestra-pwned")))
    "and nothing in it ran"

/-! ## Reaching the daemon from the cluster -/

@[test]
def theBackendMovesTheEndpointAndKeepsTheToken : Test := do
  match Kubernetes.factory.make (options) with
  | .error e => TestM.fail s!"a valid config was rejected: {e}"
  | .ok b =>
    TestM.assert (b.exposure == .network "0.0.0.0" none)
      "the daemon has to listen where a pod can reach it"
    let reached ← b.mcpEndpoint { host := "127.0.0.1", port := 8080, token := some "s3cret" }
    TestM.assertEqual reached.host "orchestra.orchestra.svc.cluster.local"
      (msg := "the agent is told the daemon's cluster address")
    TestM.assertEqual reached.port 8080 (msg := "on the port the server actually bound")
    TestM.assertEqual reached.token (some "s3cret") (msg := "carrying the token it must present")

@[test]
def anExposedServerAlwaysGetsAToken : Test := do
  let (bind, _ports, token) ← Exec.mcpBinding { name := "test"
                                              , exposure := .network "0.0.0.0" none
                                              , openSession := fun _ =>
                                                  throw (IO.userError "not opened") }
  TestM.assertEqual bind "0.0.0.0" (msg := "bind address")
  match token with
  | none   => TestM.fail "a server reachable over a network was left unauthenticated"
  | some t => TestM.assert (t.length ≥ 32) "and the token is long enough to be worth having"
  let (loopbackBind, loopbackPorts, loopbackToken) ← Exec.mcpBinding Landrun.backend
  TestM.assertEqual loopbackBind "127.0.0.1" (msg := "a local run still binds loopback")
  TestM.assertEqual loopbackToken none
    (msg := "and needs no token: only this machine can connect at all")
  TestM.assertEqual loopbackPorts none
    (msg := "nor a port anything outside has to be told about in advance")

@[test]
def theClientSendsItsTokenBeforeAnythingElse : Test := do
  -- `nc` has no way to put a line on the connection before the agent's own traffic, so a token
  -- turns the transport into a `bash` relay that sends it first on every connection — and keeps
  -- the agent's side open while the server is away (`McpEndpoint.relayScript`).
  let (cmd, args) := McpEndpoint.stdioCommand { host := "10.0.0.1", port := 4000 }
  TestM.assertEqual cmd "nc" (msg := "an unauthenticated endpoint is still plain nc")
  TestM.assertEqual args #["10.0.0.1", "4000"] (msg := "with the host and port")
  let (cmd', args') := McpEndpoint.stdioCommand
    { host := "orchestra.svc", port := 4000, token := some "abc123" }
  TestM.assertEqual cmd' "bash" (msg := "an authenticated one goes through bash")
  let script := args'[1]!
  TestM.assert (AgentDef.containsCI script "t=abc123") "which carries the token"
  TestM.assert (AgentDef.containsCI script "h=orchestra.svc; p=4000") "and the address"
  TestM.assert (AgentDef.containsCI script "echo \"$t\" >&3")
    "and sends the token first on each connection"
  TestM.assert (!AgentDef.containsCI script "\\")
    "with no backslash anywhere, which TOML and JSON would read differently"
  TestM.assert (!AgentDef.containsCI script "\n") "and on one line, which a TOML string needs"

private def testServerState (token : Option String) : Server.State :=
  { repo := some { upstream := { owner := "acme", name := "widgets" }
                 , fork := { owner := "acme", name := "widgets" } }
    allowedTools := []
    appId := 0, privateKeyPath := "", installationId := some 0, pat := ""
    authToken := token }

private def await (p : IO.Promise (Except IO.Error α)) : IO α := do
  match ← IO.wait p.result! with
  | .error e => throw e
  | .ok v    => return v

/-- Open one connection to the MCP server on `port`, send `lines`, and return what came back —
    `""` if the server hung up without saying anything.

    Blocking on the answer is safe here precisely because of the property being tested: a client is
    either served or disconnected, so something always arrives. An agent reaches the same socket
    through `nc` (see `theClientSendsItsTokenBeforeAnythingElse` for the command that puts the
    token on it); a socket is used here because `nc` does not exit when the far end hangs up while
    its own stdin is still open, which would leave a test waiting on a pipe forever. -/
private def ask (port : UInt16) (lines : List String) : IO String := do
  let sock ← Std.Internal.UV.TCP.Socket.new
  let addr := Std.Net.SocketAddress.v4 { addr := Std.Net.IPv4Addr.ofParts 127 0 0 1, port }
  await (← sock.connect addr)
  for l in lines do
    await (← sock.send #[(l ++ "\n").toUTF8])
  let answer ← match ← await (← sock.recv? 65536) with
    | none       => pure ""
    | some bytes => pure (String.fromUTF8! bytes)
  -- Closed from this side too, so the server's handler stops waiting on a connection nobody is
  -- going to say anything else on.
  try await (← sock.shutdown) catch _ => pure ()
  return answer

private def toolsList : String := "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/list\"}"

@[test]
def anAgentWithTheTokenIsServedAndOneWithoutIsNot : Test := do
  -- The server as a pod would find it: listening for something that is not on this machine, and
  -- letting in only what presents the secret minted with it.
  let token := "s3cret-" ++ (← Exec.randomHex 8)
  let (port, shutdown) ← Server.start (testServerState (some token)) (bindHost := "127.0.0.1")
  let served ← ask port [token, toolsList]
  let wrong  ← ask port ["not-the-token", toolsList]
  let silent ← ask port [toolsList]
  shutdown
  TestM.assert (AgentDef.containsCI served "tools") "an agent holding the token gets its tools"
  TestM.assertEqual wrong "" (msg := "one with the wrong token is hung up on, not asked again")
  TestM.assertEqual silent ""
    (msg := "and so is one that starts talking without presenting a token at all")

@[test]
def aLoopbackServerIsUnchanged : Test := do
  -- No token configured, no line expected: for a local run the protocol is exactly what it was
  -- before any of this existed, which is what keeps `nc <host> <port>` a working transport.
  let (port, shutdown) ← Server.start (testServerState none)
  let served ← ask port [toolsList]
  shutdown
  TestM.assert (AgentDef.containsCI served "tools") "a client that sends no token is served"

@[test]
def aDaemonOutsideTheClusterCanBeGivenPortsToLiveOn : Test := do
  -- The point of a range: something between the pods and the daemon — a firewall rule, a
  -- port-forward, a tunnel — has to be told the port before the task that uses it exists, and an
  -- ephemeral one cannot be told to anybody.
  let c := config [("mcp_ports", .arr #[.num 31000, .num 31009])]
  TestM.assertEqual c.mcpPorts (some (31000, 31009)) (msg := "the range is read")
  match Kubernetes.factory.make (options [("mcp_ports", .arr #[.num 31000, .num 31009])]) with
  | .error e => TestM.fail s!"a valid config was rejected: {e}"
  | .ok b =>
    let (_, ports, _) ← Exec.mcpBinding b
    TestM.assertEqual ports (some (31000, 31009)) (msg := "and reaches the server that binds it")
  -- Nonsense is refused rather than dropped. Dropping it means an ephemeral port — precisely the
  -- outcome the setting exists to prevent — and the operator learns about it as agents that
  -- silently reach no MCP server, rather than as one line naming the key.
  for bad in [Json.arr #[.num 900, .num 100], Json.arr #[.num 1], Json.arr #[.num 0, .num 10],
              Json.str "31000-31009", Json.num 31000] do
    match Config.fromJson (options [("mcp_ports", bad)]) with
    | .ok c    => TestM.fail s!"mcp_ports {bad.compress} was accepted as {repr c.mcpPorts}"
    | .error e => TestM.assert (AgentDef.containsCI e "mcp_ports") "the error names the key"
  -- Absent is still absent, and still means an ephemeral port.
  TestM.assertEqual (config []).mcpPorts none (msg := "no range configured is not an error")

@[test]
def theServerListensInsideTheRangeItWasGiven : Test := do
  -- Started for real: this is the property a firewall rule depends on.
  let (port, shutdown) ← Server.start (testServerState none) (bindHost := "127.0.0.1")
    (portRange := some (39120, 39129))
  shutdown
  TestM.assert (port ≥ 39120 && port ≤ 39129) s!"the server listened on {port}, inside the range"
  -- A second server takes the next port, which is what makes the range's width the number of
  -- tasks that can run at once.
  let (first, shutFirst) ← Server.start (testServerState none) (bindHost := "127.0.0.1")
    (portRange := some (39130, 39131))
  let (second, shutSecond) ← Server.start (testServerState none) (bindHost := "127.0.0.1")
    (portRange := some (39130, 39131))
  shutFirst
  shutSecond
  TestM.assert (first != second) "two tasks at once do not land on the same port"

@[test]
def theServerBindsWhatItIsTold : Test := do
  TestM.assert (Server.parseIPv4? "0.0.0.0" |>.isSome) "0.0.0.0 parses"
  TestM.assert (Server.parseIPv4? "127.0.0.1" |>.isSome) "loopback parses"
  TestM.assert (Server.parseIPv4? "10.1.2.3" |>.isSome) "a private address parses"
  -- A name would have to be resolved before a socket could be bound to it, so it is not accepted
  -- silently: `Server.start` falls back to loopback and says so.
  TestM.assert (Server.parseIPv4? "orchestra.svc.cluster.local" |>.isNone) "a hostname does not"
  TestM.assert (Server.parseIPv4? "1.2.3.999" |>.isNone) "nor does an out-of-range quad"

/-! ## Selecting the backend -/

@[test]
def aMisconfiguredBackendFailsBeforeAnyClusterIsContacted : Test := do
  -- An empty options object is now short exactly one thing — `mcp_host`, the setting nothing can
  -- guess. The point of the test is unchanged: a configuration mistake is caught where it can be
  -- reported as one, rather than as a pod that comes up wrong.
  match ← Exec.resolve { backend := "kubernetes", options := Json.mkObj [] } with
  | .ok _    => TestM.fail "a kubernetes backend with no mcp_host was accepted"
  | .error e =>
    TestM.assert (AgentDef.containsCI e "misconfigured") "it reads as a configuration error"
    TestM.assert (AgentDef.containsCI e "mcp_host") "and names the key to fix"

@[test]
def theBackendListNamesKubernetes : Test := do
  match Exec.factoryOf? "kubernetes" with
  | none   => TestM.fail "kubernetes is not registered"
  | some f => TestM.assert (!f.summary.isEmpty) "and it says what it is in the unknown-name error"


-- The instance label, and what a starting daemon removes

private def podLabels (cfg : Config) : Option Json :=
  (podManifest cfg sampleSession "orchestra-abc123" (imageOf cfg sampleSession)
      (stagedPaths cfg "/home/daemon" sampleSession)).getObjVal? "metadata" |>.toOption
    |>.bind (·.getObjVal? "labels" |>.toOption)

@[test]
def everyPodSaysWhichDaemonItBelongsTo : Test := do
  TestM.assertEqual (config).inst "default" (msg := "one daemon per namespace needs nothing set")
  let c := config [("instance", .str "prod-a")]
  TestM.assertEqual c.inst "prod-a" (msg := "instance is read through")
  match podLabels c with
  | none => TestM.fail "the pod has no labels"
  | some ls =>
    TestM.assertEqual (ls.getObjValAs? String instanceLabel |>.toOption) (some "prod-a")
      (msg := "the pod carries its daemon's instance")
    TestM.assertEqual (ls.getObjValAs? String "app.kubernetes.io/managed-by" |>.toOption)
      (some "orchestra") (msg := "and is still orchestra's")

@[test]
def aDaemonsPodsCanBeSelectedByHand : Test := do
  TestM.assertEqual (instanceSelector (config [("instance", .str "prod-a")]))
    "app.kubernetes.io/managed-by=orchestra,orchestra.dev/instance=prod-a"
    (msg := "both halves: orchestra's pods, and of them only this daemon's")
  TestM.assertEqual (instanceSelector (config))
    "app.kubernetes.io/managed-by=orchestra,orchestra.dev/instance=default"

/-- What the startup reclaim reads back from the cluster: every orchestra pod and the task it was
    for, which the daemon's database then decides on. A pod with no task label (one of some other
    tool's, or from before the label existed) comes back with an empty task and is never removed. -/
@[test]
def theReclaimReadsEachPodsTask : Test := do
  TestM.assertEqual (parsePodTasks "orchestra-a1\tt-1\norchestra-b2\t\n\njunk\n")
    [("orchestra-a1", "t-1"), ("orchestra-b2", "")]

@[test]
def anInstanceHasToBeALabelValue : Test := do
  for bad in [Json.str "", .str "a/b", .str "-lead", .str "trail.", .str "has space",
              .str (String.ofList (List.replicate 64 'a')), .num 3] do
    match Config.fromJson (options [("instance", bad)]) with
    | .ok c    => TestM.fail s!"instance {bad.compress} was accepted as {c.inst}"
    | .error e => TestM.assert (AgentDef.containsCI e "instance") "the error names the key"
  for good in ["a", "prod-a", "team_1.blue", String.ofList (List.replicate 63 'a')] do
    TestM.assert (validLabelValue good) s!"{good} is a label value"


-- Whether a workspace claim's holder is still working

@[test]
def aHolderIsJudgedByItsPodsOnceTheGraceIsPast : Test := do
  let mark := inUseValue "t-1" 1000
  TestM.assert (!holderStillWorking "" 5000 720 (some true)) "nobody holds an unmarked claim"
  TestM.assert (holderStillWorking mark 1100 720 (some false))
    "within the grace a holder is alive though it has no pod yet"
  TestM.assert (!holderStillWorking mark 2000 720 (some false)) "past it, no pod means gone"
  TestM.assert (holderStillWorking mark 2000 720 (some true)) "a live pod means alive"
  TestM.assert (holderStillWorking mark 2000 720 none) "a cluster that cannot be asked means alive"

@[test]
def aKnownDeadPredecessorGetsNoGrace : Test := do
  let mark := inUseValue "t-1" 1000
  TestM.assert (!holderStillWorking mark 1100 720 (some false) (deadTasks := ["t-1"]))
    "a restart resume takes over its killed predecessor's claim at once"
  TestM.assert (holderStillWorking mark 1100 720 (some true) (deadTasks := ["t-1"]))
    "but never past a pod that is still up"
  TestM.assert (holderStillWorking mark 1100 720 none (deadTasks := ["t-1"]))
    "nor when the cluster cannot say"
  TestM.assert (holderStillWorking mark 1100 720 (some false) (deadTasks := ["t-2"]))
    "a mark naming some other task keeps its grace"
  TestM.assert (!holderStillWorking (inUseValue "t-0" 1000) 1100 720 (some false) (deadTasks := ["t-1", "t-0"]))
    "the earlier run a workspace was found under gets no grace either, when known to be over"

/-! ## A resident's environment

A resident's pod is kept for hours while it is warm and its volume for as long as it is a resident
(`docs/design/resident-sessions.md` §9), so neither the pod deadline nor retention may touch them. -/

@[test]
def aResidentsClaimIsLabelledSizedAndExemptFromRetention : Test := do
  let tv := tvConfig.taskVolumes.getD {}
  let spec := { sampleSession with resident := some "secretary", volumeSize := some "5Gi" }
  let s := (workspaceClaimManifest tvConfig tv spec "orchestra-ws-0" "resident-secretary" 1).compress
  TestM.assert (AgentDef.containsCI s s!"\"{residentLabel}\":\"secretary\"")
    "labelled as the resident's"
  TestM.assert (AgentDef.containsCI s "\"storage\":\"5Gi\"") "with the residents' volume size"
  TestM.assert (AgentDef.containsCI retentionSelector s!"!{residentLabel}")
    "and the retention sweep selects every workspace claim but a resident's"
  let plain := (workspaceClaimManifest tvConfig tv sampleSession "orchestra-ws-1" "t-1" 1).compress
  TestM.assert (!AgentDef.containsCI plain residentLabel) "a task's claim is not a resident's"
  TestM.assert (AgentDef.containsCI plain "\"storage\":\"30Gi\"") "and keeps the configured size"

@[test]
def aResidentsPodHasNoDeadline : Test := do
  let spec := { sampleSession with resident := some "secretary" }
  let m := podManifest (config) spec "orchestra-abc123" (imageOf (config) spec) staged
  TestM.assert (!AgentDef.containsCI m.compress "activeDeadlineSeconds")
    "warm sleep keeps it on purpose; going cold deletes it"
  TestM.assert (AgentDef.containsCI manifest.compress "activeDeadlineSeconds")
    "a task's pod still has one"

/-! ## Seccomp

The agent's container runs under the runtime's default seccomp profile unless the operator names
another, because the default refuses user namespaces to a process without capabilities and a
non-setuid `bwrap` needs one. Whatever the profile, privilege escalation stays forbidden and every
capability stays dropped. -/

private def securityContextOf (m : Json) : Option Json :=
  match m.getObjVal? "spec" |>.toOption |>.bind (·.getObjVal? "containers" |>.toOption) with
  | some (.arr cs) => cs[0]?.bind (·.getObjVal? "securityContext" |>.toOption)
  | _              => none

private def seccompOf (m : Json) : Option Json :=
  securityContextOf m |>.bind (·.getObjVal? "seccompProfile" |>.toOption)

private def manifestWith (cfg : Config) (spec : SessionSpec := sampleSession) : Json :=
  podManifest cfg spec "orchestra-abc123" (imageOf cfg spec) staged

private def userns : String := "Localhost:orchestra/user-namespaces.json"

private def runtimeDefaultJson : Json := Json.mkObj [("type", .str "RuntimeDefault")]

private def usernsJson : Json :=
  Json.mkObj [("type", .str "Localhost"), ("localhostProfile", .str "orchestra/user-namespaces.json")]

/-- The two settings that hold whatever the profile is. -/
private def assertStillLockedDown (m : Json) (what : String) : Test := do
  let sc := securityContextOf m
  TestM.assertEqual (sc.bind (·.getObjValAs? Bool "allowPrivilegeEscalation" |>.toOption))
    (some false) (msg := s!"{what}: privilege escalation stays forbidden")
  TestM.assertEqual
    (sc.bind (·.getObjVal? "capabilities" |>.toOption) |>.map (·.compress))
    (some (Json.mkObj [("drop", .arr #[.str "ALL"])]).compress)
    (msg := s!"{what}: every capability stays dropped")

@[test]
def seccomp_theDefaultIsTheRuntimesProfile : Test := do
  TestM.assertEqual ((config).seccompProfile) .runtimeDefault (msg := "unset means RuntimeDefault")
  TestM.assertEqual (seccompOf manifest |>.map (·.compress)) (some runtimeDefaultJson.compress)
    (msg := "and the pod asks for exactly that, as before the option existed")
  assertStillLockedDown manifest "the default"

@[test]
def seccomp_eachValueReachesThePod : Test := do
  let cases : List (String × Json) := [
    ("RuntimeDefault", runtimeDefaultJson),
    ("Unconfined", Json.mkObj [("type", .str "Unconfined")]),
    (userns, usernsJson)]
  for (v, want) in cases do
    match Config.fromJson (options [("seccomp_profile", .str v)]) with
    | .error e => TestM.fail s!"'{v}' was refused: {e}"
    | .ok cfg =>
      TestM.assertEqual (cfg.seccompProfile.render) v (msg := s!"'{v}' reads back as written")
      let m := manifestWith cfg
      TestM.assertEqual (seccompOf m |>.map (·.compress)) (some want.compress)
        (msg := s!"'{v}' is the pod's seccompProfile")
      assertStillLockedDown m v

@[test]
def seccomp_anInvalidValueIsRefusedAtLoad : Test := do
  let bad : List (Json × String) := [
    (.str "runtimedefault", "RuntimeDefault"),
    (.str "Localhost", "RuntimeDefault"),
    (.str "Localhost:", "needs a path"),
    (.str "Localhost:/var/lib/kubelet/seccomp/p.json", "absolute"),
    (.str "Localhost:../etc/p.json", ".."),
    (.str "Localhost:a//p.json", "plain path"),
    (.str "Localhost:my profile.json", "characters"),
    (.num 1, "must be a string")]
  for (v, says) in bad do
    match Config.fromJson (options [("seccomp_profile", v)]) with
    | .ok _    => TestM.fail s!"seccomp_profile {v.compress} was accepted"
    | .error e =>
      TestM.assert (AgentDef.containsCI e "seccomp_profile") s!"{v.compress}: the error names the key"
      TestM.assert (AgentDef.containsCI e says) s!"{v.compress}: and says why ({e})"

/-- `cfg` with `image` as its default image, so that `image` is the operator's choice. -/
private def withDefaultImage (cfg : Config) (image : String) : Config := { cfg with image }

@[test]
def seccomp_anOverrideCanBeNarrowedToAnImageOrARepository : Test := do
  let cfg := config [("seccomp_profiles", Json.mkObj [
    ("images", Json.mkObj [
      ("ghcr.io/acme/", .str "Unconfined"),
      ("ghcr.io/acme/widgets-ci/", .str userns),
      ("ghcr.io/example/agent:1", .str userns)]),
    ("repositories", Json.mkObj [("Acme/Widgets", .str "RuntimeDefault")])])]
  -- An image named exactly.
  TestM.assertEqual (seccompFor cfg sampleSession "ghcr.io/example/agent:1")
    (.localhost "orchestra/user-namespaces.json") (msg := "an exact image entry applies")
  TestM.assertEqual (seccompOf (manifestWith cfg) |>.map (·.compress)) (some usernsJson.compress)
    (msg := "and reaches the pod of a task running that image")
  let other := withDefaultImage cfg "ghcr.io/example/agent:2"
  TestM.assertEqual (seccompFor other sampleSession "ghcr.io/example/agent:2") .runtimeDefault
    (msg := "a different tag is a different image")
  -- The longest matching prefix wins.
  let ci := withDefaultImage cfg "ghcr.io/acme/widgets-ci/x:2"
  TestM.assertEqual (seccompFor ci sampleSession "ghcr.io/acme/widgets-ci/x:2")
    (.localhost "orchestra/user-namespaces.json") (msg := "the longest prefix wins")
  let acme := withDefaultImage cfg "ghcr.io/acme/other:1"
  TestM.assertEqual (seccompFor acme sampleSession "ghcr.io/acme/other:1") .unconfined
    (msg := "a shorter prefix covers the rest")
  -- A repository's entry beats an image's, matched without regard to case.
  let repoTask : SessionSpec := { sampleSession with repo := some "acme/widgets" }
  TestM.assertEqual (seccompFor ci repoTask "ghcr.io/acme/widgets-ci/x:2") .runtimeDefault
    (msg := "the repository's entry beats the image's")
  TestM.assertEqual (seccompFor acme { sampleSession with repo := some "acme/other" }
      "ghcr.io/acme/other:1") .unconfined (msg := "and applies only to that repository")
  -- Neither: the global setting.
  let global := config [("seccomp_profile", .str "Unconfined"),
    ("seccomp_profiles", Json.mkObj [("repositories", Json.mkObj [("acme/widgets", .str userns)])])]
  TestM.assertEqual (seccompFor global sampleSession "ghcr.io/example/agent:1") .unconfined
    (msg := "with no matching entry, seccomp_profile applies")
  let m := manifestWith global repoTask
  TestM.assertEqual (seccompOf m |>.map (·.compress)) (some usernsJson.compress)
    (msg := "a repository's entry reaches its pod")
  assertStillLockedDown m "a per-repository override"

@[test]
def seccomp_anImageEntryAppliesOnlyToAnImageTheOperatorChose : Test := do
  let reviewer := "ghcr.io/chrisflav/diff-reviewer/agent:1.4"
  let cfg := config [
    ("seccomp_profiles", Json.mkObj [
      ("images", Json.mkObj [("ghcr.io/chrisflav/diff-reviewer/", .str userns)])]),
    ("images", Json.mkObj [
      ("acme/reviews", .str reviewer),
      ("acme/locked", Json.mkObj [("image", .str reviewer), ("absolute", .bool true)])])]
  let spec (repo : String) (image taskImage : Option String := none) : SessionSpec :=
    { sampleSession with repo := some repo, image, taskImage }
  let profileOf (s : SessionSpec) : Option SeccompProfile :=
    match imageFor cfg s with
    | .ok i    => some (seccompFor cfg s i)
    | .error _ => none
  let loosened : Option SeccompProfile := some (.localhost "orchestra/user-namespaces.json")
  -- Chosen by the operator: a pin, absolute or not, and the default image.
  TestM.assertEqual (profileOf (spec "acme/reviews")) loosened
    (msg := "a repository pinned to the image gets the image's entry")
  TestM.assertEqual (profileOf (spec "acme/locked" (taskImage := some reviewer))) loosened
    (msg := "so does one pinned absolutely, whatever its task asks for")
  TestM.assertEqual (profileOf (spec "acme/widgets" (image := some reviewer))) (some .runtimeDefault)
    (msg := "a repository's .orchestra/config.json naming the image does not get it")
  TestM.assertEqual (profileOf (spec "acme/widgets" (taskImage := some reviewer))) (some .runtimeDefault)
    (msg := "nor does a task naming the image")
  TestM.assertEqual (profileOf (spec "acme/reviews" (taskImage := some reviewer)))
    (some .runtimeDefault)
    (msg := "nor a task naming it on a pinned repository: the task's image is the task's choice")
  let byDefault := withDefaultImage cfg reviewer
  TestM.assertEqual (seccompFor byDefault (spec "acme/widgets") reviewer) loosened.get!
    (msg := "the default image is the operator's choice")
  TestM.assertEqual (seccompFor byDefault (spec "acme/widgets" (image := some reviewer)) reviewer)
    .runtimeDefault
    (msg := "but the same image named by the repository is not, even when it is the default")
  -- And the pod is what `seccompFor` says.
  let asked := spec "acme/widgets" (taskImage := some reviewer)
  TestM.assertEqual (seccompOf (manifestWith cfg asked) |>.map (·.compress))
    (some runtimeDefaultJson.compress) (msg := "a task naming the image runs under the default")
  TestM.assertEqual (seccompOf (manifestWith cfg (spec "acme/reviews")) |>.map (·.compress))
    (some usernsJson.compress) (msg := "a pinned repository's pod gets the image's profile")
  -- A repository entry still applies to a task in an image it asked for.
  let byRepo := config [("seccomp_profiles", Json.mkObj [
    ("repositories", Json.mkObj [("acme/widgets", .str userns)])])]
  TestM.assertEqual (seccompFor byRepo asked reviewer) loosened.get!
    (msg := "a repository's entry does not depend on where the image came from")

@[test]
def seccomp_invalidOverridesAreRefusedAtLoad : Test := do
  let bad : List (Json × String) := [
    (.str "Unconfined", "must be an object"),
    (Json.mkObj [("image", Json.mkObj [])], "only 'images' and 'repositories'"),
    (Json.mkObj [("images", .arr #[])], "must be an object"),
    (Json.mkObj [("images", Json.mkObj [("ghcr.io/x/", .str "Localhost:/abs.json")])],
      "seccomp_profiles.images.ghcr.io/x/"),
    (Json.mkObj [("repositories", Json.mkObj [("acme/widgets", .str "unconfined")])],
      "seccomp_profiles.repositories.acme/widgets"),
    (Json.mkObj [("repositories", Json.mkObj [("", .str "Unconfined")])], "empty key"),
    (Json.mkObj [("images", Json.mkObj [("ghcr.io/x/y", .str userns)])], "tag or digest"),
    (Json.mkObj [("images", Json.mkObj [("ghcr.io/x/my image:1", .str userns)])],
      "not an image reference"),
    (Json.mkObj [("repositories", Json.mkObj [("widgets", .str userns)])], "owner/name"),
    (Json.mkObj [("repositories", Json.mkObj [("acme/widgets/x", .str userns)])], "owner/name"),
    (Json.mkObj [("repositories", Json.mkObj [("acme/", .str userns)])], "owner/name"),
    (Json.mkObj [("repositories", Json.mkObj [("acme/wid gets", .str userns)])], "owner/name")]
  for (v, says) in bad do
    match Config.fromJson (options [("seccomp_profiles", v)]) with
    | .ok _    => TestM.fail s!"seccomp_profiles {v.compress} was accepted"
    | .error e => TestM.assert (AgentDef.containsCI e says) s!"{v.compress}: {e}"
  let good := Json.mkObj [
    ("images", Json.mkObj [("ghcr.io/x/y:1", .str userns), ("ghcr.io/x/z@sha256:0123", .str userns),
      ("registry.example:5000/team/", .str userns)]),
    ("repositories", Json.mkObj [("Acme-Corp/widgets.js", .str userns), ("a_b/c-d", .str userns)])]
  match Config.fromJson (options [("seccomp_profiles", good)]) with
  | .ok c    =>
    TestM.assertEqual c.imageSeccompProfiles.size 3 (msg := "tags, digests and prefixes are read")
    TestM.assertEqual c.repoSeccompProfiles.size 2 (msg := "owner/name keys are read")
  | .error e => TestM.fail s!"well-formed keys were refused: {e}"

/-- The committed profile is what `generate.py` makes of the vendored upstream file, so a hand edit
    or a forgotten regeneration fails here. Needs `python3`; without it, only that the file parses
    and carries the additions is checked. -/
@[test]
def seccomp_theShippedProfileIsGeneratedFromThePinnedUpstream : Test := do
  let committed ← IO.FS.readFile "docker/seccomp/user-namespaces.json"
  match Json.parse committed with
  | .error e => TestM.fail s!"docker/seccomp/user-namespaces.json is not JSON: {e}"
  | .ok j =>
    let names : List String := match j.getObjVal? "syscalls" with
      | .ok (.arr rules) => rules.toList.flatMap fun r =>
          if (r.getObjValAs? String "action" |>.toOption) == some "SCMP_ACT_ALLOW" then
            match r.getObjVal? "names" with
            | .ok (.arr ns) => ns.toList.filterMap (·.getStr?.toOption)
            | _ => []
          else []
      | _ => []
    for n in ["clone", "unshare", "mount", "umount2", "pivot_root", "mount_setattr", "sethostname",
        "setdomainname"] do
      TestM.assert (names.contains n) s!"the profile allows {n}"
    TestM.assert (!names.contains "setns") "the profile does not allow setns"
    TestM.assert (!names.contains "clone3") "clone3 is not allowed (it stays ENOSYS)"
    TestM.assert (AgentDef.containsCI committed "9ee3204f0d0c")
      "the profile names the upstream commit it was generated from"
  let probe ← IO.Process.output { cmd := "sh", args := #["-c", "command -v python3"] }
  if probe.exitCode != 0 then
    TestM.skip "no python3 here"; return
  let out ← IO.Process.output
    { cmd := "python3", args := #["-I", "docker/seccomp/generate.py"] }
  TestM.assertEqual out.exitCode 0 (msg := s!"generate.py ran: {out.stderr}")
  TestM.assert (out.stdout == committed)
    "docker/seccomp/user-namespaces.json is byte-identical to generate.py's output; regenerate it"

@[test]
def seccomp_theInitContainerKeepsTheDefault : Test := do
  -- The root `chmod` on a task volume needs no namespace, so a loosened profile is not its.
  let cfg := { tvConfig with seccompProfile := .unconfined }
  let m := podManifest cfg sampleSession "orchestra-abc123" (imageOf cfg sampleSession) staged
    (workspaceClaim := some "orchestra-ws-1")
  let init := match m.getObjVal? "spec" |>.toOption |>.bind (·.getObjVal? "initContainers" |>.toOption) with
    | some (.arr cs) => cs[0]?
    | _ => none
  TestM.assertEqual (init.bind (·.getObjVal? "securityContext" |>.toOption)
      |>.bind (·.getObjVal? "seccompProfile" |>.toOption) |>.map (·.compress))
    (some runtimeDefaultJson.compress) (msg := "the init container runs under RuntimeDefault")
  TestM.assertEqual (seccompOf m |>.map (·.compress))
    (some (Json.mkObj [("type", .str "Unconfined")]).compress) (msg := "the agent's container does not")

end OrchestraTest.Kubernetes
