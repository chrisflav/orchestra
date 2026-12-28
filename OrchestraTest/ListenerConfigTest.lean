import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra
open Orchestra.Listener

@[test]
def repoEntryRoundTrip : Test := do
  let entry : RepoEntry := { upstream := { owner := "org", name := "repo" },
                             fork := { owner := "my-org", name := "fork" } }
  let entryJson := ToJson.toJson entry
  match FromJson.fromJson? entryJson (α := RepoEntry) with
  | .error e => TestM.fail s!"RepoEntry round-trip parse: {e}"
  | .ok got =>
    TestM.assertEqual got.upstream.toString "org/repo"
      (msg := "RepoEntry.upstream round-trip")
    TestM.assertEqual got.fork.toString "my-org/fork"
      (msg := "RepoEntry.fork round-trip")

@[test]
def githubCommentsNewFormat : Test := do
  let newFormat := r#"
    {"type": "github-comments",
     "repos": [{"upstream": "org/repo", "fork": "my-org/fork"}],
     "trigger": "@bot",
     "authorized_users": ["alice", "bob"]}
  "#
  match Json.parse newFormat >>= FromJson.fromJson? (α := SourceConfig) with
  | .error e => TestM.fail s!"new repos format parse: {e}"
  | .ok (.githubComments repos _labels trigger authorizedUsers) =>
    TestM.assertEqual repos.length 1 (msg := "repos length")
    match repos with
    | [r] =>
      TestM.assertEqual r.upstream.toString "org/repo" (msg := "repos[0].upstream")
      TestM.assertEqual r.fork.toString "my-org/fork" (msg := "repos[0].fork")
    | _ => TestM.fail "repos not a singleton"
    TestM.assertEqual trigger "@bot" (msg := "trigger")
    TestM.assertEqual authorizedUsers ["alice", "bob"]
      (msg := "authorized_users")
  | .ok _ => TestM.fail "unexpected SourceConfig variant"

@[test]
def githubCommentsBackwardCompat : Test := do
  let oldFormat :=
    r#"{"type": "github-comments", "fork": "org/repo", "trigger": "@bot"}"#
  match Json.parse oldFormat >>= FromJson.fromJson? (α := SourceConfig) with
  | .error e => TestM.fail s!"backward compat parse: {e}"
  | .ok (.githubComments repos _labels _trigger authorizedUsers) =>
    TestM.assertEqual repos.length 1 (msg := "repos length")
    match repos with
    | [r] =>
      TestM.assertEqual r.upstream.toString "org/repo" (msg := "upstream")
      TestM.assertEqual r.fork.toString "org/repo" (msg := "fork")
    | _ => TestM.fail "repos not a singleton"
    TestM.assertEqual authorizedUsers ([] : List String)
      (msg := "authorized_users empty")
  | .ok _ => TestM.fail "unexpected SourceConfig variant"

@[test]
def githubIssuesNewFormat : Test := do
  let issuesFormat := r#"
    {"type": "github-issues",
     "repos": [{"upstream": "org/repo", "fork": "my-org/fork"},
               {"upstream": "org/other", "fork": "my-org/other"}],
     "labels": ["bug"],
     "authorized_users": ["carol"]}
  "#
  match Json.parse issuesFormat >>= FromJson.fromJson? (α := SourceConfig) with
  | .error e => TestM.fail s!"github-issues new format: {e}"
  | .ok (.githubIssues repos labels trigger authorizedUsers) =>
    TestM.assertEqual repos.length 2 (msg := "repos length")
    TestM.assertEqual labels ["bug"] (msg := "labels")
    TestM.assertEqual trigger "" (msg := "trigger default")
    TestM.assertEqual authorizedUsers ["carol"] (msg := "authorized_users")
  | .ok _ => TestM.fail "unexpected SourceConfig variant"

@[test]
def githubIssuesWithTrigger : Test := do
  let json := r#"
    {"type": "github-issues",
     "repos": [{"upstream": "org/repo", "fork": "my-org/fork"}],
     "trigger": "@bot",
     "authorized_users": []}
  "#
  match Json.parse json >>= FromJson.fromJson? (α := SourceConfig) with
  | .error e => TestM.fail s!"github-issues with trigger: {e}"
  | .ok (.githubIssues _repos _labels trigger _authorizedUsers) =>
    TestM.assertEqual trigger "@bot" (msg := "trigger")
  | .ok _ => TestM.fail "unexpected SourceConfig variant"

@[test]
def githubPrReviewsWithTrigger : Test := do
  let json := r#"
    {"type": "github-pr-reviews",
     "repos": [{"upstream": "org/repo", "fork": "my-org/fork"}],
     "trigger": "@orchestra",
     "authorized_users": []}
  "#
  match Json.parse json >>= FromJson.fromJson? (α := SourceConfig) with
  | .error e => TestM.fail s!"github-pr-reviews with trigger: {e}"
  | .ok (.githubPrReviews _repos _labels trigger _authorizedUsers) =>
    TestM.assertEqual trigger "@orchestra" (msg := "trigger")
  | .ok _ => TestM.fail "unexpected SourceConfig variant"

@[test]
def githubPrReviewsNewFormat : Test := do
  let json := r#"
    {"type": "github-pr-reviews",
     "repos": [{"upstream": "org/repo", "fork": "my-org/fork"}],
     "labels": []}
  "#
  match Json.parse json >>= FromJson.fromJson? (α := SourceConfig) with
  | .error e => TestM.fail s!"github-pr-reviews new format: {e}"
  | .ok (.githubPrReviews repos _labels trigger authorizedUsers) =>
    TestM.assertEqual repos.length 1 (msg := "repos length")
    TestM.assertEqual trigger "" (msg := "trigger default")
    TestM.assertEqual authorizedUsers ([] : List String)
      (msg := "authorized_users")
  | .ok _ => TestM.fail "unexpected SourceConfig variant"

@[test]
def sourceConfigRoundTrip : Test := do
  let sc : SourceConfig := .githubComments
    [{ upstream := { owner := "pimotte-agents", name := "orchestra" }
       fork := { owner := "my-fork", name := "orchestra" } }]
    ["agent"] "@orchestra" ["dave"]
  match FromJson.fromJson? (ToJson.toJson sc) (α := SourceConfig) with
  | .error e => TestM.fail s!"SourceConfig round-trip: {e}"
  | .ok (.githubComments repos _labels trigger authorizedUsers) =>
    TestM.assertEqual repos.length 1 (msg := "repos length")
    TestM.assertEqual trigger "@orchestra" (msg := "trigger")
    TestM.assertEqual authorizedUsers ["dave"] (msg := "authorized_users")
    match repos with
    | [r] =>
      TestM.assertEqual r.upstream.toString "pimotte-agents/orchestra"
        (msg := "upstream")
      TestM.assertEqual r.fork.toString "my-fork/orchestra" (msg := "fork")
    | _ => TestM.fail "repos not a singleton"
  | .ok _ => TestM.fail "wrong variant"

@[test]
def appConfigAuthorizedUsers : Test := do
  let json := r#"
    {"github_app": {"app_id": 42, "private_key_path": "/key"},
     "authorized_users": ["alice", "bob"]}
  "#
  match Json.parse json >>= FromJson.fromJson? (α := AppConfig) with
  | .error e => TestM.fail s!"AppConfig authorized_users parse: {e}"
  | .ok cfg =>
    TestM.assertEqual cfg.authorizedUsers ["alice", "bob"]
      (msg := "authorizedUsers")

@[test]
def appConfigDefaultAuthorizedUsers : Test := do
  let json := r#"
    {"github_app": {"app_id": 42, "private_key_path": "/key"}}
  "#
  match Json.parse json >>= FromJson.fromJson? (α := AppConfig) with
  | .error e => TestM.fail s!"AppConfig no authorized_users: {e}"
  | .ok cfg =>
    TestM.assertEqual cfg.authorizedUsers ([] : List String)
      (msg := "authorizedUsers default empty")

@[test]
def agentAuthConfigExtraPorts : Test := do
  let json := r#"
    {"name": "claude", "extra_ports": [8080, 9090]}
  "#
  match Json.parse json >>= FromJson.fromJson? (α := AgentAuthConfig) with
  | .error e => TestM.fail s!"AgentAuthConfig extra_ports parse: {e}"
  | .ok cfg =>
    TestM.assertEqual cfg.extraPorts #[8080, 9090] (msg := "extraPorts")

@[test]
def agentAuthConfigExtraPortsDefault : Test := do
  let json := r#"
    {"name": "claude"}
  "#
  match Json.parse json >>= FromJson.fromJson? (α := AgentAuthConfig) with
  | .error e => TestM.fail s!"AgentAuthConfig no extra_ports: {e}"
  | .ok cfg =>
    TestM.assertEqual cfg.extraPorts (#[] : Array Nat) (msg := "extraPorts default empty")

@[test]
def githubLabelCountBasic : Test := do
  let json := r#"
    {"type": "github-label-count",
     "repos": [{"upstream": "org/repo", "fork": "my-org/fork"}],
     "labels": ["needs-review"],
     "max": 5}
  "#
  match Json.parse json >>= FromJson.fromJson? (α := SourceConfig) with
  | .error e => TestM.fail s!"github-label-count parse: {e}"
  | .ok (.githubLabelCount repos labels max kind) =>
    TestM.assertEqual repos.length 1 (msg := "repos length")
    TestM.assertEqual labels ["needs-review"] (msg := "labels")
    TestM.assertEqual max 5 (msg := "max")
    TestM.assertEqual kind "issues" (msg := "kind default")
    match repos with
    | [r] =>
      TestM.assertEqual r.upstream.toString "org/repo" (msg := "upstream")
      TestM.assertEqual r.fork.toString "my-org/fork" (msg := "fork")
    | _ => TestM.fail "repos not a singleton"
  | .ok _ => TestM.fail "unexpected SourceConfig variant"

@[test]
def githubLabelCountKindPulls : Test := do
  let json := r#"
    {"type": "github-label-count",
     "repos": [{"upstream": "org/repo", "fork": "my-org/fork"}],
     "labels": ["ready-for-review"],
     "max": 3,
     "kind": "pulls"}
  "#
  match Json.parse json >>= FromJson.fromJson? (α := SourceConfig) with
  | .error e => TestM.fail s!"github-label-count pulls parse: {e}"
  | .ok (.githubLabelCount _repos _labels max kind) =>
    TestM.assertEqual max 3 (msg := "max")
    TestM.assertEqual kind "pulls" (msg := "kind")
  | .ok _ => TestM.fail "unexpected SourceConfig variant"

@[test]
def githubLabelCountRoundTrip : Test := do
  let sc : SourceConfig := .githubLabelCount
    [{ upstream := { owner := "org", name := "repo" }
       fork := { owner := "my-org", name := "repo" } }]
    ["bug", "help-wanted"] 10 "all"
  match FromJson.fromJson? (ToJson.toJson sc) (α := SourceConfig) with
  | .error e => TestM.fail s!"github-label-count round-trip: {e}"
  | .ok (.githubLabelCount repos labels max kind) =>
    TestM.assertEqual repos.length 1 (msg := "repos length")
    TestM.assertEqual labels ["bug", "help-wanted"] (msg := "labels")
    TestM.assertEqual max 10 (msg := "max")
    TestM.assertEqual kind "all" (msg := "kind")
  | .ok _ => TestM.fail "wrong variant"

@[test]
def githubLabelsBasic : Test := do
  let json := r#"
    {"type": "github-labels",
     "repos": [{"upstream": "org/repo", "fork": "my-org/fork"}],
     "labels": ["needs-review", "help-wanted"],
     "authorized_users": ["alice"]}
  "#
  match Json.parse json >>= FromJson.fromJson? (α := SourceConfig) with
  | .error e => TestM.fail s!"github-labels parse: {e}"
  | .ok (.githubLabels repos labels kind authorizedUsers) =>
    TestM.assertEqual repos.length 1 (msg := "repos length")
    TestM.assertEqual labels ["needs-review", "help-wanted"] (msg := "labels")
    TestM.assertEqual kind "all" (msg := "kind default")
    TestM.assertEqual authorizedUsers ["alice"] (msg := "authorized_users")
    match repos with
    | [r] =>
      TestM.assertEqual r.upstream.toString "org/repo" (msg := "upstream")
      TestM.assertEqual r.fork.toString "my-org/fork" (msg := "fork")
    | _ => TestM.fail "repos not a singleton"
  | .ok _ => TestM.fail "unexpected SourceConfig variant"

@[test]
def githubLabelsKindIssues : Test := do
  let json := r#"
    {"type": "github-labels",
     "repos": [{"upstream": "org/repo", "fork": "my-org/fork"}],
     "labels": ["bug"],
     "kind": "issues"}
  "#
  match Json.parse json >>= FromJson.fromJson? (α := SourceConfig) with
  | .error e => TestM.fail s!"github-labels kind=issues parse: {e}"
  | .ok (.githubLabels _repos _labels kind _authorizedUsers) =>
    TestM.assertEqual kind "issues" (msg := "kind")
  | .ok _ => TestM.fail "unexpected SourceConfig variant"

@[test]
def githubLabelsRoundTrip : Test := do
  let sc : SourceConfig := .githubLabels
    [{ upstream := { owner := "org", name := "repo" }
       fork := { owner := "my-org", name := "repo" } }]
    ["triage", "needs-work"] "pulls" ["carol", "dave"]
  match FromJson.fromJson? (ToJson.toJson sc) (α := SourceConfig) with
  | .error e => TestM.fail s!"github-labels round-trip: {e}"
  | .ok (.githubLabels repos labels kind authorizedUsers) =>
    TestM.assertEqual repos.length 1 (msg := "repos length")
    TestM.assertEqual labels ["triage", "needs-work"] (msg := "labels")
    TestM.assertEqual kind "pulls" (msg := "kind")
    TestM.assertEqual authorizedUsers ["carol", "dave"] (msg := "authorized_users")
  | .ok _ => TestM.fail "wrong variant"

/-! ## What an event may fill into a path or a series -/

private def actionOf (body : String) : Except String ActionConfig :=
  Json.parse body >>= FromJson.fromJson?

/-- `workflow_path` may name the repositories, which come from the listener's configuration, and
    nothing an event says: a path chosen by an event could run a workflow somebody else put on
    this disk. -/
@[test]
def aWorkflowPathNamesOnlyTheRepositories : Test := do
  match actionOf "{\"prompt_template\": \"x\", \"workflow_path\": \"/wf/{{upstream_escaped}}.yaml\"}" with
  | .error e => TestM.fail s!"a path naming the repository should load: {e}"
  | .ok a =>
    let path := renderRestricted (a.workflowPath.getD "") [("upstream_escaped", "acme_widgets"),
      ("title", "../../evil")] workflowPathVars
    TestM.assertEqual path "/wf/acme_widgets.yaml"
  match actionOf "{\"prompt_template\": \"x\", \"workflow_path\": \"/wf/{{title}}.yaml\"}" with
  | .ok _ => TestM.fail "a path naming an event's variable was accepted"
  | .error e => TestM.assert ((e.splitOn "workflow_path").length ≥ 2) e
  -- Rendered in one pass, and only with the allowed variables, whatever got past the check.
  TestM.assertEqual (renderRestricted "/wf/{{fork}}/{{title}}"
      [("fork", "{{title}}"), ("title", "x")] workflowPathVars)
    "/wf/{{title}}/{{title}}"

/-- A relative `workflow_path` is looked up in `<config>/concerts/`, then in `<config>` itself;
    an absolute one is taken as it is; a missing one points into `concerts/`. -/
@[test]
def aRelativeWorkflowPathResolvesUnderTheConfigDirectory : Test := do
  let dir ← IO.FS.createTempDir
  try
    IO.FS.createDirAll (dir / "concerts" / "sub")
    IO.FS.writeFile (dir / "concerts" / "review.yaml") ""
    IO.FS.writeFile (dir / "concerts" / "sub" / "nested.yaml") ""
    IO.FS.writeFile (dir / "top.yaml") ""
    -- Both exist: `concerts/` wins.
    IO.FS.writeFile (dir / "review.yaml") ""
    TestM.assertEqual (← resolveWorkflowPath dir "review.yaml") (dir / "concerts" / "review.yaml")
    TestM.assertEqual (← resolveWorkflowPath dir "sub/nested.yaml")
      (dir / "concerts" / "sub" / "nested.yaml")
    TestM.assertEqual (← resolveWorkflowPath dir "top.yaml") (dir / "top.yaml")
    TestM.assertEqual (← resolveWorkflowPath dir "concerts/review.yaml")
      (dir / "concerts" / "review.yaml")
    -- Absolute: as written, whether or not it exists.
    let abs := dir / "elsewhere" / "wf.yaml"
    TestM.assertEqual (← resolveWorkflowPath dir abs.toString) abs
    -- Missing: the `concerts/` candidate, which reading then fails on.
    let missing ← resolveWorkflowPath dir "missing.yaml"
    TestM.assertEqual missing (dir / "concerts" / "missing.yaml")
    TestM.assert (!(← missing.pathExists)) "the missing workflow should not exist"
  finally
    IO.FS.removeDirAll dir

/-- A single-task listener's `series` may name the numbers and the repositories: a series built
    from an issue title would let whoever wrote it choose which series the task joins. -/
@[test]
def aSeriesNamesOnlyNumbersAndRepositories : Test := do
  match actionOf "{\"prompt_template\": \"x\", \"series\": \"pr-{{pr_number}}-{{upstream_escaped}}\"}" with
  | .error e => TestM.fail s!"a series naming the number should load: {e}"
  | .ok a =>
    let entry ← buildQueueEntry a [("pr_number", "7"), ("upstream_escaped", "acme_widgets"),
      ("title", "evil")]
    TestM.assertEqual entry.series (some "pr-7-acme_widgets")
  match actionOf "{\"prompt_template\": \"x\", \"series\": \"{{title}}\"}" with
  | .ok _ => TestM.fail "a series naming an event's title was accepted"
  | .error e => TestM.assert ((e.splitOn "series").length ≥ 2) e

/-! ## Who may trigger a listener -/

@[test]
def isAuthorized_emptyIsNobodyAndStarIsEveryone : Test := do
  TestM.assert (!isAuthorized [] "alice") (msg := "an empty list admits nobody")
  TestM.assert (isAuthorized ["*"] "mallory") (msg := "`*` admits everyone")
  TestM.assert (isAuthorized ["alice"] "alice")
  TestM.assert (!isAuthorized ["alice"] "mallory")
  TestM.assert (!isAuthorized ["alice"] "") (msg := "an item without an author is nobody's")

@[test]
def isAuthorizedAuthor_admitsThePatOwnerOnlyByName : Test := do
  TestM.assert (!isAuthorizedAuthor ["*"] (some "Bot") "bot") (msg := "`*` does not admit it")
  TestM.assert (isAuthorizedAuthor ["*"] (some "bot") "alice")
  TestM.assert (isAuthorizedAuthor ["bot"] (some "bot") "bot") (msg := "listed by name it is")
  TestM.assert (isAuthorizedAuthor ["*"] none "bot") (msg := "an unknown PAT owner changes nothing")

private def listenerWith (users : String) : Option ListenerConfig :=
  let j := s!"\{\"source\": \{\"type\": \"github-comments\",
      \"repos\": [\{\"upstream\": \"org/repo\", \"fork\": \"my-org/fork\"}],
      \"trigger\": \"@bot\"{users}},
    \"action\": \{\"prompt_template\": \"x\"}}"
  (Json.parse j >>= FromJson.fromJson? (α := ListenerConfig)).toOption

/-- A listener the old reading of `authorized_users` left open to everyone is named, so that the
    daemon can refuse to start rather than change what it does without a word. -/
@[test]
def unauthorizedListeners_namesTheOnesThatWouldAdmitNobody : Test := do
  let parsed := #[("open-old-way", listenerWith ""),
                  ("empty", listenerWith ", \"authorized_users\": []"),
                  ("star", listenerWith ", \"authorized_users\": [\"*\"]"),
                  ("named", listenerWith ", \"authorized_users\": [\"alice\"]")]
  let configs := parsed.filterMap fun (n, c) => c.map (n, ·)
  TestM.assertEqual configs.size 4 (msg := "every test listener parses")
  TestM.assertEqual (unauthorizedListeners configs []) #["open-old-way", "empty"]
  TestM.assertEqual (unauthorizedListeners configs ["bob"]) #[]
    (msg := "the global list covers the listeners that name none")

/-- A display of a listener reads the file as stored: the `{{secret}}` placeholder stays a
    placeholder rather than becoming the value the daemon substitutes. -/
@[test]
def displayListenerConfigKeepsPlaceholders : Test := do
  let raw := r#"
    {"interval_seconds": 60,
     "source": {"type": "shell", "command": "curl",
                "args": ["-H", "Authorization: Bearer {{feed_token}}"]},
     "action": {"upstream": "org/repo", "fork": "my-org/repo",
                "prompt_template": "token {{feed_token}}"}}
  "#
  match displayListenerConfig? raw with
  | none => TestM.fail "a stored shell listener should read as a config"
  | some c =>
    match c.source with
    | .shell _ args =>
      TestM.assertEqual args ["-H", "Authorization: Bearer {{feed_token}}"] (msg := "shell args")
    | _ => TestM.fail "expected a shell source"
    TestM.assertEqual c.action.promptTemplate "token {{feed_token}}" (msg := "prompt template")
  TestM.assertEqual (displayListenerConfig? "not json").isNone true (msg := "invalid text")

/-- `Redact.scrubJson` replaces a secret value wherever it sits in a JSON document. -/
@[test]
def scrubJsonReplacesNestedValues : Test := do
  let secret := "s3cr3t-value-123"
  let j := Json.mkObj [
    ("detail", Json.str s!"curl -H Bearer {secret}"),
    ("action", Json.mkObj [("promptTemplate", Json.str secret), ("priority", (3 : Nat))]),
    ("extras", Json.arr #[Json.arr #[Json.str "k", Json.str s!"x{secret}y"]])]
  let out := (Redact.scrubJson [secret] j).compress
  TestM.assertEqual ((out.splitOn secret).length) 1 (msg := s!"secret left in {out}")
  TestM.assertEqual ((out.splitOn Redact.marker).length) 4 (msg := s!"three markers in {out}")

/-- An error about a config read with its secrets substituted quotes the placeholders again, not
    the values: here the unknown source type that a secret's value filled in. -/
@[test]
def unsubstituteSecretsPutsPlaceholdersBack : Test := do
  let secrets := [("short", "abc"), ("feed_token", "tok-abcdef-123"), ("unused", "hi")]
  let raw := r#"{"interval_seconds": 60, "source": {"type": "{{feed_token}}"},
    "action": {"prompt_template": "{{short}}"}}"#
  let err := match Json.parse (applySecrets secrets raw) >>=
      (FromJson.fromJson? · : Json → Except String ListenerConfig) with
    | .error e => e
    | .ok _ => ""
  TestM.assert ((err.splitOn "tok-abcdef-123").length > 1) s!"the error quotes the value: {err}"
  let out := unsubstituteSecrets secrets raw err
  TestM.assertEqual ((out.splitOn "tok-abcdef-123").length) 1 (msg := s!"value left in {out}")
  TestM.assert ((out.splitOn "{{feed_token}}").length > 1) s!"placeholder in {out}"
  TestM.assertEqual (unsubstituteSecrets secrets raw "hi there") "hi there"
    (msg := "a secret the config does not reference is not replaced")
  -- A value with `"` or `\` in it is caught as written inside a JSON string, and as decoded.
  let quoted := [("pw", "q\"r\\s")]
  let qraw := r#"{"action": {"prompt_template": "{{pw}}"}}"#
  TestM.assertEqual (unsubstituteSecrets quoted qraw "got \"q\\\"r\\\\s\"")
    "got \"{{pw}}\"" (msg := "the JSON-escaped form is put back")
  TestM.assertEqual (unsubstituteSecrets quoted qraw "got q\"r\\s") "got {{pw}}"
    (msg := "the value as it is is put back")
  let escaped := [("pw", "a\\\"b")]
  TestM.assertEqual (unsubstituteSecrets escaped qraw "got a\"b") "got {{pw}}"
    (msg := "a value written escaped is put back as the JSON string decodes it")
