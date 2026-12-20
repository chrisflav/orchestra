import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra

/-!
# Following a queued task, and being told when it ends

`orchestra queue log` / `GET /api/v1/queue/{id}/log` (`TaskLog`, `Dashboard.queueLogView`,
`Dashboard.queueLogStep`): the numbered items, the compact views, following and reconnecting,
redaction, and who may read it. `Orchestra.QueueNotify`: a completion for each final status, in a
resident's inbox and in a client's feed, never another client's, batched into one turn.
-/

namespace OrchestraTest.QueueLog

private def withTempData (act : IO α) : IO α := Orchestra.withTempData "queue-log" act

private def has (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def entry (id : String) (status : Queue.QueueStatus := .pending)
    (apiClient : Option String := none) (spawnedBy : Option String := none)
    (taskId : Option String := none) : Queue.QueueEntry :=
  { id, createdAt := "2026-12-12T10:00:00Z", status, repo := none, prompt := s!"# Fix {id}\n\nmore"
  , apiClient, spawnedBy, taskId }

private def client (name : String) (resident : Option String := none) : ApiClient.ApiClient :=
  { name, token := "", defaults := {}, policy := {}, resident }

private def agentLine (j : String) : String := j

private def run1 : Array String := #[
  "{\"type\":\"init\",\"session_id\":\"s\",\"model\":\"opus\"}",
  "{\"type\":\"assistant\",\"item\":{\"type\":\"text\",\"text\":\"Looking.\"}}",
  "{\"type\":\"tool_result\",\"stdout\":\"GH_TOKEN=ghs_abcdefghijklmnopqrstuvwxyz0123\\nHTTPS_PROXY=http://orchestra:s3cr3t-kleis-token@proxy:3128\",\"stderr\":\"\"}",
  "{\"type\":\"result\",\"subtype\":\"error_max_turns\",\"result\":\"\",\"num_turns\":3}"]

private def run2 : Array String := #[
  "{\"type\":\"assistant\",\"item\":{\"type\":\"text\",\"text\":\"Opened https://github.com/acme/w/pull/7\"}}",
  "{\"type\":\"result\",\"subtype\":\"success\",\"result\":\"All done: https://github.com/acme/w/pull/7\",\"num_turns\":5,\"total_cost_usd\":0.5}"]

private def validation (passed : Bool) : String :=
  (Json.mkObj [("type", "validation"), ("passed", Json.bool passed),
    ("output", "lake build\nerror: token sk-ant-api03-abcdefghijklmnopqrstuvwx leaked")]).compress

/-! ## Redaction -/

@[test]
def credentialsAreScrubbedAndTheLineStillParses : Test := do
  let line := run1[2]!
  let out := Redact.redact [] line
  TestM.assert (!has out "ghs_abcdefghijklmnopqrstuvwxyz0123") "a GitHub token by its prefix"
  TestM.assert (!has out "s3cr3t-kleis-token") "the kleis token in the proxy URL"
  TestM.assert (has out "GH_TOKEN=[REDACTED]") "an assignment keeps its name"
  TestM.assert (Json.parse out).toOption.isSome "the line is still JSON"
  TestM.assert (!has (Redact.redact ["my-configured-secret"] "x my-configured-secret y")
    "my-configured-secret") "a configured value, wherever it appears"
  TestM.assert (!has (Redact.scrubPatterns "Authorization: Bearer abcdefgh12345678") "abcdefgh12345678")
    "a bearer token"
  let jwt := "eyJhbGciOiJIUzI1NiJ9.eyJzdWIiOiIxMjM0In0.c2lnbmF0dXJlLXNpZ25hdHVyZQ"
  TestM.assertEqual (Redact.scrubPatterns s!"t={jwt}") "t=[REDACTED]"
  TestM.assertEqual (Redact.scrubPatterns "see https://github.com/a/b/pull/3 and highs_score")
    "see https://github.com/a/b/pull/3 and highs_score" (msg := "ordinary text is left alone")
  TestM.assertEqual (Redact.secretsOfEnv #[("ANTHROPIC_API_KEY", "sk-1234567890"), ("HOME", "/home/someone")])
    ["sk-1234567890"]
  TestM.assert ((Redact.secretsOfEnv #[("HTTPS_PROXY", "http://orchestra:tok-tok-tok-tok@p:1")]).contains
    "tok-tok-tok-tok") "a proxy URL's password on its own"

@[test]
def theItemsAreNumberedRedactedAndInOrder : Test := do
  let items := TaskLog.collect #[run1, run2] #[some (validation false), some (validation true)]
  TestM.assertEqual (items.map (·.kind)).toList
    ["attempt", "agent", "agent", "agent", "agent", "validation",
     "attempt", "agent", "agent", "validation"]
  TestM.assertEqual (items.map (·.seq)).toList (List.range' 1 10)
  TestM.assert (items.all fun i => !has i.event.compress "s3cr3t-kleis-token" &&
    !has i.event.compress "sk-ant-api03-abcdefghijklmnopqrstuvwx") "nothing secret in any item"
  -- Growing at the end only: the first attempt's items keep their seqs when the second arrives.
  let before := TaskLog.collect #[run1] #[none]
  TestM.assertEqual (before.map (·.seq)).toList ((items.extract 0 5).map (·.seq)).toList

/-! ## The views -/

private def items : Array TaskLog.Item :=
  TaskLog.collect #[run1, run2] #[some (validation false), some (validation true)]

private def str (j : Json) (k : String) : String := (j.getObjValAs? String k).toOption.getD ""

@[test]
def theDefaultIsTheFinalAnswerOnceEndedAndTheTailBefore : Test := do
  let ended := Dashboard.queueLogView (entry "q" .done (taskId := some "t")) #[] items .auto
  TestM.assertEqual (str ended "view") "final"
  TestM.assertEqual ((ended.getObjVal? "final").toOption.map (str · "text"))
    (some "All done: https://github.com/acme/w/pull/7")
  TestM.assert (ended.getObjVal? "events").toOption.isNone "no events in the final view"
  let running := Dashboard.queueLogView (entry "q" .running (taskId := some "t")) #[] items .auto
  TestM.assertEqual (str running "view") "tail"
  let evs := (running.getObjVal? "events").toOption.bind (·.getArr?.toOption) |>.getD #[]
  TestM.assertEqual evs.size Dashboard.defaultTailItems (msg := "the last few, by default")
  TestM.assert (!evs.any fun e => has e.compress "\"init\"") "bookkeeping is left out"

@[test]
def summaryIsOneLinePerAttempt : Test := do
  let j := Dashboard.queueLogView (entry "q" .done) #[] items .summary
  let atts := (j.getObjVal? "attempts").toOption.bind (·.getArr?.toOption) |>.getD #[]
  TestM.assertEqual atts.size 2
  TestM.assertEqual (atts.map (str · "validation")).toList ["failed", "passed"]
  TestM.assertEqual (atts.map (str · "endReason")).toList ["error_max_turns", "success"]
  let lines := Client.logViewLines j
  TestM.assert (lines.any (has · "validation failed")) "printed per attempt"

@[test]
def theFullLogPagesFromACursor : Test := do
  let p1 := Dashboard.queueLogView (entry "q" .done) #[] items .full (since := 0) (limit := 4)
  TestM.assertEqual ((p1.getObjValAs? Nat "nextSince").toOption) (some 4)
  TestM.assertEqual ((p1.getObjValAs? Bool "more").toOption) (some true)
  let p2 := Dashboard.queueLogView (entry "q" .done) #[] items .full (since := 4) (limit := 100)
  let evs := (p2.getObjVal? "events").toOption.bind (·.getArr?.toOption) |>.getD #[]
  TestM.assertEqual (evs.map fun e => (e.getObjValAs? Nat "seq").toOption.getD 0).toList [5, 6, 7, 8, 9, 10]
  TestM.assertEqual ((p2.getObjValAs? Bool "more").toOption) (some false)

/-! ## Following, and reconnecting -/

@[test]
def aFollowerGetsEachItemOnceAndAnEnd : Test := do
  let hist : Array Queue.QueueEvent := #[{ changedAt := "a", status := "pending" }]
  let e := entry "q" .running (taskId := some "t")
  let early := TaskLog.collect #[run1] #[none]
  -- First tick: everything after cursor 0.
  let (f1, c1, over1) := Dashboard.queueLogStep e hist early .tail 0 0 200
  TestM.assert (!over1 && f1.isSome) "an update while it runs"
  TestM.assertEqual c1 early.size
  -- Nothing new: no frame, same cursor.
  let (f2, c2, _) := Dashboard.queueLogStep e hist early .tail c1 1 200
  TestM.assert f2.isNone "a quiet tick sends nothing"
  TestM.assertEqual c2 c1
  -- The second attempt arrives, and a status change: only those are sent.
  let hist2 := hist.push { changedAt := "b", status := "running" }
  let (f3, c3, _) := Dashboard.queueLogStep e hist2 items .tail c2 1 200
  let some f3 := f3 | TestM.fail "an update for the new items"
  let seqs := ((f3.getObjVal? "events").toOption.bind (·.getArr?.toOption) |>.getD #[]).map
    fun j => (j.getObjValAs? Nat "seq").toOption.getD 0
  TestM.assert (seqs.all (· > c2)) "nothing sent twice"
  TestM.assertEqual ((f3.getObjVal? "history").toOption.bind (·.getArr?.toOption) |>.map (·.size)) (some 1)
    (msg := "only the new status change")
  TestM.assertEqual c3 items.size
  -- A reconnect from the cursor it had (Last-Event-ID) gets exactly the same.
  let (f3', c3', _) := Dashboard.queueLogStep e hist2 items .tail c2 0 200
  TestM.assertEqual (f3'.map fun f => (f.getObjVal? "events").toOption.map (·.compress))
    (some ((f3.getObjVal? "events").toOption.map (·.compress)))
  TestM.assertEqual c3' c3
  -- It ends: the last frame carries the final answer, and the stream is over.
  let (f4, _, over4) := Dashboard.queueLogStep { e with status := .done } hist2 items .tail c3 2 200
  TestM.assert over4 "the stream ends"
  TestM.assertEqual (f4.map (str · "type")) (some "end")
  TestM.assert ((f4.map Client.endLines).getD [] |>.any (has · "All done")) "with the answer"

/-! ## Who may read it -/

@[test]
def onlyTheQueuingClientReadsTheLogAndTheCompletions : Test := do
  let c := client "pm"
  TestM.assertEqual (Dashboard.clientGate c .get "/api/v1/queue/q-1/log") (.ownEntry "q-1")
  TestM.assertEqual (Dashboard.clientGate c .get "/sse/v1/queue/q-1/log") (.ownEntry "q-1")
  TestM.assertEqual (Dashboard.clientGate c .get "/api/v1/queue/completions") .allow
  TestM.assertEqual (Dashboard.clientGate c .get "/sse/v1/queue/completions") .allow
  let theirs ← withTempData do
    Queue.saveEntry (entry "theirs" (apiClient := some "reviews"))
    Queue.saveEntry { entry "theirs" (apiClient := some "reviews") with status := .done }
    Queue.saveEntry (entry "mine" (apiClient := some "pm"))
    Queue.saveEntry { entry "mine" (apiClient := some "pm") with status := .failed }
    let (cs, _) ← QueueNotify.feed QueueNotify.host (some c) 0 50
    return cs.map (·.entry.id)
  TestM.assertEqual theirs.toList ["mine"] (msg := "another client's completion is never in the feed")

/-! ## Being told -/

/-- Each final status, for an entry a resident's client queued and one the resident queued with
    `queue_task`; one that opted out; one of a client with no resident; one still running. -/
@[test]
def aResidentIsToldOfEveryFinalStatusOnce : Test := do
  let lookup (n : String) : IO (Option ApiClient.ApiClient) :=
    pure (if n == "pm-client" then some (client "pm-client" (some "pm")) else some (client n))
  let (log, items, again, feedIds) ← withTempData do
    let mut i := 0
    for st in [Queue.QueueStatus.done, .failed, .unfinished, .cancelled] do
      i := i + 1
      let e := entry s!"r{i}" (apiClient := some "pm-client") (taskId := some s!"t{i}")
      Queue.saveEntry e
      Queue.saveEntry { e with status := st } { actor := "daemon", reason := some s!"why {i}" }
    let s := entry "s1" (spawnedBy := some "resident-pm@2026-12-12")
    Queue.saveEntry s
    Queue.saveEntry { s with status := .done }
    let quiet := { entry "quiet" (apiClient := some "pm-client") with notify := some false }
    Queue.saveEntry quiet
    Queue.saveEntry { quiet with status := .done }
    Queue.saveEntry { entry "plain" (apiClient := some "other") with status := .done }
    Queue.saveEntry { entry "busy" (apiClient := some "pm-client") with status := .running }
    -- The run of r1 left a log with an answer and a pull request.
    let dir ← TaskLog.logDir none
    IO.FS.createDirAll dir
    IO.FS.writeFile (TaskLog.attemptFile dir "t1" 0) ("\n".intercalate run2.toList ++ "\n")
    let cursor ← IO.mkRef 0
    let log ← QueueNotify.sweep cursor [] lookup
    let items ← Resident.ready "pm"
    let again ← QueueNotify.sweep (← IO.mkRef 0) [] lookup
    let (cs, _) ← QueueNotify.feed QueueNotify.host (some (client "pm-client" (some "pm"))) 0 50
    return (log, items, again, cs.map (·.entry.id))
  TestM.assertEqual log.size 5 (msg := s!"four statuses and the queue_task entry: {log}")
  TestM.assertEqual (items.map (·.source)).toList (List.replicate 5 "queue")
  let statuses := items.map fun i => (i.payload.getObjValAs? String "status").toOption.getD ""
  TestM.assertEqual statuses.toList ["done", "failed", "unfinished", "cancelled", "done"]
  let first := items[0]!.text
  -- By its number, the first the store gave out; its run has no task record here, so no number.
  TestM.assert (has first "Entry orchestra#1 (task t1)") s!"the entry and its task: {first}"
  TestM.assert (has first "orchestra queue log orchestra#1 ") "and how to read more, by number"
  TestM.assert (has first "ended done — why 1") "the status and why"
  TestM.assert (has first "https://github.com/acme/w/pull/7") "its pull request"
  TestM.assert (has first "All done") "the end of its answer"
  TestM.assert (!items.any fun i => has i.text "quiet") "notify: false is left out"
  TestM.assert (!items.any fun i => has i.text "plain") "a client with no resident has no inbox"
  TestM.assertEqual again.size 0 (msg := "a second sweep from the start delivers nothing twice")
  TestM.assert (!feedIds.contains "quiet" && feedIds.contains "s1" && feedIds.contains "r4")
    "the feed says the same to the client"

@[test]
def severalCompletionsBecomeOneTurn : Test := do
  let mk (id : Nat) (eventId : String) : Resident.InboxItem :=
    { id, resident := "pm", source := "queue", eventId, trusted := false
      receivedAt := "2026-12-12T10:00:0" ++ toString id ++ "Z"
      payload := Json.mkObj [("text", .str s!"Entry e{id} ended done.")] }
  let batch := #[mk 1 "e1@1", mk 2 "e2@2", mk 3 "e3@3"]
  -- Due a window after the oldest, not at each arrival: the three wait for one another.
  TestM.assertEqual (Resident.batchDueAt batch 30)
    ((Usage.parseIso8601 "2026-12-12T10:00:01Z").map (· + 30))
  let turn := Resident.renderTurn batch
  for k in [1, 2, 3] do
    TestM.assert (has turn s!"Entry e{k} ended done.") s!"completion {k} is in the one turn"
  TestM.assert (has turn "A task you queued has ended") "each says what it is"

@[test]
def aRequestMayOptOut : Test := do
  match ApiClient.parseRequest (Json.mkObj [("prompt", "p"), ("notify", Json.bool false)]) with
  | .ok r => TestM.assertEqual r.notify (some false)
  | .error e => TestM.fail e
  TestM.assert (ApiClient.parseRequest (Json.mkObj [("prompt", "p"), ("notify", "no")]) matches .error _)
    "not a boolean"
  let e := { entry "q" with notify := some false }
  TestM.assertEqual ((FromJson.fromJson? (ToJson.toJson e) : Except String Queue.QueueEntry).toOption.bind (·.notify))
    (some false) (msg := "through the daemon's socket")
  TestM.assertEqual (Queue.QueueEntry.ofRow? e.toRow |>.toOption |>.bind (·.notify)) (some false)
  TestM.assertEqual (QueueNotify.residentOfStamp "resident-pm@ops@2026-12-12") (some "pm@ops")
  TestM.assertEqual (QueueNotify.residentOfStamp "t-42") none

@[test]
def queueTaskReadsNotify : Test := do
  let parse (extra : List (String × Json)) :=
    (QueueTaskTool.parseArgs (Json.mkObj (("prompt", Json.str "p") :: extra))).toOption.map (·.notify)
  TestM.assertEqual (parse []) (some none) (msg := "absent: the default")
  TestM.assertEqual (parse [("notify", Json.bool false)]) (some (some false))
  TestM.assertEqual (parse [("notify", Json.bool true)]) (some (some true))
  TestM.assert (QueueTaskTool.parseArgs (Json.mkObj [("prompt", "p"), ("notify", "no")]) matches .error _)
    "not a boolean"
  TestM.assert (has QueueTaskTool.queueTaskToolDef.compress "\"notify\"") "listed in the tool's schema"

/-! ## Redaction, every form -/

private def scrubbed (s secret : String) : Bool :=
  let out := Redact.scrubPatterns s
  !has out secret && has out Redact.marker

@[test]
def quotedEscapedAndJsonSecretsAreScrubbed : Test := do
  let tok := "kleis-tok-0123456789abcdef"
  TestM.assert (scrubbed s!"export KLEIS_TOKEN=\"{tok}\"" tok) "a double-quoted assignment"
  TestM.assert (scrubbed s!"FOO_TOKEN='{tok}'" tok) "a single-quoted assignment"
  -- The same, as a command's output sits in a JSON line.
  let line := (Json.mkObj [("type", "tool_result"),
    ("stdout", .str s!"export KLEIS_TOKEN=\"{tok}\"\nok")]).compress
  let out := Redact.scrubPatterns line
  TestM.assert (!has out tok) s!"the escaped form inside a JSON line: {out}"
  TestM.assert (Json.parse out).toOption.isSome "which still parses"
  TestM.assert (scrubbed "{\"GEMINI_API_KEY\":\"AIzaNotAKeyButLongEnough0123\"}" "NotAKey")
    "a JSON key naming a secret"
  TestM.assert (scrubbed "{\"X-Api-Key\": \"plain-value-123456\"}" "plain-value-123456") "X-Api-Key in JSON"
  let mcp := (Json.mkObj [("stdout", .str
    "{\"mcpServers\":{\"o\":{\"headers\":{\"Authorization\":\"Bearer mcp-secret-value-1\"},\"env\":{\"GITHUB_TOKEN\":\"plain-gh-value-1\"}}}}")]).compress
  let out := Redact.scrubPatterns mcp
  TestM.assert (!has out "mcp-secret-value-1" && !has out "plain-gh-value-1") s!"an MCP config, escaped: {out}"
  TestM.assert (Json.parse out).toOption.isSome "which still parses"
  TestM.assert (scrubbed "curl -u alice:hunter2pass https://x" "hunter2pass") "curl -u"
  TestM.assert (scrubbed "curl --user 'alice:hunter2pass' https://x" "hunter2pass") "curl --user, quoted"
  TestM.assert (scrubbed "machine github.com login alice password hunter2pass" "hunter2pass") "netrc"
  TestM.assert (scrubbed "machine h\n  login alice\n  password hunter2pass\n" "hunter2pass")
    "netrc over several lines"
  TestM.assert (scrubbed "curl -H 'X-Api-Key: abcdef123456' x" "abcdef123456") "a header"
  TestM.assert (scrubbed "Authorization: token abcdefghijklmnopqrstuvwxyz" "abcdefghij") "a token header"
  TestM.assert (scrubbed "Authorization: Basic YWxpY2U6aHVudGVyMg==" "YWxpY2U6aHVudGVyMg") "basic auth"
  -- Prose is left alone.
  for prose in ["the token abcdefghijklmnopqrstuvwxyz is mentioned in passing",
                "Token abcdefghijklmnopqrstuvwxyz0123 refresh failed",
                "Basic authentication is configured elsewhere",
                "the password reset flow sends a mail",
                "a bearer instrument"] do
    TestM.assertEqual (Redact.scrubPatterns prose) prose (msg := "prose is not redacted")

@[test]
def theBypassesOfTheFirstRoundAreScrubbed : Test := do
  let tok := "kleis-tok-0123456789abcdef"
  -- Blanks around `=`, as Python, TOML and ini files write it.
  TestM.assert (scrubbed s!"api_key = \"{tok}\"" tok) "api_key = \"…\""
  TestM.assert (scrubbed s!"GH_TOKEN = {tok}" tok) "GH_TOKEN = x"
  TestM.assert (scrubbed s!"[auth]\npassword\t=\t'{tok}'" tok) "ini, with tabs"
  for code in ["max_tokens = 4096", "password = getpass.getpass()", "token = env[\"X\"]",
               "if token == other:"] do
    TestM.assertEqual (Redact.scrubPatterns code) code (msg := "code is not a credential")
  -- A header with no space after the colon.
  TestM.assert (scrubbed s!"curl -H 'X-Api-Key:{tok}' x" tok) "X-Api-Key:abc"
  TestM.assert (scrubbed "Authorization:Basic YWxpY2U6aHVudGVyMg==" "YWxpY2U6aHVudGVyMg") "Authorization:Basic"
  TestM.assertEqual (Redact.scrubPatterns "Authorization:Basic YWxpY2U6aHVudGVyMg==")
    "Authorization:Basic [REDACTED]" (msg := "the scheme is kept")
  -- JSON printed inside a tool result's JSON: escaped twice in the log line.
  let inner := (Json.mkObj [("GEMINI_API_KEY", .str tok)]).compress
  let twice := (Json.mkObj [("stdout", .str (Json.mkObj [("result", .str inner)]).compress)]).compress
  TestM.assert (has twice "\\\\\\\"GEMINI_API_KEY\\\\\\\"") s!"the test line is escaped twice: {twice}"
  let out := Redact.scrubPatterns twice
  TestM.assert (!has out tok) s!"a doubly escaped JSON key: {out}"
  TestM.assert (Json.parse out).toOption.isSome "which still parses"
  let shell := (Json.mkObj [("stdout", .str (Json.mkObj [("cmd", .str s!"KLEIS_TOKEN=\"{tok}\"")]).compress)]).compress
  let out := Redact.scrubPatterns shell
  TestM.assert (!has out tok) s!"a doubly escaped assignment: {out}"
  TestM.assert (Json.parse out).toOption.isSome "which still parses"
  -- A key, then a tab or a line break, then the value: pretty-printed JSON.
  TestM.assert (scrubbed s!"\{\"api_key\":\t\"{tok}\"}" tok) "a tab after the colon"
  TestM.assert (scrubbed s!"\{\n  \"api_key\":\n    \"{tok}\"\n}" tok) "a newline after the colon"
  let pretty := (Json.mkObj [("stdout", .str s!"\{\n  \"api_key\":\n    \"{tok}\"\n}")]).compress
  let out := Redact.scrubPatterns pretty
  TestM.assert (!has out tok) s!"an escaped newline after the colon: {out}"
  TestM.assert (Json.parse out).toOption.isSome "which still parses"
  -- URL credentials: a password with `:` in it, and a token as the user.
  TestM.assert (scrubbed "https://user:pa:ss-0123456789@host/x" "ss-0123456789") "a password with a colon"
  TestM.assertEqual (Redact.scrubPatterns "https://user:pa:ss-0123456789@host/x")
    "https://user:[REDACTED]@host/x" (msg := "the user is kept")
  TestM.assert (scrubbed s!"git clone https://{tok}@github.com/a/b" tok) "a token as the user"
  for url in ["ssh://git@github.com/a/b", "https://x-access-token@host", "https://github.com/a/b",
              "http://host:8080/path"] do
    TestM.assertEqual (Redact.scrubPatterns url) url (msg := "an ordinary URL is left alone")
  -- curl and mysql options.
  TestM.assert (scrubbed "curl -usomeone:hunter2pass https://x" "hunter2pass") "-uuser:password"
  TestM.assert (scrubbed "curl -U proxyuser:hunter2pass https://x" "hunter2pass") "-U"
  TestM.assert (scrubbed "docker login --password hunter2pass" "hunter2pass") "--password x"
  TestM.assert (scrubbed "tool --password=hunter2pass" "hunter2pass") "--password=x"
  TestM.assert (scrubbed "gh auth --api-key 'hunter2pass' x" "hunter2pass") "--api-key 'x'"
  TestM.assert (scrubbed "mysql -u root -phunter2pass db" "hunter2pass") "mysql -psecret"
  TestM.assert (scrubbed "mysqldump -h h -p'hunter2pass' db" "hunter2pass") "mysqldump -p'secret'"
  for cmd in ["echo x | docker login --password-stdin -u alice", "mkdir -p some/dir",
              "ssh -p 2222 host", "mysql -p dbname", "tool --token-file /run/token",
              "pip install --upgrade foo"] do
    TestM.assertEqual (Redact.scrubPatterns cmd) cmd (msg := "an option that is not a credential")

/-- A megabyte of each line that made the scrubber quadratic, and a few more of the same kind:
    each is scrubbed in well under a second here (the bound leaves a slow CI machine room), where
    re-reading a run from every word in it took hours. -/
@[test]
def theScrubberIsLinearOnAdversarialLines : Test := do
  let n := 1024 * 1024
  let rep (unit : String) : String := String.join (List.replicate (n / unit.length) unit)
  let lines := [rep "a.", rep "x-", rep "eyJ.", rep "eyJ-", rep "aZ09-_", rep "-u=", rep "--a",
    rep "\"a\":", rep "\\\"x_token\\\":", rep "X-Api-Key", rep "://a", rep "a b ", rep "\\\\\\",
    rep "TOKEN = ", rep "-u a", rep "\"api_key\": \"", rep "mysql -p", rep "--api-key=$",
    rep "--auth=$", rep "--api-key=-", "mysql " ++ rep "-p$", "mysql " ++ rep "-p-"]
  for line in lines do
    let t0 ← IO.monoMsNow
    let out ← IO.lazyPure fun _ => Redact.scrubPatterns line
    let ms := (← IO.monoMsNow) - t0
    TestM.assert (out.length > 0) "scrubbed"
    TestM.assert (ms < 10000) s!"{(line.take 12).toString}…: {ms} ms for a megabyte"

@[test]
def aGrownLogIsReadFromWhereItStopped : Test := do
  let (first, grown, rewritten) ← withTempData do
    let dir ← TaskLog.logDir none
    IO.FS.createDirAll dir
    let path := TaskLog.attemptFile dir "t" 0
    IO.FS.writeFile path (run1[0]! ++ "\n" ++ run1[1]! ++ "\n")
    let a ← TaskLog.load none "t"
    let h ← IO.FS.Handle.mk path .append
    h.putStr (run1[2]! ++ "\n" ++ run1[3]! ++ "\n")
    h.flush
    let b ← TaskLog.load none "t"
    -- Written anew from its start, longer than before: read whole, not from the old end.
    IO.FS.writeFile path (run2[0]! ++ "\n" ++ run2[1]! ++ "\n" ++ run1[0]! ++ "\n" ++ run1[1]! ++ "\n" ++
      run1[2]! ++ "\n")
    let c ← TaskLog.load none "t"
    return (a.map (·.event.compress), b.map (·.event.compress), c.map (·.event.compress))
  TestM.assertEqual first.size 3 (msg := "the attempt marker and two events")
  TestM.assertEqual (grown.extract 0 3) first (msg := "what was read is kept")
  TestM.assertEqual grown.size 5 (msg := "and what was appended follows")
  TestM.assert (!grown.any (has · "ghs_abcdefghijklmnopqrstuvwxyz0123")) "the appended part is redacted"
  TestM.assertEqual (rewritten.size) 6 (msg := "a rewritten file is read from its start")
  TestM.assert (has rewritten[1]! "pull/7") s!"{rewritten[1]!}"

@[test]
def theAgentsInjectedKeyIsScrubbedByValue : Test := do
  -- `GEMINI_API_KEY` is the backend's own (`setupMcp`), not the caller's.
  let env := Sandbox.envFor "ghs_short" #[("GEMINI_API_KEY", some "gemini-value-0123456789"),
    ("AGY_CLI_DISABLE_AUTO_UPDATE", some "true")] #[("TMPDIR", some "/tmp/x")]
  let ss := Redact.runSecrets "gh-token-0123456789" (some "mcp-token-0123456789") env
  for v in ["gemini-value-0123456789", "gh-token-0123456789", "mcp-token-0123456789"] do
    TestM.assert (ss.contains v) s!"{v} is a run secret"
  TestM.assert (!ss.contains "/tmp/x" && !ss.contains "true") "ordinary values are not"
  TestM.assert (!has (Redact.redact ss "echo gemini-value-0123456789") "gemini-value-0123456789")
    "and is taken out wherever it appears"

@[test]
def validationOutputIsScrubbedWithTheRunsSecrets : Test := do
  let raw ← withTempData do
    TaskLog.writeValidation none "t1" 0 false "build: run-only-secret-xyz123 leaked" ["run-only-secret-xyz123"]
    IO.FS.readFile (TaskLog.validationFile (← TaskLog.logDir none) "t1" 0)
  TestM.assert (!has raw "run-only-secret-xyz123") "the record on disk does not hold it"
  TestM.assert (has raw "[REDACTED]") "it is marked"

/-! ## A line still being written -/

@[test]
def aPartialLastLineWaitsUntilItIsWhole : Test := do
  TestM.assertEqual (TaskLog.completeLines "a\nb\nc").toList ["a", "b"]
  TestM.assertEqual (TaskLog.completeLines "a\nb\n").toList ["a", "b"]
  TestM.assertEqual (Sandbox.completeLines "a\nb\n{\"ty") ("a\nb\n", 2)
  let (partialSeqs, wholeSeqs, again) ← withTempData do
    let dir ← TaskLog.logDir none
    IO.FS.createDirAll dir
    let path := TaskLog.attemptFile dir "t" 0
    let l0 := run1[0]!
    let l1 := run1[1]!
    IO.FS.writeFile path (l0 ++ "\n" ++ (l1.take 10).toString)
    let a ← TaskLog.load none "t"
    IO.FS.writeFile path (l0 ++ "\n" ++ l1 ++ "\n")
    let b ← TaskLog.load none "t"
    let c ← TaskLog.load none "t"
    return (a.map (·.seq), b.map (·.seq), c.map (·.event.compress))
  TestM.assertEqual partialSeqs.toList [1, 2] (msg := "the cut line is not an item yet")
  TestM.assertEqual wholeSeqs.toList [1, 2, 3] (msg := "and is the next item once whole")
  TestM.assert (!again.any (has · "parse_error")) "no torn line was ever parsed"

/-! ## Completions: bounded, untrusted, and kept across a restart -/

private def residentLookup (n : String) : IO (Option ApiClient.ApiClient) :=
  pure (if n == "pm-client" then some (client "pm-client" (some "pm")) else some (client n))

private def endEntry (id : String) (st : Queue.QueueStatus := .done) : IO Unit := do
  let e := entry id (apiClient := some "pm-client")
  Queue.saveEntry e
  Queue.saveEntry { e with status := st }

@[test]
def theSweepCursorSurvivesARestart : Test := do
  let (first, during, afterDown, again, trusted) ← withTempData do
    -- Ended before notices existed: the first start does not replay it.
    endEntry "before"
    let c1 ← IO.mkRef (← QueueNotify.startCursor)
    let first ← QueueNotify.sweep c1 [] residentLookup
    endEntry "during"
    let during ← QueueNotify.sweep c1 [] residentLookup
    -- The daemon is down while two more end; the next one starts where this one stopped.
    endEntry "down1"
    endEntry "down2" .failed
    let afterDown ← QueueNotify.sweep (← IO.mkRef (← QueueNotify.startCursor)) [] residentLookup
    let again ← QueueNotify.sweep (← IO.mkRef (← QueueNotify.startCursor)) [] residentLookup
    let items ← Resident.ready "pm"
    return (first.size, during.size, afterDown.size, again.size, items.map (·.trusted))
  TestM.assertEqual first 0 (msg := "nothing from before is replayed")
  TestM.assertEqual during 1
  TestM.assertEqual afterDown 2 (msg := "what ended while down is delivered")
  TestM.assertEqual again 0 (msg := "and nothing twice")
  TestM.assertEqual trusted.toList [false, false, false]
    (msg := "a notice quotes the agent's text, so it is not trusted")

@[test]
def aFeedBuildsABoundedNumberOfCompletionsAtATime : Test := do
  let n := QueueNotify.maxBuiltPerFeed + 5
  let (firstIds, allIds) ← withTempData do
    for k in [0:n] do endEntry s!"e{k}"
    let c := some (client "pm-client" (some "pm"))
    let (a, cur) ← QueueNotify.feed QueueNotify.host c 0 50
    let (b, _) ← QueueNotify.feed QueueNotify.host c cur 50
    return (a.map (·.entry.id), (a ++ b).map (·.entry.id))
  TestM.assertEqual firstIds.size QueueNotify.maxBuiltPerFeed
  TestM.assertEqual allIds.toList ((List.range n).map (s!"e{·}")) (msg := "the next call goes on from there")

/-! ## Who may read it, end to end -/

private def pmTok : String := "pm-token-0123456789abcdef0123456789"
private def otherTok : String := "other-token-0123456789abcdef01234567"

private def clientFile (secret : String) : String :=
  "{\"token\": \"{{" ++ secret ++ "}}\", \"backend\": \"claude\", \"model\": \"sonnet\",
    \"queue_policy\": {\"repos\": [\"acme/widgets\"], \"models\": [\"sonnet\"], \"max_budget\": 3.0}}"

/-- The client a token belongs to, as `ApiClient.authenticate` finds it among the files `pm.json`
    and `other.json`, in the fake world: what the server is given to look its clients up with. -/
private def clientFor (token : String) : IO (Option ApiClient.ApiClient) :=
  let w : Fake.World := { clients := [("pm", clientFile "pm_token"), ("other", clientFile "other_token")]
                          secrets := [("pm_token", pmTok), ("other_token", otherTok)] }
  match Fake.run (ApiClient.authenticate token) w with
  | (.ok c, _)    => pure c
  | (.error e, _) => throw e

@[test]
def anotherClientIsRefusedTheLogOverHttpAndSse : Test := do
  let codes : List String ← withTempData do
    Queue.saveEntry (entry "q-own" (apiClient := some "pm") (taskId := some "t1"))
    let ((port : UInt16), (stop : IO Unit)) ←
      Dashboard.serve { password := "operator-password-0123456789", port := 0, clientFor }
    let get (tok path : String) : IO String := do
      let out ← IO.Process.output { cmd := "curl", args := #["-s", "-o", "/dev/null",
        "-w", "%{http_code}", "-m", "2", "-H", s!"Authorization: Bearer {tok}",
        s!"http://127.0.0.1:{port}{path}"] }
      pure out.stdout.trimAscii.toString
    let codes : List String ← tryFinally (do
        let a ← get otherTok "/api/v1/queue/q-own/log"
        let b ← get otherTok "/sse/v1/queue/q-own/log"
        let c ← get pmTok "/api/v1/queue/q-own/log"
        pure [a, b, c]) stop
    pure codes
  TestM.assertEqual codes ["404", "404", "200"]
    (msg := "another client is told there is nothing there, over HTTP and SSE; the owner reads it")

/-- A stream with nothing new to say still writes, every fraction of a second: a comment, which
    `EventSource` ignores. It is what ends the server's side of a stream whose client has gone —
    `Std.Http`'s connection loop spins on the closed socket until a write to it fails — so how long
    a stream stays quiet is how long every closed page costs the server a core. -/
@[test]
def aQuietStreamStillWritesEveryFractionOfASecond : Test := do
  let out ← withTempData do
    let ((port : UInt16), (stop : IO Unit)) ←
      Dashboard.serve { password := "operator-password-0123456789", port := 0, clientFor }
    tryFinally (do
        let out ← IO.Process.output { cmd := "curl", args := #["-s", "-N", "-m", "1.5",
          "-H", "Authorization: Bearer operator-password-0123456789",
          s!"http://127.0.0.1:{port}/sse/v1/overview"] }
        pure out.stdout) stop
  let lines := out.splitOn "\n"
  TestM.assertEqual (lines.filter (·.startsWith "data: ")).length 1
    (msg := "the payload is sent once, and not again while it has not changed")
  TestM.assert ((lines.filter (· == ":")).length ≥ 3)
    s!"and comments keep coming in the meantime: {lines.filter (·.startsWith ":")}"

/-! ## The operator's lines and summary, kept between reads -/

/-- `taskLogLines` is read through a cache, because the dashboard's page of a run reads it on every
    tick of its stream. What it answers must still be the file as it stands: a line appended
    since, a cut line once it is whole, and a file written anew from its start. -/
@[test]
def theOperatorsLinesFollowTheFile : Test := do
  let (first, grown, again, rewritten) ← withTempData do
    let dir ← TaskLog.logDir none
    IO.FS.createDirAll dir
    let path := TaskLog.attemptFile dir "t" 0
    IO.FS.writeFile path (run1[0]! ++ "\n" ++ (run1[1]!.take 10).toString)
    let first ← TaskLog.taskLogLines none "t"
    IO.FS.writeFile path (run1[0]! ++ "\n" ++ run1[1]! ++ "\n" ++ run1[2]! ++ "\n")
    let grown ← TaskLog.taskLogLines none "t"
    let again ← TaskLog.taskLogLines none "t"
    IO.FS.writeFile path (run2[0]! ++ "\n")
    let rewritten ← TaskLog.taskLogLines none "t"
    return (first, grown, again, rewritten)
  TestM.assertEqual first [run1[0]!] (msg := "a cut last line is not a line yet")
  TestM.assertEqual grown [run1[0]!, run1[1]!, run1[2]!]
    (msg := "what was appended is read, and the cut line once it is whole")
  TestM.assertEqual again grown (msg := "an unchanged file answers the same")
  TestM.assertEqual rewritten [run2[0]!] (msg := "a file written anew is read anew, not appended to")

/-- The lines `taskLogLines` keeps are bounded by the bytes they hold, not by how many files they
    come from: a few long runs could otherwise pin hundreds of megabytes. Over the budget, whole
    entries go, the least recently used first; an entry over the per-file bound is not kept. -/
@[test]
def theLinesKeptAreBoundedByBytes : Test := do
  let c : TaskLog.ByteBoundedCache String := { budget := 100, fileMax := 80 }
  let c := (c.put "a" "a" 30).put "b" "b" 30 |>.put "c" "c" 30
  TestM.assertEqual c.bytes 90
  -- `a` is read again, so `b` is now the one used least recently.
  let c := (c.touch "a").put "d" "d" 30
  TestM.assertEqual c.bytes 90 (msg := "one entry made room for the new one")
  TestM.assertEqual [c.find? "a", c.find? "b", c.find? "c", c.find? "d"]
    [some "a", none, some "c", some "d"] (msg := "and it was the one used least recently")
  let c := c.put "e" "e" 90
  TestM.assertEqual (c.find? "e") none (msg := "an entry over the per-file bound is not kept")
  TestM.assertEqual c.bytes 90 (msg := "and takes nothing out to make room")
  let c := c.put "c" "c'" 70
  TestM.assertEqual c.bytes 100 (msg := "an entry put again counts its new size, not both")
  TestM.assertEqual [c.find? "a", c.find? "c", c.find? "d"] [none, some "c'", some "d"]
  let c := c.put "d" "d'" 90
  TestM.assertEqual [c.find? "c", c.find? "d"] [some "c'", none]
    (msg := "an entry grown over the per-file bound is dropped, not left at its old size")
  TestM.assertEqual c.bytes 70
  let c := c.put "f" "f" 80
  TestM.assertEqual [c.find? "c", c.find? "f"] [none, some "f"]
  TestM.assertEqual c.bytes 80

/-- A log longer than `maxCachedLineFileBytes` is read, but not kept. -/
@[test]
def aLongLogIsReadButNotKept : Test := do
  let (short, (long, written), keptShort, keptLong) ← withTempData do
    let dir ← TaskLog.logDir none
    IO.FS.createDirAll dir
    IO.FS.writeFile (TaskLog.attemptFile dir "s" 0) (run1[0]! ++ "\n")
    let line := "{\"type\":\"assistant\",\"text\":\"" ++ "".pushn 'x' 1000 ++ "\"}"
    let lines := TaskLog.maxCachedLineFileBytes / line.length + 1
    let h ← IO.FS.Handle.mk (TaskLog.attemptFile dir "l" 0) .write
    for _ in [0:lines] do h.putStr (line ++ "\n")
    h.flush
    let short ← TaskLog.taskLogLines none "s"
    let long ← TaskLog.taskLogLines none "l"
    return (short, (long.length, lines), ← TaskLog.linesKept (TaskLog.attemptFile dir "s" 0),
      ← TaskLog.linesKept (TaskLog.attemptFile dir "l" 0))
  TestM.assertEqual short [run1[0]!]
  TestM.assertEqual long written (msg := "every line of the long log")
  TestM.assert keptShort "a short log is kept"
  TestM.assert (!keptLong) "a long one is not"

/-- The dashboard's page of a run shows its last lines: read from the end of the files, across
    attempts, and with how many lines there are in all. -/
@[test]
def theTailOfARunIsReadFromItsEnd : Test := do
  let (first, across, grown, rewritten, none_) ← withTempData do
    let dir ← TaskLog.logDir none
    IO.FS.createDirAll dir
    let path0 := TaskLog.attemptFile dir "t" 0
    IO.FS.writeFile path0 ("\n".intercalate run1.toList ++ "\n\n  \n" ++ (run2[0]!.take 10).toString)
    let first ← TaskLog.taskLogTail none "t" 2
    IO.FS.writeFile (TaskLog.attemptFile dir "t" 1) (run2[0]! ++ "\n")
    let across ← TaskLog.taskLogTail none "t" 2
    let h ← IO.FS.Handle.mk (TaskLog.attemptFile dir "t" 1) .append
    h.putStr (run2[1]! ++ "\n")
    h.flush
    let grown ← TaskLog.taskLogTail none "t" 100
    IO.FS.writeFile path0 (run1[0]! ++ "\n")
    let rewritten ← TaskLog.taskLogTail none "t" 100
    return (first, across, grown, rewritten, ← TaskLog.taskLogTail none "t" 0)
  let n := run1.size
  TestM.assertEqual first (#[run1[n - 2]!, run1[n - 1]!], n)
    (msg := "the last lines that say anything, and a cut last line is not one yet")
  TestM.assertEqual across (#[run1[n - 1]!, run2[0]!], n + 1) (msg := "across attempts, in order")
  TestM.assertEqual grown (run1 ++ #[run2[0]!, run2[1]!], n + 2)
    (msg := "what was appended counts, and a tail longer than the log is all of it")
  TestM.assertEqual rewritten (#[run1[0]!, run2[0]!, run2[1]!], 3)
    (msg := "a file written anew is counted anew")
  TestM.assertEqual none_ (#[], 3) (msg := "no lines asked for, the count all the same")

/-- The tail of a log longer than the window it is first read in. -/
@[test]
def aLongTailIsReadWhole : Test := do
  let line (i : Nat) := s!"\{\"type\":\"assistant\",\"n\":{i},\"text\":\"" ++ "".pushn 'y' 300 ++ "\"}"
  let (tail, total) ← withTempData do
    let dir ← TaskLog.logDir none
    IO.FS.createDirAll dir
    IO.FS.writeFile (TaskLog.attemptFile dir "t" 0)
      (String.join ((List.range 2000).map fun i => line i ++ "\n"))
    TaskLog.taskLogTail none "t" 1500
  TestM.assert (tail.toList == ((List.range 2000).drop 500).map line)
    "the last 1500 lines, whole and in order"
  TestM.assertEqual total 2000

/-- The summary an entry's page shows is kept until the run's log changes, and follows it then:
    a retry's attempt adds its cost and its pull request, and the latest ending wins. -/
@[test]
def theSummaryFollowsTheRunsAttempts : Test := do
  let (first, second) ← withTempData do
    let dir ← TaskLog.logDir none
    IO.FS.createDirAll dir
    IO.FS.writeFile (TaskLog.attemptFile dir "t" 0) ("\n".intercalate run1.toList ++ "\n")
    let first ← TaskLog.logSummary none "t"
    let _ ← TaskLog.logSummary none "t"
    IO.FS.writeFile (TaskLog.attemptFile dir "t" 1) ("\n".intercalate run2.toList ++ "\n")
    return (first, ← TaskLog.logSummary none "t")
  TestM.assertEqual first.endReason (some "error_max_turns") (msg := "the first attempt's ending")
  TestM.assertEqual first.pullRequests #[] (msg := "and no pull request yet")
  TestM.assertEqual second.endReason (some "success") (msg := "the retry's ending, once it is there")
  TestM.assertEqual second.numTurns (some 5)
  TestM.assertEqual second.pullRequests #["https://github.com/acme/w/pull/7"]
  let whole := TaskLog.summarizeLog (run1 ++ run2).toList
  TestM.assertEqual (repr second).pretty (repr whole).pretty
    (msg := "the kept summary is the one the whole log gives")

/-- Lines that cannot carry a run's ending are not parsed for one, and the words alone do not make
    a line one: a tool's output that says "result", or a `tool_result` event. -/
@[test]
def onlyAResultEventEndsARun : Test := do
  let sum := TaskLog.summarizeLog [
    "{\"type\":\"result\",\"subtype\":\"success\",\"num_turns\":2,\"total_cost_usd\":1.0}",
    "{\"type\":\"tool_result\",\"stdout\":\"the result is in\",\"subtype\":\"nope\"}",
    "{ \"type\" : \"result\", \"subtype\" : \"error_max_turns\", \"total_cost_usd\" : 0.5 }"]
  TestM.assertEqual sum.endReason (some "error_max_turns") (msg := "a spaced-out result line counts")
  TestM.assertEqual sum.numTurns (some 2)
  TestM.assert (sum.costUsd == some 1.5) s!"both results' costs are added: {sum.costUsd}"

end OrchestraTest.QueueLog
