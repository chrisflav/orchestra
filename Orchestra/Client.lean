import Lean.Data.Json
import Orchestra.Secret
import Orchestra.Utils.Http
import Orchestra.StreamFormat


open Lean (Json)

/-!
# The API client

`orchestra` is a client of `orchestrad`. This is the half of that sentence that lives in the
library: resolving where the server is and which secret to present, making the request, and
turning what comes back into either a `Json` or a sentence a person can act on.

The transport is curl, via `Orchestra.Utils.Http`, for the same reason the GitHub and usage code
uses it: it is already a dependency, it handles TLS and redirects and proxies, and a hand-rolled
HTTP client would be a second one of those to get wrong.

Authentication is the bearer half of the dashboard's scheme (see "Authentication" in
`Orchestra.Dashboard`): `Authorization: Bearer <secret>` on every request, no cookie, no
session. A CLI has no ambient credential to be confused about and nothing to protect a session
from, so the browser half —
`POST /api/login`, `SameSite=Strict`, CSRF — does not apply to it at all.

## Where the server is

`--api-url`, then `$ORCHESTRA_API_URL`, then `http://127.0.0.1:8080` — the address `orchestrad
dashboard` binds by default. The secret is resolved by `Orchestra.Secret`, which reads the same
three places the server does, so a CLI on the same host as the server finds it in
`<data>/dashboard.secret` without being told anything.

That last point is what keeps the split from costing the single-host user anything: `orchestrad
serve` and `orchestra listener list` share a filesystem and therefore share a secret. Pointing
the CLI at a *remote* orchestra is the case that needs `$ORCHESTRA_API_URL` and
`$ORCHESTRA_DASHBOARD_PASSWORD` set, and it is a case that did not exist before.
-/

namespace Orchestra.Client

/-- The env var naming the server to talk to. -/
def urlEnvVar : String := "ORCHESTRA_API_URL"

/-- The env var holding an API client's token (`Orchestra.ApiClient`), as opposed to the
    operator's password. Read before the password, so that a sandbox given a client's credential
    — or, behind kleis, a placeholder kleis replaces with it — never falls back to looking for
    the operator's. -/
def tokenEnvVar : String := "ORCHESTRA_API_TOKEN"

/-- Where `orchestrad dashboard` listens unless told otherwise. -/
def defaultBaseUrl : String := "http://127.0.0.1:8080"

/-- A resolved server address and credential. -/
structure Config where
  /-- Base URL with no trailing slash. -/
  baseUrl : String
  /-- The shared secret, sent as a bearer token. -/
  token   : String

/-- What to say when there is no secret to be found. Long because every one of the three ways out
    is a thing the reader may not know exists yet. -/
private def noSecretMessage : String :=
  s!"No orchestra API secret configured.\n\
\n\
The CLI talks to the backend over its HTTP API and has to authenticate. Give it the secret in \
any of the ways the server accepts:\n\
  * export ${Secret.passwordEnvVar}=<secret>\n\
  * pass --api-token <secret>\n\
  * or run the CLI on the host where the server persisted it (<data>/dashboard.secret)\n\
\n\
`orchestrad serve` prints a generated secret once, on first start."

/-- Resolve where to talk and what to present. -/
def resolve (flagUrl : Option String := none) (flagToken : Option String := none) :
    IO (Except String Config) := do
  let baseUrl ← match flagUrl with
    | some u => pure u
    | none   => pure ((← IO.getEnv urlEnvVar).getD defaultBaseUrl)
  -- A trailing slash would produce `//api/v1/...`, which some proxies normalise and others
  -- 404; dropping it once here is cheaper than being careful at every call site.
  let baseUrl := if baseUrl.endsWith "/" then baseUrl.dropEnd 1 |>.toString else baseUrl
  if flagToken.isNone then
    if let some t ← IO.getEnv tokenEnvVar then
      if !t.trimAscii.isEmpty then return .ok { baseUrl, token := t.trimAscii.toString }
  match ← Secret.lookupPassword flagToken with
  | none       => return .error noSecretMessage
  | some token => return .ok { baseUrl, token }

private def hexDigit (n : Nat) : Char :=
  if n < 10 then Char.ofNat (n + '0'.toNat) else Char.ofNat (n - 10 + 'A'.toNat)

/-- Percent-encode one path component.

    Configuration names are checked against `Utils.validConfigName` before they get here, so a
    separator can never appear in one — but a space or a `#` can, and either would silently
    truncate or re-route the request. Everything outside the unreserved set is escaped, which is
    more than strictly necessary and exactly what the server's `safeSegment` decodes. -/
def encodeSegment (s : String) : String :=
  s.toUTF8.foldl (init := "") fun acc b =>
    let c := Char.ofNat b.toNat
    if ('a' ≤ c && c ≤ 'z') || ('A' ≤ c && c ≤ 'Z') || ('0' ≤ c && c ≤ '9')
        || c == '-' || c == '_' || c == '.' || c == '~' then
      acc.push c
    else
      acc ++ String.ofList ['%', hexDigit (b.toNat >>> 4), hexDigit (b.toNat &&& 0xf)]

/-- The `error` field of an API error body, or the body itself when it is not one of ours.

    Every route in `Orchestra.Dashboard` answers a failure as `{"error": "…"}` carrying a
    sentence; passing that sentence through unchanged is the whole point of the server having
    written one. -/
private def errorText (status : Nat) (body : String) : String :=
  match Json.parse body with
  | .ok j =>
    match j.getObjValAs? String "error" with
    | .ok e    => e
    | .error _ => s!"HTTP {status}: {body.trimAscii}"
  | .error _ =>
    if body.trimAscii.isEmpty then s!"HTTP {status}" else s!"HTTP {status}: {body.trimAscii}"

/-- One request. `body` is sent as `application/json`, which is what the server requires of a
    write (see the CSRF discussion in `Orchestra.Dashboard`).

    A `204` and an empty body both come back as `Json.null` rather than as a parse error: they
    are the successful answer to a `DELETE`, not a malformed one to anything. -/
def request (cfg : Config) (method : String) (path : String) (body : Option String := none)
    (maxTime : Nat := 30) : IO (Except String Json) := do
  let url := cfg.baseUrl ++ path
  let mut args := #["-X", method]
  if let some b := body then
    args := args ++ #["-H", "Content-Type: application/json", "--data-binary", b]
  let (status, respBody) ← try
      -- The secret goes to curl over stdin, not in `argv`; see `Utils.Http.bearerConfig`.
      Utils.Http.curlWithStatus (args.push url) (maxTime := maxTime) (bearer := some cfg.token)
    catch e =>
      -- A transport failure is the commonest way this goes wrong on a first run, and "connection
      -- refused" on its own does not say which of the two halves is missing.
      return .error s!"Could not reach the orchestra API at {cfg.baseUrl}: {e}\n\
Is the backend running? Start it with 'orchestrad serve', or point the CLI elsewhere with \
--api-url / ${urlEnvVar}."
  if status == 401 then
    return .error s!"The orchestra API at {cfg.baseUrl} rejected the secret.\n\
It resolves the same secret the server does; if they are not on the same host, set \
${Secret.passwordEnvVar} to the server's."
  if status < 200 || status ≥ 300 then
    return .error (errorText status respBody)
  if respBody.trimAscii.isEmpty then return .ok Json.null
  match Json.parse respBody with
  | .ok j    => return .ok j
  | .error e => return .error s!"The orchestra API answered {status} with a body that is not \
JSON: {e}"

def get (cfg : Config) (path : String) (maxTime : Nat := 30) : IO (Except String Json) :=
  request cfg "GET" path (maxTime := maxTime)

/-- `maxTime` is worth passing for a route that does real work before it answers. Starting an
    interactive session clones a repository and launches an agent inside the sandbox, and the
    30 s that is right for a route reading a file off disk cuts that off at the point where it
    has already begun — leaving a session running on the daemon that the caller was told had
    failed. -/
def post (cfg : Config) (path : String) (body : String) (maxTime : Nat := 30)
    : IO (Except String Json) :=
  request cfg "POST" path (some body) (maxTime := maxTime)

def put (cfg : Config) (path : String) (body : String) : IO (Except String Json) :=
  request cfg "PUT" path (some body)

def delete (cfg : Config) (path : String) : IO (Except String Json) :=
  request cfg "DELETE" path

/-! ## Collections

Every list the API serves answers in one envelope (`items`, `total`, `limit`, `offset`). The CLI
prints tables, so it wants the items and the count of what it did not ask for. -/

/-- The `items` of a collection envelope, and its `total`. -/
def items (j : Json) : Array Json × Nat :=
  let arr := (j.getObjVal? "items" |>.toOption).bind (·.getArr?.toOption) |>.getD #[]
  let total := (j.getObjValAs? Nat "total").toOption |>.getD arr.size
  (arr, total)

/-- A string field of a payload, or `dflt` when it is absent or `null`. -/
def str (j : Json) (field : String) (dflt : String := "") : String :=
  (j.getObjValAs? String field).toOption |>.getD dflt

/-- A `Nat` field of a payload, or `dflt`. -/
def nat (j : Json) (field : String) (dflt : Nat := 0) : Nat :=
  (j.getObjValAs? Nat field).toOption |>.getD dflt

/-- A `Bool` field of a payload, or `dflt`. -/
def bool (j : Json) (field : String) (dflt : Bool := false) : Bool :=
  (j.getObjValAs? Bool field).toOption |>.getD dflt

/-! ## Queue entries, as `orchestra queue entry` and `queue mine` print them

Pure, over the payloads `GET /api/v1/queue/{id}` and `GET /api/v1/queue` answer, so what the CLI
prints can be tested without a server. -/

/-- An actor object (`Dashboard.actorJson`) as one word, `kind:name` or `kind`; `-` for none. -/
def actorText (j : Json) : String :=
  match j.getObjValAs? String "actor" with
  | .ok a => a
  | .error _ => "-"

/-- A field of `j` that is an object, if it is one. -/
private def obj? (j : Json) (field : String) : Option Json :=
  match j.getObjVal? field with
  | .ok v@(.obj _) => some v
  | _ => none

/-- A number field of `j` as text, `none` when absent or `null`. -/
private def numText? (j : Json) (field : String) : Option String :=
  match j.getObjVal? field with
  | .ok (.num n) => some n.toString
  | _ => none

/-- How the payload `j` names its record to people: its `label` (`orchestra#1234`), or its `id`
    from a server that sends no label. -/
def label (j : Json) : String := str j "label" (str j "id")

/-- How `j` names the run it became: `taskLabel`, else `taskId`; `""` with no run. -/
def taskLabel (j : Json) : String := str j "taskLabel" (str j "taskId")

/-- One line per entry for `orchestra queue mine`: id, status, who queued it, repository, model,
    the task once there is one, and the prompt's first line. -/
def entryListLine (j : Json) : String :=
  let up := match str j "upstream" with | "" => "(no repository)" | u => u
  let who := (obj? j "submittedBy").map actorText |>.getD "-"
  let model := match str j "model" with | "" => "-" | m => m
  let task := match taskLabel j with | "" => "" | t => s!"  task {t}"
  s!"{label j}  {str j "status"}  by {who}  {up}  {model}{task}\n    {str j "promptPreview"}"

/-- One history event (`Dashboard.queueEventJson`) as a line. -/
def eventLine (ev : Json) : String :=
  let actor := (obj? ev "actor").map actorText |>.getD "-"
  let reason := match str ev "reason" with | "" => "" | r => s!"  {r}"
  s!"  {str ev "at"}  {str ev "status"}  by {actor}{reason}"

/-- Everything `GET /api/v1/queue/{id}` says about an entry, as `orchestra queue entry` prints
    it. The prompt is shown by its first line; `--prompt` prints the whole of it. -/
def entryDetailLines (j : Json) : List String := Id.run do
  let mut out : Array String := #[]
  out := out.push s!"Entry      {label j}  {str j "status"}  (id {str j "id"})"
  let submitted := obj? j "submittedBy"
  let subWho := submitted.map actorText |>.getD "-"
  let subWhy := match submitted.map (str · "reason") with
    | some "" | none => ""
    | some r => s!" ({r})"
  out := out.push s!"Queued     {str j "createdAt"} by {subWho}{subWhy}"
  match str j "upstream" with
  | "" => out := out.push "Repository (none)"
  | u =>
    let fork := str j "fork"
    out := out.push s!"Repository {u}{if fork.isEmpty || fork == u then "" else s!" (fork {fork})"}"
  let orDash (s : String) := if s.isEmpty then "-" else s
  out := out.push s!"Backend    {orDash (str j "backend")}  model {orDash (str j "model")}"
  let tools := match j.getObjValAs? (List String) "tools" with
    | .ok [] => "none"
    | .ok ts => String.intercalate ", " ts
    | .error _ => "(from the mode)"
  let budget := match numText? j "budget" with | some b => s!"{b} USD" | none => "default"
  out := out.push s!"Tools      {tools}{if bool j "readOnly" then "  (read-only)" else ""}  budget {budget}"
  match j.getObjVal? "spawnPolicy" with
  | .ok .null | .error _ => out := out.push "May queue  nothing (no spawn_policy)"
  | .ok p => out := out.push s!"May queue  spawn_policy {p.compress}"
  unless (str j "goal").isEmpty do out := out.push s!"Goal       {str j "goal"}"
  out := out.push s!"Prompt     {str j "promptPreview"}  (--prompt for all of it)"
  let history := (j.getObjVal? "history" |>.toOption).bind (·.getArr?.toOption) |>.getD #[]
  if history.isEmpty then
    out := out.push "History    (not recorded: queued before status changes were kept)"
  else
    out := out.push "History"
    for ev in history do out := out.push (eventLine ev)
  if let some c := obj? j "cancelled" then
    let who := (obj? c "actor").map actorText |>.getD "-"
    let why := match str c "reason" with | "" => "" | r => s!": {r}"
    out := out.push s!"Cancelled  by {who} at {str c "at"}{why}"
  match obj? j "task" with
  | none => out := out.push "Task       none yet"
  | some t =>
    let st := orDash (str t "status")
    let cost := match numText? t "costUsd" with | some c => s!"  spent ${c}" | none => ""
    let ended := match str t "endReason" with | "" => "" | r => s!"  ended {r}"
    out := out.push s!"Task       {label t}  {st}{cost}{ended}"
    let prs := (t.getObjValAs? (Array String) "pullRequests").toOption.getD #[]
    for pr in prs do out := out.push s!"           {pr}"
    unless (str t "forkUrl").isEmpty do out := out.push s!"           pushes to {str t "forkUrl"}"
  unless (str j "continuedBy").isEmpty do
    out := out.push s!"Continued  by entry {str j "continuedByLabel" (str j "continuedBy")}"
  return out.toList

/-! ## Transcript streams

The one thing this client does that is not a request and a reply. -/

/-- Attach to a session's transcript from `after`.

    The caller reads frames off the returned stream and closes it when it is done. Detaching is
    not ending: closing this leaves the session up on the daemon, which is what lets a person
    close a laptop and pick the conversation up from somewhere else. -/
def openTranscript (cfg : Config) (id : String) (after : Nat) : IO Utils.Http.Stream :=
  Utils.Http.openStream
    s!"{cfg.baseUrl}/sse/v1/interactive/{encodeSegment id}/events?after={after}" cfg.token

/-- The payload of one SSE `data:` line, or `none` for anything else on the wire — a comment,
    the `id:` line, or the blank line between frames.

    The `id:` line is not needed here: the seqs are in the payload, and a client that trusts the
    payload cannot disagree with itself about where it has got to. -/
def sseData (line : String) : Option String :=
  let line := line.trimAsciiEnd.toString
  if line.startsWith "data: " then some (line.drop "data: ".length).toString else none

/-! ## Task logs and completions

What `orchestra queue log` and `orchestra queue completions` print, from what
`GET /api/v1/queue/{id}/log` and `GET /api/v1/queue/completions` answer. Pure, so
`OrchestraTest.QueueLog` pins them. -/

/-- Follow entry `id`'s log; `query` is the query string, without the `?`. -/
def openQueueLog (cfg : Config) (id query : String) : IO Utils.Http.Stream :=
  Utils.Http.openStream s!"{cfg.baseUrl}/sse/v1/queue/{encodeSegment id}/log?{query}" cfg.token

/-- Follow this client's completions from cursor `after`. -/
def openCompletions (cfg : Config) (after : Nat) : IO Utils.Http.Stream :=
  Utils.Http.openStream s!"{cfg.baseUrl}/sse/v1/queue/completions?after={after}" cfg.token

/-- An array field of a payload, or empty. -/
def arr (j : Json) (field : String) : Array Json :=
  (j.getObjVal? field |>.toOption).bind (·.getArr?.toOption) |>.getD #[]

private def lastLines (s : String) (n : Nat) : List String :=
  let ls := (s.splitOn "\n").filter (!·.trimAscii.isEmpty)
  if ls.length ≤ n then ls else s!"… ({ls.length - n} earlier lines; --full shows them)" :: ls.drop (ls.length - n)

/-- One log item (`TaskLog.Item`) as lines: an attempt's start, a validation's verdict and the end
    of its output (all of it with `full`), or an agent event as the console shows it. -/
def logItemLines (item : Json) (full : Bool := false) : List String :=
  let ev := (item.getObjVal? "event").toOption.getD .null
  let attempt := nat item "attempt" + 1
  match str item "kind" with
  | "attempt" => [s!"── attempt {attempt} ──"]
  | "validation" =>
    let verdict := if bool ev "passed" then "passed" else "FAILED"
    let out := str ev "output"
    let body := if full then (out.splitOn "\n").filter (!·.trimAscii.isEmpty) else lastLines out 20
    s!"Validation of attempt {attempt}: {verdict}" :: body.map ("  " ++ ·)
  | _ =>
    match (Lean.FromJson.fromJson? ev : Except String StreamFormat.Event) with
    | .ok e => [StreamFormat.format e]
    | .error _ => [ev.compress]

/-- The history events of a view or update from absolute index `from_`, skipping the first
    `printed`: what a follower has not shown yet. Answers the lines and the new count. -/
def newHistoryLines (frame : Json) (from_ printed : Nat) : List String × Nat := Id.run do
  let hist := arr frame "history"
  let mut out : Array String := #[]
  let mut count := printed
  for h : k in [0:hist.size] do
    if from_ + k ≥ count then
      out := out.push s!"[status]{eventLine hist[k]}"
      count := from_ + k + 1
  return (out.toList, count)

/-- The entry, its task and its status: the first line of a view. -/
def headerLine (j : Json) : String :=
  let task := match taskLabel j with | "" => " (no task yet)" | t => s!" (task {t})"
  s!"Entry {label j}{task}: {str j "status"}"

private def prLines (j : Json) : List String :=
  match (arr j "pullRequests").filterMap (·.getStr?.toOption) with
  | #[] => []
  | prs => [s!"Pull requests: {", ".intercalate prs.toList}"]

/-- The `final` of a view as lines: how the run ended and its answer. -/
def finalAnswerLines (j : Json) : List String :=
  match j.getObjVal? "final" with
  | .ok f@(.obj _) =>
    let how := match str f "endReason" with | "" => "" | r => s!" (ended {r})"
    s!"Final answer{how}:" :: ((str f "text").splitOn "\n")
  | _ => if bool j "ended" then ["The run left no final answer."] else ["No final answer yet."]

/-- One line per attempt of a `summary` view. -/
def attemptLines (j : Json) : List String :=
  (arr j "attempts").toList.map fun a =>
    let parts := [some s!"Attempt {nat a "attempt" + 1}: {nat a "events"} events",
      (match str a "endReason" with | "" => none | r => some s!"ended {r}"),
      (match a.getObjVal? "numTurns" with | .ok (.num n) => some s!"{n} turns" | _ => none),
      (match a.getObjVal? "costUsd" with | .ok (.num n) => some s!"${n}" | _ => none),
      (match str a "validation" with | "" => none | v => some s!"validation {v}"),
      (match (arr a "pullRequests").filterMap (·.getStr?.toOption) with
        | #[] => none | prs => some (", ".intercalate prs.toList))]
    ", ".intercalate (parts.filterMap id)

/-- What the last frame of a followed log (`"type": "end"`) adds to what was already printed:
    the pull requests, the attempts for a summary, and the final answer. -/
def endLines (j : Json) : List String :=
  s!"Entry {label j} ended {str j "status"}." :: prLines j ++
    (if str j "view" == "summary" then attemptLines j else []) ++ finalAnswerLines j

/-- A view of an entry's log (`Dashboard.queueLogView`) as `orchestra queue log` prints it. -/

def logViewLines (j : Json) (full : Bool := false) : List String := Id.run do
  let mut out : Array String := #[headerLine j]
  let hist := arr j "history"
  match str j "view" with
  | "final" =>
    if let some last := hist.back? then out := out.push s!"[status]{eventLine last}"
    out := out ++ (prLines j).toArray ++ (finalAnswerLines j).toArray
  | "summary" =>
    for h in hist do out := out.push s!"[status]{eventLine h}"
    out := out ++ (attemptLines j).toArray ++ (finalAnswerLines j).toArray
  | _ =>
    let events := arr j "events"
    for ev in events do out := out ++ (logItemLines ev full).toArray
    if str j "view" == "tail" then
      out := out.push s!"(the last {events.size} of {nat j "total"} log items; --full for all of \
them, --summary for one line per attempt)"
    if bool j "more" then
      out := out.push s!"(more after item {nat j "nextSince"}; --since {nat j "nextSince"} for the next page)"
    if bool j "ended" && str j "view" == "tail" then
      out := out ++ (finalAnswerLines j).toArray
  return out.toList

/-- One completion (`QueueNotify.Completion.toJson`) as lines. -/
def completionLines (c : Json) : List String := Id.run do
  let why := match str c "reason" with | "" => "" | r => s!" — {r}"
  let task := match taskLabel c with | "" => "" | t => s!" (task {t})"
  let repo := match str c "upstream" with | "" => "" | u => s!" on {u}"
  let mut out := #[s!"{str c "label" (str c "entryId")}{task}{repo} ended {str c "status"}{why}"]
  unless (str c "prompt").isEmpty do out := out.push s!"  {str c "prompt"}"
  out := out ++ ((prLines c).map ("  " ++ ·)).toArray
  unless (str c "continuedBy").isEmpty do out := out.push s!"  continued as {str c "continuedByLabel" (str c "continuedBy")}"
  unless (str c "answerTail").isEmpty do
    out := out.push "  answer:"
    out := out ++ (((str c "answerTail").splitOn "\n").map ("    " ++ ·)).toArray
  return out.toList

end Orchestra.Client
