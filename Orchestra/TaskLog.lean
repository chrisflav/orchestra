import Lean.Data.Json
import Orchestra.Config
import Orchestra.Dirs
import Orchestra.Redact
import Orchestra.TaskStore

open Lean (Json ToJson FromJson)

/-!
# A run's log, as a client reads it

A task's trace lives in `<data>/logs/<repo>/`, one file per attempt: `<id>.log` for the first,
`<id>.retry<k>.log` for the `k`-th validation retry, each a JSON line per agent event
(`StreamFormat.Event`). Next to each attempt the run writes what its validation said,
`<id>[.retry<k>].validation.json` (`writeValidation`) — kept out of the attempt's own file, which
the agent's stream rewrites whole when a restarted daemon picks the run up again.

The log a client follows (`GET /api/v1/queue/{id}/log`) is these read in order and numbered: per
attempt a marker, the agent's events, then the validation record. Attempt `k + 1`'s file is only
created after attempt `k` and its validation are over, so the numbering only ever grows at the
end, and `seq` is a cursor a client can reconnect from (`--since`).

Everything read here goes through `Redact.redact` first: the log is the agent's whole run, and a
client is not the operator.

The views a reading agent asks for so as not to flood its context — the final answer, the last
few events, one line per attempt — are computed here, from the items, so that they are pure and
pinned by `OrchestraTest.QueueLog`.
-/

namespace Orchestra.TaskLog

/-- How many attempts a log is followed across: the first, plus this many validation retries.

    A hard ceiling, not a guess at the usual case — a repository whose `validation.max_retries`
    reaches it would have its last attempts left out. It is set well above any retry count that
    makes sense (each attempt is a full agent run) so that this is a bound on a runaway config
    rather than one anybody tunes against. -/
def maxAttempts : Nat := 100

/-- Where the logs of tasks on `repo` are. -/
def logDir (repo : Option RepoPair) : IO System.FilePath :=
  return (← Dirs.dataBase) / "logs" / repoLogDir repo

/-- What attempt `k`'s files are suffixed with: nothing for the first. -/
def attemptSuffix (attempt : Nat) : String :=
  if attempt == 0 then "" else s!".retry{attempt}"

def attemptFile (dir : System.FilePath) (id : String) (attempt : Nat) : System.FilePath :=
  dir / s!"{id}{attemptSuffix attempt}.log"

def validationFile (dir : System.FilePath) (id : String) (attempt : Nat) : System.FilePath :=
  dir / s!"{id}{attemptSuffix attempt}.validation.json"

private def readLines (path : System.FilePath) : IO (Array String) := do
  let raw ← IO.FS.readFile path
  return ((raw.splitOn "\n").filter (!·.trimAscii.isEmpty)).toArray

/-- Each attempt's lines, in order, up to the first attempt that has no file. -/
def attemptLines (repo : Option RepoPair) (id : String) : IO (Array (Array String)) := do
  let dir ← logDir repo
  let mut out : Array (Array String) := #[]
  for attempt in [0:maxAttempts] do
    let path := attemptFile dir id attempt
    if !(← path.pathExists) then break
    out := out.push (← readLines path)
  return out

/-- Every attempt's lines, concatenated: the run's whole agent trace. Unredacted — for the
    operator's own routes and for summaries; a client is served `load`. -/
def taskLogLines (repo : Option RepoPair) (id : String) : IO (List String) := do
  -- Joined once at the end rather than appended to per attempt: this runs on every SSE tick,
  -- and `++` would recopy the whole run's log for each retry it has been through.
  return ((← attemptLines repo id).map (·.toList)).toList.flatten

/-! ## Validation records -/

/-- How much of a validation's output is kept: the end of it, which is where a build or a test
    run says what failed. -/
def maxValidationOutput : Nat := 65536

/-- The last `n` characters of `s`, marked as cut when they are not all of it. -/
def textTail (s : String) (n : Nat) : String :=
  if s.length ≤ n then s else "…" ++ (s.drop (s.length - n)).toString

/-- Record what attempt `attempt`'s validation said: whether it passed, and the end of its output. -/
def writeValidation (repo : Option RepoPair) (id : String) (attempt : Nat) (passed : Bool)
    (output : String) : IO Unit := do
  let dir ← logDir repo
  IO.FS.createDirAll dir
  let j := Json.mkObj [("type", "validation"), ("attempt", ToJson.toJson attempt),
    ("passed", Json.bool passed), ("output", Json.str (textTail output maxValidationOutput)),
    ("at", Json.str (← TaskStore.currentIso8601))]
  IO.FS.writeFile (validationFile dir id attempt) (j.compress ++ "\n")

/-! ## The items a client follows -/

/-- One numbered item of a run's log. `kind` is `attempt` (an attempt began), `agent` (one of the
    agent's events, as `StreamFormat.Event` writes it), or `validation`. -/
structure Item where
  seq : Nat
  attempt : Nat
  kind : String
  event : Json
deriving Inhabited

instance : ToJson Item where
  toJson i := Json.mkObj [("seq", ToJson.toJson i.seq), ("attempt", ToJson.toJson i.attempt),
    ("kind", Json.str i.kind), ("event", i.event)]

/-- Parse one redacted line; a line that is not JSON (a torn write) is kept as an `unknown`. -/
private def parseLine (secrets : List String) (line : String) : Json :=
  match Json.parse (Redact.redact secrets line) with
  | .ok j => j
  | .error _ => Json.mkObj [("type", "unknown"), ("event_type", "parse_error")]

/-- Number a run's attempts (`attemptLines`) and validation records into items, redacting every
    line. Pure, so the numbering is pinned without files. -/
def collect (attempts : Array (Array String)) (validations : Array (Option String))
    (secrets : List String := []) : Array Item := Id.run do
  let mut out : Array Item := #[]
  let mut seq := 0
  for h : k in [0:attempts.size] do
    seq := seq + 1
    out := out.push { seq, attempt := k, kind := "attempt"
                      event := Json.mkObj [("type", "attempt"), ("attempt", ToJson.toJson k)] }
    for line in attempts[k] do
      seq := seq + 1
      out := out.push { seq, attempt := k, kind := "agent", event := parseLine secrets line }
    if let some (some v) := validations[k]? then
      seq := seq + 1
      out := out.push { seq, attempt := k, kind := "validation", event := parseLine secrets v }
  return out

/-- The run `id` (on `repo`) as numbered, redacted items. `secrets` are scrubbed by value as well
    as by shape (`Redact.redact`). -/
def load (repo : Option RepoPair) (id : String) (secrets : List String := []) :
    IO (Array Item) := do
  let attempts ← attemptLines repo id
  let dir ← logDir repo
  let mut validations : Array (Option String) := #[]
  for k in [0:attempts.size] do
    let path := validationFile dir id k
    let v ← if ← path.pathExists then pure (some (← IO.FS.readFile path).trimAscii.toString)
      else pure none
    validations := validations.push v

  return collect attempts validations secrets

/-! ## Views -/

private def jStr? (j : Json) (key : String) : Option String := (j.getObjValAs? String key).toOption

/-- The event's own type: an agent event's `type`, otherwise the item's kind. -/
def Item.type (i : Item) : String :=
  if i.kind == "agent" then (jStr? i.event "type").getD "unknown" else i.kind

/-- Bookkeeping a reader looking at "the last few messages" does not want: the agent's session
    start, system notices, rate-limit events, and lines that did not parse. -/
def Item.isNoise (i : Item) : Bool :=
  i.kind == "agent" && ["init", "system", "rate_limit", "unknown"].contains i.type

/-- Every string in `j` longer than `n` characters cut to its first `n`, saying how much went:
    what the compact views show of a tool's output, which may be megabytes. -/
partial def shorten (n : Nat) : Json → Json
  | .str s => if s.length ≤ n then .str s
    else .str ((s.take n).toString ++ s!"… [{s.length - n} more characters; --full shows them]")
  | .arr xs => .arr (xs.map (shorten n))
  | .obj kvs => Json.mkObj (kvs.toList.map fun (k, v) => (k, shorten n v))
  | j => j

/-- How long a string the compact views show. -/
def compactChars : Nat := 2000

/-- The last `n` items that are not noise, their strings shortened (`shorten`). -/
def tail (items : Array Item) (n : Nat) : Array Item :=
  let kept := items.filter (!·.isNoise)
  (kept.extract (kept.size - n) kept.size).map fun i => { i with event := shorten compactChars i.event }

/-- How a run's agent answered at the end. -/
structure FinalAnswer where
  attempt : Nat
  /-- The last `result`'s subtype (`success`, `error_max_turns`, ...); `none` when the answer is
      the agent's last message because no `result` was written. -/
  endReason : Option String
  text : String
deriving Repr, BEq, Inhabited

/-- The run's final response: the last `result` event's text, or — for a run that wrote none, or
    an empty one — the last thing the agent said. -/
def finalAnswer (items : Array Item) : Option FinalAnswer := Id.run do
  let mut lastResult : Option FinalAnswer := none
  let mut lastText : Option FinalAnswer := none
  for i in items do
    unless i.kind == "agent" do continue
    match i.type with
    | "result" =>
      lastResult := some { attempt := i.attempt, endReason := jStr? i.event "subtype"
                           text := (jStr? i.event "result").getD "" }
    | "assistant" =>
      let item := (i.event.getObjVal? "item").toOption.getD .null
      if jStr? item "type" == some "text" then
        lastText := some { attempt := i.attempt, endReason := none, text := (jStr? item "text").getD "" }
    | _ => pure ()
  match lastResult, lastText with
  | some r, some t => if r.text.trimAscii.isEmpty then some { t with endReason := r.endReason } else some r
  | some r, none => some r
  | none, t => t

/-- The GitHub pull request URLs in `text` (`https://github.com/<owner>/<name>/pull/<n>`), in
    order, each once. -/
def pullRequestUrls (text : String) : Array String := Id.run do
  let pre := "https://github.com/"
  let mut out : Array String := #[]
  for piece in (text.splitOn pre).drop 1 do
    let segs := (piece.splitOn "/").take 4
    match segs with
    | [owner, name, "pull", num] =>
      let digits := (num.takeWhile Char.isDigit).toString
      let ok (seg : String) := !seg.isEmpty &&
        seg.all fun c => c.isAlphanum || c == '-' || c == '_' || c == '.'
      if ok owner && ok name && !digits.isEmpty then
        let url := s!"{pre}{owner}/{name}/pull/{digits}"
        unless out.contains url do out := out.push url
    | _ => pure ()
  return out

/-- What a run's log says about how it went, for an entry's `task`. -/
structure LogSummary where
  /-- What the agent reported spending, summed over every attempt's `result`. -/
  costUsd     : Option Float := none
  /-- The last `result`'s subtype: `success`, `error_max_budget_usd`, `error_max_turns`, ... -/
  endReason   : Option String := none
  numTurns    : Option Nat := none
  /-- Pull request URLs the log mentions, in the order they first appear. -/
  pullRequests : Array String := #[]
deriving Repr, Inhabited

/-- Summarise a run's log lines (`taskLogLines`). Pure, so `OrchestraTest.QueueInspect` can pin
    it on recorded lines. -/
def summarizeLog (lines : List String) : LogSummary := Id.run do
  let mut sum : LogSummary := {}
  for line in lines do
    -- Pull requests from any line: a `create_pr` answer is a tool result, a mention is text.
    for url in pullRequestUrls line do
      unless sum.pullRequests.contains url do
        sum := { sum with pullRequests := sum.pullRequests.push url }
    let some j := (Json.parse line).toOption | continue
    unless (j.getObjValAs? String "type").toOption == some "result" do continue
    let cost := match j.getObjVal? "total_cost_usd" with
      | .ok (.num n) => some n.toFloat
      | _ => none
    sum := { sum with
      costUsd := match sum.costUsd, cost with
        | some a, some b => some (a + b)
        | none, some b   => some b
        | a, none        => a
      endReason := (j.getObjValAs? String "subtype").toOption.orElse fun _ => sum.endReason
      numTurns := (j.getObjValAs? Nat "num_turns").toOption.orElse fun _ => sum.numTurns }
  return sum

/-- One attempt, in a line: how the agent's run ended, what validation said, its pull requests. -/
structure AttemptSummary where
  attempt : Nat
  events : Nat
  summary : LogSummary
  /-- `some passed` once the attempt's validation has run; `none` while it has not, or when the
      repository has no validation. -/
  validation : Option Bool
deriving Inhabited

/-- One `AttemptSummary` per attempt in `items`. -/
def attemptSummaries (items : Array Item) : Array AttemptSummary := Id.run do
  let attempts := items.foldl (fun n i => max n (i.attempt + 1)) 0
  let mut out : Array AttemptSummary := #[]
  for k in [0:attempts] do
    let mine := items.filter (·.attempt == k)
    let agentLines := (mine.filter (·.kind == "agent")).toList.map (·.event.compress)
    let validation := (mine.find? (·.kind == "validation")).bind fun v =>
      (v.event.getObjValAs? Bool "passed").toOption
    out := out.push { attempt := k, events := agentLines.length, summary := summarizeLog agentLines
                      validation }
  return out

instance : ToJson AttemptSummary where
  toJson a := Json.mkObj [
    ("attempt", ToJson.toJson a.attempt),
    ("events", ToJson.toJson a.events),
    ("endReason", match a.summary.endReason with | some s => .str s | none => .null),
    ("numTurns", match a.summary.numTurns with | some n => ToJson.toJson n | none => .null),
    ("costUsd", match a.summary.costUsd with | some c => ToJson.toJson c | none => .null),
    ("validation", match a.validation with
      | some true => "passed" | some false => "failed" | none => .null),
    ("pullRequests", ToJson.toJson a.summary.pullRequests)]

/-- The pull requests the whole run mentions, each once, in order. -/
def pullRequestsOf (items : Array Item) : Array String :=
  items.foldl (init := #[]) fun acc i =>
    (pullRequestUrls i.event.compress).foldl (init := acc) fun acc u =>
      if acc.contains u then acc else acc.push u

/-- A page of the full log: the items after `since`, at most `limit` of them and at most about
    `maxBytes` of JSON — the first always, however large — and whether there are more. -/
def page (items : Array Item) (since limit maxBytes : Nat) : Array Item × Bool := Id.run do
  let after := items.filter (·.seq > since)
  let mut out : Array Item := #[]
  let mut bytes := 0
  for i in after do
    if out.size ≥ limit then break
    let size := i.event.compress.utf8ByteSize
    if !out.isEmpty && bytes + size > maxBytes then break
    out := out.push i
    bytes := bytes + size
  return (out, out.size < after.size)

end Orchestra.TaskLog
