import Lean.Data.Json
import Orchestra.Utils.Time

open Lean (Json ToJson FromJson)

namespace Orchestra.StreamFormat

-- Helpers

private def truncate (s : String) (n : Nat := 150) : String :=
  let s := s.replace "\n" " "
  if s.length ≤ n then s
  else String.ofList (s.toList.take n) ++ "..."

/-- The string field `key` of `j`, or empty when it is absent or not a string. Shared with the
    backends' own stream parsers (`Agents/Vibe.lean`). -/
def jStr (j : Json) (key : String) : String :=
  j.getObjValAs? String key |>.toOption |>.getD ""

/-- The field `key` of `j`, if there is one. -/
def jVal (j : Json) (key : String) : Option Json :=
  j.getObjVal? key |>.toOption

/-- The array field `key` of `j`, if it is one. -/
def jArr (j : Json) (key : String) : Option (Array Json) :=
  match j.getObjVal? key with
  | .ok (.arr a) => some a
  | _ => none

-- Types

/-- A content item within an assistant message.

    `toolUse` carries the provider's own id for the call when the backend reports one. It is
    what pairs a call with the result that answers it: a turn can have several calls in flight,
    and without the id a reader can only guess which `toolResult` belongs to which. `none` for
    a backend that does not report one, which is why it is optional rather than empty. -/
inductive ContentItem where
  | thinking (text : String)
  | toolUse (name : String) (input : Json) (toolUseId : Option String)
  | text (text : String)

/-- The subtype of a result event emitted by the agent. -/
inductive ResultSubtype where
  | success
  | errorMaxBudgetUsd
  | error (msg : String)
  | unknown (raw : String)
deriving BEq, Repr

/-- A parsed stream-json event. -/
inductive Event where
  | init (sessionId : String) (model : String)
  | system (subtype : String)
  | assistant (item : ContentItem)
  | toolResult (stdout : String) (stderr : String) (toolUseId : Option String)
  | result (subtype : ResultSubtype) (numTurns : Option Nat) (durationMs : Option Nat)
            (costUsd : Option Json) (res : String)
  /-- A `rate_limit_event` from the agent's stream. Its payload has changed shape between CLI
      releases, so only two things are lifted out, each only if present: the `status` —
      `allowed`, `allowed_warning` or `rejected` — and the reset timestamp, as RFC 3339. The CLI
      sends the event whenever what it knows about its limits changes, not only when one is hit:
      `rateLimitReached` is what tells the two apart. Never displayed; it exists so the usage
      monitor can learn a real reset time instead of guessing one. -/
  | rateLimit (status : Option String) (resetsAt : Option String)
  /-- What the agent's running total stood at, in USD, when it was asked (`Wire.sessionCost`). Never
      displayed; it is how a resumed process says what it carried over from the ones before it.
      `requestId` is the request it answers. -/
  | sessionCost (requestId : String) (usd : Float)
  /-- How large the conversation is, in tokens, as of the agent's latest request
      (`contextTokens`). Never displayed or logged; only an interactive session is told. -/
  | contextSize (tokens : Nat)
  | unknown (type : String)

-- Serialisation

private def resultSubtypeStr : ResultSubtype → String
  | .success           => "success"
  | .errorMaxBudgetUsd => "error_max_budget_usd"
  | .error _           => "error"
  | .unknown raw       => raw

instance : ToJson ResultSubtype where
  toJson sub := Json.str (resultSubtypeStr sub)

/-- An optional string as a field: present as itself, absent as `null`. Absent is `null` rather
    than an omitted key, so a reader never has to tell "no id" from "this version did not say". -/
private def optStr : Option String → Json
  | some s => Json.str s
  | none   => Json.null

instance : ToJson ContentItem where
  toJson
    | .thinking t    => Json.mkObj [("type", "thinking"), ("text", t)]
    | .toolUse n inp id =>
      Json.mkObj [("type", "tool_use"), ("name", n), ("input", inp),
                  ("tool_use_id", optStr id)]
    | .text t        => Json.mkObj [("type", "text"), ("text", t)]

instance : ToJson Event where
  toJson
    | .init sid model =>
      Json.mkObj [("type", "init"), ("session_id", sid), ("model", model)]
    | .system sub =>
      Json.mkObj [("type", "system"), ("subtype", sub)]
    | .assistant ci =>
      Json.mkObj [("type", "assistant"), ("item", ToJson.toJson ci)]
    | .toolResult stdout stderr id =>
      Json.mkObj [("type", "tool_result"), ("stdout", stdout), ("stderr", stderr),
                  ("tool_use_id", optStr id)]
    | .result sub numTurns durationMs costUsd res =>
      let fields : List (String × Json) := [
        ("type",    "result"),
        ("subtype", ToJson.toJson sub),
        ("result",  res)
      ]
      let fields := match numTurns  with | some n => fields ++ [("num_turns",   ToJson.toJson n)]   | none => fields
      let fields := match durationMs with | some n => fields ++ [("duration_ms", ToJson.toJson n)]   | none => fields
      let fields := match costUsd   with | some v => fields ++ [("total_cost_usd", v)] | none => fields
      Json.mkObj fields
    | .rateLimit status resetsAt =>
      let fields : List (String × Json) := [("type", "rate_limit")]
      let fields := match status with
        | some st => fields ++ [("status", Json.str st)]
        | none    => fields
      let fields := match resetsAt with
        | some r => fields ++ [("resets_at", Json.str r)]
        | none   => fields
      Json.mkObj fields
    | .sessionCost id usd =>
      Json.mkObj [("type", "session_cost"), ("request_id", id), ("usd", ToJson.toJson usd)]
    | .contextSize n =>
      Json.mkObj [("type", "context_size"), ("tokens", ToJson.toJson n)]
    | .unknown t =>
      Json.mkObj [("type", "unknown"), ("event_type", t)]

/-! ### Reading an event back

The events written to a task log and to a session transcript are read back by anything rendering
them — the CLI attaching to a chat, a test asserting on a fixture. Written out rather than
derived, because the `ToJson` above is hand-written and does not have the shape `deriving` would
expect.

One asymmetry worth naming: a `.error` subtype serialises as the bare string `"error"`, its
message living in the event's own `result` field. Reading back therefore takes the message from
there, which reconstructs the same value for every event this module wrote. -/

instance : FromJson ContentItem where
  fromJson? j := do
    match ← j.getObjValAs? String "type" with
    | "thinking" => return .thinking (← j.getObjValAs? String "text")
    | "text"     => return .text (← j.getObjValAs? String "text")
    | "tool_use" =>
      return .toolUse (← j.getObjValAs? String "name")
                      ((j.getObjVal? "input").toOption.getD (Json.mkObj []))
                      (j.getObjValAs? String "tool_use_id" |>.toOption)
    | t => throw s!"unknown content item type: {t}"

instance : FromJson Event where
  fromJson? j := do
    let str (key : String) : String := j.getObjValAs? String key |>.toOption |>.getD ""
    match ← j.getObjValAs? String "type" with
    | "init"      => return .init (str "session_id") (str "model")
    | "system"    => return .system (str "subtype")
    | "assistant" => return .assistant (← j.getObjValAs? ContentItem "item")
    | "tool_result" =>
      return .toolResult (str "stdout") (str "stderr")
                         (j.getObjValAs? String "tool_use_id" |>.toOption)
    | "result" =>
      let res := str "result"
      let sub := match str "subtype" with
        | "success"              => ResultSubtype.success
        | "error_max_budget_usd" => ResultSubtype.errorMaxBudgetUsd
        | "error"                => ResultSubtype.error res
        | raw                    => ResultSubtype.unknown raw
      return .result sub
        (j.getObjValAs? Nat "num_turns" |>.toOption)
        (j.getObjValAs? Nat "duration_ms" |>.toOption)
        (j.getObjVal? "total_cost_usd" |>.toOption)
        res
    | "rate_limit" =>
      return .rateLimit (j.getObjValAs? String "status" |>.toOption)
        (j.getObjValAs? String "resets_at" |>.toOption)
    | "session_cost" => return .sessionCost (str "request_id") (← j.getObjValAs? Float "usd")
    | "context_size" => return .contextSize (← j.getObjValAs? Nat "tokens")
    | "unknown" => return .unknown (str "event_type")
    | t => throw s!"unknown event type: {t}"

-- Parsing

/-- A string field that may be absent, where absent and empty mean the same thing. -/
def jStr? (j : Json) (key : String) : Option String :=
  match j.getObjValAs? String key with
  | .ok s => if s.isEmpty then none else some s
  | _     => none

private def parseContentItem (item : Json) : Option ContentItem :=
  match jStr item "type" with
  | "thinking" =>
    -- Empty is not malformed: it is what the API sends when the thinking display is `omitted`
    -- — the block is there, carrying only its `signature`, so the reasoning can be handed back
    -- on the next request without anyone being shown it. It is the default for the models
    -- current Claude Code runs headless, which is why `AgentDef.claude` asks for `summarized`.
    -- A block with nothing in it has nothing to show, and neither has `redacted_thinking`,
    -- which falls through to the `none` below.
    let t := jStr item "thinking"
    if t.isEmpty then none else some (.thinking t)
  | "tool_use" =>
    some (.toolUse (jStr item "name") (jVal item "input" |>.getD (Json.mkObj []))
                   (jStr? item "id"))
  | "text" =>
    let t := jStr item "text"
    if t.isEmpty then none else some (.text t)
  | _ => none

/-- Pull the value of a `"key": "value"` pair out of a raw JSON line.

    Deliberately textual rather than structural. It is used on `rate_limit_event`, whose payload
    is undocumented and whose nesting has moved between CLI releases; a scan for the key finds it
    wherever it currently sits, where a path-based lookup would silently return nothing the next
    time it moves. Nothing depends on the result being present, so a false negative costs only a
    less precise reset time. -/
def extractStringField (s key : String) : Option String := do
  let parts := s.splitOn ("\"" ++ key ++ "\"")
  let after ← (parts.drop 1).head?
  let rest := after.toList.dropWhile fun c => c == ' ' || c == ':'
  guard (rest.head? == some '"')
  let val := (rest.drop 1).takeWhile (· != '"')
  guard !val.isEmpty
  return String.ofList val

/-- The `tool_result` content block of a `user` line, if it has one.

    This is where the id that pairs a result with its call lives — `message.content[i]
    .tool_use_id`. It is emphatically not at the top level of the line, and not inside
    `tool_use_result`, which is the raw tool return value and differs per tool. -/
private def toolResultBlock (json : Json) : Option Json := do
  let msg ← jVal json "message"
  let items ← jArr msg "content"
  items.find? fun b => jStr b "type" == "tool_result"

/-- What a `tool_result` block says, as text. Its `content` is either a bare string or a list of
    text blocks. -/
private def blockText (block : Json) : String :=
  match jVal block "content" with
  | some (.str s)   => s
  | some (.arr its) =>
    String.intercalate "\n" <| its.toList.filterMap fun i =>
      if jStr i "type" == "text" then
        let t := jStr i "text"
        if t.isEmpty then none else some t
      else none
  | _ => ""

/-- The `status` and reset time of a `rate_limit_event` line.

    Claude Code 2.1.302 sends `{"type":"rate_limit_event","rate_limit_info":{"status":"allowed",
    "resetsAt":1767225600,"rateLimitType":"five_hour",…},…}` — the reset as epoch seconds, which
    is restated as RFC 3339 here because that is what every consumer parses. The object is looked
    for under `rate_limit_info`, then `rate_limit` (earlier releases), then at the top level;
    failing all three, the line is scanned for the keys (`extractStringField`). -/
def rateLimitInfo (line : String) (json : Json) : Option String × Option String :=
  let info := ((jVal json "rate_limit_info").orElse fun _ => jVal json "rate_limit").getD json
  let reset (key : String) : Option String :=
    (jStr? info key).orElse fun _ => (info.getObjValAs? Int key).toOption.map Time.secsToIso8601
  let status := (jStr? info "status").orElse fun _ => extractStringField line "status"
  let resetsAt := ((reset "resetsAt").orElse fun _ => reset "resets_at").orElse fun _ =>
    (extractStringField line "resets_at").orElse fun _ => extractStringField line "resetsAt"
  (status, resetsAt)

/-- Whether a rate-limit event with `status` and `resetsAt` says a limit has been hit, at epoch
    `now`.

    Only `rejected` does: `allowed` and `allowed_warning` are the CLI keeping its caller informed
    while requests still go through, and treating them as a hit blocked a source for an hour
    after every turn that produced one (#306). An event with no status at all is what a CLI
    older than the field sent; it counts as a hit only if it names a reset still in the future,
    because a limit that has already lifted, or one with no time attached, says nothing
    about whether the next request would be refused. -/
def rateLimitReached (status resetsAt : Option String) (now : Int) : Bool :=
  match status with
  | some st => st == "rejected"
  | none    => match resetsAt.bind Time.parseIso8601 with
    | some r => r > now
    | none   => false

/-- The running total in the answer to a `get_session_cost` control request, in USD.

    The CLI answers in prose, for a person: `{"text": "Estimated cost:        $3.42\n…"}`. The total
    is the first line that names a cost; the per-model lines below it carry amounts too. `none` for
    any other answer, including the error an older CLI gives to a request it does not know. -/
private def sessionCostOf (response : Json) : Option Float := do
  let line ← ((jStr response "text").splitOn "\n").find? fun l =>
    (l.toLower.splitOn "cost:").length > 1
  let amount ← (line.splitOn "$")[1]?
  let digits := String.ofList (amount.toList.filter (· != ',') |>.takeWhile fun c =>
    c.isDigit || c == '.')
  let n ← (Json.parse digits).toOption >>= (·.getNum?.toOption)
  return n.toFloat

/-- The line types that carry exactly one event. Split out so that `parseEvents` below reads as
    the dispatch it is: the two interesting cases are the ones that do not answer one event. -/
private def parseSingle (line : String) (json : Json) : Option Event :=
  match jStr json "type" with
  | "system" =>
    let sub := jStr json "subtype"
    if sub == "init" then
      some (.init (jStr json "session_id") (jStr json "model"))
    -- A running estimate of how many tokens the model has thought so far, sent while it is
    -- thinking — several per turn, each superseding the last. It is a progress bar, not an event,
    -- and in a log it was the only trace thinking left: a column of `[system] thinking_tokens`
    -- where the reasoning should have been.
    else if sub == "thinking_tokens" then
      none
    else
      some (.system sub)
  | "user" =>
    -- A `user` line is a tool result only when it carries `tool_use_result`. Without that key
    -- it is an ordinary user message, and the CLI emits plenty of those: feedback from a `Stop`
    -- hook (which is exactly what `AgentDef.goalArgs` installs), "continue from where you left
    -- off" after an interruption, and other synthetic injections. Treating those as tool
    -- results puts a result into the log for a call that never happened. The CLI discriminates
    -- the same way — `type === "user" && toolUseResult === undefined` is not a result to it
    -- either.
    match jVal json "tool_use_result" with
    | none => none
    | some tr =>
      -- Only Bash reports `stdout`/`stderr` here; every other tool's answer is in the
      -- `tool_result` content block, as a string or as text blocks. Reading just the two
      -- streams rendered every `Read` and `Edit` as an empty `[output]` — which says the tool
      -- returned nothing, when it returned something this parser could not see.
      let block  := toolResultBlock json
      let stdout := jStr tr "stdout"
      let stderr := jStr tr "stderr"
      let stdout :=
        if stdout.isEmpty && stderr.isEmpty then (block.map blockText).getD "" else stdout
      -- What is still kept is a result that really is empty: "the command produced no output"
      -- is a fact a reader needs, and dropped, a tool call reads as one that never returned.
      some (.toolResult stdout stderr (block.bind (jStr? · "tool_use_id")))
  | "result" =>
    let isError := json.getObjValAs? Bool "is_error" |>.toOption |>.getD false
    let res := jStr json "result"
    let sub :=
      if isError then ResultSubtype.error res
      else match jStr json "subtype" with
        | "success"              => ResultSubtype.success
        | "error_max_budget_usd" => ResultSubtype.errorMaxBudgetUsd
        | raw                    => ResultSubtype.unknown raw
    some (.result
      sub
      (json.getObjValAs? Nat "num_turns" |>.toOption)
      (json.getObjValAs? Nat "duration_ms" |>.toOption)
      (jVal json "total_cost_usd")
      res)
  | "rate_limit_event" =>
    let (status, resetsAt) := rateLimitInfo line json
    some (.rateLimit status resetsAt)
  | "control_response" =>
    let response := jVal json "response"
    some <| match response, response.bind (jVal · "response") |>.bind sessionCostOf with
      | some r, some usd => .sessionCost (jStr r "request_id") usd
      | _, _             => .unknown "control_response"
  | other => some (.unknown other)

/-- Parse a stream-json event line into the typed events it carries.

    An array rather than an `Option`, because one line is not one event. An assistant message
    carries a *list* of content items, and a turn that thinks, then says what it is about to do,
    then calls a tool is all three of those on one line. Keeping only the last — which is what
    this did before — rendered that turn as the tool call alone, with the reasoning and the
    narration dropped on the floor. In a log that was a lossy summary; in a transcript someone
    reads as a conversation, it is the conversation missing.

    An empty array is a line with nothing to show: one that does not parse, or an assistant
    message whose every item was empty. -/
def parseEvents (line : String) : Array Event := Id.run do
  let some json := (Json.parse line.trimAscii.toString).toOption | return #[]
  if jStr json "type" == "assistant" then
    let some msg := jVal json "message" | return #[]
    let some items := jArr msg "content" | return #[]
    return items.filterMap fun item => (parseContentItem item).map Event.assistant
  match parseSingle line json with
  | some e => return #[e]
  | none   => return #[]

/-- The size of the conversation a stream-json line reports, in tokens: what the request behind an
    assistant message read — new, from the cache and into it — and what it wrote. `none` for every
    other line, and for a subagent's message, whose conversation is its own. -/
def contextTokens (line : String) : Option Nat := do
  let json ← (Json.parse line.trimAscii.toString).toOption
  guard (jStr json "type" == "assistant" && (jStr? json "parent_tool_use_id").isNone)
  let usage ← (jVal json "message").bind (jVal · "usage")
  let n (key : String) : Nat := (usage.getObjValAs? Nat key).toOption.getD 0
  let total := n "input_tokens" + n "cache_read_input_tokens" + n "cache_creation_input_tokens" +
    n "output_tokens"
  guard (total > 0)
  return total

/-- One event, or none, in the array `AgentDef.parseOutputLine` answers in. For the backends
    that really do emit exactly one event per line. -/
def one : Option Event → Array Event
  | some e => #[e]
  | none   => #[]

/-- The first event a line carries, or `none` for a line that carries none.

    For the callers that know their line is one event — every backend but Claude emits exactly
    one per line — and for tests, which assert about a single known line. -/
def parseEvent (line : String) : Option Event :=
  (parseEvents line)[0]?

/-! ### Reading a trace

Two judgements every renderer of a trace has to make, made once here so the console, the
terminal chat and the tests agree on them. The dashboard makes the same two in `LogView.tsx`. -/

/-- The `system` subtypes worth a line of their own: something happened to the run that a reader
    of its trace would want to know — a failed or retried request, a model swapped for another,
    a compacted context, a permission refused.

    An allow-list rather than a deny-list because the CLI emits some seventy subtypes and adds
    more with most releases. Nearly all are bookkeeping — hook progress, task progress, state
    changes, UI hints — and a new one is far more likely to be another of those than news. -/
def noteworthySystemSubtypes : List String :=
  ["api_error", "api_retry", "compact_boundary", "model_fallback", "model_refusal_fallback",
   "model_refusal_no_fallback", "permission_denied", "notification"]

/-- Whether this event is the agent's own bookkeeping rather than part of the trace: a `system`
    event that is not one of `noteworthySystemSubtypes`.

    Kept in the structured log — it is a record, and the next question may be about exactly
    that — but not printed among what the agent thought, said and did. (`thinking_tokens` is
    the exception: it is dropped by the parser and never reaches the log at all.) -/
def isSystemNoise : Event → Bool
  | .system sub => !noteworthySystemSubtypes.contains sub
  | _           => false

/-- What the agent has said since it last did anything else, after `e`: the text blocks of its
    latest message, joined. Starts from `said`, what it had said before `e`.

    All the blocks rather than the last one, because the `result` that ends a turn repeats the
    whole final message, and a message can be several text blocks — which `parseEvents` makes
    several events. Thinking and the agent's bookkeeping leave it as it was: they come between the
    blocks of one message without being part of what it says. Anything else — a tool call, its
    result, the end of the turn — starts it over. -/
def spokenAfter (said : Option String) : Event → Option String
  | .assistant (.text t)     => some (match said with | some s => s ++ "\n\n" ++ t | none => t)
  | .assistant (.thinking _) => said
  | .system _ | .init .. | .rateLimit .. | .contextSize _ | .unknown _ => said
  | _                        => none

/-- `s` with every whitespace character removed: what two renderings of the same text agree on. -/
private def squashed (s : String) : String :=
  String.ofList (s.toList.filter (!·.isWhitespace))

/-- A successful result with its text dropped when that text is only `said` again — what the
    agent said last, as `spokenAfter` tracks it.

    Claude's `result` event repeats the turn's last assistant message as its `result` — it is
    meant for a caller that reads nothing but the result, which is not a trace. Printed after
    the message itself, the final answer appeared twice, the second copy truncated. Compared
    ignoring whitespace, as the CLI trims one and not always the other, and joins the blocks of a
    message with its own separator. An echo is the end of what was said rather than all of it,
    so a result that repeats only the last block — as one that does not join them would — is
    dropped as well: either way, all of it is already on the screen above.

    An error keeps its message whatever it says: there, the text is the failure, not an echo. -/
def withoutEchoedResult (said : Option String) : Event → Event
  | .result sub n d c res =>
    let echoed := match sub, said with
      | .error _, _    => false
      | _, some last   => !res.isEmpty && (squashed last).endsWith (squashed res)
      | _, none        => false
    .result sub n d c (if echoed then "" else res)
  | e => e

-- Formatting

private def formatContentItem : ContentItem → String
  | .thinking t => s!"[thinking] {truncate t 300}"
  | .toolUse name input _ =>
    let desc := jStr input "description"
    let cmd := jStr input "command"
    let fp := jStr input "file_path"
    let fpAlt := jStr input "filePath"
    let fpFinal := if !fp.isEmpty then fp else fpAlt
    let pat := jStr input "pattern"
    let detail :=
      if !cmd.isEmpty then
        let header := if !desc.isEmpty then s!"{desc}\n" else ""
        s!"{header}  > {truncate cmd}"
      else if !fpFinal.isEmpty then fpFinal
      else if !pat.isEmpty then s!"pattern: {pat}"
      else desc
    s!"[tool] {name}: {detail}"
  | .text t => s!"[text] {truncate t 300}"

/-- Format a typed `Event` as a human-readable string. -/
def format : Event → String
  | .init sid model =>
    let sidShort := if sid.length > 8 then String.ofList (sid.toList.take 8) ++ "..." else sid
    s!"[init] session={sidShort} model={model}"
  | .system sub => s!"[system] {sub}"
  | .assistant ci => formatContentItem ci
  | .toolResult stdout stderr _ =>
    let outPart :=
      if stdout.isEmpty then ""
      else
        let lines := stdout.splitOn "\n"
        if lines.length > 5 then
          let preview := String.intercalate "\n  " (lines.take 3)
          s!"\n  {preview}\n  ... ({lines.length} lines)"
        else
          s!"\n  {String.intercalate "\n  " lines}"
    let errPart := if stderr.isEmpty then "" else s!"\n  stderr: {truncate stderr}"
    s!"[output]{outPart}{errPart}"
  | .result sub numTurns durationMs costUsd res =>
    let turns := match numTurns with | some n => s!" | {n} turns" | none => ""
    let dur := match durationMs with | some ms => s!" | {ms / 1000}s" | none => ""
    let cost := match costUsd with | some v => s!" | ${v.compress}" | none => ""
    let resPart := match sub with
      | .error msg => s!"\n{truncate msg 300}"
      | _ => if res.isEmpty then "" else s!"\n{truncate res 300}"
    s!"[done] {resultSubtypeStr sub}{turns}{dur}{cost}{resPart}"
  | .rateLimit status resetsAt =>
    let st := match status with | some st => s!" {st}" | none => ""
    match resetsAt with
    | some r => s!"[rate-limit]{st}, resets at {r}"
    | none   => s!"[rate-limit]{st}"
  | .sessionCost _ usd => s!"[cost] ${usd}"
  | .contextSize n => s!"[context] {n} tokens"
  | .unknown t => s!"[{t}]"

end Orchestra.StreamFormat
