import Orchestra.Store
import Orchestra.Usage
import Orchestra.TaskStore
import Orchestra.Resident.Cron
import Orchestra.Resident.Inbox
import Orchestra.Utils.TimeZone
import Orchestra.Config
import Lean.Data.Json

open Lean (Json ToJson FromJson)

/-!
# Scheduled wake-ups

`docs/design/resident-sessions.md` §16. A resident — or its operator — schedules a wake-up: once
(`at`), or on a cron expression in a time zone (`cron`), each with the prompt it is to be handed.
The schedules live in the store (`resident_schedule`), not in the agent's session, so a session
restart, a reset or a daemon restart loses none of them; and they are delivered the way everything
else reaches a resident — as an item in its inbox (`Orchestra.Resident.Inbox`), which the delivery
loop hands over, waking the resident if it sleeps, within `max_awake`, `max_turns_per_hour`, the
day's budget and any pause.

The daemon's resident loop calls `fireDue` every few seconds. A schedule that is due:

* is delivered as an inbox item (source `schedule`, event `<id>@<due>`, trusted: the resident or
  its operator wrote it), which reads in the turn as "Scheduled wake-up (schedule 3, cron …)";
* when it is more than `lateGraceSeconds` late — the daemon was down, or the resident's loop was —
  is delivered **once**, marked late by how much and with how many runs were missed, or not at
  all under the `skip` policy. Its next run is computed from *now*, so missed recurrences never
  arrive as a burst;
* when its previous delivery is still in the inbox, not yet handed over and answered, is not
  delivered again: the waiting item stands for it, and the schedule moves on to its next run.

A one-shot that has fired stays listed, done, for a week (`doneRetentionSeconds`); it no longer
counts against `max_schedules`.

The pure halves — reading a call's arguments, checking a schedule, deciding what a due schedule
does — are separate, so they can be tested without a database or a clock.
-/

namespace Orchestra.Resident

open Orchestra.TimeZone

/-- One schedule, as the store reads it. -/
structure Schedule where
  id : Nat
  resident : String
  /-- `at` (one-shot) or `cron` (recurring). -/
  kind : String
  /-- The instant (ISO 8601, UTC) for `at`; the expression for `cron`. -/
  spec : String
  timezone : String
  prompt : String
  /-- `operator`, or `resident` for one it scheduled itself. -/
  createdBy : String
  createdAt : String
  nextFire : Option Int := none
  lastFired : Option Int := none
  enabled : Bool := true
  /-- What becomes of a run nobody was there for: `once` (delivered late, once) or `skip`. -/
  missed : String := "once"
deriving Repr, Inhabited, BEq

/-- How late a run may be and still count as on time: a tick or two of the loop, a slow wake. -/
def lateGraceSeconds : Nat := 120

/-- How long a fired one-shot stays listed. -/
def doneRetentionSeconds : Nat := 7 * 86400

/-- The longest prompt a schedule may carry. -/
def maxPromptLength : Nat := 8000

def Schedule.state (s : Schedule) : String :=
  if s.enabled then "scheduled" else if s.kind == "at" && s.lastFired.isSome then "done"
  else "disabled"

private def optIso (t : Option Int) : Json :=
  match t with | some t => .str (Usage.secsToIso8601 t) | none => .null

instance : ToJson Schedule where
  toJson s := Json.mkObj [
    ("id", ToJson.toJson s.id), ("resident", .str s.resident), ("kind", .str s.kind),
    ("spec", .str s.spec), ("timezone", .str s.timezone), ("prompt", .str s.prompt),
    ("createdBy", .str s.createdBy), ("createdAt", .str s.createdAt),
    ("nextFire", optIso s.nextFire), ("lastFired", optIso s.lastFired),
    ("enabled", .bool s.enabled), ("missed", .str s.missed), ("state", .str s.state)]

/-! ## What a `schedule` call asks for -/

/-- A `schedule` call's arguments, read. -/
structure ScheduleRequest where
  /-- `at` or `cron`. -/
  kind : String
  /-- What follows `at` or `cron`, as given. -/
  spec : String
  timezone : Option String := none
  prompt : String
  missed : String := "once"
deriving Repr, BEq, DecidableEq

/-- Read a `schedule` call's arguments (or the body of `POST …/schedules`): exactly one of `at`
    and `cron`, a `prompt`, and optionally `tz` (or `timezone`) and `missed`. -/
def parseScheduleArgs (args : Json) : Except String ScheduleRequest := do
  let .obj _ := args | throw "the arguments are an object: {\"cron\": …, \"prompt\": …}"
  let str (k : String) : Except String (Option String) :=
    match args.getObjVal? k with
    | .error _ | .ok .null => pure none
    | .ok (.str s) => pure (if s.trimAscii.isEmpty then none else some s.trimAscii.toString)
    | .ok _ => throw s!"'{k}' is a string"
  let at_ ← str "at"
  let cron ← str "cron"
  let (kind, spec) ← match at_, cron with
    | some a, none => pure ("at", a)
    | none, some c => pure ("cron", c)
    | some _, some _ => throw "name either 'at' (once) or 'cron' (recurring), not both"
    | none, none => throw "name when: 'at' (an instant, or a span from now such as 2h) or 'cron' \
(a cron expression such as \"0 9 * * 1-5\")"
  let some prompt ← str "prompt" | throw "'prompt' is what you will be handed when it fires; it is empty"
  if prompt.length > maxPromptLength then
    throw s!"'prompt' is {prompt.length} characters; at most {maxPromptLength}"
  let tz ← match ← str "tz" with
    | some t => pure (some t)
    | none => str "timezone"
  let missed ← match ← str "missed" with
    | none => pure "once"
    | some m =>
      if m == "once" || m == "skip" then pure m
      else throw s!"'missed' is 'once' (a run nobody was there for is delivered late, once) or \
'skip' (it is dropped), not '{m}'"
  return { kind, spec, timezone := tz, prompt, missed }

/-- The id an `unschedule` call names. -/
def parseScheduleId (args : Json) : Except String Nat :=
  match args.getObjVal? "id" with
  | .ok (.num n) => match (Json.num n).getNat? with
    | .ok i => .ok i
    | .error _ => .error "'id' is a schedule's number, as list_schedules shows it"
  | .ok (.str s) => match s.trimAscii.toString.toNat? with
    | some i => .ok i
    | none => .error s!"'id' is a schedule's number, not '{s}'"
  | _ => .error "'id' names the schedule, by the number list_schedules shows"

/-- Read when a one-shot is due: a span from `now` (`90m`, `2h`, `1d`), an instant with an offset
    (`2026-12-10T09:00:00Z`, `…+01:00`), or a wall-clock time in zone `z` (`2026-12-10T09:00`,
    `2026-12-10 09:00`). -/
def parseAt (s : String) (z : Zone) (now : Int) : Except String Int := do
  let s := s.trimAscii.toString
  let unit := s.back
  let mult : Option Nat := match unit with
    | 's' => some 1 | 'm' => some 60 | 'h' => some 3600 | 'd' => some 86400 | 'w' => some 604800
    | _ => none
  if let (some m, some n) := (mult, (s.dropEnd 1).toString.toNat?) then
    return now + Int.ofNat (n * m)
  let bad := s!"'at' is an instant (2026-12-10T09:00, read in the time zone, or \
2026-12-10T09:00:00Z) or a span from now (90m, 2h, 1d), not '{s}'"
  if s.length < 16 then throw bad
  let date := (s.take 10).toString
  let rest := (s.drop 11).toString
  -- The time, and whatever follows it: an offset, or nothing.
  let (time, suffix) :=
    let cs := rest.toList
    let t := cs.takeWhile fun c => c.isDigit || c == ':' || c == '.'
    (String.ofList t, String.ofList (cs.drop t.length))
  let time := if time.length == 5 then time ++ ":00" else time
  let sep := (s.toList[10]?).getD ' '
  unless sep == 'T' || sep == ' ' || sep == 't' do throw bad
  let iso := date ++ "T" ++ time
  let some wall := Usage.parseIso8601 iso | throw bad
  if suffix.isEmpty then return z.fromWall wall
  match Usage.parseIso8601 (iso ++ suffix) with
  | some t => return t
  | none => throw bad

/-- A schedule's due time as its zone's wall clock shows it. -/
def wallLabel (z : Zone) (t : Int) : String :=
  s!"{formatWall (z.toWall t)} {z.name}"

/-- Check a request against zone `z` at `now`, and answer the spec as stored and when it first
    fires. A one-shot is at least `minInterval` seconds away; a cron expression fires at all, and
    never twice within `minInterval`. -/
def planSchedule (req : ScheduleRequest) (z : Zone) (now : Int) (minInterval : Nat) :
    Except String (String × Int) := do
  if req.kind == "at" then
    let t ← parseAt req.spec z now
    if t < now + Int.ofNat minInterval then
      if t ≤ now then
        throw s!"'at' ({req.spec}, {wallLabel z t}) is already past"
      throw s!"'at' ({req.spec}) is {humanSpan (t - now)} from now; a wake-up is at least \
{humanSpan minInterval} away (residents.min_schedule_interval)"
    return (Usage.secsToIso8601 t, t)
  else
    let c ← parseCron req.spec
    let some first := c.nextFire z now
      | throw s!"'{c.text}' never fires (no day matches it)"
    if let some gap := c.shortestGap z now then
      if gap < Int.ofNat minInterval then
        throw s!"'{c.text}' fires every {humanSpan gap}; a wake-up recurs at most every \
{humanSpan minInterval} (residents.min_schedule_interval)"
    return (c.text, first)

/-! ## What a due schedule does -/

/-- What becomes of a schedule that is due. -/
inductive FireAction where
  /-- Into the inbox; `late` by this many seconds if it is late, after `missedRuns` further
      recurrences nobody was there for, folded into this one. -/
  | deliver (late : Option Int) (missedRuns : Nat)
  /-- Its previous delivery is still waiting in the inbox: that one stands for this run too. -/
  | coalesce
  /-- Late, and its policy is `skip`. -/
  | skip
deriving Repr, BEq, DecidableEq

/-- The decision for a due schedule, and what it becomes. -/
structure FirePlan where
  action : FireAction
  /-- When it is next due; `none` for a one-shot that has fired (or a cron that never will). -/
  next : Option Int
  enabled : Bool
deriving Repr, BEq, DecidableEq

/-- Decide what schedule `s`, due at `due`, does at `now`. `pending` is whether an earlier
    delivery of it is still in the inbox, unanswered. `cron` is its parsed expression (for a
    `cron` schedule) and `z` its zone. A recurring schedule's next run is the first after `now`:
    however many runs were missed, they come to one. -/
def planFire (s : Schedule) (cron : Option Cron) (z : Zone) (due now : Int) (pending : Bool) :
    FirePlan :=
  let isLate := now - due > Int.ofNat lateGraceSeconds
  match s.kind, cron with
  | "cron", some c =>
    let next := c.nextFire z now
    let missedRuns := c.firesBetween z due now
    let action :=
      if pending then .coalesce
      else if isLate && s.missed == "skip" then .skip
      else .deliver (if isLate then some (now - due) else none) missedRuns
    { action, next, enabled := next.isSome }
  | _, _ =>
    let action :=
      if isLate && s.missed == "skip" then .skip
      else .deliver (if isLate then some (now - due) else none) 0
    { action, next := none, enabled := false }

/-- The inbox item a delivered run becomes: its event id (`<id>@<due>`, so a run is put in the
    inbox once however often the loop is interrupted between the two steps) and its payload, which
    `renderItem` makes the turn's heading from. -/
def scheduleItem (s : Schedule) (z : Zone) (due : Int) (late : Option Int) (missedRuns : Nat) :
    String × Json :=
  (s!"{s.id}@{due}", Json.mkObj [
    ("kind", .str "schedule"), ("text", .str s.prompt), ("schedule", ToJson.toJson s.id),
    ("scheduleKind", .str s.kind), ("spec", .str s.spec), ("timezone", .str s.timezone),
    ("due", .str (Usage.secsToIso8601 due)), ("dueLocal", .str (wallLabel z due)),
    ("lateBy", match late with | some l => ToJson.toJson l | none => .null),
    ("missedRuns", ToJson.toJson missedRuns)])

/-- Whether inbox item `i` is a delivery of schedule `id`. -/
def isDeliveryOf (id : Nat) (i : InboxItem) : Bool :=
  i.source == "schedule" && (i.payload.getObjValAs? Nat "schedule").toOption == some id

/-! ## The store -/

private def ofRow (r : Store.ResidentScheduleRow) : Schedule :=
  { id := r.id.toNat, resident := r.resident, kind := r.kind, spec := r.spec
    timezone := r.timezone, prompt := r.prompt, createdBy := r.created_by
    createdAt := r.created_at, nextFire := r.next_fire, lastFired := r.last_fired
    enabled := r.enabled, missed := r.missed }

open Db.Query.DSL in
/-- Every schedule of `resident`, by id. -/
def listSchedules (resident : String) : IO (Array Schedule) := do
  let rows ← Store.run <| HasModel.fetch <| query% do
    let s ← from Store.ResidentScheduleRow
    guard s.resident = resident
    select s
    order_by s.id
  return rows.map ofRow

open Db.Query.DSL in
/-- Every schedule that is on, of every resident. -/
def enabledSchedules : IO (Array Schedule) := do
  let rows ← Store.run <| HasModel.fetch <| query% do
    let s ← from Store.ResidentScheduleRow
    guard s.enabled = true
    select s
    order_by s.id
  return rows.map ofRow

/-- What bounds a resident's schedules: `residents.max_schedules`, `…min_schedule_interval`, and
    the zone a schedule naming none is read in. -/
structure ScheduleLimits where
  maxSchedules : Nat := 50
  minIntervalSeconds : Nat := 300
  defaultTimezone : String := "UTC"
deriving Repr, Inhabited

/-- The limits `residents` sets, with `timezone` — the resident's own, or the block's — as the
    default zone. -/
def scheduleLimits (cfg : ResidentsConfig) (timezone : String) : ScheduleLimits :=
  { maxSchedules := cfg.maxSchedules, minIntervalSeconds := cfg.minScheduleIntervalSeconds
    defaultTimezone := timezone }

/-- Add a schedule for `resident`, checked: the zone exists, the time or expression reads and
    keeps to the minimum interval, and the resident has fewer than `maxSchedules` on. `now?` is
    the clock, for a test. -/
def addSchedule (resident : String) (req : ScheduleRequest) (createdBy : String)
    (limits : ScheduleLimits) (now? : Option Int := none) : IO (Except String Schedule) := do
  let tzName := req.timezone.getD limits.defaultTimezone
  let z ← match ← loadZone tzName with
    | .ok z => pure z
    | .error e => return .error e
  let now ← match now? with | some t => pure t | none => Usage.nowEpoch
  let (spec, first) ← match planSchedule req z now limits.minIntervalSeconds with
    | .ok p => pure p
    | .error e => return .error e
  let createdAt ← TaskStore.currentIso8601
  let row : Store.ResidentScheduleRow := {
    id := 0, resident, kind := req.kind, spec, timezone := z.name, prompt := req.prompt
    created_by := createdBy, created_at := createdAt, next_fire := some first, last_fired := none
    enabled := true, missed := req.missed }
  Store.transaction do
    let mine ← HasModel.fetch <| query% do
      let s ← from Store.ResidentScheduleRow
      guard s.resident = resident
      select s
    let on := (mine.filter (·.enabled)).size
    if on ≥ limits.maxSchedules then
      return .error s!"{resident} already has {on} schedules, the most it may \
(residents.max_schedules); unschedule one first"
    HasModel.insert row
    let after ← HasModel.fetch <| query% do
      let s ← from Store.ResidentScheduleRow
      guard s.resident = resident
      select s
    let known := mine.map (·.id)
    match after.toList.filter (fun r => !known.contains r.id) with
    | r :: _ => return .ok (ofRow r)
    | [] => return .error "the schedule could not be read back"

/-- Remove schedule `id` of `resident` — only `resident`'s: another resident's schedule with that
    id is not found. Answers whether there was one. -/
def removeSchedule (resident : String) (id : Nat) : IO Bool := do
  let n ← Store.run <| HasModel.delete (α := Store.ResidentScheduleRow)
    (.and (.eq (.var Store.ResidentScheduleRowIndex.resident .text) (.text resident))
          (.eq (.var Store.ResidentScheduleRowIndex.id .int) (.int (Int.ofNat id))))
  return n > 0

/-- Record what a firing made of schedule `id`. Conditional on it still being due at `due`, so an
    `unschedule` or a second loop in between is not undone. -/
private def recordFire (id : Nat) (due : Int) (plan : FirePlan) (fired : Option Int) : IO Unit := do
  let _ ← Store.run <| HasModel.update (α := Store.ResidentScheduleRow)
    { value
        | .next_fire  => some (match plan.next with | some t => .int t | none => .null .int)
        | .enabled    => some (if plan.enabled then .true else .false)
        | .last_fired => fired.map .int
        | _           => none
      condition := .and (.eq (.var Store.ResidentScheduleRowIndex.id .int) (.int (Int.ofNat id)))
        (.eq (.var Store.ResidentScheduleRowIndex.next_fire .int) (.int due)) }

/-- Drop the one-shots that fired more than `doneRetentionSeconds` ago. -/
private def purgeDone (now : Int) : IO Unit := do
  let rows ← Store.run <| HasModel.fetch <| query% do
    let s ← from Store.ResidentScheduleRow
    guard s.enabled = false
    select s
  let old := rows.filter fun r =>
    match r.last_fired with
    | some t => t < now - Int.ofNat doneRetentionSeconds
    | none => false
  unless old.isEmpty do
    let _ ← Store.run <| HasModel.delete (α := Store.ResidentScheduleRow)
      (.inList (.var Store.ResidentScheduleRowIndex.id .int) (old.toList.map (·.id)))

/-- One pass of the scheduler, at `now`: every enabled schedule of the residents in `residents`
    that is due is fired — into its resident's inbox, or folded into a delivery still waiting
    there, or dropped under `skip` — and moved on to its next run. Answers a line per schedule
    for the daemon's log. A resident not in `residents` (no longer configured, or residents are
    off) keeps its schedules as they are: they fire, late, once it is back. -/
def fireDue (residents : List String) (now : Int) : IO (Array String) := do
  let mut log : Array String := #[]
  let mut zones : List (String × Zone) := []
  for s in ← enabledSchedules do
    unless residents.contains s.resident do continue
    let some due := s.nextFire | continue
    if due > now then continue
    let z ← match zones.lookup s.timezone with
      | some z => pure z
      | none => match ← loadZone s.timezone with
        | .ok z => zones := (s.timezone, z) :: zones; pure z
        | .error e =>
          log := log.push s!"schedule {s.id} of {s.resident}: {e}; read in UTC"
          pure { Zone.utc with name := s.timezone }
    let cron := if s.kind == "cron" then (parseCron s.spec).toOption else none
    let pending := (← ready s.resident).any (isDeliveryOf s.id)
    let plan := planFire s cron z due now pending
    match plan.action with
    | .deliver late missedRuns =>
      let (eventId, payload) := scheduleItem s z due late missedRuns
      let item ← insert s.resident "schedule" eventId true payload
      recordFire s.id due plan (some now)
      let lateNote := (late.map fun l => s!", late by {humanSpan l}").getD ""
      log := log.push s!"schedule {s.id} of {s.resident} fired{lateNote}\
{match item with | some i => s!" (inbox item {i})" | none => " (already in the inbox)"}"
    | .coalesce =>
      recordFire s.id due plan none
      log := log.push s!"schedule {s.id} of {s.resident}: its last wake-up is still waiting in \
the inbox; not delivered again"
    | .skip =>
      recordFire s.id due plan none
      log := log.push s!"schedule {s.id} of {s.resident}: missed by {humanSpan (now - due)}; \
skipped (missed: skip)"
  purgeDone now
  return log

/-! ## The tools -/

/-- How the schedule list reads to the agent. -/
def renderSchedules (ss : Array Schedule) : String :=
  if ss.isEmpty then "Nothing is scheduled."
  else "\n".intercalate (ss.toList.map fun s =>
    let what := if s.kind == "cron" then s!"cron \"{s.spec}\" in {s.timezone}" else s!"once at {s.spec}"
    let next := match s.nextFire with
      | some t => s!", next {Usage.secsToIso8601 t}"
      | none => ""
    let last := match s.lastFired with
      | some t => s!", last fired {Usage.secsToIso8601 t}"
      | none => ""
    let state := if s.enabled then "" else s!" [{s.state}]"
    let missed := if s.missed == "skip" then ", missed runs skipped" else ""
    let prompt := oneLine s.prompt
    let prompt := if prompt.length > 80 then (prompt.take 77).toString ++ "..." else prompt
    s!"- {s.id}: {what}{next}{last}{missed}{state} — {prompt}")

/-- The sentence a new schedule is acknowledged with. -/
def describeNew (s : Schedule) : IO String := do
  let z ← match ← loadZone s.timezone with
    | .ok z => pure z
    | .error _ => pure Zone.utc
  let when := match s.nextFire with
    | some t => wallLabel z t
    | none => "never"
  let what := if s.kind == "cron" then s!"cron \"{s.spec}\" in {s.timezone}" else "once"
  return s!"Scheduled wake-up {s.id} ({what}); next {when}."

/-- One of a resident's schedule tools (`schedule`, `unschedule`, `list_schedules`), or the API
    routes that do the same. Answers the text the agent is shown, or why the call was refused. -/
def scheduleTool (resident : String) (limits : ScheduleLimits) (createdBy : String) (tool : String)
    (args : Json) : IO (Except String String) := do
  match tool with
  | "schedule" =>
    let req ← match parseScheduleArgs args with
      | .ok r => pure r
      | .error e => return .error e
    match ← addSchedule resident req createdBy limits with
    | .ok s => return .ok (← describeNew s)
    | .error e => return .error e
  | "unschedule" =>
    let id ← match parseScheduleId args with
      | .ok i => pure i
      | .error e => return .error e
    if ← removeSchedule resident id then return .ok s!"Schedule {id} removed."
    return .error s!"you have no schedule {id} (list_schedules shows yours)"
  | "list_schedules" => return .ok (renderSchedules (← listSchedules resident))
  | _ => return .error s!"unknown schedule tool {tool}"

end Orchestra.Resident
