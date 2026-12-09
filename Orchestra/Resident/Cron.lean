import Orchestra.Utils.TimeZone

/-!
# Cron expressions, in a time zone

The recurrence a resident's scheduled wake-up (`Orchestra.Resident.Schedule`) names: the five
fields of a crontab line — minute, hour, day of month, month, day of week — read the way cron reads
them, against the wall clock of a time zone (`Orchestra.TimeZone`).

* each field is `*`, a number, a range `a-b`, any of them with a step (`*/15`, `8-18/2`), or a
  comma-separated list of those; months and weekdays may be named (`jan`, `mon`), Sunday is `0`
  or `7`;
* `@hourly`, `@daily` (`@midnight`), `@weekly`, `@monthly`, `@yearly` (`@annually`);
* when both the day of the month and the day of the week are restricted, a day matching either
  matches (cron's own rule): `0 9 1 * mon` is the 1st of every month and every Monday.

Daylight-saving changes are taken as `Zone.fromWall` takes them: a time the clocks skip runs
just after the change, a time they repeat runs once.

Pure, so the DST cases are testable from a zone built out of its rule alone.
-/

namespace Orchestra.Resident

open Orchestra.TimeZone

/-- A parsed cron expression. Each set is ascending. -/
structure Cron where
  /-- As written, for display. -/
  text : String
  minutes : List Nat
  hours : List Nat
  doms : List Nat
  months : List Nat
  /-- 0–6, Sunday 0. -/
  dows : List Nat
  domRestricted : Bool
  dowRestricted : Bool
deriving Repr, Inhabited, BEq

private def monthNames : List String :=
  ["jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec"]

private def dayNames : List String := ["sun", "mon", "tue", "wed", "thu", "fri", "sat"]

/-- One value of a field: a number, or a name the field knows (`names[i]` is `i + nameBase`). -/
private def fieldValue (what : String) (names : List String) (nameBase : Nat) (s : String) :
    Except String Nat :=
  match s.toNat? with
  | some n => .ok n
  | none =>
    match names.idxOf? s.toLower with
    | some i => .ok (i + nameBase)
    | none => .error s!"'{s}' is not a {what}"

/-- One field: `*`, `n`, `a-b`, each with an optional `/step`, comma-separated. Answers the
    values, ascending, and whether the field was a bare `*` (or `*/1`)-like wildcard. -/
def parseField (what : String) (lo hi : Nat) (names : List String := []) (nameBase : Nat := 0)
    (s : String) : Except String (List Nat × Bool) := do
  if s.isEmpty then throw s!"the {what} field is empty"
  let mut vals : Array Nat := #[]
  for part in s.splitOn "," do
    let (range, step) ← match part.splitOn "/" with
      | [r] => pure (r, none)
      | [r, st] => match st.toNat? with
        | some n => if n == 0 then throw s!"a step of 0 in the {what} field" else pure (r, some n)
        | none => throw s!"'{st}' is not a step in the {what} field"
      | _ => throw s!"'{part}' has more than one '/' in the {what} field"
    let (a, b) ← if range == "*" then pure (lo, hi)
      else match range.splitOn "-" with
        | [x] =>
          let v ← fieldValue what names nameBase x
          -- `a/n` is `a-max/n`, as in cron.
          pure (v, if step.isSome then hi else v)
        | [x, y] => pure (← fieldValue what names nameBase x, ← fieldValue what names nameBase y)
        | _ => throw s!"'{range}' is not a range in the {what} field"
    if a < lo || b > hi then
      throw s!"'{part}' is out of range for the {what} field ({lo}-{hi})"
    if a > b then throw s!"'{part}' runs backwards in the {what} field"
    let st := step.getD 1
    let mut v := a
    while v ≤ b do
      vals := vals.push v
      v := v + st
  let sorted := (vals.qsort (· < ·)).toList.eraseDups
  return (sorted, s.startsWith "*")

/-- Read a cron expression. -/
def parseCron (s : String) : Except String Cron := do
  let text := s.trimAscii.toString
  let expanded := match text.toLower with
    | "@hourly" => "0 * * * *"
    | "@daily" | "@midnight" => "0 0 * * *"
    | "@weekly" => "0 0 * * 0"
    | "@monthly" => "0 0 1 * *"
    | "@yearly" | "@annually" => "0 0 1 1 *"
    | _ => text
  if expanded.startsWith "@" then
    throw s!"unknown cron shorthand '{text}' (@hourly, @daily, @weekly, @monthly, @yearly)"
  let fields := (expanded.splitOn " ").filter (!·.isEmpty) |>.flatMap (·.splitOn "\t")
    |>.filter (!·.isEmpty)
  let [mi, h, dom, mo, dow] := fields
    | throw s!"a cron expression has five fields (minute hour day-of-month month day-of-week), \
not {fields.length}: '{text}'"
  let (minutes, _) ← parseField "minute" 0 59 [] 0 mi
  let (hours, _) ← parseField "hour" 0 23 [] 0 h
  let (doms, domStar) ← parseField "day-of-month" 1 31 [] 0 dom
  let (months, _) ← parseField "month" 1 12 monthNames 1 mo
  let (dows7, dowStar) ← parseField "day-of-week" 0 7 dayNames 0 dow
  let dows := (dows7.map (· % 7)).toArray.qsort (· < ·) |>.toList.eraseDups
  return { text, minutes, hours, doms, months, dows,
           domRestricted := !domStar, dowRestricted := !dowStar }

/-- Whether the cron fires on day `days` (since 1970-01-01, local). -/
def Cron.matchesDay (c : Cron) (days : Int) : Bool :=
  let (_, m, d) := civilFromDays days
  if !c.months.contains m then false
  else
    let domOk := c.doms.contains d
    let dowOk := c.dows.contains (weekday days)
    if c.domRestricted && c.dowRestricted then domOk || dowOk
    else if c.domRestricted then domOk
    else if c.dowRestricted then dowOk
    else true

/-- How far ahead `nextFire` looks: eight years and a little, so `0 0 29 2 *` (every leap day) is
    found from any day. -/
def searchDays : Nat := 8 * 366 + 2

/-- The first instant strictly after `after` the cron fires at, in zone `z`, or `none` if it never
    does (`0 0 30 2 *`). -/
def Cron.nextFire (c : Cron) (z : Zone) (after : Int) : Option Int := Id.run do
  -- From the day before the local day `after` falls on: a time the clocks skipped yesterday
  -- evening could, in principle, land after it.
  let start := floorDiv (z.toWall after) 86400 - 1
  for i in [0:searchDays] do
    let day := start + i
    if !c.matchesDay day then continue
    let dayStart := day * 86400
    let steady := z.steadyOn dayStart
    let mut best : Option Int := none
    for h in c.hours do
      for m in c.minutes do
        let u := z.fromWall (dayStart + Int.ofNat (h * 3600 + m * 60))
        if u > after then
          best := some (match best with | some b => min b u | none => u)
      -- Times are increasing through a day the offset does not change on: the first is the one.
      if steady && best.isSome then return best
    if best.isSome then return best
  return none

/-- The next `n` fires after `after`. -/
def Cron.nextFires (c : Cron) (z : Zone) (after : Int) (n : Nat) : List Int := Id.run do
  let mut out : Array Int := #[]
  let mut t := after
  for _ in [0:n] do
    match c.nextFire z t with
    | some u => out := out.push u; t := u
    | none => break
  return out.toList

/-- The shortest gap between two consecutive fires among the next `n`, in seconds; `none` when
    fewer than two are found. What the minimum interval is checked against. -/
def Cron.shortestGap (c : Cron) (z : Zone) (after : Int) (n : Nat := 200) : Option Int :=
  let fs := c.nextFires z after n
  match fs with
  | [] | [_] => none
  | f :: rest => some ((rest.foldl (fun (acc : Int × Int) u => (min acc.1 (u - acc.2), u))
      ((rest.headD f) - f, f)).1)

/-- How many times the cron fired in `(from_, to_]`, counting at most `cap`. -/
def Cron.firesBetween (c : Cron) (z : Zone) (from_ to_ : Int) (cap : Nat := 1000) : Nat := Id.run do
  let mut n := 0
  let mut t := from_
  while n < cap do
    match c.nextFire z t with
    | some u => if u ≤ to_ then n := n + 1; t := u else break
    | none => break
  return n

end Orchestra.Resident
