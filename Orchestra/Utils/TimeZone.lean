/-!
# Time zones, as the host's zone database describes them

What a resident's scheduled wake-ups (`Orchestra.Resident.Schedule`) need to say "09:00 in
Europe/Berlin": the zone's offset from UTC at any instant, past or future, and the way back from a
local wall-clock time to an instant — which is not a function, since a daylight-saving change
skips an hour (a wall time that never happens) and repeats one (a wall time that happens twice).

A zone is read from the host's TZif file (RFC 8536, `/usr/share/zoneinfo/<name>`): its list of
transitions, and — for the instants after the last of them — the POSIX `TZ` rule in its footer
(`CET-1CEST,M3.5.0,M10.5.0/3`). `Std.Time` reads the transitions but not the footer, and a "slim"
zone file has no transitions after the year its rules last changed, so on such a host every
future instant would read as whatever the last transition said: winter time forever. Hence a
reader of its own, and an evaluator for the rule.

Everything but `loadZone` is pure, so a test can build Europe/Berlin from its rule alone
(`Zone.ofPosix`) and does not depend on the host having a zone database.
-/

namespace Orchestra.TimeZone

/-! ## Civil dates -/

/-- `a / b` rounded towards negative infinity, for a positive `b`. -/
def floorDiv (a : Int) (b : Nat) : Int := Int.fdiv a b

/-- `a mod b` in `[0, b)`. -/
def floorMod (a : Int) (b : Nat) : Nat := (Int.fmod a b).toNat

/-- Days between 1970-01-01 and `y-m-d` (Howard Hinnant's `days_from_civil`), for any year. -/
def daysFromCivil (y : Int) (m d : Nat) : Int :=
  let y := if m ≤ 2 then y - 1 else y
  let era := floorDiv y 400
  let yoe : Int := y - era * 400
  let mp : Int := if m > 2 then m - 3 else m + 9
  let doy : Int := (153 * mp + 2) / 5 + d - 1
  let doe : Int := yoe * 365 + yoe / 4 - yoe / 100 + doy
  era * 146097 + doe - 719468

/-- The civil date `(year, month, day)` of a day count since 1970-01-01. -/
def civilFromDays (z : Int) : Int × Nat × Nat :=
  let z := z + 719468
  let era := floorDiv z 146097
  let doe : Int := z - era * 146097
  let yoe : Int := (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
  let y : Int := yoe + era * 400
  let doy : Int := doe - (365 * yoe + yoe / 4 - yoe / 100)
  let mp : Int := (5 * doy + 2) / 153
  let d : Int := doy - (153 * mp + 2) / 5 + 1
  let m : Int := if mp < 10 then mp + 3 else mp - 9
  (if m ≤ 2 then y + 1 else y, m.toNat, d.toNat)

/-- Day of the week of a day count, `0` for Sunday. 1970-01-01 was a Thursday. -/
def weekday (days : Int) : Nat := floorMod (days + 4) 7

def isLeap (y : Int) : Bool := (y % 4 == 0 && y % 100 != 0) || y % 400 == 0

def daysInMonth (y : Int) (m : Nat) : Nat :=
  match m with
  | 2 => if isLeap y then 29 else 28
  | 4 | 6 | 9 | 11 => 30
  | _ => 31

private def pad (n : Nat) (w : Nat := 2) : String :=
  let s := toString n
  String.ofList (List.replicate (w - s.length) '0') ++ s

/-- A wall-clock time in seconds since 1970-01-01T00:00 local, as `YYYY-MM-DD HH:MM`. -/
def formatWall (wall : Int) : String :=
  let (y, m, d) := civilFromDays (floorDiv wall 86400)
  let s := floorMod wall 86400
  s!"{pad y.toNat 4}-{pad m}-{pad d} {pad (s / 3600)}:{pad (s % 3600 / 60)}"

/-! ## POSIX `TZ` rules -/

/-- The day a rule changes on, as POSIX writes it. -/
inductive RuleDate where
  /-- `Jn`: day `n` of the year, 1–365, February 29 never counted. -/
  | julian (n : Nat)
  /-- `n`: day `n` of the year, 0–365, counting February 29. -/
  | zeroBased (n : Nat)
  /-- `Mm.w.d`: weekday `d` (0 Sunday) of week `w` (1–5, 5 the last) of month `m`. -/
  | monthWeekDay (m w d : Nat)
deriving Repr, BEq, Inhabited

/-- The day count (since 1970-01-01) a rule date falls on in year `y`. -/
def RuleDate.day (r : RuleDate) (y : Int) : Int :=
  let jan1 := daysFromCivil y 1 1
  match r with
  | .julian n => jan1 + (n - 1 : Int) + (if isLeap y && n ≥ 60 then 1 else 0)
  | .zeroBased n => jan1 + n
  | .monthWeekDay m w d =>
    let first := daysFromCivil y m 1
    let firstMatch := first + Int.ofNat ((d + 7 - weekday first) % 7)
    let candidate := firstMatch + Int.ofNat ((w - 1) * 7)
    let last := first + Int.ofNat (daysInMonth y m) - 1
    if candidate > last then candidate - 7 else candidate

/-- A POSIX `TZ` rule: a standard offset and, if the zone keeps daylight-saving time, the DST
    offset and when it starts and ends (each at a local time, seconds, which may be negative or
    past 24h). Offsets are seconds *east* of UTC, the opposite of how POSIX writes them. -/
structure PosixTz where
  stdOffset : Int
  dst : Option (Int × (RuleDate × Int) × (RuleDate × Int)) := none
deriving Repr, BEq, Inhabited

/-- The offset at instant `t` (epoch seconds). -/
def PosixTz.offsetAt (p : PosixTz) (t : Int) : Int :=
  match p.dst with
  | none => p.stdOffset
  | some (dstOff, (sd, st), (ed, et)) =>
    let y := (civilFromDays (floorDiv (t + p.stdOffset) 86400)).1
    -- The change to DST happens at a standard-time wall clock, the change back at a DST one.
    let start := sd.day y * 86400 + st - p.stdOffset
    let stop := ed.day y * 86400 + et - dstOff
    let inDst := if start < stop then start ≤ t && t < stop else !(stop ≤ t && t < start)
    if inDst then dstOff else p.stdOffset

private partial def takeWhileList (p : Char → Bool) : List Char → List Char × List Char
  | c :: cs => if p c then let (a, b) := takeWhileList p cs; (c :: a, b) else ([], c :: cs)
  | [] => ([], [])

/-- A zone abbreviation: `<…>` quoted, or three or more letters. -/
private def parseName (cs : List Char) : Option (List Char) :=
  match cs with
  | '<' :: rest =>
    let (_, after) := takeWhileList (· != '>') rest
    match after with
    | '>' :: r => some r
    | _ => none
  | _ =>
    let (name, rest) := takeWhileList Char.isAlpha cs
    if name.length ≥ 3 then some rest else none

private def parseNum (cs : List Char) : Option (Nat × List Char) :=
  let (ds, rest) := takeWhileList Char.isDigit cs
  if ds.isEmpty then none
  else some (ds.foldl (fun a c => a * 10 + (c.toNat - '0'.toNat)) 0, rest)

/-- `[+|-]hh[:mm[:ss]]`, in seconds, with its sign. -/
private def parseHms (cs : List Char) : Option (Int × List Char) := do
  let (neg, cs) := match cs with
    | '-' :: r => (true, r)
    | '+' :: r => (false, r)
    | r => (false, r)
  let (h, cs) ← parseNum cs
  let (m, cs) ← match cs with
    | ':' :: r => parseNum r
    | r => some (0, r)
  let (s, cs) ← match cs with
    | ':' :: r => parseNum r
    | r => some (0, r)
  let v : Int := Int.ofNat (h * 3600 + m * 60 + s)
  return (if neg then -v else v, cs)

private def parseRuleDate (cs : List Char) : Option (RuleDate × List Char) := do
  match cs with
  | 'J' :: r => let (n, r) ← parseNum r; return (.julian n, r)
  | 'M' :: r =>
    let (m, r) ← parseNum r
    let r ← match r with | '.' :: r => some r | _ => none
    let (w, r) ← parseNum r
    let r ← match r with | '.' :: r => some r | _ => none
    let (d, r) ← parseNum r
    guard (1 ≤ m && m ≤ 12 && 1 ≤ w && w ≤ 5 && d ≤ 6)
    return (.monthWeekDay m w d, r)
  | r => let (n, r) ← parseNum r; return (.zeroBased n, r)

/-- A rule date and its time (`/time`, default 02:00). -/
private def parseRulePart (cs : List Char) : Option ((RuleDate × Int) × List Char) := do
  let (d, r) ← parseRuleDate cs
  match r with
  | '/' :: r => let (t, r) ← parseHms r; return ((d, t), r)
  | r => return ((d, 7200), r)

/-- Read a POSIX `TZ` string, such as a TZif footer holds. -/
def parsePosixTz (s : String) : Option PosixTz := do
  let cs := s.trimAscii.toString.toList
  let cs ← parseName cs
  let (std, cs) ← parseHms cs
  let stdOffset := -std
  if cs.isEmpty then return { stdOffset }
  let cs ← parseName cs
  let (dstOffset, cs) ← match cs with
    | [] => some (stdOffset + 3600, [])
    | ',' :: r => some (stdOffset + 3600, ',' :: r)
    | r => do let (o, r) ← parseHms r; pure (-o, r)
  -- No rule: the US rule, which is what glibc assumes.
  let (start, stop, cs) ← match cs with
    | [] => some ((RuleDate.monthWeekDay 3 2 0, (7200 : Int)), (RuleDate.monthWeekDay 11 1 0, (7200 : Int)), [])
    | ',' :: r => do
      let (a, r) ← parseRulePart r
      let r ← match r with | ',' :: r => some r | _ => none
      let (b, r) ← parseRulePart r
      pure (a, b, r)
    | _ => none
  guard cs.isEmpty
  return { stdOffset, dst := some (dstOffset, start, stop) }

/-! ## Zones -/

/-- A zone: its offset before the first transition, the transitions (instant, offset from then
    on), ascending, and the rule for every instant after the last of them. -/
structure Zone where
  name : String
  initial : Int := 0
  transitions : Array (Int × Int) := #[]
  rule : Option PosixTz := none
deriving Repr, Inhabited

def Zone.utc : Zone := { name := "UTC" }

/-- A zone that is nothing but its POSIX rule: how a test spells Europe/Berlin
    (`CET-1CEST,M3.5.0,M10.5.0/3`) without a zone database. -/
def Zone.ofPosix (name rule : String) : Option Zone := do
  let r ← parsePosixTz rule
  return { name, initial := r.stdOffset, rule := some r }

/-- The index of the last transition at or before `t`, if any. -/
private def lastAtOrBefore (ts : Array (Int × Int)) (t : Int) : Option Nat := Id.run do
  if ts.isEmpty || t < ts[0]!.1 then return none
  let mut lo := 0
  let mut hi := ts.size - 1
  -- invariant: ts[lo].1 ≤ t, and every index above hi is past t
  while lo < hi do
    let mid := (lo + hi + 1) / 2
    if ts[mid]!.1 ≤ t then lo := mid else hi := mid - 1
  return some lo

/-- The zone's offset from UTC at instant `t`, seconds east. -/
def Zone.offsetAt (z : Zone) (t : Int) : Int :=
  match lastAtOrBefore z.transitions t with
  | none =>
    if z.transitions.isEmpty then (z.rule.map (·.offsetAt t)).getD z.initial else z.initial
  | some i =>
    if i + 1 == z.transitions.size then
      match z.rule with
      | some r => r.offsetAt t
      | none => z.transitions[i]!.2
    else z.transitions[i]!.2

/-- The wall-clock time at instant `t`, in seconds since 1970-01-01T00:00 local. -/
def Zone.toWall (z : Zone) (t : Int) : Int := t + z.offsetAt t

/-- The instant a wall-clock time stands for. A time that happens twice (the hour repeated when
    the clocks go back) is its first occurrence; a time that never happens (the hour skipped when
    they go forward) is read with the offset from before the change, which puts it as far past the
    change as it was past its start: 02:30 on the night Berlin moves from 02:00 to 03:00 is 03:30.
    So nothing scheduled in the gap is lost, and nothing in the repeated hour runs twice. -/
def Zone.fromWall (z : Zone) (wall : Int) : Int :=
  let oa := z.offsetAt (wall - 86400)
  let ob := z.offsetAt (wall + 86400)
  let c1 := wall - oa
  let c2 := wall - ob
  let v1 := z.offsetAt c1 == oa
  let v2 := z.offsetAt c2 == ob
  if v1 && v2 then min c1 c2
  else if v1 then c1
  else if v2 then c2
  else c1

/-- Whether the offset is the same all through the local day starting at wall time `dayStart`. -/
def Zone.steadyOn (z : Zone) (dayStart : Int) : Bool :=
  z.offsetAt (dayStart - 2 * 86400) == z.offsetAt (dayStart + 2 * 86400) &&
  z.offsetAt (dayStart - 2 * 86400) == z.offsetAt dayStart

/-! ## TZif -/

private def be (b : ByteArray) (off len : Nat) : Option Nat := do
  guard (off + len ≤ b.size)
  let mut v := 0
  for i in [0:len] do
    v := v * 256 + (b.get! (off + i)).toNat
  return v

private def signed (v bits : Nat) : Int :=
  if v ≥ 2 ^ (bits - 1) then (v : Int) - (2 ^ bits : Nat) else v

/-- Read a TZif file (RFC 8536): its transitions and footer rule. A version 2+ file is read from
    its 64-bit block, a version 1 file from its only one. -/
def parseTzif (name : String) (b : ByteArray) : Except String Zone := do
  let header (off : Nat) : Option (Nat × Nat × Nat × Nat × Nat × Nat × Nat) := do
    guard (off + 44 ≤ b.size)
    guard (b.extract off (off + 4) == "TZif".toUTF8)
    let ver := (b.get! (off + 4)).toNat
    return (ver, ← be b (off + 20) 4, ← be b (off + 24) 4, ← be b (off + 28) 4,
      ← be b (off + 32) 4, ← be b (off + 36) 4, ← be b (off + 40) 4)
  let some (ver, isut, isstd, leap, timecnt, typecnt, charcnt) := header 0
    | throw s!"{name}: not a TZif file"
  let v1size := timecnt * 5 + typecnt * 6 + charcnt + leap * 8 + isstd + isut
  let (off, tsize, counts) ←
    if ver == 0 then pure (44, 4, (isut, isstd, leap, timecnt, typecnt, charcnt))
    else
      let some (_, isut, isstd, leap, timecnt, typecnt, charcnt) := header (44 + v1size)
        | throw s!"{name}: a truncated TZif file"
      pure (44 + v1size + 44, 8, (isut, isstd, leap, timecnt, typecnt, charcnt))
  let (isut, isstd, leap, timecnt, typecnt, charcnt) := counts
  let types ← (List.range typecnt).toArray.mapM fun i => do
    let some u := be b (off + timecnt * (tsize + 1) + i * 6) 4
      | throw s!"{name}: a truncated TZif file"
    pure (signed u 32)
  if types.isEmpty then throw s!"{name}: a TZif file with no time types"
  let mut transitions : Array (Int × Int) := #[]
  for i in [0:timecnt] do
    let some t := be b (off + i * tsize) tsize | throw s!"{name}: a truncated TZif file"
    let some idx := be b (off + timecnt * tsize + i) 1 | throw s!"{name}: a truncated TZif file"
    let some o := types[idx]? | throw s!"{name}: a transition to time type {idx}, which is not there"
    transitions := transitions.push (signed t (tsize * 8), o)
  let dataEnd := off + timecnt * (tsize + 1) + typecnt * 6 + charcnt + leap * (tsize + 4) +
    isstd + isut
  let rule : Option PosixTz :=
    if ver == 0 || dataEnd + 1 ≥ b.size then none
    else
      let footer := String.fromUTF8? (b.extract (dataEnd + 1) b.size) |>.getD ""
      let footer := (footer.splitOn "\n").headD ""
      if footer.isEmpty then none else parsePosixTz footer
  return { name, initial := types[0]!, transitions, rule }

/-- Whether `name` reads as a zone name and nothing else: letters, digits, `_`, `+`, `-`, and `/`
    between parts, never `..` — it becomes a path. -/
def validZoneName (name : String) : Bool :=
  !name.isEmpty && name.length ≤ 64 && !name.startsWith "/" && !name.endsWith "/" &&
  name.all (fun c => c.isAlphanum || c == '_' || c == '+' || c == '-' || c == '/') &&
  !((name.splitOn "/").any fun p => p.isEmpty || p == "." || p == "..")

/-- Where hosts keep their zone database: `$TZDIR` first, then the usual places (NixOS keeps it
    under `/etc/zoneinfo`). -/
def zoneDirs : IO (List System.FilePath) := do
  let fromEnv := (← IO.getEnv "TZDIR").toList.filter (!·.isEmpty) |>.map System.FilePath.mk
  return fromEnv ++ (["/usr/share/zoneinfo", "/etc/zoneinfo", "/usr/lib/zoneinfo",
    "/usr/share/lib/zoneinfo"].map System.FilePath.mk)

/-- The zone named `name` — `UTC`, or an IANA name such as `Europe/Berlin` the host's zone
    database has — or why there is none. -/
def loadZone (name : String) : IO (Except String Zone) := do
  let name := name.trimAscii.toString
  if name == "UTC" || name == "Etc/UTC" || name == "Z" then return .ok { Zone.utc with name }
  unless validZoneName name do
    return .error s!"'{name}' is not a time zone name (an IANA name such as Europe/Berlin, or UTC)"
  for dir in ← zoneDirs do
    let path := dir / name
    if ← path.isDir then continue
    if ← path.pathExists then
      let bytes ← try IO.FS.readBinFile path catch e => return .error s!"{name}: {e}"
      return parseTzif name bytes
  return .error s!"unknown time zone '{name}' (an IANA name such as Europe/Berlin, or UTC)"

end Orchestra.TimeZone
