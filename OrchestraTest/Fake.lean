import Orchestra.Effects

/-!
# A fake world for code written against the capability classes

`Fake.M` is a pure monad — `EStateM` over a `Fake.World` — with an instance of every class in
`Orchestra.Effects`. A function generic in its monad runs here exactly as it runs in `IO`, except
that the clock is a field, the store is two arrays, the probe answers from a script and records
what it was sent, and a logged line is kept rather than printed. Nothing here touches the
network, the database or the real time, so a test built on it needs no `withTempData`, cannot
flake on timing, and can reach states (a 429 with a given `retry-after`, a clock five minutes on,
a history write that fails) the `IO` instances give no handle on. See `docs/effects.md`.

`EStateM` rather than `StateT` over `Except`: a thrown error keeps the state it was thrown in, as a
write made in `IO` before a later failure stays made. A caught failure therefore still shows
in `log` and `probeCalls`.

The fake is deliberately dumb. It implements what the class documents and nothing it does not,
so a test that passes here and fails against PostgreSQL points at a gap in the class's contract,
which is the thing to fix.
-/

namespace Orchestra.Fake

/-- What the fake probe answers to the next request. -/
inductive ProbeAnswer where
  /-- A response arrived, with this status, these headers and this body. -/
  | respond (status : Nat) (headers : Array (String × String) := #[]) (body : String := "")
  /-- No response arrived: the request throws, as `curl` failing to connect does. -/
  | fail (message : String)

/-- One request the fake probe was sent. -/
structure ProbeCall where
  url : String
  token : String
  body : String
  extraHeaders : Array String

/-- Everything the effects can see or change. -/
structure World where
  /-- The wall clock, in epoch seconds. -/
  epoch : Int := 0
  /-- How many times `epochNanos` has been read; added to it so successive reads are distinct
      even when `epoch` has not moved, as successive reads of a real nanosecond clock are. -/
  nanoReads : Nat := 0
  /-- Every line logged, oldest first. -/
  log : Array String := #[]
  /-- The `usage_source` table. -/
  usageSources : Array Store.UsageSourceRow := #[]
  /-- The `usage_window` table, in id order. -/
  usageWindows : Array Store.UsageWindowRow := #[]
  /-- The id the next inserted `usage_window` row takes. -/
  nextWindowId : Int := 1
  /-- When set, every `usage_window` write fails with this message and changes nothing. -/
  failWindowWrites : Option String := none
  /-- The probe's answers, consumed one per request. A request with none left throws. -/
  probeAnswers : List ProbeAnswer := []
  /-- Every probe request made, oldest first. -/
  probeCalls : Array ProbeCall := #[]

/-- The fake monad. -/
abbrev M := EStateM IO.Error World

/-- Run `x` in `w`: its result, or the error it ended on, and the world it left. -/
def run (x : M α) (w : World) : Except IO.Error α × World :=
  match x.run w with
  | .ok a w'    => (.ok a, w')
  | .error e w' => (.error e, w')

/-- Move the clock on by `secs` seconds. -/
def advance (secs : Int) : M Unit :=
  modify fun w => { w with epoch := w.epoch + secs }

instance : MonadClock M where
  epochSecs  := return (← get).epoch
  epochNanos := modifyGet fun w =>
    (w.epoch * 1000000000 + w.nanoReads, { w with nanoReads := w.nanoReads + 1 })

instance : MonadLogger M where
  logLine line := modify fun w => { w with log := w.log.push line }

instance : MonadUsageProbe M where
  postProbe url token body extraHeaders := do
    modify fun w => { w with probeCalls := w.probeCalls.push { url, token, body, extraHeaders } }
    match (← get).probeAnswers with
    | [] => throw (IO.userError s!"fake probe: no answer scripted for {url}")
    | a :: rest =>
      modify fun w => { w with probeAnswers := rest }
      match a with
      | .respond status headers body => return (status, headers, body)
      | .fail msg                    => throw (IO.userError msg)

private def windowId (r : Store.UsageWindowRow) : Int := r.id

private def ofSource (backend label : String) (r : Store.UsageWindowRow) : Bool :=
  r.backend == backend && r.label == label

/-- Append `rows` to the window table, numbering them from `nextWindowId`. -/
private def insertWindows (rows : Array Store.UsageWindowRow) : M Unit :=
  modify fun w => Id.run do
    let mut w := w
    for r in rows do
      w := { w with usageWindows := w.usageWindows.push { r with id := w.nextWindowId }
                    nextWindowId := w.nextWindowId + 1 }
    return w

private def failIfAsked : M Unit := do
  if let some msg := (← get).failWindowWrites then throw (IO.userError msg)

instance : MonadUsageStore M where
  usageSourceRow backend label :=
    return (← get).usageSources.find? fun r => r.backend == backend && r.label == label
  saveUsageSourceRow row := modify fun w =>
    let others := w.usageSources.filter fun r => !(r.backend == row.backend && r.label == row.label)
    { w with usageSources := others.push row }
  usageWindowRows backend label :=
    return (← get).usageWindows.filter (ofSource backend label)
  writeUsageWindowRows drop change add := do
    failIfAsked
    modify fun w =>
      let kept := w.usageWindows.filter fun r => !drop.contains (windowId r)
      let updated := kept.map fun r =>
        match change.find? (windowId · == windowId r) with
        | none   => r
        | some c => { r with reset_epoch := c.reset_epoch, last_epoch := c.last_epoch
                             peak_percent := c.peak_percent, last_percent := c.last_percent
                             samples := c.samples }
      { w with usageWindows := updated }
    insertWindows add
  replaceUsageWindowRows backend label rows := do
    failIfAsked
    modify fun w => { w with usageWindows := w.usageWindows.filter (!ofSource backend label ·) }
    insertWindows rows

end Orchestra.Fake
