import Orchestra.Utils.TimeZone

/-!
# The host's zone database, as a capability

`MonadTimeZones m` is the right to read a time zone by name: what a resident's scheduled wake-ups
need to say "09:00 in Europe/Berlin". Its `IO` instance is `TimeZone.loadZone`, which reads the
host's TZif file and which `Resident.Schedule` called inline before; a test monad answers from a
list of zones it built with `Zone.ofPosix`, so a schedule's arithmetic does not depend on the host
having a zone database.
-/

namespace Orchestra

/-- Reading time zones. -/
class MonadTimeZones (m : Type → Type) where
  /-- The zone named `name` — `UTC`, or an IANA name such as `Europe/Berlin` — or why there is
      none. -/
  zoneNamed : (name : String) → m (Except String TimeZone.Zone)

export MonadTimeZones (zoneNamed)

instance : MonadTimeZones IO where
  zoneNamed name := TimeZone.loadZone name

instance (priority := low) (m n) [MonadLift m n] [MonadTimeZones m] : MonadTimeZones n where
  zoneNamed name := liftM (zoneNamed name : m _)

end Orchestra
