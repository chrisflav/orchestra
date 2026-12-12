import Std.Time

/-!
# The wall clock, as a capability

`MonadClock m` is what a function needs to ask what time it is, and to wait for a later one. In
`IO` it is `Std.Time.Timestamp.now` and `IO.sleep`, which is what every caller used before the
class existed; a test monad answers from a field it controls and moves it on instead of waiting, so
code that decides "has this backoff passed yet", or retries after a pause, runs at any instant
without sleeping. See `docs/effects.md`.

Only the wall clock is here. The monotonic clock (`IO.monoNanosNow`) measures durations inside one
process and has no test that needs to fake it yet; it joins this class when one does.
-/

namespace Orchestra

/-- Reading the wall clock, and waiting. -/
class MonadClock (m : Type → Type) where
  /-- Seconds since the Unix epoch. -/
  epochSecs : m Int
  /-- Nanoseconds since the Unix epoch. For ordering events that can share a second; the value
      is not promised to be more precise than the platform clock. -/
  epochNanos : m Int
  /-- Wait `ms` milliseconds before going on. -/
  sleepMs : (ms : Nat) → m Unit

export MonadClock (epochSecs epochNanos sleepMs)

instance : MonadClock IO where
  epochSecs  := return (← Std.Time.Timestamp.now).toSecondsSinceUnixEpoch.val
  epochNanos := return (← Std.Time.Timestamp.now).toNanosecondsSinceUnixEpoch.val
  sleepMs ms := IO.sleep (UInt32.ofNat ms)

/-- Through any monad that `IO` (or another clock) lifts into — a `ReaderT` over `IO`, the test
    monad — the clock is the one underneath. Lean's own `MonadEnv` and `MonadLog` lift the same
    way. -/
instance (priority := low) (m n) [MonadLift m n] [MonadClock m] : MonadClock n where
  epochSecs  := liftM (epochSecs : m Int)
  epochNanos := liftM (epochNanos : m Int)
  sleepMs ms := liftM (sleepMs ms : m Unit)

end Orchestra
