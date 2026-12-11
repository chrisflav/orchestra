/-!
# Diagnostic lines, as a capability

`MonadLogger m` is what a function needs to report something to whoever operates orchestra: a
row that would not parse, a poll that failed, a history write that did not go through. In `IO`
a line goes to standard error — the daemon's log file, a terminal for `orchestra run` — exactly as
the `IO.eprintln` it replaces did. A test monad keeps the lines, so a test can assert that a
failure was reported rather than only that it was survived. See `docs/effects.md`.

Named `MonadLogger` rather than `MonadLog` so that it cannot collide with `Lean.MonadLog` in the
many modules that `open Lean`.
-/

namespace Orchestra

/-- Writing one diagnostic line to the operator's log. -/
class MonadLogger (m : Type → Type) where
  /-- Report `line`. The line carries its own prefix (`[usage] …`); no newline is needed. -/
  logLine : String → m Unit

export MonadLogger (logLine)

instance : MonadLogger IO where
  logLine := IO.eprintln

instance (priority := low) (m n) [MonadLift m n] [MonadLogger m] : MonadLogger n where
  logLine line := liftM (logLine line : m Unit)

end Orchestra
