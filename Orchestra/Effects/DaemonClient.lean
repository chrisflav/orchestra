import Lean.Data.Json
import Orchestra.Effects.QueueStore
import Orchestra.Utils.UnixSocket

/-!
# The queue daemon's control socket, as a capability

`MonadDaemonClient m` is the right to hand the queue daemon a request over its control socket and
read its answer: what the dashboard does for every write that changes something live — queueing
an entry, cancelling or withdrawing one, starting, telling, interrupting and ending a session, a
resident's message, its pause, resume and reset, and its watches. The daemon may be another
container; the socket is what the two share. The `IO` instance is the round trip the dashboard's
`askDaemon` made inline before: connect to `Queue.socketFile`, send one line, read one line, close.
A test monad records the requests and answers what the test scripted, so the decisions around a
request — what is refused before it is sent, and what a refusal becomes — run without a daemon.
-/

open Lean (Json)

namespace Orchestra

/-- The daemon's control socket, beside its queue. -/
def Queue.socketFile : IO System.FilePath :=
  return (← Queue.queueDir) / "daemon.sock"

/-- Talking to the queue daemon. -/
class MonadDaemonClient (m : Type → Type) where
  /-- Send `request` as one line and read the daemon's one line back: the line, or why there is
      none (nothing listening, or the connection failing mid-request). What the line says, a
      refusal included, is the caller's to read. -/
  daemonRoundTrip : (request : Json) → m (Except String String)

export MonadDaemonClient (daemonRoundTrip)

private def daemonRoundTripIO (request : Json) : IO (Except String String) := do
  try
    let conn ← Orchestra.Utils.UnixSocket.Connection.connect (← Queue.socketFile)
    -- The round trip is its own `try` so that the descriptor is closed on the way out of a
    -- failure as well as a success. A daemon that dies mid-request throws here, and a handler
    -- that leaks a descriptor per attempt is a server that stops answering eventually.
    let answer : Except String String ← try
        conn.sendLine request.compress
        Except.ok <$> conn.recvLine
      catch e => pure (Except.error (toString e))
    conn.close
    pure answer
  catch e => pure (Except.error (toString e))

instance : MonadDaemonClient IO where
  daemonRoundTrip := daemonRoundTripIO

instance (priority := low) (m n) [MonadLift m n] [MonadDaemonClient m] : MonadDaemonClient n where
  daemonRoundTrip request := liftM (daemonRoundTrip request : m _)

end Orchestra
