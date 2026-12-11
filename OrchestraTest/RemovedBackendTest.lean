import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson)
open Orchestra
open Orchestra.DaemonRequest (DaemonRequest)

/-!
# Removed backends

`opencode` was dropped (#63). A config that still names it is refused at load with a message
that says so, rather than run on claude — where an unknown backend name otherwise falls — or
failing on something unrelated.
-/

namespace OrchestraTest.RemovedBackend

private def removedMessage := "the opencode backend was removed; use claude, vibe, pi or agy"

@[test]
def aTaskNamingOpencodeIsRefusedAtLoad : Test := do
  let j := Json.mkObj [("prompt", "x"), ("backend", "opencode")]
  match (FromJson.fromJson? j : Except String Task) with
  | .ok _    => TestM.fail "a task naming the opencode backend was accepted"
  | .error e => TestM.assertEqual e removedMessage (msg := "the error names the removal")

@[test]
def theRemainingBackendsStillLoad : Test := do
  for b in ["claude", "vibe", "pi", "agy", "merger", "triage"] do
    let j := Json.mkObj [("prompt", "x"), ("backend", Json.str b)]
    match (FromJson.fromJson? j : Except String Task) with
    | .error e => TestM.fail s!"{b}: {e}"
    | .ok t    => TestM.assertEqual t.ioTask.backend (some b) (msg := s!"{b} is read")

@[test]
def anInteractiveSessionOnOpencodeIsRefused : Test := do
  let j := Json.mkObj [("type", "interactive_start"),
    ("spec", Json.mkObj [("backend", "opencode")])]
  match (FromJson.fromJson? j : Except String DaemonRequest) with
  | .ok _    => TestM.fail "an interactive session on opencode was accepted"
  | .error e => TestM.assertEqual e removedMessage (msg := "the error names the removal")

end OrchestraTest.RemovedBackend
