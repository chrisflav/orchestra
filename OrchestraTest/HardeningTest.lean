import OrchestraTest.TestM
import Orchestra

open Orchestra
open Lean (Json)

/-!
# Credentials and untrusted strings at the edges

Database URLs in error messages, control characters in log lines, the dashboard's response
headers, and the `queue_task` ceiling under concurrent calls.
-/

namespace OrchestraTest.Hardening

/-! ## Database URLs -/

private def hidden (url : String) (secret : String := "s3cr%40t") : TestM Unit := do
  let r := Store.redactDatabaseUrl url
  TestM.assert (!(r.splitOn secret).length > 1 && !(r.splitOn "s3cr@t").length > 1)
    (msg := s!"the password is gone from {url}: {r}")

@[test]
def redactDatabaseUrl_coversEveryPasswordSpelling : Test := do
  hidden "postgresql://orchestra:s3cr%40t@db:5432/orchestra"
  hidden "postgres://orchestra:s3cr@t@db/orchestra" "s3cr@t"
  hidden "postgres://orchestra:s3cr?t/x@db/orchestra" "s3cr"
  hidden "postgres://orchestra:a/b?c@db/orchestra?sslpassword=s3cr%40t" "a/b"
  hidden "postgresql://db/x?application_name=a@b&password=s3cr%40t"
  hidden "postgresql://db:5432/x?application_name=a@b&password=s3cr%40t"
  hidden "postgresql://u:pw@db/x?options=a:b@c&password=s3cr%40t"
  hidden "postgresql://u:pw@db/x?options=a:b@c&password=s3cr%40t" "pw"
  hidden "postgresql://db/x?application_name=x:y@z&password=s3cr%40t"
  hidden "postgres://orchestra:1234/5@db/orchestra" "1234/5"
  hidden "postgresql://db/orchestra?user=o&password=s3cr%40t&sslmode=require"
  hidden "postgresql://db/orchestra?sslmode=require&pass%77ord=s3cr%40t"
  hidden "postgresql://db/orchestra?sslpassword=s3cr%40t"
  hidden "host=db user=o password=s3cr%40t dbname=orchestra"
  hidden "host=db password = 's3cr%40t' dbname=orchestra"
  hidden "host=db PASSWORD='s3cr%40t with \\' quote' dbname=x" "with"
  TestM.assertEqual (Store.redactDatabaseUrl "postgresql://o:pw@db:5432/x?sslmode=require")
    "postgresql://o:***@db:5432/x?sslmode=require" (msg := "the rest is left as it was")
  TestM.assertEqual (Store.redactDatabaseUrl "host=db password='a b' dbname=x")
    "host=db password=*** dbname=x"
  TestM.assertEqual (Store.redactDatabaseUrl "postgresql://db/x") "postgresql://db/x"
  TestM.assertEqual
    (Store.redactDatabaseUrl "postgresql://u:pw@db/x?options=a:b@c&password=s3cr")
    "postgresql://u:***@db/x?options=a:b@c&password=***"
    (msg := "an `@` in the query is not taken for the end of the user information")
  TestM.assertEqual
    (Store.redactDatabaseUrl "postgresql://db/x?application_name=x:y@z&password=s3cr")
    "postgresql://db/x?application_name=x:y@z&password=***"

/-! ## Log lines -/

@[test]
def escapeForLog_leavesNoControlCharacters : Test := do
  TestM.assertEqual (Utils.escapeForLog "a\nb\r\tc\x1b[31m") "a\\nb\\r\\tc\\u{1b}[31m"
  TestM.assertEqual (Utils.escapeForLog "line sep") "line\\u{2028}sep"
  TestM.assertEqual (Utils.escapeForLog "plain — ünïcode") "plain — ünïcode"

/-! ## Dashboard response headers -/

@[test]
def transportHeaders_hstsOnlyOverHttps : Test := do
  let names (secure https : Bool) := (Dashboard.transportHeaders secure https).map (·.1)
  TestM.assertEqual (names true true)
    ["Content-Security-Policy-Report-Only", "Strict-Transport-Security"]
  TestM.assertEqual (names true false) ["Content-Security-Policy-Report-Only"]
    (msg := "not over plain HTTP")
  TestM.assertEqual (names false true) ["Content-Security-Policy-Report-Only"]
    (msg := "not with --insecure-cookie")

/-! ## `queue_task`'s ceiling -/

/-- Many calls from one task at once: the count and the insert of each happen under one lock, so
    the ceiling holds. The hook stands in for `TaskRunner.enqueueTaskWith`, which counts, yields,
    and inserts. -/
@[test]
def queueTask_ceilingHoldsUnderConcurrentCalls : Test := do
  let queued ← IO.mkRef (0 : Nat)
  let enqueue : ResolvedSpawn → String → IO (Except String (String × String)) := fun r _ => do
    let n ← queued.get
    if n ≥ r.maxTasks then return .error "ceiling"
    IO.sleep 20
    queued.set (n + 1)
    return .ok (s!"e{n}", s!"#{n}")
  let env : QueueTaskTool.Env :=
    { spawnPolicy := some { maxTasks := 2 }, enqueueTask := some enqueue, taskId := some "t1" }
  let calls ← (List.range 8).mapM fun _ =>
    IO.asTask (QueueTaskTool.eval env (.ok { prompt := "go" }))
  for c in calls do discard <| IO.ofExcept c.get
  TestM.assertEqual (← queued.get) 2 (msg := "no more than max_tasks were queued")

end OrchestraTest.Hardening
