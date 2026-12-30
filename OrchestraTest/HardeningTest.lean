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
  hidden "host=db\x0cpassword=s3cr%40t dbname=x"
  hidden "host=db\x0bpassword=s3cr%40t"
  hidden "postgresql://u:p@q/r@db/x" "p@q/r"
  hidden "postgresql://u:p@q?r@db/x" "p@q?r"
  hidden "postgresql://a/b:s3cr%40t@db/x"
  hidden "postgresql://db/x?password=a&b c;d" "a&b c;d"
  hidden "postgresql://db/x?password=s3cr@t" "s3cr@t"
  hidden "host=db password=ab://cd dbname=x" "ab://cd"
  hidden "password=ab://s3cr%40t host=db"
  hidden "host=db password=a\\ s3cr%40t dbname=x"
  hidden " postgresql://u:s3cr%40t@db/x"
  TestM.assertEqual (Store.redactDatabaseUrl "postgresql://o:pw@db:5432/x?sslmode=require")
    "postgresql://***@db:5432/x?sslmode=require" (msg := "the host and the rest are left as they were")
  TestM.assertEqual (Store.redactDatabaseUrl "host=db password='a b' dbname=x")
    "host=db password=*** dbname=x"
  TestM.assertEqual (Store.redactDatabaseUrl "host=db password=ab://cd dbname=x")
    "host=db password=*** dbname=x" (msg := "a `://` in a value does not make a URL")
  TestM.assertEqual (Store.redactDatabaseUrl "postgresql://db/x") "postgresql://db/x"
  TestM.assertEqual (Store.redactDatabaseUrl "postgresql://db/x?sslmode=require&password=s3cr")
    "postgresql://db/x?sslmode=require&password=***"
  TestM.assertEqual
    (Store.redactDatabaseUrl "postgresql://u:pw@db/x?options=a:b@c&password=s3cr")
    "postgresql://***@c&password=***"
    (msg := "everything up to the last `@` is hidden, wherever it is")
  TestM.assertEqual
    (Store.redactDatabaseUrl "postgresql://db/x?application_name=x:y@z&password=s3cr")
    "postgresql://***@z&password=***"
  TestM.assertEqual (Store.redactDatabaseUrl "postgresql://db/x?password=a@b&sslmode=x")
    "postgresql://***@***" (msg := "a password parameter running past the last `@`")

/-! ### Generated passwords

Passwords and user names drawn from the characters a careless connection string has — `@ : / ?
# & = ' " \`, spaces, percent-escapes and non-ASCII — embedded in every form libpq takes. Whatever
the redaction makes of the rest, the password itself is never in its output. -/

/-- The pieces a generated password or user name is made of. -/
private def pieces : Array String :=
  #["a", "b", "Z", "0", "9", "@", ":", "/", "?", "#", "&", "=", "'", "\"", "\\", " ", "\t",
    "%", "%40", "%3A", "%2F", "%25", "\x0b", "\x0c", "ü", "密", "😀", "-", ".", ";", "://", "pass", "x=y"]

/-- A linear congruential generator: the next state, and a number below `n` taken from it. -/
private def next (seed n : Nat) : Nat × Nat :=
  let s := (seed * 6364136223846793005 + 1442695040888963407) % 2 ^ 64
  (s, (s / 2 ^ 33) % n)

/-- A string of `4` to `12` pieces, and the state after it. -/
private def genString (seed : Nat) : String × Nat := Id.run do
  let (seed, len) := next seed 9
  let mut seed := seed
  let mut out := ""
  for _ in [0:len + 4] do
    let (s, i) := next seed pieces.size
    seed := s
    out := out ++ pieces[i]!
  return (out, seed)

/-- `s` percent-encoded as a URL's user information or query value would be. -/
private def uriEncode (s : String) : String :=
  s.toUTF8.foldl (init := "") fun acc b =>
    let c := Char.ofNat b.toNat
    if c.isAlphanum || c == '-' || c == '.' || c == '_' || c == '~' then acc.push c
    else
      let hex := "0123456789ABCDEF".toList.toArray
      acc.push '%' |>.push hex[b.toNat / 16]! |>.push hex[b.toNat % 16]!

/-- `s` as a quoted `key=value` value: `'…'`, with `\` and `'` escaped. -/
private def kwQuote (s : String) : String :=
  "'" ++ s.foldl (init := "") (fun acc c =>
    if c == '\\' || c == '\'' then acc.push '\\' |>.push c else acc.push c) ++ "'"

/-- `s` as an unquoted `key=value` value: spaces, `\` and `'` escaped with a backslash. -/
private def kwEscape (s : String) : String :=
  s.foldl (init := "") fun acc c =>
    if c.isWhitespace || c == '\\' || c == '\'' then acc.push '\\' |>.push c else acc.push c

/-- Every way a password `p` and a user name `u` are put into a connection string here, given a
    host and a URL query (`?…`, or empty). -/
private def forms (host query : String) (u p : String) : List String :=
  let amp := if query.isEmpty then "" else "&" ++ String.ofList (query.toList.drop 1)
  [ s!"postgresql://{u}:{p}@{host}/x{query}",
    s!"postgres://{uriEncode u}:{uriEncode p}@{host}/x{query}",
    s!"postgresql://{u}:{p}@{host}{query}",
    s!"postgresql://{host}/x?password={p}{amp}",
    s!"postgresql://{host}/x{query}{if query.isEmpty then "?" else "&"}password={uriEncode p}",
    s!"postgresql://{uriEncode u}@{host}/x?sslpassword={p}&sslmode=require",
    s!"postgresql://{u}:{p}@{host}/x?pass%77ord={p}{amp}",
    s!"host={host} user={kwQuote u} password={kwQuote p} dbname=x",
    s!"password={kwEscape p} host=db user={kwEscape u}",
    s!"host=db port=5432 PASSWORD = {kwQuote p} dbname=x",
    s!"dbname=x sslpassword={kwEscape p}" ]

@[test]
def redactDatabaseUrl_neverShowsAGeneratedPassword : Test := do
  let hosts := #["db", "db:5432", "[::1]", "[::1]:5432", "10.0.0.1:5432", "db.example.com"]
  let queries := #["", "?sslmode=require", "?application_name=a@b:c&sslmode=x",
    "?options=-c%20x=y@z:w", "?connect_timeout=3&target_session_attrs=any"]
  let contains (s t : String) := !t.isEmpty && (s.splitOn t).length > 1
  let mut seed := 20261220
  let mut checked := 0
  let mut leaks : Array String := #[]
  for _ in [0:300] do
    let (p, s) := genString seed
    let (u, s) := genString s
    let (s, h) := next s hosts.size
    let (s, q) := next s queries.size
    seed := s
    let shown := [p, uriEncode p, kwQuote p, kwEscape p]
    let without := forms hosts[h]! queries[q]! u ""
    for (url, base) in (forms hosts[h]! queries[q]! u p).zip without do
      -- A password the string holds anyway, without it, says nothing about the redaction.
      if shown.any (contains base) then continue
      checked := checked + 1
      let r := Store.redactDatabaseUrl url
      if shown.any (contains r) then leaks := leaks.push s!"{url} ↦ {r}"
  TestM.assert (checked > 2000) (msg := s!"enough strings were checked: {checked}")
  TestM.assert leaks.isEmpty
    (msg := s!"{leaks.size} passwords shown, among them: {leaks.toList.take 5}")

/-! ## The listener's own account -/

/-- A failed `GET /user` is asked again only after `tokenLoginRetryMs`, and reported once per
    token; a login once learnt is not asked again. -/
@[test]
def tokenLogin_warnsOnceAndBacksOff : Test := do
  let cache : GitHub.TokenLoginCache :=
    { logins := ← IO.mkRef [], failures := ← IO.mkRef [], warned := ← IO.mkRef [] }
  let clock ← IO.mkRef (1000 : Nat)
  let fetched ← IO.mkRef ([] : List String)
  let answer ← IO.mkRef (none : Option String)
  let warnings ← IO.mkRef (0 : Nat)
  let login (t : String) := GitHub.tokenLoginWith cache clock.get
    (fun t => do fetched.modify (· ++ [t]); answer.get) (fun _ => warnings.modify (· + 1)) t
  let retry := GitHub.tokenLoginRetryMs
  TestM.assertEqual (← login "pat") none
  TestM.assertEqual (← login "pat") none
  clock.modify (· + retry - 1)
  TestM.assertEqual (← login "pat") none
  TestM.assertEqual (← fetched.get) ["pat"] (msg := "not asked again within the back-off")
  TestM.assertEqual (← warnings.get) 1
  clock.modify (· + 1)
  TestM.assertEqual (← login "pat") none
  TestM.assertEqual (← fetched.get) ["pat", "pat"] (msg := "asked again after it")
  TestM.assertEqual (← warnings.get) 1 (msg := "and not reported again")
  TestM.assertEqual (← login "other") none
  TestM.assertEqual (← warnings.get) 2 (msg := "another token is reported on its own")
  answer.set (some "bot")
  clock.modify (· + retry)
  TestM.assertEqual (← login "pat") (some "bot")
  TestM.assertEqual (← login "pat") (some "bot")
  TestM.assertEqual (← fetched.get) ["pat", "pat", "other", "pat"]
    (msg := "a login learnt is remembered")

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
    ["Content-Security-Policy", "Strict-Transport-Security"]
  TestM.assertEqual (names true false) ["Content-Security-Policy"]
    (msg := "not over plain HTTP")
  TestM.assertEqual (names false true) ["Content-Security-Policy"]
    (msg := "not with --insecure-cookie")

/-- The policy is enforced, not reported, and allows no script or style written into a page:
    neither `'unsafe-inline'` nor `'unsafe-eval'`, and no source but the site. -/
@[test]
def contentSecurityPolicy_allowsNothingInlineAndNothingElsewhere : Test := do
  let directives := (Dashboard.contentSecurityPolicy.splitOn ";").map (·.trimAscii.toString)
  let directive (name : String) : Option String :=
    directives.find? (·.startsWith (name ++ " "))
  TestM.assertEqual (directive "script-src") (some "script-src 'self'")
  TestM.assertEqual (directive "style-src") (some "style-src 'self'")
  TestM.assertEqual (directive "default-src") (some "default-src 'self'")
  TestM.assertEqual (directive "object-src") (some "object-src 'none'")
  TestM.assertEqual (directive "frame-ancestors") (some "frame-ancestors 'none'")
  TestM.assert (!(Dashboard.contentSecurityPolicy.splitOn "unsafe").length > 1)
    (msg := Dashboard.contentSecurityPolicy)
  TestM.assert ((Dashboard.transportHeaders false false).any
      (· == ("Content-Security-Policy", Dashboard.contentSecurityPolicy)))
    (msg := "every response carries it, enforced")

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
