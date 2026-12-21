import Db
import Db.Postgres
import Orchestra.Store.Schema

/-!
# Getting at the database

One PostgreSQL database, and one way in: `Store.run`, which opens a connection, runs the
computation and closes it again.

**A connection per call, not a shared one.** The daemon runs its workers, the reaper, the
listeners and the HTTP server on separate threads, and one connection shared between them would
let their transactions interleave — a `withTransaction` on one thread would wrap whatever another
thread happened to be doing at the time. So each `run` holds a connection of its own for as long
as it runs, and nobody else touches it meanwhile.

**Kept, between calls.** Opening one is a TCP handshake, a SCRAM authentication and the
`SET`s below: several milliseconds, against well under one for the query it was opened for. That
was small while the busiest caller was a listener tick; it stopped being small once the dashboard
read every listener's state, every resident's inbox and spend, and every source's usage on each
render of a page, and re-rendered every open page every two seconds. The listeners page alone
opened fifty connections a render. So a connection a `run` is done with goes back to a small pool
(`maxIdle`) instead of being closed, and the next `run` takes it — exclusively, as before. Only a
connection that is still healthy and outside any transaction goes back; anything else is closed.
A pooled connection is pinged before it is handed out, so one the server dropped while it sat
idle is replaced rather than failing the caller's first statement. Nothing here leaves session
state behind beyond the `SET`s every connection is given anyway.

**Where the server is.** `ORCHESTRA_DATABASE_URL`, or `setUrlOverride` for tests. There is no
default and no fallback: a wrong guess would silently write the records of a live install into
whatever database happened to answer, and there is no longer a file on disk whose absence would
make the mistake obvious. Absent, every command that touches a record fails with the name of the
variable to set, and every command that does not still works.

**The bounds a wedged query runs into.** `lock_timeout` and `statement_timeout`, set on each
connection because they are per-session settings and each call brings its own session. This is
the half of the move away from SQLite that was actually wanted: a `busy_timeout` could bound a
writer waiting for a lock and nothing else, so a statement that had *acquired* its locks and then
ran forever was unbounded and invisible. These bound both, and `pg_stat_activity` on the server
says which statement is in which state while it is happening rather than afterwards.

`idle_in_transaction_session_timeout` is the backstop under those two: `run` opens and closes a
connection around each computation, so a transaction cannot ordinarily outlive its caller — but a
caller that blocks between statements is exactly the failure this deployment has had, and this is
what stops such a caller from holding a row lock against every other process indefinitely.

**The schema, once per URL per process.** The first `run` against a given URL applies the declared
migrations. Remembered per URL rather than globally because `setUrlOverride` moves the database: a
test that switches to a fresh schema gets a fresh set of migrations applied, and production pays
for it once.

**Two processes migrating at the same time.** The library writes the migration's record first,
inside the migration's own transaction and under the primary key of the tracking table, so the
loser of that race does not apply a step twice — it blocks on the uncommitted row until the winner
commits and then fails with a unique-violation, or finds the row already there. That failure is
the daemon's first `Store.run`, after it has already written its pid file, so it is not one to let
escape: `ensureSchema` catches it and migrates once more. The second pass finds the migration
recorded and does nothing. A failure that is not the race fails the same way the second time, and
that one is rethrown.

This is also why the two containers can start simultaneously. Under SQLite the loser of that race
got `database is locked` as soon as the winner's transaction outlasted the busy timeout, because
the whole file was the unit of contention; here the unit is the row, and waiting for it is what
the loser is supposed to do.
-/

namespace Orchestra.Store

/-- The URL this process was told to use, overriding the environment.

    Set by tests, which give each case a schema of its own rather than a database of its own —
    see `OrchestraTest.TestM.withTempData`. Nothing in production sets it. -/
private initialize urlOverride : IO.Ref (Option String) ← IO.mkRef none

/-- Point the store at `u`, or back at the environment with `none`. Returns nothing: the caller
    that has to restore the previous value reads it with `getUrlOverride` first. -/
def setUrlOverride (u : Option String) : IO Unit :=
  urlOverride.set u

/-- What `setUrlOverride` was last given, so a nested override can put it back. -/
def getUrlOverride : IO (Option String) :=
  urlOverride.get

/-- Where the database is: the override if one is set, otherwise `ORCHESTRA_DATABASE_URL`.

    Throws rather than defaulting. See the module docs — a default here would be a silent write
    into the wrong database, and unlike a missing file there is nothing on disk to notice. -/
def url : IO String := do
  if let some u ← urlOverride.get then return u
  match ← IO.getEnv "ORCHESTRA_DATABASE_URL" with
  | some u => return u
  | none =>
    throw <| IO.userError
      "ORCHESTRA_DATABASE_URL is not set, and orchestra keeps its records in PostgreSQL. \
       Set it to a libpq connection string — postgresql://user:password@host/database — for \
       the database this install's daemon, dashboard and CLI all share."

/-- How long a statement may wait for a lock before giving up, in milliseconds.

    Generous, because the thing most worth waiting for is another process's migration or the
    one-time import of the JSON stores, both of which are a single transaction over every record
    there is. Ten seconds was the SQLite busy timeout and was *shorter than the import it had to
    outlast*, which is how two containers starting together each ended up reporting that the
    other had the database locked. -/
private def lockTimeoutMs : Nat := 60000

/-- How long a single statement may run before the server cancels it, in milliseconds.

    Above anything this schema asks for — the largest query here pages a few hundred rows out of
    a table of a few thousand — and far enough above it that reaching this bound means something
    is wrong rather than something is big. -/
private def statementTimeoutMs : Nat := 120000

/-- How long a session may sit inside an open transaction doing nothing, in milliseconds.

    The backstop described in the module docs: not a bound on work, a bound on a caller that has
    stopped doing any. -/
private def idleInTransactionTimeoutMs : Nat := 120000

/-- `s` with each `%XX` escape decoded, for comparing a parameter's name. Bytes, not UTF-8:
    a name worth matching is ASCII. -/
private def percentDecode (s : String) : String := Id.run do
  let hex (c : Char) : Option Nat :=
    if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat)
    else if 'a' ≤ c.toLower && c.toLower ≤ 'f' then some (c.toLower.toNat - 'a'.toNat + 10)
    else none
  let cs := s.toList.toArray
  let mut out := ""
  let mut i := 0
  while i < cs.size do
    if cs[i]! == '%' && i + 2 < cs.size then
      match hex cs[i+1]!, hex cs[i+2]! with
      | some a, some b => out := out.push (Char.ofNat (a * 16 + b)); i := i + 3; continue
      | _, _ => pure ()
    out := out.push cs[i]!
    i := i + 1
  return out

/-- Whether a connection parameter's name may hold a password: it contains `pass` (`password`,
    `sslpassword`, and `passfile`, which is only a path but costs nothing to hide), however it
    is cased or percent-encoded. -/
private def namesPassword (key : String) : Bool :=
  ((percentDecode key).toLower.splitOn "pass").length > 1

/-- Whether `s` is a URL scheme: a letter, then letters, digits, `+`, `-` or `.`. -/
private def isScheme (s : String) : Bool :=
  match s.toList with
  | c :: cs => c.isAlpha && cs.all fun c => c.isAlphanum || c == '+' || c == '-' || c == '.'
  | [] => false

/-- What libpq's `isspace` separates keyword/value pairs with: Lean's whitespace plus `\v` and `\f`. -/
private def isLibpqSpace (c : Char) : Bool :=
  c.isWhitespace || c == '\x0b' || c == '\x0c'

/-- A database URL or connection string with every password in it replaced by `***`, for a
    message that may reach a log.

    Conservative by construction rather than by parsing: what may be a password is hidden even
    where libpq would read it otherwise, and the message loses whatever is hidden with it. A
    URL that says something odd is not one worth reproducing exactly; a password in a log is.

    - A URL (`scheme://…`): everything from the `://` to the last `@` anywhere in it is `***`,
      the user name with the password, since an unencoded `@`, `:`, `/` or `?` in either is what
      a careless URL has; the host and path go with it when the last `@` is in the query. In
      what is left, the first parameter whose name contains `pass` (`namesPassword`) has its
      value and everything after it hidden, a name being whatever runs up to its `=` from the
      last `?`, `&`, `;`, `=` or space — so a value with an unencoded `&` in it is hidden whole.
      If such a parameter begins before the last `@`, its value may run past it, and the rest is
      hidden too.
    - Anything else is the `key=value` form, `host=h password=secret` or
      `password = 'it\'s quoted'`, even with a `://` in a value: every value whose key contains
      `pass` becomes `***`, a quoted one up to its closing quote, an unquoted one up to the
      first unescaped space.

    Pure, so that each of them is tested. -/
def redactDatabaseUrl (s : String) : String :=
  let lead := String.ofList (s.toList.takeWhile isLibpqSpace)
  let body := String.ofList (s.toList.dropWhile isLibpqSpace)
  match body.splitOn "://" with
  | scheme :: restParts@(_ :: _) =>
    if isScheme scheme then s!"{lead}{scheme}://{redactRest ("://".intercalate restParts)}"
    else redactKeywordValue s
  | _ => redactKeywordValue s
where
  /-- Where the value of the first password-named parameter in `s` begins: just after its `=`. -/
  passwordValueStart (s : String) : Option Nat := Id.run do
    let cs := s.toList.toArray
    let sep (c : Char) := c == '?' || c == '&' || c == ';' || c == '=' || isLibpqSpace c
    for i in [0:cs.size] do
      if cs[i]! == '=' then
        let mut j := i
        while j > 0 && !sep cs[j-1]! do j := j - 1
        if namesPassword (String.ofList (cs.extract j i).toList) then return some (i + 1)
    return none
  /-- `s` with the value of its first password-named parameter, and all after it, as `***`. -/
  redactParams (s : String) : String :=
    match passwordValueStart s with
    | some i => String.ofList (s.toList.take i) ++ "***"
    | none => s
  /-- What follows a URL's `://`. -/
  redactRest (rest : String) : String :=
    match rest.splitOn "@" with
    | ats@(_ :: _ :: _) =>
      if (passwordValueStart ("@".intercalate ats.dropLast)).isSome then "***@***"
      else s!"***@{redactParams ats.getLast!}"
    | _ => redactParams rest
  /-- The `key=value` form: every value whose key names a password becomes `***`. -/
  redactKeywordValue (s : String) : String := Id.run do
    let cs := s.toList.toArray
    let mut out := ""
    let mut i := 0
    while i < cs.size do
      -- A key: a run of non-space, non-`=` characters.
      if (isLibpqSpace cs[i]!) then
        out := out.push cs[i]!; i := i + 1; continue
      let mut key := ""
      while i < cs.size && !(isLibpqSpace cs[i]!) && cs[i]! != '=' do
        key := key.push cs[i]!; i := i + 1
      out := out ++ key
      -- Spaces, then `=`, then spaces.
      let mut j := i
      while j < cs.size && (isLibpqSpace cs[j]!) do j := j + 1
      unless j < cs.size && cs[j]! == '=' do continue
      out := out ++ String.ofList (cs.extract i (j + 1)).toList
      j := j + 1
      let mut k := j
      while k < cs.size && (isLibpqSpace cs[k]!) do k := k + 1
      out := out ++ String.ofList (cs.extract j k).toList
      -- The value: quoted, with `\'` and `''` inside, or up to the next unescaped space. A
      -- backslash escapes the character after it in both, as it does for libpq.
      let mut value := ""
      if k < cs.size && cs[k]! == '\'' then
        value := value.push '\''
        k := k + 1
        while k < cs.size do
          let c := cs[k]!
          if c == '\\' && k + 1 < cs.size then
            value := value.push c |>.push cs[k+1]!; k := k + 2; continue
          value := value.push c
          k := k + 1
          if c == '\'' then
            if k < cs.size && cs[k]! == '\'' then
              value := value.push '\''; k := k + 1; continue
            break
      else
        while k < cs.size && !(isLibpqSpace cs[k]!) do
          if cs[k]! == '\\' && k + 1 < cs.size then
            value := value.push cs[k]! |>.push cs[k+1]!; k := k + 2; continue
          value := value.push cs[k]!; k := k + 1
      out := out ++ (if namesPassword key then "***" else value)
      i := k
    return out

/-- A connection a `run` is done with, kept for the next one: its URL, and when it was put back
    (`IO.monoMsNow`). -/
private structure Idle where
  url : String
  conn : PostgreSQL.Connection
  since : Nat

/-- How many idle connections are kept, across every URL: about as many as there are threads
    that use the store at once — a dashboard with a few pages open has a stream per page, all of
    them reading on the same two-second tick. Fewer than that and every tick opens the difference
    afresh (eight here still opened some twenty-five connections a second for five open tabs);
    more would only hold server backends nobody uses. Shared across URLs because the tests move
    the store to a fresh schema per case, and a pool per URL would keep a few connections to every
    one of them. -/
def maxIdle : Nat := 16

/-- How long a connection may sit idle before it is closed rather than reused, in milliseconds.
    Well inside any idle timeout a server or a pooler in front of it is likely to impose. -/
private def maxIdleMs : Nat := 60000

private initialize idlePool : IO.Ref (Array Idle) ← IO.mkRef #[]

/-- Whether `conn` can be handed to another `run`: connected, and not inside a transaction. -/
private def reusable (conn : PostgreSQL.Connection) : Bool :=
  conn.raw.connStatus == 0 && conn.transactionStatus == .idle

/-- The most recently returned idle connection to `u` that still answers, if there is one.
    Connections idle for too long are closed on the way. -/
private def takeIdle (u : String) : IO (Option PostgreSQL.Connection) := do
  let now ← IO.monoMsNow
  let ((stale, found) : Array Idle × Option PostgreSQL.Connection) ←
    idlePool.modifyGet fun pool =>
      let (old, fresh) := pool.partition (fun i => i.since + maxIdleMs < now)
      -- The newest is at the end; it is the one least likely to have been dropped.
      match (List.range fresh.size).reverse.find? (fun k => fresh[k]?.any (·.url == u)) with
      | some k => ((old, fresh[k]?.map (·.conn)), fresh.eraseIdxIfInBounds k)
      | none => ((old, none), fresh)
  for i in stale do i.conn.close
  let some conn := found | return none
  -- A round trip, to find out now rather than in the caller's first statement whether the server
  -- still has this connection: it may have restarted, or timed the session out, while it sat here.
  match ← conn.exec "SELECT 1" with
  | .data _ => if reusable conn then return some conn
  | _ => pure ()
  conn.close
  return none

/-- Hand `conn` back for the next `run`, or close it when it cannot be reused or the pool is
    full (the connection idle longest makes room). -/
private def giveBack (u : String) (conn : PostgreSQL.Connection) : IO Unit := do
  unless reusable conn do
    conn.close
    return
  let now ← IO.monoMsNow
  let evicted ← idlePool.modifyGet fun pool =>
    let pool := pool.push { url := u, conn, since := now }
    if pool.size > maxIdle then (pool[0]?.map (·.conn), pool.eraseIdxIfInBounds 0)
    else (none, pool)
  if let some c := evicted then c.close

/-- Close every idle connection. For a test that wants to see connections opened afresh. -/
def closeIdleConnections : IO Unit := do
  for i in ← idlePool.modifyGet (·, #[]) do i.conn.close

/-- A connection to `u`: an idle one if there is one, else a new one with the timeouts set. -/
private def acquire (u : String) : IO (Except PostgreSQL.Exception PostgreSQL.Connection) := do
  if let some conn ← takeIdle u then return .ok conn
  let some conn ← PostgreSQL.connect u | return .error .connectionError
  -- `SET`, not `SET LOCAL`: these are to hold for every statement the connection goes on to
  -- run, including the ones inside a `withTransaction`, and a `SET LOCAL` outside a
  -- transaction lasts exactly one statement. `extra_float_digits` is what the library's
  -- `PostgreSQL.M.run` sets before every computation, set here once instead (`withConnection`).
  for sql in [s!"SET lock_timeout = {lockTimeoutMs}",
              s!"SET statement_timeout = {statementTimeoutMs}",
              s!"SET idle_in_transaction_session_timeout = {idleInTransactionTimeoutMs}",
              "SET extra_float_digits = 3"] do
    let _ ← conn.exec sql
  return .ok conn

/-- Run `x` on a connection to `u` given the timeouts: one kept from an earlier call when there is
    one (see the module docs), and handed back afterwards when it is fit to be.

    The one place a connection is opened. `ensureSchema` uses it too, which is why it is separate
    from `run`: going through `run` from inside the first-call guard would deadlock on the mutex
    that guard holds. -/
private def withConnection {α : Type} (u : String) (x : PostgreSQL.M α) : IO α := do
  let conn ← match ← acquire u with
    | .ok conn => pure conn
    | .error e => throw <| IO.userError (describe e)
  -- `x` run as `PostgreSQL.M.run` runs it, without the `SET extra_float_digits` that sends
  -- first every time: the connection was given it when it was opened (`acquire`), and a session
  -- setting stays for as long as the connection does. One round trip fewer per call.
  let result ← try
      pure (← StateT.run (ExceptT.run x) { connectionInfo := u, connection := conn }).1
    catch e =>
      -- An `IO` error from underneath may leave a transaction open; the connection goes.
      conn.close
      throw e
  giveBack u conn
  match result with
  | .ok a => return a
  | .error e => throw <| IO.userError (describe e)
where
  /-- The backend's error as something with the database in it. `Repr` alone would say
      `connectionError` and leave the reader to guess which database did not connect. -/
  describe : PostgreSQL.Exception → String
    | .connectionError =>
      s!"could not connect to the orchestra database at {redact u}"
    | .fatal => s!"the orchestra database at {redact u} reported a fatal error"
    | .decodeError m => s!"a value from the orchestra database could not be read: {m}"
    | .migrationError m => s!"the orchestra database schema could not be brought up to date: {m}"
    | .userError m => m
  /-- The URL with its passwords removed (`redactDatabaseUrl`). -/
  redact (s : String) : String := redactDatabaseUrl s

/-- The URLs whose schema this process has already brought up to date. -/
private initialize initialized : IO.Ref (Std.HashSet String) ← IO.mkRef {}

/-- Serialises the first-call work below. Held while the migrations run, so that two threads
    starting at once do not both migrate. -/
private initialize initMutex : Std.BaseMutex ← Std.BaseMutex.new

/-- Bring the database at `u` up to the declared schema, unless this process already has.

    Idempotent and cheap after the first call: a `Std.HashSet` lookup. The check inside the lock
    is the one that decides — the one outside it only keeps every later call from taking the
    lock at all.

    The mutex orders this process's own threads; another process starting at the same moment is
    ordered by the tracking table's primary key instead, and the loser of that race fails on it.
    A second pass finds the migration recorded and applies nothing, so that is what a failure
    gets — once. The path is marked as done only if one of the two passes succeeded; a `run` that
    throws here leaves the next one to try again. -/
private def ensureSchema (u : String) : IO Unit := do
  if (← initialized.get).contains u then return
  initMutex.lock
  try
    if (← initialized.get).contains u then return
    let now := (← Std.Time.Timestamp.now).toSecondsSinceUnixEpoch.val
    let bringUpToDate : IO Unit := withConnection u do
      let _ ← Db.Migration.migrate migrations now
    try
      bringUpToDate
    catch _ =>
      -- Most likely another process applying the same migration a moment earlier. Whatever it
      -- was, the second pass either finds nothing left to do or fails the same way again, and
      -- that failure is the caller's.
      bringUpToDate
    initialized.modify (·.insert u)
  finally
    initMutex.unlock

/-- Run a database computation: open a connection to the orchestra database, run `x`, close it. -/
def run {α : Type} (x : PostgreSQL.M α) : IO α := do
  let u ← url
  ensureSchema u
  withConnection u x

/-- Run a database computation as one transaction — all of it, or none of it.

    For the handful of writes that are more than one statement (the legacy import, replacing a
    source's usage history). A single `save` needs none of this: one statement is already atomic,
    and wrapping it would only lengthen the window another process waits on. -/
def transaction {α : Type} (x : PostgreSQL.M α) : IO α :=
  run (DBMonadTransactional.withTransaction x)

end Orchestra.Store
