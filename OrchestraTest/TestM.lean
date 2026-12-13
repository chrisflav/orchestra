import Lean
import Orchestra

/-!
# Test monad and `@[test]` attribute

This module provides:
- `TestM`: a monad for writing tests, combining a reader for `AppConfig` access
  and a state monad for accumulating results.
- `Test`: an abbreviation for `TestM Unit`.
- `TestM.assert` / `TestM.fail`: basic assertion primitives.
- `@[test]`: an attribute that registers a declaration of type `Test` so that
  the test driver can discover and run it automatically.
- `Orchestra.runTests`: runs all registered tests and prints a summary.
-/

namespace Orchestra

open Lean

/-- State accumulated during a single test run. -/
structure TestState where
  /-- Number of assertions that passed. -/
  passed : Nat := 0
  /-- Accumulated failure messages (empty means the test passed). -/
  failures : Array String := #[]
  /-- Set when the test declined to run (see `TestM.skip`). Reported separately from pass/fail
      so a test that never ran can't masquerade as a passing one. -/
  skipped : Option String := none

/-- A monad for writing tests.
    It provides `assert` and `fail` commands and read-only access to the
    `AppConfig` via the `ReaderT` layer. -/
abbrev TestM := ReaderT AppConfig (StateT TestState IO)

/-- Short alias; test declarations should have type `Test`. -/
abbrev Test := TestM Unit

namespace TestM

/-- Record a failure with the given message without stopping the test. -/
def fail (msg : String) : TestM Unit :=
  modify fun s => { s with failures := s.failures.push msg }

/-- Assert that `cond` holds.  Records a failure with `msg` if it does not,
    or increments the passed-assertion counter if it does. -/
def assert (cond : Bool) (msg : String := "assertion failed") : TestM Unit := do
  if cond then
    modify fun s => { s with passed := s.passed + 1 }
  else
    fail msg

/-- Mark the test as skipped, with the reason it couldn't run. Use for tests that need an
    external resource that isn't necessarily available; the
    test body should `return` immediately after. A skipped test is neither passed nor failed. -/
def skip (reason : String) : TestM Unit :=
  modify fun s => { s with skipped := some reason }

/-- Assert that two values are equal, printing both on failure. -/
def assertEqual [DecidableEq α] [Repr α] (a b : α)
    (msg : String := "") : TestM Unit :=
  if a == b then
    modify fun s => { s with passed := s.passed + 1 }
  else
    fail (if msg.isEmpty
      then s!"expected {repr a} = {repr b}"
      else s!"{msg}: expected {repr a} = {repr b}")

end TestM

/-! ## A data directory, and a database schema, that are not the developer's

Two halves since the records moved into PostgreSQL. `Dirs.dataBase` still covers what is genuinely
a directory — task logs, the dashboard secret, the cloned repositories — and a temporary one of
those is still the whole of the isolation for them. The records themselves are in a database that
`withTempData` cannot create a copy of by making a directory, so each case gets a **schema** of
its own inside one server instead, and the connection carries a `search_path` naming it.

A schema rather than a database: `CREATE DATABASE` cannot run inside a transaction, takes a
filesystem copy of a template, and needs a role allowed to create one. A schema is a catalogue
entry, `CREATE SCHEMA` costs nothing measurable, and the isolation is the same for anything that
names tables without qualifying them — which is everything the query DSL emits.
-/

/-- The server the tests run against.

    `ORCHESTRA_TEST_DATABASE_URL`, defaulting to the same host and credentials `db`'s own suite
    uses, so a machine set up to run that one is set up to run this one. Unlike the live tests,
    which skip themselves when their cluster is absent, these fail: the record stores are
    underneath most of the suite, and a green run that had quietly skipped them would be worth
    less than a red one that says what to start. -/
def testDatabaseUrl : IO String := do
  return (← IO.getEnv "ORCHESTRA_TEST_DATABASE_URL").getD
    "postgresql://testuser:secret@localhost/orchestra_test"

/-- Run one statement against `url`, outside any schema override. For creating and dropping the
    per-case schema, which by definition cannot happen through a connection already pointed at
    it. -/
private def execOn (url stmt : String) : IO Unit := do
  match ← PostgreSQL.runDB url (PostgreSQL.execIgnoring stmt) with
  | .ok _ => pure ()
  | .error e =>
    throw <| IO.userError s!"test database at {url}: {stmt} failed ({repr e}). \
      Start a PostgreSQL server and create the database, or point \
      ORCHESTRA_TEST_DATABASE_URL at one."

/-- Run `act` against an empty data root under `/tmp` and an empty database schema, both named
    after `label`, and remove both after.

    The stores are not independent — a queue entry names the task record it became — so one
    override covers the whole root rather than one per store; see `Dirs.dataBaseOverride` and
    `Store.setUrlOverride`. -/
def withTempData (label : String) (act : IO α) : IO α := do
  let stamp ← IO.monoNanosNow
  let root := System.FilePath.mk "/tmp" / s!"orchestra-{label}-{stamp}"
  IO.FS.createDirAll root
  -- Lowercased and stripped to what an unquoted identifier may hold: a label is a test's name,
  -- and PostgreSQL would fold or reject some of those. Collisions are not a worry — the
  -- nanosecond stamp is what makes the name unique, the label is only there to make a schema
  -- left behind by a crash say which case left it.
  let safe := label.toLower.map fun c => if c.isAlphanum then c else '_'
  let schema := s!"t_{safe}_{stamp}"
  let base ← testDatabaseUrl
  execOn base s!"CREATE SCHEMA \"{schema}\""
  let previousDir ← Dirs.dataBaseOverride.get
  let previousUrl ← Store.getUrlOverride
  Dirs.setDataBaseOverride (some root)
  -- `-c search_path=...`, percent-encoded because the value carries an `=`. Every connection
  -- `Store.run` opens from here carries it, which is what makes the isolation hold across the
  -- connection-per-call design rather than only for the first one.
  Store.setUrlOverride (some s!"{base}?options=-csearch_path%3D{schema}")
  try act
  finally
    -- Restored rather than cleared: clearing happens to be right only because nothing else
    -- sets these, and a helper that quietly defeats an outer override is a bad thing to leave
    -- lying around for whoever adds one.
    Dirs.setDataBaseOverride previousDir
    Store.setUrlOverride previousUrl
    try IO.FS.removeDirAll root catch _ => pure ()
    try execOn base s!"DROP SCHEMA \"{schema}\" CASCADE" catch _ => pure ()

/-! ## Global test registry -/

/-- Global registry of `(name, test)` pairs populated at module-init time
    by `@[test]` initializers.  Never mutate this directly; use
    `registerTest` instead. -/
initialize testRegistryRef : IO.Ref (Array (String × Test)) ←
  IO.mkRef #[]

/-- Register a test by name.  Called automatically by the `@[test]` attribute;
    you normally do not need to call this directly. -/
def registerTest (name : String) (t : Test) : IO Unit :=
  testRegistryRef.modify (· ++ #[(name, t)])

/-! ## `@[test]` attribute -/

private def testAttrImpl : AttributeImpl where
  name  := `test
  descr := "Register a declaration of type `Test` as a test case."
  applicationTime := .afterCompilation
  add := fun declName _stx kind => do
    if kind != .global then
      throwError "@[test] must be applied to top-level (global) declarations"
    -- Build the initializer body: Orchestra.registerTest "declName" declName
    let body := mkApp2 (mkConst ``registerTest) (mkStrLit declName.toString)
                       (mkConst declName)
    -- Declare an auxiliary `IO Unit` function that registers the test,
    -- then tag it with `@[init]` so it runs when the module is imported.
    let auxName := declName ++ `_testRegister
    let ioUnit  := mkApp (mkConst ``IO) (mkConst ``Unit)
    let auxDecl : Declaration := .defnDecl {
      name        := auxName
      levelParams := []
      type        := ioUnit
      value       := body
      hints       := .opaque
      safety      := .safe
    }
    addAndCompile auxDecl
    -- Register the auxiliary as an `@[init]`-style initializer
    match regularInitAttr.setParam (← getEnv) auxName .anonymous with
    | .ok env' => setEnv env'
    | .error e => throwError e

initialize registerBuiltinAttribute testAttrImpl

/-! ## Test runner -/

/-- How long one test may run before the runner gives up on it, in seconds:
    `ORCHESTRA_TEST_TIMEOUT`, else five minutes. The slowest test takes about twenty seconds, so
    this is not a bound on work but on a test that has stopped making progress. -/
def testTimeoutSecs : IO Nat := do
  return ((← IO.getEnv "ORCHESTRA_TEST_TIMEOUT").bind (·.trimAscii.toString.toNat?)).getD 300

/-- How one test ended. -/
inductive TestOutcome where
  | finished (state : TestState)
  /-- It threw instead of returning: a failure, with the exception as its message. -/
  | threw (msg : String)
  | timedOut (secs : Nat)

/-- Run `test` on a thread of its own and wait at most `secs` seconds for it.

    A thread cannot be stopped from outside, so a test that times out is left running; the
    caller is to stop the run there rather than start the next test next to it. -/
def runOneTest (cfg : AppConfig) (test : Test) (secs : Nat) : IO TestOutcome := do
  let run ← IO.asTask (prio := .dedicated) do
    try
      let (_, state) ← (test.run cfg).run {}
      return TestOutcome.finished state
    catch e => return .threw e.toString
  -- In short steps that end with the test, rather than one sleep: a thread sleeping out the
  -- whole timeout after every test would leave hundreds of them behind across the suite.
  let timer ← IO.asTask (prio := .dedicated) do
    let deadline := (← IO.monoMsNow) + secs * 1000
    while (← IO.monoMsNow) < deadline do
      if ← IO.hasFinished run then break
      IO.sleep 50
    return TestOutcome.timedOut secs
  -- The test's own result wins when both are done: a timer that saw it finish breaks out early.
  match ← IO.waitAny [run, timer] with
  | .error e => return .threw e.toString
  | .ok (.timedOut _) =>
    if !(← IO.hasFinished run) then return .timedOut secs
    match run.get with
    | .ok outcome => return outcome
    | .error e => return .threw e.toString
  | .ok outcome => return outcome

/-- Run all tests that have been registered with `@[test]`, loading the
    `AppConfig` from `configPath` (defaults to `~/.agent/config.json`).
    Returns `true` if every test passed, `false` otherwise. -/
def runTests (configPath : Option System.FilePath := none) : IO Bool := do
  let cfgResult ← try
    let cfg ← loadAppConfig configPath
    pure (some cfg)
  catch e =>
    IO.eprintln s!"[orchestra-test] warning: could not load AppConfig: {e.toString}"
    IO.eprintln   "[orchestra-test] running tests with a default (empty) config"
    pure none
  let cfg := cfgResult.getD { appId := 0, privateKeyPath := "" }
  -- `ORCHESTRA_TEST_ONLY=<text>` runs the tests whose name contains it, for a run against
  -- something real (`ResidentFeedTest.zulipFeedEndToEnd`) that need not repeat the suite.
  let only := (← IO.getEnv "ORCHESTRA_TEST_ONLY").filter (!·.isEmpty)
  let tests := (← testRegistryRef.get).filter fun (name, _) =>
    match only with
    | some o => decide ((name.splitOn o).length > 1)
    | none => true
  if tests.isEmpty then
    IO.println "[orchestra-test] No tests registered."
    return true
  let mut allPassed := true
  let mut totalPassed := 0
  let mut totalFailed := 0
  let mut totalSkipped := 0
  let secs ← testTimeoutSecs
  let stdout ← IO.getStdout
  for (name, test) in tests do
    match ← runOneTest cfg test secs with
    | .finished state =>
      if !state.failures.isEmpty then
        allPassed := false
        totalFailed := totalFailed + 1
        IO.println s!"  ✗ {name}"
        for msg in state.failures do
          IO.println s!"    - {msg}"
      else if let some reason := state.skipped then
        totalSkipped := totalSkipped + 1
        IO.println s!"  ○ {name} (skipped: {reason})"
      else
        IO.println s!"  ✓ {name} ({state.passed} assertions)"
        totalPassed := totalPassed + 1
    | .threw msg =>
      allPassed := false
      totalFailed := totalFailed + 1
      IO.println s!"  ✗ {name}"
      IO.println s!"    - threw: {msg}"
    | .timedOut secs =>
      -- The test is still running and may still hold what it set up (a data override, a
      -- port), so the tests after it are not run next to it.
      IO.println s!"  ✗ {name}"
      IO.println s!"    - did not finish within {secs}s (ORCHESTRA_TEST_TIMEOUT); \
        stopping here, the remaining tests were not run"
      IO.println ""
      IO.println s!"Results: {totalPassed} passed, {totalFailed + 1} failed, \
                   {totalSkipped} skipped, the rest not run, out of {tests.size} tests."
      stdout.flush
      return false
    -- Flushed per test: on CI the output is a pipe, and a run that stops making progress
    -- should show which test it stopped in.
    stdout.flush
  let skippedNote := if totalSkipped == 0 then "" else s!", {totalSkipped} skipped"
  IO.println ""
  IO.println s!"Results: {totalPassed} passed, {totalFailed} failed{skippedNote} \
               out of {tests.size} tests."
  return allPassed

end Orchestra
