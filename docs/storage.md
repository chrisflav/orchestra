# where the records live

Orchestra's record stores are rows of one SQLite database, `<data>/orchestra.db`, reached through
[chrisflav/db](https://github.com/chrisflav/db). This is the description of what is there: the
schema, the connection, the store APIs, and the one-time import of the JSON directories the
records used to be.

## why

Every record store used to be a directory of one JSON file per record, and every listing read the
whole directory: `TaskStore.loadAllTasks`, `Queue.loadAllEntries`, `Queue.loadAllConcertRuns` and
`Interactive.loadAllSessions` opened, read and parsed every file they owned and then sorted in
memory. Those listings ran on every dashboard request, on every daemon claim, in the task reaper
every thirty seconds, in the dispatcher on every listener tick, and in the spawn-policy check of
every `queue_task` call. `Interactive.readEvents` read the whole transcript backwards to answer
"anything after seq N", three times a second per attached client. With a few thousand tasks that
was thousands of `open`/`read`/`parse` per tick.

Each of those is one query now, with indexed lookups by id and by status, and paging and counting
that do not materialise the collection. On a queue of five thousand entries, reading all of them
takes about 350 ms; asking for the fifty that are pending takes about 5 ms, and one page of
twenty task records out of five thousand takes about 3 ms.

## scope

**In the database** (the records orchestra itself writes and reads back):

| store | before | table(s) |
| --- | --- | --- |
| task records | `<data>/tasks/<id>.json` | `task` |
| series pointers | `<data>/series/<name>.json` | `series` |
| queue entries | `<data>/queue/<id>.json` | `queue_entry` |
| concert runs | `<data>/concerts/<id>.json` | `concert_run` |
| interactive sessions | `<data>/interactive/<id>/session.json` | `interactive_session` |
| interactive transcripts | `<data>/interactive/<id>/events.jsonl` | `interactive_event` |
| usage source state | `<data>/usage/<backend>/<label>.json` | `usage_source` |
| usage history | `<data>/usage/<backend>/<label>.history.json` | `usage_window` |
| listener state | `<data>/listeners/state/<name>.json` | `listener_state` |

**Still files** (not records, or not orchestra's to reshape): configuration under `<config>/`
(config.json, listeners, prompts, skills, identities, secrets), task logs (`<data>/logs`,
streamed text), clones and workspaces (`<data>/repos`, `<data>/workspaces`), agent memory
directories (`<data>/memory/_global`, `<data>/memory/<owner>/<name>`,
`<data>/identities/<name>/memory`; see the README's *memory directories*), `dashboard.secret`, and the daemon's pid,
socket and log files under `<data>/queue/`.

## the database

One file, `<data>/orchestra.db`, under `Dirs.dataBase` — so `Dirs.setDataBaseOverride`, which is
what `withTempData` sets in tests, redirects it along with everything else.

**Processes.** Three touch it: `orchestrad` as the daemon, `orchestrad` as the dashboard (in the
compose deployment those are two containers sharing `/data`), and the `orchestra` CLI, which
enqueues and reads history directly. WAL mode and a busy timeout are the whole of what SQLite
needs for that.

**Connections.** `Orchestra.Store.run (x : Sqlite.M α) : IO α` opens a connection, sets
`busy_timeout` to ten seconds, runs `x`, and lets the connection close.
`Orchestra.Store.transaction` is `run (withTransaction x)`, used by the handful of writes that
are more than one statement — the legacy import, replacing a source's usage history.

There is no shared connection. The daemon runs its workers, the reaper, the listeners and the
HTTP server on separate threads, and one connection between them would let their transactions
interleave: a `withTransaction` on one thread would wrap whatever another thread happened to be
doing. Opening a connection costs microseconds against a file the operating system has cached;
reading a directory of JSON files is what was slow, not this.

Against PostgreSQL a connection is a TCP handshake, an authentication and three `SET`s, which is
several milliseconds against well under one for a typical query here; the dashboard, which reads
a row per listener, per resident and per usage source on every render, opened dozens a render. So
`run` keeps the connections it is done with in a small pool (`Store.maxIdle`, sixteen across all
URLs) and hands one to the next call. A connection is still held by one call at a time, so nothing
above changes; only one that is healthy and outside a transaction goes back, a pooled one is
pinged before it is reused, and one idle for a minute is closed (`Orchestra.Store.Connection`).

**Schema initialisation.** The first `run` in a process against a given path applies the declared
migrations (`Db.Migration.migrate`) and sets `journal_mode=WAL` and `synchronous=NORMAL`, both of
which persist in the file. It is guarded by a mutex and remembered per path rather than globally,
so that a test which switches `Dirs.dataBase` gets a fresh schema and production pays for it
once.

Two processes starting on a fresh database both reach the migration. The library writes the
tracking row first, inside the migration's own transaction and under the primary key of
`db_migrations`, so neither applies a step twice — but the loser of that race does not merely do
nothing, it *fails*, with `UNIQUE constraint failed: db_migrations.name`. Left alone that
exception comes out of the daemon's first `Store.run`, after it has written its pid file. So
`ensureSchema` catches a failed `migrate` and runs it once more: the second pass finds the
migration recorded and applies nothing. A failure that was not the race fails the same way again
and is rethrown, and a path whose migration threw is not marked as initialised, so the next `run`
tries again.

**Migrations, not `autoUpdate`.** The schema is a list of declared migrations, applied at
startup, one module per migration under `Orchestra/Store/Migrations/`. The first is
`0001_initial`, in `Orchestra/Store/Migrations/Initial.lean` — generated with `Db.Migration.planSteps`/`render` and
committed as source, so the schema a deployment gets is a function of the code rather than of the
database the code happens to find. `OrchestraTest.StoreTest` asserts that
`Db.Migration.planSteps migrations target` is empty, so a model change without a migration fails
the suite rather than the deployment. `0018_drop_project_fields` drops the columns the removed
projects subsystem kept on `task` and `queue_entry` (`project_id`, `issue_id`, `role`,
`scope_root`) with their indexes; rows that carried values load as plain tasks.

## the modules

- `Orchestra/Store/Schema.lean` — `initialize_database orchestra`, one `@[model]` row structure
  per table, the indexes those tables carry (`target`), and `migrations`.
- `Orchestra/Store/Migrations/Initial.lean` — the generated `0001_initial`.
- `Orchestra/Store/Convert.lean` — the conversions between a record's types and a column's:
  enumerations, repository pairs, JSON columns, the `since` bound, and
  `keepConvertible`, which is how a listing reports and skips a row it cannot read.
- `Orchestra/Store/Connection.lean` — `path`, `run`, `transaction`, schema initialisation.
- `Orchestra/Store.lean` — re-exports the three.
- `Orchestra/Store/Import.lean` — the one-time import of the JSON files. It imports every store,
  so it sits above them.

## rows

Each store keeps its domain record (`TaskRecord`, `QueueEntry`, `SessionRecord`, …) exactly as it
was — those are the API's shapes and carry the `ToJson`/`FromJson` the HTTP API and the legacy
import both use. Beside it the store has a flat **row structure** whose fields are only what
`@[model]` maps: `String`, `Int`, `Bool`, `Float`, and `Option` of those. Two total functions
convert: `toRow : Record → Row` and `ofRow? : Row → Except String Record`. A row that does not
convert — an unknown status name, say — is reported on stderr and left out of the listing, which
is what a file that did not parse did.

The mapping:

- Field and column names are `snake_case`, matching the JSON keys the records already use
  (`created_at`, `continues_from`, `last_event_seq`).
- Enumerations (`TaskStatus`, `QueueStatus`, `ConcertStatus`, `SessionStatus`, `TaskMode`,
  `MemoryMode`, `AuthMode`) are `text` columns holding the lower-case name their JSON instances
  write, converted through those instances (`Store.enumColumn`, `Store.enumOfColumn?`).
- `Nat` fields are `int` columns (`priority`, `slot`, `turn_count`, `seq`, `samples`,
  percentages, epochs), `.toNat` on the way out.
- `Repository` is `"owner/name"`; an `Option RepoPair` is two nullable columns, `upstream` and
  `fork`. Both or neither — a row holding half a pair is one `repoOfColumns?` refuses.
- Anything structured with no scalar form — `List String` (`tools`, `auth_sources`, `pr_labels`,
  …), `ResultType`, `SpawnPolicy`, `inputJson`/`outputJson`, the usage `limits` and `blocks`
  arrays, listener `processed_ids` and `dispatches` — is a `text` column holding
  `Json.compress (toJson x)`, read back with `Json.parse` and `fromJson?`. An empty list is `[]`
  and not NULL; `Option` is what distinguishes absent.
- `Float` columns (`budget`, `cost_usd`) are the library's `float` type, declared as `double
  precision` on both backends: PostgreSQL's own name for an IEEE 754 double, and a name SQLite
  gives the same `REAL` affinity it gives `REAL`.
- Timestamps stay the RFC 3339 UTC strings the records carry (`YYYY-MM-DDTHH:MM:SSZ`, all from
  `TaskStore.currentIso8601`). That format orders lexicographically, so `ORDER BY created_at
  DESC, id DESC` is the newest-first order `Time.sortNewestFirst` computed in memory, and a
  `since` filter is a string comparison against `Time.secsToIso8601 since`. That it orders
  lexicographically is load-bearing now rather than a convenience: `Time.sortNewestFirst` parsed
  the stamp, and would have sorted a non-canonical one sensibly, where the database sorts and
  pages the column as text — a record carrying a local-time or a fractional-second stamp would
  land somewhere arbitrary in the history. Every stamp orchestra writes comes from
  `TaskStore.currentIso8601`, which is the one spelling, and the import carries over stamps
  written by the same function.

Ordering is by the timestamp and not by the id. Ids come from a monotone clock that restarts at
boot, so across a reboot the smaller id is the *newer* record; the id is only there to break
ties.

One field is stored that was not stored before: a queue entry's `slot`, the index of the per-repo
clone slot the entry ran in. `ToJson`/`FromJson QueueEntry` never wrote or read it, so the JSON
store dropped it on every write and every entry came back out of the directory with `slot = none`;
the `slot` column keeps it. That is what the field's docstring has always described — it is
"persisted rather than kept in daemon memory so that a continuation entry can find the workspace
its predecessor left behind even across a daemon restart" — so after a restart a continuation now
really does ask for its predecessor's slot, and reuses that clone, where before the restart quietly
sent it to a fresh one.

## tables

Primary keys in **bold**; `?` marks a nullable column; `json` is a `text` column as above.

- `task` — **id**, created_at, upstream?, fork?, mode, prompt, goal?, session_id?, status,
  continues_from?, series?, backend?, model?, agent?, system_prompt?, prepend_prompt?,
  budget float?, priority int, identity?, number int?.
  Indexes: (created_at desc, id desc), (status), (series), (number, unique).
- `series` — **name**, latest_task_id.
- `queue_entry` — **id**, created_at, status, upstream?, fork?, mode, prompt, goal?, agent?,
  system_prompt?, prepend_prompt?, backend?, model?, continues_from?, series?, task_id?,
  slot int?, config_path?, budget float?, memory, identity?, auth_source?, auth_sources json,
  auth_mode?, tools json?, read_only bool, priority int, concert_step_key?, concert_id?,
  input_type json, output_type json, input_json json?, output_json json?, issue_number int?,
  pr_labels json, triage_add_labels json,
  triage_remove_labels json, listener_name?, spawn_policy json?, spawned_by?,
  resolved_auth_source?, kleis_token?, kleis_spec?, kleis_role_spec?, kleis_narrow json?,
  api_client?, external_id?, execution_image?, checkout json?, resources json?,
  node_selector json?, not_before int?, put_backs int?, notify bool?, number int?. `auth_source` is
  the source the entry asked for; `resolved_auth_source` is the one the daemon chose when it
  claimed it (migration 0003; before it, the choice was written over `auth_source`).
  `execution_image` is the image the task asked to run in (migration 0011); `checkout` the commit
  it is checked out at (0012); `resources` the container resources its pod asks for instead of
  the configured ones (0013); `node_selector` the `nodeSelector` its pod is placed by instead of
  the configured one (0015); `not_before` the epoch second before which an entry put back
  because its node is away is not claimed again, and `put_backs` how many times in a row it has
  been (0016).
  Indexes: (created_at desc, id desc), (status), (task_id), (concert_id), (spawned_by),
  (listener_name), (number, unique).
- `record_number` — **id** (`AutoKey`), record_id, kind, allocated_at. The sequence the `number`
  of `task` and `queue_entry` is drawn from (migration 0021): one for both, so `orchestra#1234`
  names one record of either kind. Index: (kind, record_id, unique; migration 0022). See "record
  numbers" below.
- `concert_run` — **id**, started_at, status, name?, workflow_file?, finished_at?.
  Indexes: (started_at desc, id desc), (status; migration 0023, for the overview's count of the
  running ones).
- `interactive_session` — **id**, status, created_at, last_activity_at, ended_at?, upstream,
  fork, backend, model?, budget float, slot int, agent_session_id?, agent_started bool,
  resumed_from?, tools json?, system_prompt?, identity?, turn_count int, cost_usd float,
  last_event_seq int, title?, error?. Indexes: (created_at desc, id desc), (status).
- `interactive_event` — **session_id, seq**, occurred_at, doc. `doc` is the whole
  `TranscriptEvent` JSON exactly as a transcript line was written, so `readEvents` keeps handing
  back parsed JSON a newer orchestra may have put fields into.
- `usage_source` — **backend, label**, fetched_epoch int?, limits json, blocks json,
  last_used_tick int?, last_error?, poll_after int?.
- `usage_window` — **id** (`AutoKey`), backend, label, kind, scope?, reset_epoch int?,
  start_epoch int, last_epoch int, peak_percent int, last_percent int, samples int.
  Index: (backend, label, id). `id` order is insertion order, which is the oldest-first order the
  history functions fold over.
- `listener_state` — **name**, last_checked, enabled bool, processed_ids json, dispatches json.
- `legacy_import` — **store**, imported_at, records int. One row per store the import has carried
  over; see below.

Every index is declared on `Store.target` rather than by `@[model]`, which of a structure's
fields deserve one not being something the structure says. Index names are unique across the
whole database on both backends, hence the `idx_<table>_<columns>` spelling. Each one serves a
query the stores actually run.

## the store APIs

Every function the file stores had kept its name and signature, so the callers compiled
unchanged:

- `TaskStore.saveTask` (one `HasModel.save`), `loadTask`, `loadAllTasks`, `latestInSeries`,
  `updateSeriesPointer`, and `allSeries`, which is new — `orchestra series` used to answer by
  listing the directory the pointers were files in, and there is no directory to list.
- `Queue.saveEntry`, `loadEntry`, `loadAllEntries`, `saveConcertRun`, `loadConcertRun`,
  `loadAllConcertRuns`.
- `Interactive.saveSession`, `loadSession`, `loadAllSessions`, `appendEvent`, `readEvents`.
  `readEvents id after atMost` is `WHERE session_id = id AND seq > after ORDER BY seq LIMIT
  atMost` plus a count; `appendEvent` is one insert. The write-and-rename and the torn-line
  tolerance went with the files — the tolerance survives only in the import, which is the one
  place a torn line can still turn up.
- `Usage.loadState`, `saveState`, `loadHistory`, `saveHistory`, `recordPoll`. The pure
  `recordWindows`/`pruneWindows` are untouched; `saveHistory` replaces a source's rows, delete
  and insert, in one transaction.
- `Listener.loadListenerState`, `saveListenerState`.

The per-store directory overrides (`Interactive.setSessionsDirOverride`,
`Listener.setListenerStateDirOverride`) are gone: `Dirs.setDataBaseOverride` covers the database
and tests use `withTempData`. The directory functions survive only where a non-record file still
lives there — `Queue.queueDir` for the pid, the socket and the log; `TaskStore.tasksDir` for the
`--debug` transcript — or renamed `legacy…Dir` for the import.
`Listener.migrateListenerStateNames`, which carried state written under a config's old in-file
name over to its file name at every daemon startup, is retired: the import keys state by the
file's stem, which is what that established.

### query-shaped access

Beside them are the functions that exist because the database can answer a question the array
code had to read everything to answer. Each is one statement inside one `Store.run`.

| function | answers |
| --- | --- |
| `Queue.pendingEntries` | the pending entries, in `claimOrder` |
| `Queue.activeEntries` | pending or running, newest first |
| `Queue.runningEntries` | running, newest first |
| `Queue.entryForTask (taskId)` | the entry whose run became that task |
| `Queue.findEntry (id)` | the entry under either of the two ids it answers to, or either number |
| `Queue.resolveEntry (ref)` | the entry under its id or its number (`orchestra#1234`, `1234`) |
| `TaskStore.resolveTask (ref)` | the task record under its id or its number |
| `Queue.countSpawnedBy (taskId)` | how many entries a task has queued |
| `Queue.entriesOfConcert (concertId)` | one concert's steps |
| `Queue.countByStatus` | `QueueStatus → Nat`, one count per status |
| `Queue.entriesPage (since?) (skip take)` | one page of the queue, and the total |
| `Queue.concertRunsPage (since?) (skip take)` | one page of the concert history, and the total |
| `TaskStore.count` | how many task records there are |
| `TaskStore.recent (n)` | the newest `n` records |
| `TaskStore.page (since?) (skip take)` | one page of the history, and the total |
| `TaskStore.tasksForIssue (issueId)` | every task recorded against an issue |
| `TaskStore.tasksInSeries (series)` | every task in a named series |
| `Interactive.sessionsPage (since?) (skip take)` | one page of the session list, and the total |

The paging functions take `since?` as epoch seconds and return `(items, total)`, where the total
counts everything `since?` matched *before* the window — the arithmetic `Dashboard.collection`
reports, and the only thing that makes an offset usable. No `since` at all is compared as the
empty string, which every timestamp is above, so a listing stays one query of one shape rather
than two spellings picked at runtime.

`Queue.claimDecision` takes the pending entries and a lookup `String → IO (Option QueueEntry)`
for a continuation's predecessor: the daemon passes `Queue.entryForTask`, one indexed query for
the one continuation being considered, where reading every entry to answer it was most of what a
claim cost. `pendingCandidates` and `claimOrder` stay pure and are tested as such.

`loadAllTasks`, `loadAllEntries`, `loadAllConcertRuns` and `loadAllSessions` remain for the
callers that genuinely want everything — `queue retry`, the startup reconciliation sweeps, the
concert listing on the overview — and are one query each.

## record numbers

Ids are twenty hex digits (`uniqueToken`): fine as keys, too long for people. So every task and
queue entry also has a **number**, written `orchestra#1234` (`Orchestra.RecordNumber`). The id
stays the primary key and the thing every other table, file and log refers to; the number is
what the CLI, the API's `label` fields, the dashboard, completion notices and pull request
banners show, and what every command and endpoint that takes an entry or a task accepts beside
the id (`orchestra#1234`, `#1234` or `1234`; the id is tried first). At most eighteen digits are
read as a number, so a reference never names a value outside the `bigint` column's range.

Numbers come from `record_number`, an `AutoKey` table that is the sequence: the store's write
(`saveQueueEntryRow`, `saveTaskRow`) reads the row on record, keeps its number if it has one,
else the number the written row carries, else allocates: `INSERT … ON CONFLICT DO NOTHING` into
`record_number`, then a `SELECT` of the row for that `(kind, record_id)`. The row is then written
with an upsert that sets `number = COALESCE(<table>.number, EXCLUDED.number)`
(`Store.saveKeepingNumber`). A number is therefore given on a record's first write and never
changed by a later one — writes are made from snapshots, and a snapshot without the number keeps
it rather than clearing it. Reading the row and writing it are separate statements, so two first
writes of one record can both find no number; the unique `(kind, record_id)` makes them read back
the same one, and the `COALESCE` keeps whatever number the row already has. (Migration 0022 added
that index, first deleting the extra rows such a race could have left: a record keeps the row its
`number` names, else its smallest.) Tasks and entries share the sequence, so a number names one
record of either kind, and a record written later has a larger number. Migration 0021 numbered the
records already there in creation order (`created_at`, then id). Records brought in later by the legacy import are left
without one and are shown by their id until they are next written.

## the legacy import

`Orchestra.Store.Import.run : IO Unit`, called once at startup by `orchestrad` before the daemon
or the dashboard starts, and by the `orchestra` CLI's `main`. For each store whose legacy
directory exists: read the `legacy_import` row for it, and if there is one, stop there — that
plain select is what every start after the first costs, rather than a write transaction per store
for the life of the installation. If there is none, inside one transaction write the marker row
with `insertIfAbsent` — if it was already there another process got here first, so there is
nothing to do — read every legacy file with the record's existing `FromJson`, and store the rows.
Transcripts are imported line by line with the same tolerance `readEvents` used to have, including
a tail torn mid-character.

**Nothing one record does stops the rest.** A file that does not parse is reported and skipped, as
its loader did; so is one that cannot be read at all (a permission, a dangling symlink, a name
that is a directory). A record whose key is already in the database is reported and left alone —
rows go in with `insertIfAbsent`, and the stored copy is the newer truth, being what a running
orchestra has written where the file is what it was written from. And each store's import is
wrapped on its own, so a directory this process cannot read costs that store and not the ones
after it. The alternative is what it replaced: one unimportable record threw, rolled its store
back with no marker, and left every store after it unimported — on that start and on every start
after it, forever.

**A marker is claimed only for a directory that held something.** Two of these directories are
live: `<data>/queue` is the daemon's own (pid file, socket, log) and `<data>/tasks` holds the
`--debug` transcripts, and both exist on a fresh installation. An importer therefore answers with
how many candidate records it found as well as how many it stored, and a store that offered no
candidates is left unmarked, so that a directory which gains legacy files later — through
`orchestra migrate`, say — is still picked up.

It prints one line per store that had candidates: how many records it carried over, and that the
JSON records in that directory are no longer read. A store whose candidates all turned out to be
already in the database, or unreadable, says that instead. The files are left exactly where they
are — a deployment that wants the disk back deletes them when it is ready rather than having the
decision made for it, and which files in a live directory those are is a judgement the import does
not make for it. On a fresh installation, and on every start after the first, it says nothing.

`orchestra migrate` (the `~/.agent` → XDG copy) is unchanged: it copies the legacy directories,
which the import then picks up.

## build and deployment

The library is Lean plus `leansqlite`, which orchestra then built through taxis, so
`docker/Dockerfile` and `container/configuration.nix` need no new packages. The PostgreSQL option
stays off.

`/data` must be one real directory shared by the daemon and the dashboard containers — they are
two processes on one SQLite file, and WAL mode needs a filesystem that supports it rather than a
network mount.

`lakefile.lean` pins the library to the revision of its master that merged chrisflav/db#14;
move the pin forward as the library gains what orchestra needs.

## what the library gained

Orchestra needed five things that [chrisflav/db](https://github.com/chrisflav/db) did not have,
and they are on its `orchestra-support` branch:

1. **`DBExpr.text`**, a `String` constant at type `text` (merged from the `text-literal`
   branch). Every id, name and status column here is `text` and every lookup is
   `guard row.id = id`, so this was a hard requirement.
2. **A `float` column type.** `DBType.float` with `Value := Float`, declared `double precision`
   on both backends, a `DBExpr.float` literal, `HasDBType Float`, introspection reading the type
   back, and `Generate` rendering it. Literals are rendered at seventeen significant digits of
   the exact binary value, so that what is read back is what was written — `Float.toString`
   prints six decimals and would turn `1e-7` into `0`. NaN and the infinities have no SQL
   literal and are refused rather than approximated. `budget` and `costUsd` need this.
3. **A declared primary key on `@[model]`**, e.g. `@[model (dbName := "task")
   (primaryKey := ["id"]) orchestra]`, composite allowed (`["session_id", "seq"]`), validated
   against the fields and incompatible with an `AutoKey`. Before it, a model without an
   `AutoKey` had no key at all and `upsert` had nothing to conflict on.
4. **`HasModel.save (x : α)`** — insert-or-replace on the table's primary key, setting every
   non-key column. That is the "write this record" every store here does, and it fails with a
   clear message for a model that declares no key.
5. **`leansqlite` pinned to `v4.31.0`** (`0be4df9`), the revision orchestra then got through
   taxis, so a dependent does not see two.

Two further commits on that branch stop the query DSL reserving the words it borrows: `guard`,
`select`, `order_by`, `limit`, `offset`, `v` and `to` are recognised only inside a `query% do`
block and are ordinary identifiers everywhere else.

Everything else orchestra needs was already there: `query%` with `guard`/`order_by`/`limit`/
`offset` (dynamic limits through `QuerySet.limit`/`.offset` on the elaborated set),
`HasModel.count`, `HasModel.update`/`delete` on a condition, `withTransaction`, declared
migrations with `createIndex`, and `insertIfAbsent`.

## out of scope, worth doing after

- `TaskStore.currentIso8601` spawns `date` for every timestamp; `Std.Time` can format one.
- `processed_ids` is a JSON array in one row; a listener that never prunes it could get its own
  table with a membership index.
- The library could grow a partial-decoding `HasDBType` (enumerations as typed columns rather
  than strings) and `AVG` over the new float type.
- `Dashboard.overviewApi` still reads every concert run to count the running ones, for want of a
  `countByStatus` on that table. Concert runs are far fewer than queue entries, so it has not
  been worth a second counting function yet.
- `Queue.reconcileStaleTaskRecords` and `cancelStaleConcertEntries` read the whole queue at
  startup. Both are startup sweeps that run once, but the first would be a join if the library
  had one in the DSL.
- `Queue.markTaskUnfinished` reads a record, decides, and writes it back; with
  `HasModel.update` on a condition it could be one statement and would not need the read to be
  a snapshot anyone trusts.
