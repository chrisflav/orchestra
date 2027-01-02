import Db
import Orchestra.Store.Migrations.Initial
import Orchestra.Store.Migrations.UsageEstimate
import Orchestra.Store.Migrations.ResolvedAuthSource
import Orchestra.Store.Migrations.TaskRunState
import Orchestra.Store.Migrations.KleisSource
import Orchestra.Store.Migrations.ResidentSessions
import Orchestra.Store.Migrations.ResidentFeeds
import Orchestra.Store.Migrations.ResidentRuntime
import Orchestra.Store.Migrations.SessionTokens
import Orchestra.Store.Migrations.ApiClients
import Orchestra.Store.Migrations.ExecutionImage
import Orchestra.Store.Migrations.Checkout
import Orchestra.Store.Migrations.TaskResources
import Orchestra.Store.Migrations.ResidentSchedules
import Orchestra.Store.Migrations.TaskNodeSelector
import Orchestra.Store.Migrations.QueueNotBefore
import Orchestra.Store.Migrations.QueueEntryNotify
import Orchestra.Store.Migrations.QueueNotifyCursor
import Orchestra.Store.Migrations.RecordNumbers
import Orchestra.Store.Migrations.RecordNumberUnique
import Orchestra.Store.Migrations.ConcertRunStatus
import Orchestra.Store.Migrations.ResidentScheduleTrust
import Orchestra.Store.Migrations.ResidentBudget
import Orchestra.Store.Migrations.QueueContinuesFromIndex
import Orchestra.Store.Migrations.ResidentAutoReply

import Orchestra.Store.Migrations.QueueEntryEvents
import Orchestra.Store.Migrations.DropProjectFields

/-!
# The shape of orchestra's database

One `@[model]` structure per table of the record database, the indexes those tables carry, and
the list of migrations that builds them.

Every table is declared here, including the ones whose stores still write files: the schema is a
single object — index names are unique across the whole database, and `planSteps` diffs the whole
of it — so declaring it store by store as the stores are ported would mean a migration per stage
that renames nothing and a schema that is never the one the code describes. The stores that have
not moved yet simply have no reader or writer for their table.

The row structures are flat by necessity: a column holds a `String`, `Int`, `Bool`, `Float` or an
`Option` of one, so everything structured — a list, a `ResultType`, a `SpawnPolicy`, a `Json`
payload — is a `text` column holding the compressed JSON the record's own `ToJson` produces. The
conversions live with the stores, next to the records they convert, since they are where the
knowledge of what those strings mean is.

The migrations are in `Orchestra/Store/Migrations/`, one module per migration, generated with
`Db.Migration.planSteps`/`render` and committed as source. `Store.target` below is the schema the
code declares; `OrchestraTest.StoreTest` asserts that the two agree, so a model change without a
migration fails the suite rather than the deployment.
-/

namespace Orchestra.Store

initialize_database orchestra

/-- One agent run, from the moment the daemon starts it. The record a continuation inherits from
    and the row every listing of history is built out of. See `Orchestra.TaskStore.TaskRecord`. -/
@[model (dbName := "task") (primaryKey := ["id"]) orchestra]
structure TaskRow where
  id : String
  created_at : String
  /-- The repository pair, split in two: both columns or neither, a repository-independent run
      having no repository at all rather than half a pair. -/
  upstream : Option String
  fork : Option String
  mode : String
  prompt : String
  goal : Option String
  session_id : Option String
  status : String
  continues_from : Option String
  series : Option String
  backend : Option String
  model : Option String
  agent : Option String
  system_prompt : Option String
  prepend_prompt : Option String
  budget : Option Float
  priority : Int
  identity : Option String
  /-- The task's kleis source and narrowings (`IOTask.kleisToken` and the rest), so that a
      continuation built from this record runs under the same access. The token column holds the
      `{{secret}}` reference, never a token. `kleis_narrow` is a JSON array, NULL for none. -/
  kleis_token : Option String
  kleis_spec : Option String
  kleis_role_spec : Option String
  kleis_narrow : Option String
  /-- The task's number (`orchestra#1234`), from the `record_number` sequence. NULL until the
      first write allocates one; never changed after. See `Orchestra.RecordNumber`. -/
  number : Option Int
  deriving Repr

/-- Where a named series has got to: the id of its most recent task, which is what a `--series`
    run continues from. -/
@[model (dbName := "series") (primaryKey := ["name"]) orchestra]
structure SeriesRow where
  name : String
  latest_task_id : String
  deriving Repr

/-- One entry on the queue: everything the daemon needs to start a run, plus what it wrote back
    when it claimed one. See `Orchestra.Queue.QueueEntry`. -/
@[model (dbName := "queue_entry") (primaryKey := ["id"]) orchestra]
structure QueueEntryRow where
  id : String
  created_at : String
  status : String
  upstream : Option String
  fork : Option String
  mode : String
  prompt : String
  goal : Option String
  agent : Option String
  system_prompt : Option String
  prepend_prompt : Option String
  backend : Option String
  model : Option String
  continues_from : Option String
  series : Option String
  task_id : Option String
  slot : Option Int
  config_path : Option String
  budget : Option Float
  memory : String
  identity : Option String
  auth_source : Option String
  /-- A JSON array. Empty is `[]` rather than NULL: the entry that names no candidate source and
      the entry whose list happens to be empty are the same entry. -/
  auth_sources : String
  auth_mode : Option String
  /-- A JSON array, and nullable — absent means "derive the tools from `mode`", which an empty
      list does not. -/
  tools : Option String
  read_only : Bool
  priority : Int
  concert_step_key : Option String
  concert_id : Option String
  input_type : String
  output_type : String
  input_json : Option String
  output_json : Option String
  issue_number : Option Int
  pr_labels : String
  triage_add_labels : String
  triage_remove_labels : String
  listener_name : Option String
  spawn_policy : Option String
  spawned_by : Option String
  /-- The source the daemon chose for this entry when it claimed it. Kept apart from `auth_source`,
      which is what whoever queued the entry asked for: with one column for both, an entry revived
      after a failed run read the account that run happened to land on as a pin. -/
  resolved_auth_source : Option String
  /-- The entry's kleis source and narrowings, as on `task`. -/
  kleis_token : Option String
  kleis_spec : Option String
  kleis_role_spec : Option String
  kleis_narrow : Option String
  /-- The API client that queued the entry over HTTP, and its own id for it (`Orchestra.ApiClient`).
      The pair is unique, which is what makes queueing the same work twice answer the first entry. -/
  api_client : Option String
  external_id : Option String
  /-- The image the entry's task runs in, when whatever queued it named one
      (`Config.IOTask.executionImage`). -/
  execution_image : Option String
  /-- The commit the entry's task is checked out at (`Config.CheckoutSpec`), as JSON. -/
  checkout : Option String
  /-- The container `resources` of the entry's pod (`Config.IOTask.resources`), as JSON. -/
  resources : Option String
  /-- The `nodeSelector` of the entry's pod (`Config.IOTask.nodeSelector`), as JSON. -/
  node_selector : Option String
  /-- When a put-back entry may be claimed again, in epoch seconds (`QueueEntry.notBefore`). -/
  not_before : Option Int
  /-- How many times in a row the entry has been put back because its node was away; NULL for
      none. -/
  put_backs : Option Int
  /-- Whether whoever queued the entry is told when it ends (`QueueEntry.notify`); NULL for the
      default, which is to tell. -/
  notify : Option Bool
  /-- The entry's number, as on `task`. -/
  number : Option Int
  deriving Repr

/-- The sequence the numbers of tasks and queue entries are drawn from: one row per number handed
    out, `id` the number, `record_id` the long id of the task or entry it went to and `kind` which
    of the two that is. One sequence for both, so `orchestra#1234` names one record of either
    kind. The column on `task` and `queue_entry` is what readers use; this table is the counter,
    and the ledger of what it handed out. `(kind, record_id)` is unique, so a record is handed
    at most one number however many first writes of it race (`Store.recordNumberFor`); a number
    the sequence skipped on such a race is a gap, not a second name. See
    `Orchestra.RecordNumber`. -/
@[model (dbName := "record_number") orchestra]
structure RecordNumberRow where
  id : AutoKey
  record_id : String
  kind : String
  allocated_at : String
  deriving Repr

/-- One change of a queue entry's status: when, to what, who made it and why. Appended by
    `Queue.saveEntry` whenever the status it writes differs from the one on record (and once when
    the entry is first written), never rewritten. A table of its own rather than columns on
    `queue_entry`, for the reason `task_run_state` is one: the entry is saved whole from snapshots,
    and a history kept on it would be overwritten by the next of them. See
    `Orchestra.Queue.QueueEvent`. -/
@[model (dbName := "queue_entry_event") orchestra]
structure QueueEntryEventRow where
  id : AutoKey
  entry_id : String
  changed_at : String
  status : String
  /-- Who made the change, as `kind` or `kind:name` (`client:pm`, `operator`, `daemon`, ...);
      NULL when the writer did not say. -/
  actor : Option String
  reason : Option String
  deriving Repr

/-- Where a running task has got to, for a daemon that picks the task up after a restart instead of
    losing what it was doing. One row per task id, written as the task moves from step to step and
    removed when it ends. See `Orchestra.RunState`.

    A table of its own rather than columns on `task`: the task record is saved whole, from a
    snapshot taken when the run started (`TaskRunner`), and a column there would be reset by every
    one of those saves. `phase` and `attempt` are columns because they are what a person looking
    at a stuck task asks; the rest is `state`, as JSON. -/
@[model (dbName := "task_run_state") (primaryKey := ["task_id"]) orchestra]
structure TaskRunStateRow where
  task_id : String
  updated_at : String
  phase : String
  attempt : Int
  state : String
  deriving Repr

/-- One run of a concert workflow. See `Orchestra.Queue.ConcertRun`. -/
@[model (dbName := "concert_run") (primaryKey := ["id"]) orchestra]
structure ConcertRunRow where
  id : String
  started_at : String
  status : String
  name : Option String
  workflow_file : Option String
  finished_at : Option String
  deriving Repr

/-- One interactive session. See `Orchestra.Interactive.SessionRecord`. Written by a later stage
    of the port; the table is declared here so that stage adds no migration of its own. -/
@[model (dbName := "interactive_session") (primaryKey := ["id"]) orchestra]
structure InteractiveSessionRow where
  id : String
  status : String
  created_at : String
  last_activity_at : String
  ended_at : Option String
  upstream : String
  fork : String
  backend : String
  model : Option String
  budget : Float
  slot : Int
  agent_session_id : Option String
  agent_started : Bool
  resumed_from : Option String
  tools : Option String
  system_prompt : Option String
  identity : Option String
  turn_count : Int
  cost_usd : Float
  last_event_seq : Int
  title : Option String
  error : Option String
  /-- The resident this session is, by name; unique. See `Orchestra.Interactive.SessionRecord`. -/
  resident : Option String
  paused_reason : Option String
  pause_id : Option String
  deriving Repr

/-- One line of a session's transcript, keyed as the transcript addresses it.

    `doc` is the whole event as JSON rather than a column per field, because a reader hands the
    document straight back to the client: an orchestra that writes a field this one has never
    heard of should not lose it on the way through. -/
@[model (dbName := "interactive_event") (primaryKey := ["session_id", "seq"]) orchestra]
structure InteractiveEventRow where
  session_id : String
  seq : Int
  occurred_at : String
  doc : String
  deriving Repr

/-- One thing for a resident to be handed: a feed event, a human message, a listener event. See
    `Orchestra.Resident.Inbox`. `(resident, source, event_id)` is unique, which is what makes a
    replaying source insert each event once. `sent_in` is the turn it was written into and
    `sent_seq` the transcript seq of that turn's text; `confirmed` says the turn produced a
    result. Ready is not confirmed. -/
@[model (dbName := "resident_inbox") orchestra]
structure ResidentInboxRow where
  id : AutoKey
  resident : String
  source : String
  event_id : String
  trusted : Bool
  received_at : String
  payload : String
  sent_in : Option Int
  sent_seq : Option Int
  confirmed : Bool
  /-- Whether the automatic reply of a paused resident was sent, or tried, for it
      (`Orchestra.Resident.AutoReply`); `none` is no. -/
  auto_replied : Option Bool
  deriving Repr

/-- The one automatic reply a bot gets of a paused resident in a conversation and a pause
    (`Orchestra.Resident.AutoReply`): there is a row once it was sent, or tried. -/
@[model (dbName := "resident_auto_reply")
  (primaryKey := ["resident", "site", "sender", "conversation", "pause"]) orchestra]
structure ResidentAutoReplyRow where
  resident : String
  site : String
  /-- The bot's user id on `site`. -/
  sender : Int
  /-- `AutoReply.Place.key`. -/
  conversation : String
  /-- `AutoReply.Pause.id`. -/
  pause : String
  deriving Repr

/-- What a resident has spent on one budget day, in USD. See `Orchestra.Resident.Inbox`. -/
@[model (dbName := "resident_spend") (primaryKey := ["resident", "day"]) orchestra]
structure ResidentSpendRow where
  resident : String
  day : String
  usd : Float
  deriving Repr

/-- The daily budget an operator set for a resident, in USD, in force instead of the configured one;
    no row when none was set. See `Orchestra.Resident.Inbox`. -/
@[model (dbName := "resident_budget") (primaryKey := ["resident"]) orchestra]
structure ResidentBudgetRow where
  resident : String
  usd_per_day : Float
  set_at : String
  deriving Repr

/-- Where a sweep for completion notices has got to in `queue_entry_event`, by name. See
    `Orchestra.QueueNotify.startCursor`. -/
@[model (dbName := "queue_notify_cursor") (primaryKey := ["name"]) orchestra]
structure QueueNotifyCursorRow where
  name : String
  cursor : Int
  deriving Repr

/-- What the delivery loop knows about a resident beyond its record: wake failures in a row, when
    it may be tried again (epoch seconds), when recent turns were handed over (a JSON array of
    epoch seconds), and when its agent process's kleis token expires. See
    `Orchestra.Resident.Inbox`. -/
@[model (dbName := "resident_runtime") (primaryKey := ["resident"]) orchestra]
structure ResidentRuntimeRow where
  resident : String
  failures : Int
  retry_after : Int
  turn_stamps : String
  token_expires : Option Int
  deriving Repr

/-- A kleis token a session holds, by revocation id, until it is revoked: what a daemon that died
    holding it revokes at the next start. See `Orchestra.Interactive`. -/
@[model (dbName := "session_token") (primaryKey := ["revocation_id"]) orchestra]
structure SessionTokenRow where
  revocation_id : String
  session_id : String
  recorded_at : String
  deriving Repr

/-- The last poll of one backend's one authentication source: what the provider said, and when to
    ask again. See `Orchestra.Usage`. -/
@[model (dbName := "usage_source") (primaryKey := ["backend", "label"]) orchestra]
structure UsageSourceRow where
  backend : String
  label : String
  fetched_epoch : Option Int
  limits : String
  blocks : String
  last_used_tick : Option Int
  last_error : Option String
  poll_after : Option Int
  /-- The learned consumption estimate, as JSON (`Usage.Estimate`). Nullable: rows written before
      it existed have none, and read as nothing learned yet. -/
  estimate : Option String
  deriving Repr

/-- One window of usage history. Keyed by a generated id because the rows are a sequence rather
    than a set: `id` order is insertion order, which is the oldest-first order the history
    functions fold over. -/
@[model (dbName := "usage_window") orchestra]
structure UsageWindowRow where
  id : AutoKey
  backend : String
  label : String
  kind : String
  scope : Option String
  reset_epoch : Option Int
  start_epoch : Int
  last_epoch : Int
  peak_percent : Int
  last_percent : Int
  samples : Int
  deriving Repr

/-- What a listener has already seen, so a restart does not dispatch it all again. See
    `Orchestra.Listener`. -/
@[model (dbName := "listener_state") (primaryKey := ["name"]) orchestra]
structure ListenerStateRow where
  name : String
  last_checked : String
  enabled : Bool
  processed_ids : String
  dispatches : String
  /-- A long-poll source's checkpoint — for a Zulip feed, the last message id it has seen. -/
  checkpoint : Option String
  /-- What went wrong on the last attempt, while it is still wrong; for the dashboard. -/
  error : Option String
  /-- The revocation ids of the kleis tokens the source holds, as a JSON array: what a run that
      died without revoking them left live, revoked by the next one at its start. -/
  revocations : Option String
  deriving Repr

/-- A topic a resident asked to be told about (`docs/design/resident-sessions.md` §6). `key` is
    the feed's own key as compact JSON — for Zulip `{"stream": …, "topic": …}` — and
    `(resident, feed, key)` is unique. `expires_at` is when it lapses (the tool's `until`), if
    ever. -/
@[model (dbName := "resident_watch") orchestra]
structure ResidentWatchRow where
  id : AutoKey
  resident : String
  feed : String
  key : String
  note : Option String
  created_at : String
  expires_at : Option String
  deriving Repr

/-- A wake-up a resident (or its operator) scheduled (`docs/design/resident-sessions.md` §16):
    one-shot (`kind` `at`, `spec` the instant, ISO 8601) or recurring (`kind` `cron`, `spec` the
    five-field expression, read in `timezone`). `next_fire` is the epoch second it is next due —
    `NULL` once a one-shot has fired — and `last_fired` when it last was. `missed` is what is done
    with a run nobody was there for: `once` (delivered late, once) or `skip`. `trusted` is whether
    its deliveries are trusted inbox items: `false` for one made in a turn that carried no
    trusted item (`Resident.turnTrust`), and whatever the operator last set it to
    (`Resident.setScheduleTrust`). Rows written before the column were backfilled by migration
    `0024_resident_schedule_trust` (trusted when the operator made them); `NULL` reads as untrusted. -/
@[model (dbName := "resident_schedule") orchestra]
structure ResidentScheduleRow where
  id : AutoKey
  resident : String
  kind : String
  spec : String
  timezone : String
  prompt : String
  created_by : String
  created_at : String
  next_fire : Option Int
  last_fired : Option Int
  enabled : Bool
  missed : String
  trusted : Option Bool
  deriving Repr

/-- One store the legacy JSON import has carried over. The row is the marker that says so: it is
    written under its primary key before anything is read, so two processes starting at once
    cannot import the same directory twice. See `Orchestra.Store.Import`. -/
@[model (dbName := "legacy_import") (primaryKey := ["store"]) orchestra]
structure LegacyImportRow where
  store : String
  imported_at : String
  records : Int
  deriving Repr

/-- The schema the code declares: the model tables with their indexes attached.

    `@[model]` generates a table without indexes — which of a structure's fields are worth one is
    not something the structure says — so every index this database has is named here. Index names
    are unique across the whole database on both backends, hence the `idx_<table>_<columns>`
    spelling.

    Each index serves a query the stores actually run: `(created_at, id)` is the newest-first
    order every listing is in, `(status)` the filter the daemon and the dashboard count by, and
    the rest are the foreign-key-shaped lookups (a task's entry, a concert's steps, a listener's
    work) that used to be a scan of the whole directory. -/
def target : DatabaseRecipe :=
  (%database orchestra).recipe
    |>.withIndexes "task" (tableIndexes TaskRowIndex
        [{ name := "idx_task_created_at_id",
           keys := [{ column := .created_at, direction := .desc },
                    { column := .id, direction := .desc }] },
         { name := "idx_task_status", keys := [{ column := .status }] },
         { name := "idx_task_series", keys := [{ column := .series }] },
         { name := "idx_task_number", keys := [{ column := .number }], unique := true }])
    |>.withIndexes "queue_entry" (tableIndexes QueueEntryRowIndex
        [{ name := "idx_queue_entry_created_at_id",
           keys := [{ column := .created_at, direction := .desc },
                    { column := .id, direction := .desc }] },
         { name := "idx_queue_entry_status", keys := [{ column := .status }] },
         { name := "idx_queue_entry_task_id", keys := [{ column := .task_id }] },
         { name := "idx_queue_entry_concert_id", keys := [{ column := .concert_id }] },
         { name := "idx_queue_entry_spawned_by", keys := [{ column := .spawned_by }] },
         { name := "idx_queue_entry_continues_from", keys := [{ column := .continues_from }] },
         { name := "idx_queue_entry_listener_name", keys := [{ column := .listener_name }] },
         { name := "idx_queue_entry_client_external_id",
           keys := [{ column := .api_client }, { column := .external_id }],
           unique := true },
         { name := "idx_queue_entry_number", keys := [{ column := .number }], unique := true }])
    |>.withIndexes "record_number" (tableIndexes RecordNumberRowIndex
        [{ name := "idx_record_number_kind_record_id",
           keys := [{ column := .kind }, { column := .record_id }], unique := true }])
    |>.withIndexes "queue_entry_event" (tableIndexes QueueEntryEventRowIndex
        [{ name := "idx_queue_entry_event_entry_id", keys := [{ column := .entry_id }] }])
    |>.withIndexes "concert_run" (tableIndexes ConcertRunRowIndex
        [{ name := "idx_concert_run_started_at_id",
           keys := [{ column := .started_at, direction := .desc },
                    { column := .id, direction := .desc }] },
         { name := "idx_concert_run_status", keys := [{ column := .status }] }])
    |>.withIndexes "interactive_session" (tableIndexes InteractiveSessionRowIndex
        [{ name := "idx_interactive_session_created_at_id",
           keys := [{ column := .created_at, direction := .desc },
                    { column := .id, direction := .desc }] },
         { name := "idx_interactive_session_status", keys := [{ column := .status }] },
         { name := "idx_interactive_session_resident", keys := [{ column := .resident }],
           unique := true }])
    |>.withIndexes "resident_inbox" (tableIndexes ResidentInboxRowIndex
        [{ name := "idx_resident_inbox_key",
           keys := [{ column := .resident }, { column := .source }, { column := .event_id }],
           unique := true },
         { name := "idx_resident_inbox_resident_confirmed",
           keys := [{ column := .resident }, { column := .confirmed }] }])
    |>.withIndexes "resident_watch" (tableIndexes ResidentWatchRowIndex
        [{ name := "idx_resident_watch_key",
           keys := [{ column := .resident }, { column := .feed }, { column := .key }],
           unique := true }])
    |>.withIndexes "resident_schedule" (tableIndexes ResidentScheduleRowIndex
        [{ name := "idx_resident_schedule_resident", keys := [{ column := .resident }] }])
    |>.withIndexes "usage_window" (tableIndexes UsageWindowRowIndex
        [{ name := "idx_usage_window_backend_label_id",
           keys := [{ column := .backend }, { column := .label }, { column := .id }] }])

/-- The migrations, in the order they are applied. Appended to, never edited: a deployment that
    has recorded one is a deployment the next one has to run on top of. -/
def migrations : List Db.Migration.Migration :=
  [Orchestra.Store.Migrations.migration_0001_initial,
   Orchestra.Store.Migrations.migration_0002_usage_estimate,
   Orchestra.Store.Migrations.migration_0003_resolved_auth_source,
   Orchestra.Store.Migrations.migration_0004_task_run_state,
   Orchestra.Store.Migrations.migration_0005_kleis_source,
   Orchestra.Store.Migrations.migration_0006_resident_sessions,
   Orchestra.Store.Migrations.migration_0007_resident_feeds,
   Orchestra.Store.Migrations.migration_0008_resident_runtime,
   Orchestra.Store.Migrations.migration_0009_session_tokens,
   Orchestra.Store.Migrations.migration_0010_api_clients,
   Orchestra.Store.Migrations.migration_0011_execution_image,
   Orchestra.Store.Migrations.migration_0012_checkout,
   Orchestra.Store.Migrations.migration_0013_task_resources,
   Orchestra.Store.Migrations.migration_0014_resident_schedules,
   Orchestra.Store.Migrations.migration_0015_task_node_selector,
   Orchestra.Store.Migrations.migration_0016_queue_not_before,
   Orchestra.Store.Migrations.migration_0017_queue_entry_events,
   Orchestra.Store.Migrations.migration_0018_drop_project_fields,
   Orchestra.Store.Migrations.migration_0019_queue_entry_notify,
   Orchestra.Store.Migrations.migration_0020_queue_notify_cursor,
   Orchestra.Store.Migrations.migration_0021_record_numbers,
   Orchestra.Store.Migrations.migration_0022_record_number_unique,
   Orchestra.Store.Migrations.migration_0023_concert_run_status,
   Orchestra.Store.Migrations.migration_0024_resident_schedule_trust,
   Orchestra.Store.Migrations.migration_0025_resident_budget,
   Orchestra.Store.Migrations.migration_0026_queue_continues_from_index,
   Orchestra.Store.Migrations.migration_0027_resident_auto_reply]

end Orchestra.Store
