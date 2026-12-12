import Db

/-!
# `0018_drop_project_fields`

Drops the columns the projects subsystem kept on queue entries and task records: `project_id`,
`issue_id` and `role` on both, and `scope_root` on `queue_entry`, with the three indexes over them.
The subsystem is gone, and nothing reads or writes them any more. An installation whose rows still
carry values loses only those values: every entry and record loads as it did, as a plain task.
-/

namespace Orchestra.Store.Migrations

def migration_0018_drop_project_fields : Db.Migration.Migration where
  name := "0018_drop_project_fields"
  steps := [
    .dropIndex "queue_entry" "idx_queue_entry_project_id",
    .dropIndex "queue_entry" "idx_queue_entry_issue_id",
    .dropIndex "task" "idx_task_issue_id",
    .dropColumn "queue_entry" "project_id",
    .dropColumn "queue_entry" "issue_id",
    .dropColumn "queue_entry" "role",
    .dropColumn "queue_entry" "scope_root",
    .dropColumn "task" "project_id",
    .dropColumn "task" "issue_id",
    .dropColumn "task" "role"]

end Orchestra.Store.Migrations
