import Lean.Data.Json

open Lean (Json)

/-!
# The projects subsystem, removed

Orchestra used to carry a projects subsystem: projects, issues and claims on a taxis tracker, role
templates dispatched onto them by the `project-dispatcher` and `label-dispatcher` listeners, and
the issue tools an agent worked them with. It is gone. Taxis is a standalone tracker that an agent
reaches on its own, through kleis or the taxis CLI; orchestra no longer integrates it.

Configuration still written against it is refused where it is read, with `projectsRemoved`, rather
than ignored: a listener that silently stopped dispatching, or a task that silently lost a tool it
was told to use, would fail far from the line that has to change. Records already stored are
history and load as before; the columns that held the subsystem's fields were dropped
(`Store.Migrations.migration_0018_drop_project_fields`), and the JSON readers skip those fields.
-/

namespace Orchestra

/-- The error for configuration that still uses the projects subsystem. `what` says what to
    remove. -/
def projectsRemoved (what : String) : String :=
  s!"the projects subsystem was removed from orchestra (taxis is no longer integrated); remove {what}"

/-- The tool names and permission groups that belonged to the projects subsystem. -/
def removedProjectTools : List String :=
  [ "manage_issues", "work_issues", "review_issues"
  , "list_projects", "list_issues", "get_issue", "create_issue", "update_issue", "list_labels"
  , "list_actors", "complete_project", "list_open_issues", "claim_issue", "release_claim"
  , "split_issue", "attach_pr", "propose_complete", "list_issue_comments", "comment_issue"
  , "list_context", "add_context", "update_context", "list_issues_in_review", "decide_issue"
  , "project_info" ]

/-- Refuse a tool list naming any of `removedProjectTools`. `where_` says where the list was
    written, for the message. -/
def checkNoProjectTools (where_ : String) (tools : List String) : Except String Unit :=
  match tools.filter removedProjectTools.contains with
  | []      => .ok ()
  | removed => .error (projectsRemoved
      s!"{", ".intercalate removed} from {where_}")

/-- The JSON fields of a task description that belonged to the projects subsystem. -/
def removedTaskFields : List String := ["project_id", "issue_id", "role", "scope_root"]

/-- Refuse a task description (a task file, a queue request, a listener action) that sets one of
    `removedTaskFields`. Only for configuration: stored records are read without it. -/
def checkNoProjectFields (where_ : String) (j : Json) : Except String Unit :=
  match removedTaskFields.filter (fun f => (j.getObjVal? f).toOption.isSome) with
  | []      => .ok ()
  | present => .error (projectsRemoved
      s!"{", ".intercalate (present.map (s!"'{·}'"))} from {where_}")

/-- Refuse a configuration directory that still holds role templates: any `*.json` under
    `rolesDir` (`<config>/roles`). A role was what a dispatcher spawned; with the dispatchers gone
    the files do nothing, and leaving them in place would look like a configuration that works.
    A missing directory is fine. -/
def checkNoRoleTemplates (rolesDir : System.FilePath) : IO (Except String Unit) := do
  unless ← rolesDir.pathExists do return .ok ()
  let entries ← try rolesDir.readDir catch _ => pure #[]
  let files := entries.filter (·.fileName.endsWith ".json")
  if files.isEmpty then return .ok ()
  return .error (projectsRemoved s!"the role templates in {rolesDir}")

end Orchestra
