import Db

/-!
# `0025_resident_budget`

The daily budget an operator set for a resident from the dashboard, the API or the CLI, in place of
the one its identity (or `residents.budget_per_day`) configures (`docs/design/resident-sessions.md`
§8). No row means the configured one is in force. In the database rather than written back to
`identity.json`: a deployment may generate that file, and would put the old figure back.
-/

namespace Orchestra.Store.Migrations

def migration_0025_resident_budget : Db.Migration.Migration where
  name := "0025_resident_budget"
  steps := [
    .createTable "resident_budget"
      { columns := .ofList
          [("resident", { type := .text, nullable := false }),
           ("usd_per_day", { type := .float, nullable := false }),
           ("set_at", { type := .text, nullable := false })],
        primaryKey := ["resident"] }]

end Orchestra.Store.Migrations
