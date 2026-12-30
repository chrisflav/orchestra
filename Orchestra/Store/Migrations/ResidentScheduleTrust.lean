import Db

/-!
# `0024_resident_schedule_trust`

Adds `resident_schedule.trusted`: whether a schedule's deliveries reach its resident as trusted
inbox items. A schedule the resident makes in a turn that carried an untrusted item — a message
from a sender outside `allow_senders`, a listener event marked untrusted — is not, so what such a
sender asked for does not come back later as the resident's own trusted wake-up.

Existing rows are backfilled with `trusted = (created_by = 'operator')`: which of the resident's own
schedules came from an untrusted turn was never recorded, so only the ones the operator made over
the API keep being trusted. The column stays nullable; a NULL read later counts as untrusted.
-/

namespace Orchestra.Store.Migrations

def migration_0024_resident_schedule_trust : Db.Migration.Migration where
  name := "0024_resident_schedule_trust"
  steps := [
    .addColumn "resident_schedule" "trusted" { type := .bool, nullable := true },
    .sql "UPDATE resident_schedule SET trusted = (created_by = 'operator') WHERE trusted IS NULL"]

end Orchestra.Store.Migrations
