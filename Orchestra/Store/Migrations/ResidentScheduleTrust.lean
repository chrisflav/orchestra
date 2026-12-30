import Db

/-!
# `0024_resident_schedule_trust`

Adds `resident_schedule.trusted`: whether a schedule's deliveries reach its resident as trusted
inbox items. A schedule the resident makes in a turn that carried no trusted item, or that
carried any other untrusted item — a message from a sender outside `allow_senders`, a listener
event or a schedule's wake-up marked untrusted, a queue notice quoting its run's prompt or
answer — is not, so what such a sender asked for
does not come back later as the resident's own trusted wake-up (`Resident.turnTrust`).

Existing rows are backfilled with `trusted = (created_by = 'operator')`: what the turn that made
one of the resident's own schedules carried was never recorded, so only the ones the operator made
over the API keep being trusted. The column stays nullable; a NULL read later counts as untrusted.
An operator who knows a resident-made schedule to be wanted re-marks it with
`orchestra resident schedule-trust NAME ID trusted` (or
`PUT /api/v1/residents/{name}/schedules/{id}/trust`); `orchestra resident schedules NAME` lists
which are untrusted.
-/

namespace Orchestra.Store.Migrations

def migration_0024_resident_schedule_trust : Db.Migration.Migration where
  name := "0024_resident_schedule_trust"
  steps := [
    .addColumn "resident_schedule" "trusted" { type := .bool, nullable := true },
    .sql "UPDATE resident_schedule SET trusted = (created_by = 'operator') WHERE trusted IS NULL"]

end Orchestra.Store.Migrations
