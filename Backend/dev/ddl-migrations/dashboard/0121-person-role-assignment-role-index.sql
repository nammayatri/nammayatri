-- Who holds a role through an active assignment is read by role (findAllActiveByRoleId: disabling a role, changing
-- its second factor). The other indexes start with the person or the scope, so this read had none.
-- CONCURRENTLY so the build does not block writes; run outside a transaction.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_person_role_assignment_role_id_status
  ON atlas_dashboard.person_role_assignment USING btree (role_id, status);
