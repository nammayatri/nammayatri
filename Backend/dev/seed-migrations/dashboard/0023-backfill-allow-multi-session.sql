-- One-time backfill of person.allow_multi_session after dev/ddl-migrations adds the (NULL-able)
-- column. This preserves the behaviour of the removed role-based allowsMultiSession policy: fleet
-- owners (FLEET_OWNER / RENTAL_FLEET_OWNER) were allowed concurrent sessions, so existing such
-- persons get allow_multi_session = true; everyone else stays single-session (NULL -> treated as
-- False in code).
--
-- Access type is resolved the same way the application does (resolveDashboardAccessType): the
-- person's denormalised dashboard_access_type when set, otherwise their role's.
--
-- Rerun-safe by construction: only rows whose allow_multi_session IS NULL are touched, so a value
-- set here, at the column's steady-state population, or by any later change can never be overwritten.
UPDATE atlas_dashboard.person p
  SET allow_multi_session = true
  FROM atlas_dashboard.role r
  WHERE p.role_id = r.id
    AND p.allow_multi_session IS NULL
    AND COALESCE(p.dashboard_access_type, r.dashboard_access_type) IN ('FLEET_OWNER', 'RENTAL_FLEET_OWNER');
