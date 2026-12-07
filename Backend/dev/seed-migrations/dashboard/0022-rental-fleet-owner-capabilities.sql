-- Rental fleets register with the RENTAL_FLEET_OWNER access type and get the same pages and
-- APIs as a normal fleet: create the role if missing and give it FLEET's capabilities and
-- legacy access_matrix rows. Re-runnable.

INSERT INTO atlas_dashboard.role
  (id, name, dashboard_access_type, description, accessible_roles, is_bpp_sync_needed, is_disabled, two_fa_exempt, created_at, updated_at)
SELECT md5(random()::text || clock_timestamp()::text)::uuid, 'RENTAL_FLEET_OWNER', 'RENTAL_FLEET_OWNER', 'rental fleet owner',
       f.accessible_roles, true, f.is_disabled, f.two_fa_exempt, now(), now()
FROM atlas_dashboard.role f
WHERE f.name = 'FLEET'
  AND NOT EXISTS (SELECT 1 FROM atlas_dashboard.role WHERE dashboard_access_type = 'RENTAL_FLEET_OWNER');

INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, rc.capability_id
FROM atlas_dashboard.role_capability rc
JOIN atlas_dashboard.role f ON f.id = rc.role_id AND f.name = 'FLEET'
CROSS JOIN atlas_dashboard.role r
WHERE r.dashboard_access_type = 'RENTAL_FLEET_OWNER'
ON CONFLICT DO NOTHING;

INSERT INTO atlas_dashboard.access_matrix (id, role_id, api_entity, user_action_type, user_access_type, created_at, updated_at)
SELECT md5(random()::text || clock_timestamp()::text || m.api_entity || m.user_action_type)::uuid, r.id, m.api_entity, m.user_action_type, m.user_access_type, now(), now()
FROM atlas_dashboard.access_matrix m
JOIN atlas_dashboard.role f ON f.id = m.role_id AND f.name = 'FLEET'
CROSS JOIN atlas_dashboard.role r
WHERE r.dashboard_access_type = 'RENTAL_FLEET_OWNER'
ON CONFLICT (role_id, api_entity, user_action_type) DO NOTHING;
