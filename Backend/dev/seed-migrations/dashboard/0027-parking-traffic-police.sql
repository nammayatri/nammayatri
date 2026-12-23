-- Traffic police for parking violations. Runs after 0020 (parking roles), 0022 (violations) and 0024 (staff creation); safe to run again.
-- A police login is cluster scoped, like an area manager: it sees the violations of its clusters and approves or rejects the fines
-- (clamping, towing; warnings are approved on creation). The city manager gives it clusters when creating it. E-challan comes with the
-- Parivahan integration.

INSERT INTO atlas_dashboard.role (id, name, dashboard_access_type, description, created_at, updated_at)
SELECT '1dba0034-a099-4675-b404-550529ecd282', 'TRAFFIC_POLICE', 'DASHBOARD_USER', 'Sees the parking violations of its clusters and approves or rejects the fines', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_dashboard.role WHERE name = 'TRAFFIC_POLICE');

-- Read and decide in its clusters (0022).
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_violation.read'), ('city-operations.parking_violation.approve')) AS c(cap)
WHERE r.name = 'TRAFFIC_POLICE' ON CONFLICT DO NOTHING;

-- The city manager creates police logins (0024 staff creation); existing entries are kept.
UPDATE atlas_dashboard.role cm
SET accessible_roles = ARRAY(SELECT DISTINCT unnest(cm.accessible_roles || ARRAY(
        SELECT id FROM atlas_dashboard.role WHERE name = 'TRAFFIC_POLICE')))
WHERE cm.name = 'PARKING_CITY_MANAGER';
