-- Parking staff creation without admin.user.write.
-- Runs after 0020 (parking roles) and 0023 (TOWING_AGENCY, TOWING_AGENT). Safe to run again.
--
-- POST /{merchantId}/person/bulkUpsert (and its bulkCreate alias) is gated by the endpoint id DASHBOARD_USER_BULK_CREATE, which only
-- admin.user.write was bound to. A second capability is bound to the same id (the gate is ANY-of, Tools/Auth/Capability.hs `enforce`);
-- the two capabilities are otherwise unrelated, and no parking role gets admin.user.write.
-- What a holder may create is limited in code (Domain/Action/Dashboard/Person.hs, bulkUpsert) and by accessible_roles below.

INSERT INTO atlas_dashboard.capability (id, domain, description, is_system) VALUES
    ('city-operations.parking_staff.manage', 'city-operations', 'Create parking staff: area managers, marshals and towing agencies with their entity (city manager), tow agents for the agency''s own entity (agency)', false)
ON CONFLICT (id) DO UPDATE SET description = EXCLUDED.description;

INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES
    ('city-operations.parking_staff.manage', 'DASHBOARD', 'DASHBOARD_USER_BULK_CREATE'),
    -- POST /{merchantId}/person/setClusters: replaces the clusters of an area manager or marshal (Person.setPersonClusters).
    ('city-operations.parking_staff.manage', 'DASHBOARD', 'DASHBOARD_USER_SET_CLUSTERS')
ON CONFLICT (capability_id, server_name, endpoint_id) DO NOTHING;

INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, 'city-operations.parking_staff.manage' FROM atlas_dashboard.role r
WHERE r.name IN ('PARKING_CITY_MANAGER', 'TOWING_AGENCY') ON CONFLICT DO NOTHING;

-- accessible_roles holds role ids. The city manager may assign the two cluster roles and the towing agency, the agency only the tow agent.
-- Existing entries are kept (union), so roles an operator added by hand are not dropped.
UPDATE atlas_dashboard.role cm
SET accessible_roles = ARRAY(SELECT DISTINCT unnest(cm.accessible_roles || ARRAY(
        SELECT id FROM atlas_dashboard.role WHERE name IN ('PARKING_AREA_MANAGER', 'PARKING_MARSHAL', 'TOWING_AGENCY'))))
WHERE cm.name = 'PARKING_CITY_MANAGER';

UPDATE atlas_dashboard.role ag
SET accessible_roles = ARRAY(SELECT DISTINCT unnest(ag.accessible_roles || ARRAY(
        SELECT id FROM atlas_dashboard.role WHERE name = 'TOWING_AGENT')))
WHERE ag.name = 'TOWING_AGENCY';

-- Verification: neither role may hold admin.user.write (expect 0 rows).
-- SELECT r.name FROM atlas_dashboard.role_capability rc JOIN atlas_dashboard.role r ON r.id = rc.role_id
--  WHERE rc.capability_id = 'admin.user.write' AND r.name IN ('PARKING_CITY_MANAGER', 'TOWING_AGENCY');
