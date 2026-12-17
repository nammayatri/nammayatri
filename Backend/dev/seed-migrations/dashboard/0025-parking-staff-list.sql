-- Parking staff list for the city manager and the towing agency, and marshal management for the area manager. Runs after 0024 (parking_staff.manage). Safe to run again.
--
-- GET /{merchantId}/person/list is gated by the endpoint id DASHBOARD_USER_PT_LIST, which only admin.user.read was bound to. The gate is
-- ANY-of (Tools/Auth/Capability.hs `enforce`), so binding it to parking_staff.manage as well lets its holders list people without
-- admin.user.read. The list is limited in code (Person.ptList) to the roles in the caller's accessible_roles: the city manager sees area
-- managers, marshals and towing agencies; an agency sees tow agents; an area manager sees marshals.
--
-- The area manager also gets parking_staff.manage (create a marshal, change a marshal's clusters) and may assign only the marshal role.
-- A new marshal's clusters must be among the area manager's own (Person.checkClusters), so they cannot reach beyond their clusters.

INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES
    ('city-operations.parking_staff.manage', 'DASHBOARD', 'DASHBOARD_USER_PT_LIST')
ON CONFLICT (capability_id, server_name, endpoint_id) DO NOTHING;

INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, 'city-operations.parking_staff.manage' FROM atlas_dashboard.role r
WHERE r.name = 'PARKING_AREA_MANAGER' ON CONFLICT DO NOTHING;

-- accessible_roles holds role ids; existing entries are kept (union).
UPDATE atlas_dashboard.role am
SET accessible_roles = ARRAY(SELECT DISTINCT unnest(am.accessible_roles || ARRAY(
        SELECT id FROM atlas_dashboard.role WHERE name = 'PARKING_MARSHAL')))
WHERE am.name = 'PARKING_AREA_MANAGER';
