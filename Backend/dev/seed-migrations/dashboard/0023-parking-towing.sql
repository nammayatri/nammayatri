-- Parking towing: the capabilities, endpoint bindings, roles and grants for towing (vehicle_recovery rows of type Towing).
-- Runs after 0020 (it grants to PARKING_CITY_MANAGER and PARKING_AREA_MANAGER, created there) and is safe to run again.
-- Violations are in 0022.

-- Parking towing (vehicle_recovery rows of type Towing, see SharedLogic/Towing.hs): cluster level (resource_type TICKET_PLACE), scoped
-- by the place id after "places" in /ticket/places/{placeId}/towing... One capability per group of actions, so the gate decides who may do what:
-- read (see), manage (assign, cancel, pay, release), field (photos and field steps), waive (waive the fee).
INSERT INTO atlas_dashboard.capability (id, domain, description, is_system, resource_type) VALUES
    ('city-operations.parking_towing.read', 'city-operations', 'See the towings of a parking cluster, with their photos and fee', false, 'TICKET_PLACE'),
    ('city-operations.parking_towing.manage', 'city-operations', 'Accept, assign an agent to, cancel, take payment for and release the towings of a parking cluster', false, 'TICKET_PLACE'),
    ('city-operations.parking_towing.field', 'city-operations', 'Move a towing through its field steps and add photos', false, 'TICKET_PLACE'),
    ('city-operations.parking_towing.waive', 'city-operations', 'Waive the fee of a towing', false, 'TICKET_PLACE'),
    ('city-operations.parking_towing.dispatch', 'city-operations', 'Give a towing to one of the towing agencies, or change its agency until the field work starts', false, 'TICKET_PLACE')
ON CONFLICT (id) DO UPDATE SET resource_type = EXCLUDED.resource_type, description = EXCLUDED.description;

INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id, resource_id_param) VALUES
    ('city-operations.parking_towing.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWINGS', 'param:places'),
    ('city-operations.parking_towing.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWING', 'param:places'),
    ('city-operations.parking_towing.manage', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_MANAGE', 'param:places'),
    -- The tow agent holds `field` only: it reads one towing, and the list of its own towings, through these two
    -- (the list gives an agent only its own towings, whatever is asked).
    ('city-operations.parking_towing.field', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWING', 'param:places'),
    ('city-operations.parking_towing.field', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWINGS', 'param:places'),
    -- Towing photos are uploaded through the violations media route (0022 binds it to parking_violation.write).
    ('city-operations.parking_towing.field', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATION_MEDIA', 'param:places'),
    ('city-operations.parking_towing.field', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_FIELD', 'param:places'),
    ('city-operations.parking_towing.waive', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_WAIVE_FEE', 'param:places'),
    ('city-operations.parking_towing.dispatch', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWING_AGENCIES', 'param:places'),
    ('city-operations.parking_towing.dispatch', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_AGENCY', 'param:places')
ON CONFLICT (capability_id, server_name, endpoint_id) DO UPDATE SET resource_id_param = EXCLUDED.resource_id_param;

-- Removes the bindings of two routes an earlier run of this file had; they are merged into the ones above.
DELETE FROM atlas_dashboard.capability_endpoint
WHERE endpoint_id IN ('RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWINGS_MINE', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_MEDIA');

INSERT INTO atlas_dashboard.role (id, name, dashboard_access_type, description, created_at, updated_at)
SELECT '4e8a2525-67d2-4cc7-b374-039f7c79b053', 'TOWING_AGENCY', 'DASHBOARD_USER', 'Runs the towings of the parking clusters assigned to them: assigns agents, takes payment, releases vehicles', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_dashboard.role WHERE name = 'TOWING_AGENCY');
INSERT INTO atlas_dashboard.role (id, name, dashboard_access_type, description, created_at, updated_at)
SELECT '20eece9d-433b-460b-8c04-c4582dcebdc3', 'TOWING_AGENT', 'DASHBOARD_USER', 'Moves a towing through its field steps, with photos, in the parking clusters assigned to them', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_dashboard.role WHERE name = 'TOWING_AGENT');

-- City manager: sees every towing, gives a towing to an agency or changes its agency, cancels, takes payment, adds the release photos and
-- releases, and is the only one who waives a fee. (`field` lets it add photos only: moving a towing on stays with its agent and agency.)
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_towing.read'), ('city-operations.parking_towing.manage'), ('city-operations.parking_towing.waive'), ('city-operations.parking_towing.dispatch'), ('city-operations.parking_towing.field')) AS c(cap)
WHERE r.name = 'PARKING_CITY_MANAGER' ON CONFLICT DO NOTHING;

-- Area manager: sees the towings of their clusters.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_towing.read')) AS c(cap)
WHERE r.name = 'PARKING_AREA_MANAGER' ON CONFLICT DO NOTHING;

-- Towing agency: the office side (assign, payment, release) and the field side.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_towing.read'), ('city-operations.parking_towing.manage'), ('city-operations.parking_towing.field')) AS c(cap)
WHERE r.name = 'TOWING_AGENCY' ON CONFLICT DO NOTHING;

-- Towing agent: the field side only. It has no `read`; the towing list is also bound to `field`, and it gives an agent only its own
-- towings. The delete removes the `read` an earlier run of this file gave the role.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_towing.field')) AS c(cap)
WHERE r.name = 'TOWING_AGENT' ON CONFLICT DO NOTHING;
DELETE FROM atlas_dashboard.role_capability
WHERE capability_id = 'city-operations.parking_towing.read'
  AND role_id IN (SELECT id FROM atlas_dashboard.role WHERE name = 'TOWING_AGENT');
