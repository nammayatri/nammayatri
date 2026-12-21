-- Marshal duties and attendance (approval_request rows, see SharedLogic/ParkingDuty.hs). Runs after 0020 (parking roles). Safe to run again.
-- Cluster level (resource_type TICKET_PLACE), scoped by the place id after "places" in /ticket/places/{placeId}/duties...
-- Managers allocate, edit and mark leave; a marshal lists only their own duties (narrowed in code) and checks in and out of them.
-- The check-in photo is uploaded through /violations/media, which marshals already hold (0022).

INSERT INTO atlas_dashboard.capability (id, domain, description, is_system, resource_type) VALUES
    ('city-operations.parking_duty.write', 'city-operations', 'Allocate marshals to the zones of a cluster, edit their duties and mark leave', false, 'TICKET_PLACE'),
    ('city-operations.parking_duty.read', 'city-operations', 'See the duties and attendance of a cluster (a marshal sees only their own)', false, 'TICKET_PLACE'),
    ('city-operations.parking_duty.self', 'city-operations', 'Check in and out of one''s own duty in a cluster', false, 'TICKET_PLACE')
ON CONFLICT (id) DO UPDATE SET resource_type = EXCLUDED.resource_type, description = EXCLUDED.description;

INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id, resource_id_param) VALUES
    ('city-operations.parking_duty.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTIES', 'param:places'),
    ('city-operations.parking_duty.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTY_UPDATE', 'param:places'),
    ('city-operations.parking_duty.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_DUTY_OPTIONS', 'param:places'),
    ('city-operations.parking_duty.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_DUTIES', 'param:places'),
    ('city-operations.parking_duty.self', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTY_CHECK_IN', 'param:places'),
    ('city-operations.parking_duty.self', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTY_CHECK_OUT', 'param:places')
ON CONFLICT (capability_id, server_name, endpoint_id) DO UPDATE SET resource_id_param = EXCLUDED.resource_id_param;

INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_duty.write'), ('city-operations.parking_duty.read')) AS c(cap)
WHERE r.name IN ('PARKING_CITY_MANAGER', 'PARKING_AREA_MANAGER') ON CONFLICT DO NOTHING;

INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_duty.read'), ('city-operations.parking_duty.self')) AS c(cap)
WHERE r.name = 'PARKING_MARSHAL' ON CONFLICT DO NOTHING;
