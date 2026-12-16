-- Parking violations (approval_request rows, see SharedLogic/ParkingViolation.hs): raise and read in a cluster, approve or reject
-- in a cluster. Cluster level (resource_type TICKET_PLACE), scoped by the place id after "places" in /ticket/places/{placeId}/violations...
-- The city-wide list (GET /ticket/violations) is under city-operations.parking.read (0020).

INSERT INTO atlas_dashboard.capability (id, domain, description, is_system, resource_type) VALUES
    ('city-operations.parking_violation.write', 'city-operations', 'Report a parking violation in a cluster, with photos', false, 'TICKET_PLACE'),
    ('city-operations.parking_violation.read', 'city-operations', 'See the parking violations of a cluster, with their photos', false, 'TICKET_PLACE'),
    ('city-operations.parking_violation.approve', 'city-operations', 'Approve or reject the parking violations of a cluster', false, 'TICKET_PLACE')
ON CONFLICT (id) DO UPDATE SET resource_type = EXCLUDED.resource_type, description = EXCLUDED.description;

INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id, resource_id_param) VALUES
    ('city-operations.parking_violation.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATION_MEDIA', 'param:places'),
    ('city-operations.parking_violation.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATIONS', 'param:places'),
    ('city-operations.parking_violation.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_VIOLATIONS', 'param:places'),
    ('city-operations.parking_violation.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_VIOLATION', 'param:places'),
    ('city-operations.parking_violation.approve', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATION_RESPOND', 'param:places'),
    ('city-operations.parking.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_CITY_VIOLATIONS', NULL)
ON CONFLICT (capability_id, server_name, endpoint_id) DO UPDATE SET resource_id_param = EXCLUDED.resource_id_param;

INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_violation.write'), ('city-operations.parking_violation.read'), ('city-operations.parking_violation.approve')) AS c(cap)
WHERE r.name IN ('PARKING_CITY_MANAGER', 'PARKING_AREA_MANAGER') ON CONFLICT DO NOTHING;

INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_violation.write'), ('city-operations.parking_violation.read')) AS c(cap)
WHERE r.name = 'PARKING_MARSHAL' ON CONFLICT DO NOTHING;
