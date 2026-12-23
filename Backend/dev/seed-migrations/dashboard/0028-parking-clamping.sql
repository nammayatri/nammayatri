-- Parking clamping: its own routes, /ticket/places/{placeId}/clamping... (vehicle_recovery rows of type Clamping, see
-- SharedLogic/Towing.hs), and its own capabilities, parking_clamping.*, beside parking_towing.* (0023). Runs after 0020 (parking roles),
-- 0022 (violations) and 0023 (towing); safe to run again. Cluster level (resource_type TICKET_PLACE), scoped by the place id.
INSERT INTO atlas_dashboard.capability (id, domain, description, is_system, resource_type) VALUES
    ('city-operations.parking_clamping.read', 'city-operations', 'See the clampings of a parking cluster, with their photos and fine', false, 'TICKET_PLACE'),
    ('city-operations.parking_clamping.manage', 'city-operations', 'Cancel, take the fine for and remove the clamp of the clampings of a parking cluster', false, 'TICKET_PLACE'),
    ('city-operations.parking_clamping.field', 'city-operations', 'Clamp a vehicle and add photos', false, 'TICKET_PLACE'),
    ('city-operations.parking_clamping.waive', 'city-operations', 'Waive the fine of a clamping', false, 'TICKET_PLACE')
ON CONFLICT (id) DO UPDATE SET resource_type = EXCLUDED.resource_type, description = EXCLUDED.description;

INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id, resource_id_param) VALUES
    ('city-operations.parking_clamping.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_CLAMPINGS', 'param:places'),
    ('city-operations.parking_clamping.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_CLAMPING', 'param:places'),
    ('city-operations.parking_clamping.manage', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_MANAGE', 'param:places'),
    ('city-operations.parking_clamping.field', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_FIELD', 'param:places'),
    ('city-operations.parking_clamping.field', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATION_MEDIA', 'param:places'),
    ('city-operations.parking_clamping.waive', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_WAIVE_FEE', 'param:places')
ON CONFLICT (capability_id, server_name, endpoint_id) DO UPDATE SET resource_id_param = EXCLUDED.resource_id_param;

-- Any marshal or area manager of the cluster clamps, collects the fine and removes the clamp; the city manager also waives.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_clamping.read'), ('city-operations.parking_clamping.manage'), ('city-operations.parking_clamping.field')) AS c(cap)
WHERE r.name IN ('PARKING_CITY_MANAGER', 'PARKING_AREA_MANAGER', 'PARKING_MARSHAL') ON CONFLICT DO NOTHING;
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, 'city-operations.parking_clamping.waive' FROM atlas_dashboard.role r
WHERE r.name = 'PARKING_CITY_MANAGER' ON CONFLICT DO NOTHING;
