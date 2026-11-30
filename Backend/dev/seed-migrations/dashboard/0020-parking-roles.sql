-- Parking operators: capabilities, cluster (TICKET_PLACE) scoping and three roles. A cluster is a Parking ticket place and
-- its zones are its time-window services, run through the generic ticket dashboard routes.
--
-- City level (no resource_type): the city's clusters (GET /ticket/places?placeType=Parking) and city revenue. Cluster staff never get these.
-- Cluster level (resource_type TICKET_PLACE): /ticket/places/{placeId}/... and /ticketdashboard/ticketplace/{id}/info. The dashboard
-- gate reads the id after the "places" (or "ticketplace") path segment and checks it against person_resource_access
-- (no rows for the person = whole city; assign clusters with /person/{personId}/assignResourceAccess).
-- Creating a cluster, editing it and taking it live or back to draft are saves through /ticketdashboard/ticketplace/update
-- (parking_cluster.write, city-level: that route has no place id in its path).
--
-- The generator also emits capability_endpoint rows for the new routes (migrations-read-only/dashboard/API_AppManagement_Tickets.sql,
-- ON CONFLICT DO NOTHING); they are inserted here first so they carry the binding.

INSERT INTO atlas_dashboard.capability (id, domain, description, is_system) VALUES
    ('city-operations.parking.read', 'city-operations', 'See every parking cluster and the city''s parking revenue', false),
    ('city-operations.parking_cluster.read', 'city-operations', 'See a parking cluster and its zones'' occupancy', false),
    ('city-operations.parking_cluster.write', 'city-operations', 'Create a parking cluster, edit it, take it live or back to draft', false),
    ('city-operations.parking_revenue.read', 'city-operations', 'See a parking cluster''s revenue', false),
    ('city-operations.parking_marshal.execute', 'city-operations', 'Check parking tickets and take cash bookings in a cluster', false),
    ('city-operations.parking_bookings.read', 'city-operations', 'See the bookings of a parking cluster, by date, with the vehicle and the customer', false),
    ('city-operations.parking_cluster_details.read', 'city-operations', 'Read a parking cluster as the place editor shows it (zone shapes, rules, prices), read only', false)
ON CONFLICT (id) DO NOTHING;

UPDATE atlas_dashboard.capability
   SET resource_type = 'TICKET_PLACE'
 WHERE id IN ('city-operations.parking_cluster.read', 'city-operations.parking_revenue.read', 'city-operations.parking_marshal.execute',
              'city-operations.parking_bookings.read', 'city-operations.parking_cluster_details.read');

INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id, resource_id_param) VALUES
    ('city-operations.parking.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACES', NULL),
    -- Every parking role lists the city's clusters; the control-center home narrows them to the person's assigned ones.
    ('city-operations.parking_cluster.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACES', NULL),
    ('city-operations.parking.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_CITY_REVENUE', NULL),
    ('city-operations.parking_cluster.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_TICKETDASHBOARD_TICKETPLACE_UPDATE', NULL),
    ('city-operations.parking_cluster.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKETS_TICKETDASHBOARD_TICKETPLACE_INFO', 'param:ticketplace'),
    ('city-operations.parking_cluster.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_SERVICE_OCCUPANCY', 'param:places'),
    ('city-operations.parking_revenue.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_REVENUE', 'param:places'),
    ('city-operations.parking_marshal.execute', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_BOOKINGS_VERIFY_V2', NULL), -- any cluster's ticket
    ('city-operations.parking_marshal.execute', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACES_DIRECT_BOOK', 'param:places'),
    -- The ticket-place bookings route is shared with every other ticket place; this capability scopes a parking person to their
    -- own clusters by the place id in /ticket/places/{placeId}/bookings/list. Holders of ticket_booking.read are not affected.
    ('city-operations.parking_bookings.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_BOOKINGS', 'param:places'),
    ('city-operations.parking_cluster_details.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKETS_TICKETDASHBOARD_TICKETPLACE_INFO', 'param:ticketplace')
ON CONFLICT (capability_id, server_name, endpoint_id) DO UPDATE SET resource_id_param = EXCLUDED.resource_id_param;

INSERT INTO atlas_dashboard.role (id, name, dashboard_access_type, description, created_at, updated_at)
SELECT 'f6f28cb6-90ed-425f-b689-d068dff633d0', 'PARKING_CITY_MANAGER', 'DASHBOARD_USER', 'Runs parking for a city: all clusters, zones, revenue', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_dashboard.role WHERE name = 'PARKING_CITY_MANAGER');
INSERT INTO atlas_dashboard.role (id, name, dashboard_access_type, description, created_at, updated_at)
SELECT '74d85886-66ad-43c9-8344-eed2249e3b75', 'PARKING_AREA_MANAGER', 'DASHBOARD_USER', 'Runs the parking clusters assigned to them', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_dashboard.role WHERE name = 'PARKING_AREA_MANAGER');
INSERT INTO atlas_dashboard.role (id, name, dashboard_access_type, description, created_at, updated_at)
SELECT 'ccffc66d-1e2c-41dd-9998-92c69a686e1a', 'PARKING_MARSHAL', 'DASHBOARD_USER', 'Checks tickets and takes cash in the parking clusters assigned to them', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_dashboard.role WHERE name = 'PARKING_MARSHAL');

-- City manager: city level + every cluster (no person_resource_access rows) + the zone editor.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking.read'), ('city-operations.parking_cluster.read'),
             ('city-operations.parking_cluster.write'), ('city-operations.parking_revenue.read'), ('city-operations.parking_marshal.execute'),
             ('city-operations.ticket_place.read'), ('city-operations.ticket_place.write'),
             ('city-operations.parking_bookings.read')) AS c(cap)
WHERE r.name = 'PARKING_CITY_MANAGER' ON CONFLICT DO NOTHING;

-- Area manager: their clusters' occupancy, revenue and marshal actions; taking a cluster live stays with the city manager.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_cluster.read'), ('city-operations.parking_revenue.read'), ('city-operations.parking_marshal.execute'),
             ('city-operations.parking_bookings.read'), ('city-operations.parking_cluster_details.read')) AS c(cap)
WHERE r.name = 'PARKING_AREA_MANAGER' ON CONFLICT DO NOTHING;

-- Marshal: their clusters' occupancy, ticket checks and cash bookings.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_cluster.read'), ('city-operations.parking_marshal.execute'), ('city-operations.parking_bookings.read')) AS c(cap)
WHERE r.name = 'PARKING_MARSHAL' ON CONFLICT DO NOTHING;

-- Parking towing (vehicle_recovery rows of type Towing, see SharedLogic/Towing.hs): cluster level (resource_type TICKET_PLACE), scoped
-- by the place id after "places" in /ticket/places/{placeId}/towing... One capability per group of actions, so the gate decides who may do what:
-- read (see), manage (assign, cancel, pay, release), field (photos and field steps), waive (waive the fee).
INSERT INTO atlas_dashboard.capability (id, domain, description, is_system, resource_type) VALUES
    ('city-operations.parking_towing.read', 'city-operations', 'See the towings of a parking cluster, with their photos and fee', false, 'TICKET_PLACE'),
    ('city-operations.parking_towing.manage', 'city-operations', 'Assign, cancel, take payment for and release the towings of a parking cluster', false, 'TICKET_PLACE'),
    ('city-operations.parking_towing.field', 'city-operations', 'Move a towing through its field steps and add photos', false, 'TICKET_PLACE'),
    ('city-operations.parking_towing.waive', 'city-operations', 'Waive the fee of a towing', false, 'TICKET_PLACE')
ON CONFLICT (id) DO UPDATE SET resource_type = EXCLUDED.resource_type, description = EXCLUDED.description;

INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id, resource_id_param) VALUES
    ('city-operations.parking_towing.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWINGS', 'param:places'),
    ('city-operations.parking_towing.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWING', 'param:places'),
    ('city-operations.parking_towing.manage', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_MANAGE', 'param:places'),
    ('city-operations.parking_towing.field', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_MEDIA', 'param:places'),
    ('city-operations.parking_towing.field', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_FIELD', 'param:places'),
    ('city-operations.parking_towing.waive', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_WAIVE_FEE', 'param:places')
ON CONFLICT (capability_id, server_name, endpoint_id) DO UPDATE SET resource_id_param = EXCLUDED.resource_id_param;

INSERT INTO atlas_dashboard.role (id, name, dashboard_access_type, description, created_at, updated_at)
SELECT '4e8a2525-67d2-4cc7-b374-039f7c79b053', 'TOWING_AGENCY', 'DASHBOARD_USER', 'Runs the towings of the parking clusters assigned to them: assigns agents, takes payment, releases vehicles', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_dashboard.role WHERE name = 'TOWING_AGENCY');
INSERT INTO atlas_dashboard.role (id, name, dashboard_access_type, description, created_at, updated_at)
SELECT '20eece9d-433b-460b-8c04-c4582dcebdc3', 'TOWING_AGENT', 'DASHBOARD_USER', 'Moves a towing through its field steps, with photos, in the parking clusters assigned to them', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_dashboard.role WHERE name = 'TOWING_AGENT');

-- City manager: sees every towing, assigns, cancels, takes payment, releases and is the only one who waives a fee.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_towing.read'), ('city-operations.parking_towing.manage'), ('city-operations.parking_towing.waive')) AS c(cap)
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

-- Towing agent: the field side only.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.cap FROM atlas_dashboard.role r,
     (VALUES ('city-operations.parking_towing.read'), ('city-operations.parking_towing.field')) AS c(cap)
WHERE r.name = 'TOWING_AGENT' ON CONFLICT DO NOTHING;
