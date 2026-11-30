-- {"api":"GetTicketServiceOccupancy","migration":"capability","param":"city-operations.parking_cluster.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_cluster.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_SERVICE_OCCUPANCY' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceRevenue","migration":"capability","param":"city-operations.parking_revenue.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_revenue.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_REVENUE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketCityRevenue","migration":"capability","param":"city-operations.parking.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_CITY_REVENUE' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostTicketPlaceViolationMedia","migration":"capability","param":"city-operations.parking_violation.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_violation.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATION_MEDIA' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceViolations","migration":"capability","param":"city-operations.parking_violation.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_violation.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATIONS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceViolations","migration":"capability","param":"city-operations.parking_violation.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_violation.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_VIOLATIONS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceViolation","migration":"capability","param":"city-operations.parking_violation.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_violation.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_VIOLATION' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketCityViolations","migration":"capability","param":"city-operations.parking.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_CITY_VIOLATIONS' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostTicketPlaceViolationRespond","migration":"capability","param":"city-operations.parking_violation.approve","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_violation.approve', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATION_RESPOND' ) ON CONFLICT DO NOTHING;
