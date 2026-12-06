-- {"api":"GetTicketServiceOccupancy","migration":"capability","param":"city-operations.parking_cluster.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_cluster.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_SERVICE_OCCUPANCY' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceRevenue","migration":"capability","param":"city-operations.parking_revenue.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_revenue.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_REVENUE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketCityRevenue","migration":"capability","param":"city-operations.parking.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_CITY_REVENUE' ) ON CONFLICT DO NOTHING;
