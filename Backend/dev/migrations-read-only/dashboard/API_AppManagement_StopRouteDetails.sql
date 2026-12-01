-- {"api":"StopRouteDetailsGetRoutes","migration":"capability","param":"transit-config.stops.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'transit-config.stops.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/STOP_ROUTE_DETAILS/STOP_ROUTE_DETAILS_GET_ROUTES' ) ON CONFLICT DO NOTHING;
