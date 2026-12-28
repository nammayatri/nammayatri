-- {"api":"GetRecurringTripList","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/RECURRING_TRIP/GET_RECURRING_TRIP_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"GetRecurringTripMapPoints","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/RECURRING_TRIP/GET_RECURRING_TRIP_MAP_POINTS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetRecurringTripRequests","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/RECURRING_TRIP/GET_RECURRING_TRIP_REQUESTS' ) ON CONFLICT DO NOTHING;

-- {"api":"PostRecurringTripRequestsReview","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/RECURRING_TRIP/POST_RECURRING_TRIP_REQUESTS_REVIEW' ) ON CONFLICT DO NOTHING;
