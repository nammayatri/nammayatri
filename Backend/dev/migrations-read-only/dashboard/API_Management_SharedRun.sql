-- {"api":"GetSharedRunList","migration":"capability","param":"city-operations.scheduled-bookings.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.scheduled-bookings.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/SHARED_RUN/GET_SHARED_RUN_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"GetSharedRunDetail","migration":"capability","param":"city-operations.scheduled-bookings.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.scheduled-bookings.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/SHARED_RUN/GET_SHARED_RUN_DETAIL' ) ON CONFLICT DO NOTHING;

-- {"api":"GetSharedRunJobs","migration":"capability","param":"city-operations.scheduled-bookings.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.scheduled-bookings.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/SHARED_RUN/GET_SHARED_RUN_JOBS' ) ON CONFLICT DO NOTHING;
