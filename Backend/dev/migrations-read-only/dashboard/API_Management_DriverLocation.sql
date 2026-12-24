-- {"api":"PostDriverLocationList","migration":"capability","param":"city-operations.driver.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.driver.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/DRIVER_LOCATION/POST_DRIVER_LOCATION_LIST' ) ON CONFLICT DO NOTHING;
