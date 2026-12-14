-- {"api":"PostDriverOnlineTimeDriverOnlineTime","migration":"capability","param":"campaign.driver_online_time.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'campaign.driver_online_time.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/DRIVER_ONLINE_TIME/POST_DRIVER_ONLINE_TIME_DRIVER_ONLINE_TIME' ) ON CONFLICT DO NOTHING;

-- {"api":"PostDriverOnlineTimeDriverOnlineTimeSingle","migration":"capability","param":"campaign.driver_online_time.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'campaign.driver_online_time.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/DRIVER_ONLINE_TIME/POST_DRIVER_ONLINE_TIME_DRIVER_ONLINE_TIME_SINGLE' ) ON CONFLICT DO NOTHING;
