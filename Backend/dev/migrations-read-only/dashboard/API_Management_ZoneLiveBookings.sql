-- {"api":"GetZoneLiveBookingsMyZones","migration":"capability","param":"city-operations.scheduled-bookings.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.scheduled-bookings.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_MY_ZONES' ) ON CONFLICT DO NOTHING;

-- {"api":"GetZoneLiveBookingsBookings","migration":"capability","param":"city-operations.scheduled-bookings.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.scheduled-bookings.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_BOOKINGS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetZoneLiveBookingsNeedsAction","migration":"capability","param":"city-operations.scheduled-bookings.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.scheduled-bookings.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_NEEDS_ACTION' ) ON CONFLICT DO NOTHING;

-- {"api":"GetZoneLiveBookingsCancellations","migration":"capability","param":"city-operations.scheduled-bookings.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.scheduled-bookings.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_CANCELLATIONS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetZoneLiveBookingsRequests","migration":"capability","param":"city-operations.scheduled-bookings.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.scheduled-bookings.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_REQUESTS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetZoneLiveBookingsInfo","migration":"capability","param":"city-operations.scheduled-bookings.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.scheduled-bookings.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_INFO' ) ON CONFLICT DO NOTHING;

-- {"api":"GetZoneLiveBookingsNearbyDrivers","migration":"capability","param":"city-operations.scheduled-bookings.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.scheduled-bookings.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_NEARBY_DRIVERS' ) ON CONFLICT DO NOTHING;
