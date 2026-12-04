-- Capability rows for the Zone Live Bookings endpoints
-- (PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/*).
--
-- The generator emits the capability_endpoint links from the `migrate: capability:` lines in
-- ZoneLiveBookings.yaml, but not the capability rows themselves.
--
-- Which zones a holder sees follows the person_resource_access rules (resource type
-- SPECIAL_LOCATION) for the merchant and city: no rows or a '*' row means every zone in the city,
-- specific ids limit the holder to those zones. The handler enforces it (FOS gets specific ids).
INSERT INTO atlas_dashboard.capability (id, domain, description, is_system) VALUES
    ('city-operations.zone-live-bookings.read', 'city-operations', 'See live requests, bookings and cancellations at pickup zones', false),
    ('city-operations.zone-live-bookings.write', 'city-operations', 'Assign / unassign drivers and add ops notes on bookings at pickup zones', false)
ON CONFLICT (id) DO NOTHING;
