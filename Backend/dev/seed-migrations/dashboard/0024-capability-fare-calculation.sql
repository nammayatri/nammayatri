-- Capability for the dashboard-authenticated fare calculator (PROVIDER_MANAGEMENT/FARE_CALCULATION/...).
-- The generator emits the capability_endpoint row from the `migrate: capability:` line in
-- Backend/app/provider-platform/dynamic-offer-driver-app/Main/spec/ProviderPlatform/Management/API/FareCalculation.yaml,
-- but not the capability row itself, so it is seeded here.
INSERT INTO atlas_dashboard.capability (id, domain, description, is_system) VALUES
    ('ops.fare.calculate.read', 'ops', 'Compute fare estimates from the dashboard', false)
ON CONFLICT (id) DO NOTHING;
