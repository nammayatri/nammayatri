-- {"api":"PostFareCalculationCalculateFare","migration":"capability","param":"ops.fare.calculate.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'ops.fare.calculate.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/FARE_CALCULATION/POST_FARE_CALCULATION_CALCULATE_FARE' ) ON CONFLICT DO NOTHING;
