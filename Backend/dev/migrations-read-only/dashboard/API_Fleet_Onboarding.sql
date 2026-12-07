-- {"api":"GetOnboardingDocumentFlows","migration":"capability","param":"fleet.onboarding.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'fleet.onboarding.read', 'DASHBOARD', 'PROVIDER_FLEET/ONBOARDING/GET_ONBOARDING_DOCUMENT_FLOWS' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetOnboardingFleetTypes","migration":"capability","param":"fleet.onboarding.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'fleet.onboarding.read', 'DASHBOARD', 'PROVIDER_FLEET/ONBOARDING/GET_ONBOARDING_FLEET_TYPES' ) ON CONFLICT DO NOTHING;
