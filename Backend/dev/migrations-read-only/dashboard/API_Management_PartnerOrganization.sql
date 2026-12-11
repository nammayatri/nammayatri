-- {"api":"GetPartnerOrganizationList","migration":"capability","param":"system-config.merchant.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.merchant.read', 'DASHBOARD', 'RIDER_MANAGEMENT/PARTNER_ORGANIZATION/GET_PARTNER_ORGANIZATION_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"GetPartnerOrganizationOfferEnrollmentConfig","migration":"capability","param":"system-config.merchant.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.merchant.read', 'DASHBOARD', 'RIDER_MANAGEMENT/PARTNER_ORGANIZATION/GET_PARTNER_ORGANIZATION_OFFER_ENROLLMENT_CONFIG' ) ON CONFLICT DO NOTHING;

-- {"api":"PostPartnerOrganizationOfferEnrollmentConfig","migration":"capability","param":"system-config.merchant.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.merchant.write', 'DASHBOARD', 'RIDER_MANAGEMENT/PARTNER_ORGANIZATION/POST_PARTNER_ORGANIZATION_OFFER_ENROLLMENT_CONFIG' ) ON CONFLICT DO NOTHING;
