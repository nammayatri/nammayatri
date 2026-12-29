-- {"api":"GetCustomerLoginLimit","migration":"capability","param":"city-operations.login_limit.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.login_limit.read', 'DASHBOARD', 'RIDER_MANAGEMENT/CUSTOMER/GET_CUSTOMER_LOGIN_LIMIT' ) ON CONFLICT DO NOTHING;

-- {"api":"PostCustomerLoginLimitReset","migration":"capability","param":"city-operations.login_limit.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.login_limit.write', 'DASHBOARD', 'RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_LOGIN_LIMIT_RESET' ) ON CONFLICT DO NOTHING;
