INSERT INTO atlas_bpp_dashboard.access_matrix (id, role_id, api_entity, user_access_type, user_action_type)
SELECT gen_random_uuid(), id, 'DSL', 'USER_FULL_ACCESS', 'PROVIDER_MANAGEMENT/DRIVER/GET_DRIVER_LOGIN_LIMIT' FROM atlas_bpp_dashboard.role WHERE name = 'JUSPAY_OPS'
ON CONFLICT DO NOTHING;

INSERT INTO atlas_bpp_dashboard.access_matrix (id, role_id, api_entity, user_access_type, user_action_type)
SELECT gen_random_uuid(), id, 'DSL', 'USER_FULL_ACCESS', 'PROVIDER_MANAGEMENT/DRIVER/POST_DRIVER_LOGIN_LIMIT_RESET' FROM atlas_bpp_dashboard.role WHERE name = 'JUSPAY_OPS'
ON CONFLICT DO NOTHING;

INSERT INTO atlas_bpp_dashboard.access_matrix (id, role_id, api_entity, user_access_type, user_action_type)
SELECT gen_random_uuid(), id, 'DSL', 'USER_FULL_ACCESS', 'RIDER_MANAGEMENT/CUSTOMER/GET_CUSTOMER_LOGIN_LIMIT' FROM atlas_bpp_dashboard.role WHERE name = 'JUSPAY_OPS'
ON CONFLICT DO NOTHING;

INSERT INTO atlas_bpp_dashboard.access_matrix (id, role_id, api_entity, user_access_type, user_action_type)
SELECT gen_random_uuid(), id, 'DSL', 'USER_FULL_ACCESS', 'RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_LOGIN_LIMIT_RESET' FROM atlas_bpp_dashboard.role WHERE name = 'JUSPAY_OPS'
ON CONFLICT DO NOTHING;

INSERT INTO atlas_bap_dashboard.access_matrix (id, role_id, api_entity, user_access_type, user_action_type)
SELECT gen_random_uuid(), id, 'DSL', 'USER_FULL_ACCESS', 'PROVIDER_MANAGEMENT/DRIVER/GET_DRIVER_LOGIN_LIMIT' FROM atlas_bap_dashboard.role WHERE name = 'JUSPAY_OPS'
ON CONFLICT DO NOTHING;

INSERT INTO atlas_bap_dashboard.access_matrix (id, role_id, api_entity, user_access_type, user_action_type)
SELECT gen_random_uuid(), id, 'DSL', 'USER_FULL_ACCESS', 'PROVIDER_MANAGEMENT/DRIVER/POST_DRIVER_LOGIN_LIMIT_RESET' FROM atlas_bap_dashboard.role WHERE name = 'JUSPAY_OPS'
ON CONFLICT DO NOTHING;

INSERT INTO atlas_bap_dashboard.access_matrix (id, role_id, api_entity, user_access_type, user_action_type)
SELECT gen_random_uuid(), id, 'DSL', 'USER_FULL_ACCESS', 'RIDER_MANAGEMENT/CUSTOMER/GET_CUSTOMER_LOGIN_LIMIT' FROM atlas_bap_dashboard.role WHERE name = 'JUSPAY_OPS'
ON CONFLICT DO NOTHING;

INSERT INTO atlas_bap_dashboard.access_matrix (id, role_id, api_entity, user_access_type, user_action_type)
SELECT gen_random_uuid(), id, 'DSL', 'USER_FULL_ACCESS', 'RIDER_MANAGEMENT/CUSTOMER/POST_CUSTOMER_LOGIN_LIMIT_RESET' FROM atlas_bap_dashboard.role WHERE name = 'JUSPAY_OPS'
ON CONFLICT DO NOTHING;
INSERT INTO atlas_bpp_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.id FROM atlas_bpp_dashboard.role r, atlas_bpp_dashboard.capability c WHERE r.name = 'JUSPAY_OPS' AND c.id IN ('city-operations.login_limit.read', 'city-operations.login_limit.write')
ON CONFLICT DO NOTHING;

INSERT INTO atlas_bap_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.id FROM atlas_bap_dashboard.role r, atlas_bap_dashboard.capability c WHERE r.name = 'JUSPAY_OPS' AND c.id IN ('city-operations.login_limit.read', 'city-operations.login_limit.write')
ON CONFLICT DO NOTHING;

