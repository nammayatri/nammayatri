INSERT INTO atlas_dashboard.capability (id, domain, description, is_system) VALUES
    ('s2s.self_key.manage', 's2s', 'View and rotate the S2S API key of your own service account', false)
ON CONFLICT (id) DO NOTHING;

INSERT INTO atlas_dashboard.role_capability (role_id, capability_id, created_at)
SELECT r.id, 's2s.self_key.manage', now()
FROM atlas_dashboard.role r
WHERE r.dashboard_access_type = 'MERCHANT_SERVER'
ON CONFLICT DO NOTHING;

INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES
    ('s2s.self_key.manage', 'DASHBOARD', 'DASHBOARD_S2S_KEY_SELF_LIST'),
    ('s2s.self_key.manage', 'DASHBOARD', 'DASHBOARD_S2S_KEY_SELF_ROTATE')
ON CONFLICT (capability_id, server_name, endpoint_id) DO NOTHING;
