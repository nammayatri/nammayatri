INSERT INTO atlas_dashboard.capability (id, domain, description, is_system) VALUES
    ('city-operations.login_limit.read', 'city-operations', 'View login rate limits of a driver or rider', false),
    ('city-operations.login_limit.write', 'city-operations', 'Reset login rate limits of a driver or rider', false)
ON CONFLICT (id) DO NOTHING;
