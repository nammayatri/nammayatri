-- Dedicated capability for saving a driver's government scheme numbers (PRAN, PAN, UAN)
-- (PROVIDER_MANAGEMENT/DRIVER/POST_DRIVER_GOVT_SCHEME_UPSERT).


INSERT INTO atlas_dashboard.capability (id, domain, description, is_system) VALUES
    ('city-operations.govt_scheme.write', 'city-operations', 'Save driver government scheme numbers (PRAN, PAN, UAN)', false)
ON CONFLICT (id) DO NOTHING;

-- Granted to JUSPAY_ADMIN by role name, so it applies in every environment.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, 'city-operations.govt_scheme.write' FROM atlas_dashboard.role r
WHERE r.name = 'JUSPAY_ADMIN'
ON CONFLICT DO NOTHING;
