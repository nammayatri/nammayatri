-- Read access to the trip monitoring page (scheduled vs actual trips). Granted to every role that
-- already reads tms incidents, so nobody gains or loses a view by role. Per-person overrides are not copied.
INSERT INTO atlas_dashboard.capability (id, domain, description, is_system) VALUES
    ('tms.trips.read', 'tms', 'View scheduled vs actual trips and delays in trip monitoring', false)
ON CONFLICT (id) DO NOTHING;

INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT role_id, 'tms.trips.read'
  FROM atlas_dashboard.role_capability
 WHERE capability_id = 'tms.incidents.read'
ON CONFLICT (role_id, capability_id) DO NOTHING;
