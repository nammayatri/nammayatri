-- The marshal sees the towings of its own clusters (list and detail, read only) in the POS Enforcements tab; the towing work stays
-- with the agency and its agents. Runs after 0020 (parking roles) and 0023 (parking_towing.read, scoped by the place id). Safe to run again.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, 'city-operations.parking_towing.read' FROM atlas_dashboard.role r
WHERE r.name = 'PARKING_MARSHAL' ON CONFLICT DO NOTHING;
