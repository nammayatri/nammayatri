-- New capability for dashboard multimodal journey-leg cancel/reschedule (the capability_endpoint and
-- role_capability rows are emitted by the generator, migrations-read-only/dashboard/API_RideBooking_MultiModal.sql
-- and Local_API_RideBooking_MultiModal.sql; both reference this id and need it to exist first).
INSERT INTO atlas_dashboard.capability (id, domain, description, is_system) VALUES
    ('city-operations.multimodal.execute', 'city-operations', 'Cancel or reschedule a leg of a rider''s multimodal journey', false)
ON CONFLICT (id) DO NOTHING;
