-- Plate reading for the marshal app (Internal-OCR is in-cluster only, so it goes through rider-app), scoped to the marshal's clusters.
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id, resource_id_param) VALUES
    ('city-operations.parking_marshal.execute', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_PLATE_OCR', 'param:places')
ON CONFLICT (capability_id, server_name, endpoint_id) DO UPDATE SET resource_id_param = EXCLUDED.resource_id_param;
