-- Parking violations are approval_request rows (request_type 'VehicleViolationAlert'): listed per place and per city, and looked up by plate.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_approval_request_violation_place
  ON atlas_app.approval_request (requestee_id, created_at DESC)
  WHERE request_type = 'VehicleViolationAlert';

CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_approval_request_violation_city
  ON atlas_app.approval_request (merchant_operating_city_id, created_at DESC)
  WHERE request_type = 'VehicleViolationAlert';

CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_approval_request_violation_plate
  ON atlas_app.approval_request (entity_id)
  WHERE request_type = 'VehicleViolationAlert';
