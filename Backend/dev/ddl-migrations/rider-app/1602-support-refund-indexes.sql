-- Support refunds are refund_request rows of type SUPPORT (Control Center's lists of them).
CREATE INDEX CONCURRENTLY IF NOT EXISTS refund_request_support_city_status
  ON atlas_app.refund_request USING btree (merchant_operating_city_id, status, created_at)
  WHERE request_type = 'SUPPORT';

-- All support refunds on one ride or ticket booking.
CREATE INDEX CONCURRENTLY IF NOT EXISTS refund_request_support_subject_id
  ON atlas_app.refund_request USING btree (subject_id)
  WHERE subject_id IS NOT NULL;

-- A support refund's history.
CREATE INDEX CONCURRENTLY IF NOT EXISTS support_refund_event_request_id
  ON atlas_app.support_refund_event USING btree (request_id);

-- One set of rules per city.
CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS support_refund_config_city_uniq
  ON atlas_app.support_refund_config USING btree (merchant_operating_city_id);
