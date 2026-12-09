-- Support refunds. These rules are enforced by Postgres, not only by the handlers, so two
-- requests submitted at the same moment can't both land. The tables are DB-only (listed in
-- kv_configs.disableForKV by 1600), so a violation fails the request that caused it.

-- One open request per ride (or ticket booking) and reason. Drafts, closed and failed
-- requests don't count: a failed payout is re-raised as a new linked request.
CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS support_refund_request_open_uniq
  ON atlas_app.support_refund_request USING btree (subject_id, reason)
  WHERE status IN ('PENDING_APPROVAL', 'HELD', 'PAYOUT_PENDING');

-- A retried submit with the same key finds the request it already made.
CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS support_refund_request_idempotency_key_uniq
  ON atlas_app.support_refund_request USING btree (idempotency_key)
  WHERE idempotency_key IS NOT NULL;

-- A bank reference records one payment only.
CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS support_refund_request_paid_utr_uniq
  ON atlas_app.support_refund_request USING btree (paid_utr)
  WHERE paid_utr IS NOT NULL;

-- The approval queue (PENDING_APPROVAL, by current_pool), Finance's to-pay list and the held list.
CREATE INDEX CONCURRENTLY IF NOT EXISTS support_refund_request_city_status
  ON atlas_app.support_refund_request USING btree (merchant_operating_city_id, status);
