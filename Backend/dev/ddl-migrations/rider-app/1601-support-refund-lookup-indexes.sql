-- Support refunds: the lookups that run on almost every screen.

-- A refund's history: the detail page and every approve/reject/cancel/proof upload (the rules read
-- the events).
CREATE INDEX CONCURRENTLY IF NOT EXISTS support_refund_event_request_id
  ON atlas_app.support_refund_event USING btree (request_id);

-- What one person did: the approval queue drops the refunds the caller already decided.
CREATE INDEX CONCURRENTLY IF NOT EXISTS support_refund_event_actor_id
  ON atlas_app.support_refund_event USING btree (actor_id);

-- All refunds on one ride or ticket booking, whatever their status: the prefill, the band total
-- on every submit and edit, and "other refunds on this ride" on the detail page. The partial
-- unique index of 1599 covers open refunds only, so it can't serve these.
CREATE INDEX CONCURRENTLY IF NOT EXISTS support_refund_request_subject_id
  ON atlas_app.support_refund_request USING btree (subject_id);
