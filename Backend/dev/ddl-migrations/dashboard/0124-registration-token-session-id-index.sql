-- Reuse of a replaced token ends every token of its session, found by session_id.
-- CONCURRENTLY so the build does not block writes; run outside a transaction.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_registration_token_session_id
  ON atlas_dashboard.registration_token USING btree (session_id);
