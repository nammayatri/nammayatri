-- A request presenting a replaced token finds its login by prev_token.
-- CONCURRENTLY so the build does not block writes; run outside a transaction.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_registration_token_prev_token
  ON atlas_dashboard.registration_token USING btree (prev_token);
