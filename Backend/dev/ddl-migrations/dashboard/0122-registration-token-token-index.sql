-- With fleet scope on, every dashboard request reads its session's row by token (the OTP mark and the fleet
-- selection), and the table had no index on token, only on person_id.
-- CONCURRENTLY so the build does not block writes; run outside a transaction.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_registration_token_token
  ON atlas_dashboard.registration_token USING btree (token);
