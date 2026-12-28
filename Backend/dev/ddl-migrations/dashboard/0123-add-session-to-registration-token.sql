-- A login session outlives its token: rotation replaces the token and keeps the session.
--   session_id: the login the token belongs to; NULL on rows minted before rotation, read as the row's own id.
--   session_started_at: when that login happened, for the session cap; NULL read as created_at.
ALTER TABLE atlas_dashboard.registration_token
  ADD COLUMN IF NOT EXISTS session_id text,
  ADD COLUMN IF NOT EXISTS session_started_at timestamp with time zone;
