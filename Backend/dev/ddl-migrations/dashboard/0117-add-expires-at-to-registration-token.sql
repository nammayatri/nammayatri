-- Set only on an API key (a token issued for a machine integration): the key is
-- valid until this instant. NULL on every login session, which keeps expiring
-- by registrationTokenExpiry from created_at.
ALTER TABLE atlas_dashboard.registration_token
  ADD COLUMN IF NOT EXISTS expires_at timestamp with time zone;
