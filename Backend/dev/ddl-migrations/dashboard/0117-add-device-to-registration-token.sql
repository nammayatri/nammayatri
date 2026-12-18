-- Which browser each dashboard session was opened from, so a login can list the person's other
-- active sessions. device_id is a random id the frontend keeps per browser: it tells two
-- "Chrome on Windows" sessions apart, and is not proof of identity. device_name is the name the
-- person gave the device, if any; user_agent is the browser's User-Agent as sent, which the
-- frontend turns into a label. Sessions opened before this release keep NULLs.
ALTER TABLE atlas_dashboard.registration_token
  ADD COLUMN IF NOT EXISTS device_id character varying(36),
  ADD COLUMN IF NOT EXISTS device_name text,
  ADD COLUMN IF NOT EXISTS user_agent text;
