-- Rotation replaces a login's token on its row and keeps the token it replaced, so every server reading the shared
-- table can tell a token replaced moments ago (use the current one) from a replaced token presented again later
-- (end the login). created_at stays the login time.
--   prev_token: the token the current one replaced; NULL until the first rotation.
--   rotated_at: when it was replaced; set together with prev_token.
ALTER TABLE atlas_dashboard.registration_token
  ADD COLUMN IF NOT EXISTS prev_token text,
  ADD COLUMN IF NOT EXISTS rotated_at timestamp with time zone;
