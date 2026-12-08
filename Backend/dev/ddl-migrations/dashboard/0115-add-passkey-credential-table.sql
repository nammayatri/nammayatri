-- Passkey (WebAuthn/FIDO2) support for dashboard login: TwoFaMode PASSKEY.
-- A person may enrol several passkeys (e.g. a phone platform authenticator -- Face ID / fingerprint
-- -- and a desktop one), so credentials live in their own table rather than on the person row
-- (contrast the single TOTP secret_key). sign_counter is rewritten on every assertion, a second
-- reason to keep it off the hot person row. DDL only / idempotent per the ddl-migrations
-- convention; the mode itself reuses the existing nullable text person.two_fa_mode column (0113)
-- and needs no schema change.
CREATE TABLE IF NOT EXISTS atlas_dashboard.passkey_credential (
  id text NOT NULL PRIMARY KEY,
  person_id text NOT NULL,
  credential_id text NOT NULL,
  public_key text NOT NULL,
  sign_counter bigint NOT NULL DEFAULT 0,
  transports text[] NOT NULL DEFAULT '{}',
  device_name text,
  aaguid text,
  created_at timestamptz NOT NULL DEFAULT now(),
  last_used_at timestamptz
);

-- Login matches an assertion by credential id across all persons -> must be unique.
CREATE UNIQUE INDEX IF NOT EXISTS idx_passkey_credential_credential_id
  ON atlas_dashboard.passkey_credential (credential_id);

-- allowCredentials / manage-devices lookups are by person.
CREATE INDEX IF NOT EXISTS idx_passkey_credential_person_id
  ON atlas_dashboard.passkey_credential (person_id);
