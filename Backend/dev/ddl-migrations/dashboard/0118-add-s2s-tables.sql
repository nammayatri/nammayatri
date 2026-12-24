-- Server-to-server (S2S) static-API-key auth: s2s_client is a MERCHANT_SERVER-backed machine
-- caller; s2s_api_key holds one row per key (salted hash only), two live at once for rotation.

CREATE TABLE IF NOT EXISTS atlas_dashboard.s2s_client (
  id text NOT NULL PRIMARY KEY,
  person_id text NOT NULL,
  name text NOT NULL,
  client_type text NOT NULL,
  allowed_ips text[] NOT NULL DEFAULT '{}',
  enabled boolean NOT NULL DEFAULT true,
  created_at timestamptz NOT NULL DEFAULT now(),
  updated_at timestamptz NOT NULL DEFAULT now()
);

-- One service account per client; lookups by the backing person.
CREATE UNIQUE INDEX IF NOT EXISTS idx_s2s_client_person_id
  ON atlas_dashboard.s2s_client (person_id);

CREATE TABLE IF NOT EXISTS atlas_dashboard.s2s_api_key (
  id text NOT NULL PRIMARY KEY,
  s2s_client_id text NOT NULL,
  key_hash text NOT NULL,
  label text NOT NULL,
  enabled boolean NOT NULL DEFAULT true,
  expires_at timestamptz,
  created_at timestamptz NOT NULL DEFAULT now()
);

-- Every request hashes the incoming x-api-key and looks it up here -> must be unique.
CREATE UNIQUE INDEX IF NOT EXISTS idx_s2s_api_key_key_hash
  ON atlas_dashboard.s2s_api_key (key_hash);

-- Rotation / listing a client's keys.
CREATE INDEX IF NOT EXISTS idx_s2s_api_key_s2s_client_id
  ON atlas_dashboard.s2s_api_key (s2s_client_id);
