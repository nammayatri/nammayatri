CREATE TABLE IF NOT EXISTS atlas_dashboard.password_history (
  id character(36) NOT NULL PRIMARY KEY,
  person_id character(36) NOT NULL REFERENCES atlas_dashboard.person (id) ON DELETE CASCADE,
  password_hash bytea NOT NULL,
  created_at timestamp with time zone NOT NULL DEFAULT now()
);

CREATE INDEX IF NOT EXISTS idx_password_history_person_created ON atlas_dashboard.password_history (person_id, created_at DESC);
