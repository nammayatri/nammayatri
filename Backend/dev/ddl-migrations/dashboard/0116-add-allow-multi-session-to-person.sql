ALTER TABLE atlas_dashboard.person
  ADD COLUMN IF NOT EXISTS allow_multi_session boolean;
