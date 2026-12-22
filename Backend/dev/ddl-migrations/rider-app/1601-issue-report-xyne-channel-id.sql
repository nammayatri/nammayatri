ALTER TABLE atlas_app.issue_report
  ADD COLUMN IF NOT EXISTS xyne_channel_id text;
