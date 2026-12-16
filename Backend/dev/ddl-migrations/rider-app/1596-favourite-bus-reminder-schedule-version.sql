-- Bumped on every reminder schedule edit; start jobs of an earlier version drop themselves. NULL counts as 0.
ALTER TABLE atlas_app.saved_location ADD COLUMN IF NOT EXISTS reminder_schedule_version integer;
