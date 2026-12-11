-- How far back, in days, the issue list shown to the user goes, counted from
-- the issue's last update time. NULL = 90 days (about three months).
ALTER TABLE atlas_driver_offer_bpp.issue_config
  ADD COLUMN IF NOT EXISTS issue_list_max_age_days integer;
