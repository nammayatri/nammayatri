-- Human-readable coin event labels for driver history UI.
-- History rows snapshot the name at award time; config holds the fallback for older rows.
ALTER TABLE atlas_driver_offer_bpp.coin_config
  ADD COLUMN IF NOT EXISTS display_name text;

ALTER TABLE atlas_driver_offer_bpp.coin_history
  ADD COLUMN IF NOT EXISTS display_name text;
