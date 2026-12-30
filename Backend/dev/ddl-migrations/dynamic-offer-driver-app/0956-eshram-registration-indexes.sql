CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_eshram_registration_driver_id_created_at
  ON atlas_driver_offer_bpp.eshram_registration USING btree (driver_id, created_at DESC);
CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS idx_eshram_registration_launch_token
  ON atlas_driver_offer_bpp.eshram_registration USING btree (launch_token);
CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS idx_eshram_registration_state_id
  ON atlas_driver_offer_bpp.eshram_registration USING btree (state_id);
-- Finds whether another driver already has a UAN.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_driver_govt_scheme_uan_number_hash
  ON atlas_driver_offer_bpp.driver_govt_scheme USING btree (uan_number_hash)
  WHERE uan_number_hash IS NOT NULL;
