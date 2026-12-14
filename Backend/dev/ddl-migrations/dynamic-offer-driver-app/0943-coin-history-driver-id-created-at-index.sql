CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_coin_history_driver_id_created_at ON atlas_driver_offer_bpp.coin_history USING btree (driver_id, created_at DESC);
