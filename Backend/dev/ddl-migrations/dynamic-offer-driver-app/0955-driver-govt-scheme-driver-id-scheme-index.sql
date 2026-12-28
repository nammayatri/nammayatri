-- One row per driver per scheme; also serves the lookups by driver_id.
CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS idx_driver_govt_scheme_driver_id_scheme
  ON atlas_driver_offer_bpp.driver_govt_scheme USING btree (driver_id, scheme);
