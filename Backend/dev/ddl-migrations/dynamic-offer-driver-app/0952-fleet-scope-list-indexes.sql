-- Fleet lists in ENFORCE read across every city and several fleets at once, so the scan is bounded by
-- the fleet, not the city. The ride table had no index on the fleet (the existing ride index only
-- covers INPROGRESS rides); fleet_driver_association needs none of its own, as 0908's index starts with
-- fleet_owner_id. CONCURRENTLY so the build does not block writes; run outside a transaction.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_ride_fleet_owner_id_created_at
  ON atlas_driver_offer_bpp.ride USING btree (fleet_owner_id, created_at);
