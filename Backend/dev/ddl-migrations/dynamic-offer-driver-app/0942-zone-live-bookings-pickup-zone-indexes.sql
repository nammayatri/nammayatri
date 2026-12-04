-- Zone Live Bookings reads bookings and searches by pickup zone (special location) and time.
-- pickup_special_location_id is written by the generated Booking / SearchRequest toTType from
-- `area` / `pickup_area`; the ADD COLUMN lines repeat the generated migration so the indexes below
-- never run ahead of it. Only rows at a zone carry the column, so the indexes are partial.
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN IF NOT EXISTS pickup_special_location_id character varying(36);
ALTER TABLE atlas_driver_offer_bpp.search_request ADD COLUMN IF NOT EXISTS pickup_special_location_id character varying(36);

-- Bookings & Rides, Needs Action and the summary tiles: zone + pickup time window.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_booking_pickup_special_location_start_time
  ON atlas_driver_offer_bpp.booking USING btree (pickup_special_location_id, start_time)
  WHERE pickup_special_location_id IS NOT NULL;

-- Cancellations tab: zone + when the booking last changed (cancelled / reallocated).
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_booking_pickup_special_location_updated_at
  ON atlas_driver_offer_bpp.booking USING btree (pickup_special_location_id, updated_at)
  WHERE pickup_special_location_id IS NOT NULL;

-- Ride Requests tab: zone + the last N minutes of searches.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_search_request_pickup_special_location_created_at
  ON atlas_driver_offer_bpp.search_request USING btree (pickup_special_location_id, created_at)
  WHERE pickup_special_location_id IS NOT NULL;
