-- Parking: a zone's 4-digit number (shown on the sign and the map pin, typed by the rider), unique within a merchant operating city.
ALTER TABLE atlas_app.ticket_service ADD COLUMN IF NOT EXISTS zone_code text;
CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS idx_ticket_service_city_zone_code ON atlas_app.ticket_service USING btree (merchant_operating_city_id, zone_code) WHERE zone_code IS NOT NULL;
