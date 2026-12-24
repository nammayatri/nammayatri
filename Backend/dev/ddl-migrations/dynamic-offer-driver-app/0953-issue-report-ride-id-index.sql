-- A driver's issue reports on a ride, read by findAllByPersonAndRideId: before each payment dispute (is one raised
-- already) and when an issue is reported on a ride.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_issue_report_ride_id ON atlas_driver_offer_bpp.issue_report USING btree (ride_id) WHERE ride_id IS NOT NULL;
