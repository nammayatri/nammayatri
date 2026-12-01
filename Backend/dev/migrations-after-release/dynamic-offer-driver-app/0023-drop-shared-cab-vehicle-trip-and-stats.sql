DROP TABLE IF EXISTS atlas_driver_offer_bpp.vehicle_trip;

ALTER TABLE atlas_driver_offer_bpp.daily_stats DROP COLUMN IF EXISTS shared_cab_trips;
ALTER TABLE atlas_driver_offer_bpp.daily_stats DROP COLUMN IF EXISTS shared_cab_earnings;
ALTER TABLE atlas_driver_offer_bpp.daily_stats DROP COLUMN IF EXISTS shared_cab_ride_time;

ALTER TABLE atlas_driver_offer_bpp.transporter_config DROP COLUMN IF EXISTS shared_cab_daily_trip_target;
ALTER TABLE atlas_driver_offer_bpp.transporter_config DROP COLUMN IF EXISTS shared_cab_trip_earnings_target;
