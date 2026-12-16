-- Favourite bus reminder.

-- A favourite bus is a saved_location row of kind BUS_ROUTE. kind defaults to PLACE, so every existing row (and every
-- insert from a pod that doesn't know the column) stays a saved place.
ALTER TABLE atlas_app.saved_location ADD COLUMN IF NOT EXISTS kind character varying(30) DEFAULT 'PLACE';
ALTER TABLE atlas_app.saved_location ADD COLUMN IF NOT EXISTS route_code character varying(255);
ALTER TABLE atlas_app.saved_location ADD COLUMN IF NOT EXISTS from_stop_code character varying(255);
ALTER TABLE atlas_app.saved_location ADD COLUMN IF NOT EXISTS reminder_time character varying(5);
ALTER TABLE atlas_app.saved_location ADD COLUMN IF NOT EXISTS recurrence_rule_days integer[];
ALTER TABLE atlas_app.saved_location ADD COLUMN IF NOT EXISTS rider_geo_hash character varying(12);
-- Set only on favourite-bus rows; NULL for saved places.
ALTER TABLE atlas_app.saved_location ADD COLUMN IF NOT EXISTS merchant_id character varying(36);
ALTER TABLE atlas_app.saved_location ADD COLUMN IF NOT EXISTS merchant_operating_city_id character varying(36);
-- Run state of the card: its push token and when it started. NULL while no card is running.
ALTER TABLE atlas_app.saved_location ADD COLUMN IF NOT EXISTS activity_push_token text;
ALTER TABLE atlas_app.saved_location ADD COLUMN IF NOT EXISTS activity_started_at timestamp with time zone;

-- iOS push-to-start token for the card. Per device, replaced on every app launch.
ALTER TABLE atlas_app.person ADD COLUMN IF NOT EXISTS bus_eta_push_to_start_token text;

ALTER TABLE atlas_app.rider_config ADD COLUMN IF NOT EXISTS max_favourite_bus_routes integer;
ALTER TABLE atlas_app.rider_config ADD COLUMN IF NOT EXISTS bus_card_live_eta_threshold_secs integer;
ALTER TABLE atlas_app.rider_config ADD COLUMN IF NOT EXISTS bus_card_schedule_eta_threshold_secs integer;
ALTER TABLE atlas_app.rider_config ADD COLUMN IF NOT EXISTS bus_card_second_push_delay_secs integer;
ALTER TABLE atlas_app.rider_config ADD COLUMN IF NOT EXISTS bus_card_tick_interval_secs integer;
-- Per-city switch for the card and reminder pushes. NULL means off; 0101 turns it on for Chennai One only.
ALTER TABLE atlas_app.rider_config ADD COLUMN IF NOT EXISTS favourite_bus_card_enabled boolean;
