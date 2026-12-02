-- Picnic trips for Guwahati can last more than one day: the application has an end date.
-- Run after 0093-permit-config-guwahati.sql. Safe to run again.
--   * TOO_LONG_TRIP limits a trip to 3 days, counting the first and the last day.
-- The departure and return times apply on every day of the trip, so the other rules need
-- no change: at a checkpoint, scan.isTravelDate is true on any day of the trip.
-- The permit library caches a city's settings in Redis for an hour; after changing these
-- rows, delete the key permit:settings:<merchant_operating_city_id>:PICNIC.

WITH city AS (
  SELECT id, merchant_id
  FROM atlas_driver_offer_bpp.merchant_operating_city
  WHERE merchant_short_id = 'NAMMA_YATRI_PARTNER' AND city = 'Guwahati'
)
INSERT INTO atlas_driver_offer_bpp.permit_rule
  (id, merchant_id, merchant_operating_city_id, permit_type, code, stages, conditions, outcome, outcome_value, clause, priority, enabled, created_at, updated_at)
SELECT md5(city.id || ':PICNIC:TOO_LONG_TRIP')::uuid::text, city.merchant_id, city.id, 'PICNIC', 'TOO_LONG_TRIP',
  '{SUBMIT}'::text[], '{">":[{"var":"trip.days"},3]}'::json, 'BLOCK', NULL, NULL, 25, true, now(), now()
FROM city
ON CONFLICT DO NOTHING;
