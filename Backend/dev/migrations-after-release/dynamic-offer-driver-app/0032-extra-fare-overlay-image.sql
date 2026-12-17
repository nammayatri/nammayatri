-- New image for the two overlays of EVENTS versions of the extra-fare behaviour:
-- EXTRA_FARE_NUDGE_EVENTS and EXTRA_FARE_WARN_EVENTS. 0025 seeded them with
-- ny_ic_asked_extra_fare.png; this moves them to the new image, in the same style as the
-- low-rating overlays (0027), on the default templates and on the copies Enable already made
-- in cities.
-- Only rows still on the old image or with none are touched: an image a city set itself stays.
-- An UPDATE only, so on an empty database it changes nothing. Idempotent.
-- Overlays are cached: a city shows the new image once its cache expires.
UPDATE atlas_driver_offer_bpp.merchant_overlay
SET image_url = 'https://ny.assets.juspay.in/beckn/common/driver/images/ny_ic_extra_fare_warning.webp'
WHERE overlay_key IN ('EXTRA_FARE_NUDGE_EVENTS', 'EXTRA_FARE_WARN_EVENTS')
  AND (image_url IS NULL
       OR image_url = ''
       OR image_url = 'https://assets.moving.tech/beckn/common/driver/images/ny_ic_asked_extra_fare.png');
