-- Image for the two overlays of EVENTS versions of the low-rating behaviour (RATING_BEHAVIOR):
-- LOW_RATING_NUDGE_EVENTS and LOW_RATING_WARN_EVENTS. 0026 seeded their default-city templates
-- without an image. This sets it on those templates and on the copies that Enable already made
-- in cities, so no city has to add it by hand in the CC overlay editor.
-- Only rows without an image are touched: an image a city set itself stays. Idempotent.
-- Overlays are cached: a city shows the image once its cache expires.
UPDATE atlas_driver_offer_bpp.merchant_overlay
SET image_url = 'https://ny.assets.juspay.in/beckn/common/driver/images/ny_ic_low_rating_warning_final.webp'
WHERE overlay_key IN ('LOW_RATING_NUDGE_EVENTS', 'LOW_RATING_WARN_EVENTS')
  AND (image_url IS NULL OR image_url = '');
