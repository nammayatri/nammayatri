-- Default-city templates for the two overlays that EVENTS versions ("offences in the
-- driver's last X events") of the low-rating behaviour (RATING_BEHAVIOR) use:
-- LOW_RATING_NUDGE_EVENTS and LOW_RATING_WARN_EVENTS. Behaviour Enable copies a version's
-- overlays from the "default" city into the city it enables, so without these templates
-- EVENTS nudges and warns fire but show the driver nothing. A city enabled before this
-- migration ran has to be enabled again.
--
-- One line per (overlay key, language): the nudge and the warning have different text.
-- English only: overlays have no English fallback, so add each city's other languages in
-- the CC overlay editor before its rulebook goes live (or add their lines to the VALUES
-- list below). No image yet: add it per city in the CC overlay editor, and on these
-- "default" rows so later Enables copy it.
-- Other columns take their defaults. merchant_id is required; Enable overwrites it when it
-- copies the row into a city, so any real merchant works.
-- Idempotent: rows that already exist under "default" are left alone.
INSERT INTO atlas_driver_offer_bpp.merchant_overlay
  (id, merchant_id, merchant_operating_city_id, overlay_key, language, title, description, ok_button_text)
SELECT gen_random_uuid()::text,
       (SELECT merchant_id FROM atlas_driver_offer_bpp.merchant_operating_city ORDER BY id LIMIT 1),
       'default', texts.overlay_key, texts.language, texts.title, texts.description, texts.ok_button_text
FROM (VALUES
    ('LOW_RATING_NUDGE_EVENTS', 'ENGLISH', 'Your ratings are dropping', 'Riders rated some of your recent rides low. Good service keeps your account in good standing.', 'Ok, Got it'),
    ('LOW_RATING_WARN_EVENTS', 'ENGLISH', 'Warning!', 'Too many low ratings in your recent rides. Continuing may get your account blocked.', 'Ok, Got it')
) AS texts(overlay_key, language, title, description, ok_button_text)
WHERE NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.merchant_overlay existing
    WHERE existing.merchant_operating_city_id = 'default'
      AND existing.overlay_key = texts.overlay_key
      AND existing.language = texts.language
      AND existing.udf1 IS NULL
      AND existing.vehicle_category IS NULL
)
-- On an empty database (CI, fresh dev box) this runs before config-sync loads any city, so the
-- merchant_id subquery above is NULL; skip the insert there instead of failing NOT NULL.
AND EXISTS (SELECT 1 FROM atlas_driver_offer_bpp.merchant_operating_city);
