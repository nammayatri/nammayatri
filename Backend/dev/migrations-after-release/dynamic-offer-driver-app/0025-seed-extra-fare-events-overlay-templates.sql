-- Default-city templates for the two overlays that EVENTS versions ("offences in the
-- driver's last X events") of the extra-fare behaviour (ISSUE_BREACH_BEHAVIOR) use:
-- EXTRA_FARE_NUDGE_EVENTS and EXTRA_FARE_WARN_EVENTS. Behaviour Enable copies a version's
-- overlays from the "default" city into the city it enables, so without these templates
-- EVENTS nudges and warns fire but show the driver nothing. A city enabled before this
-- migration ran has to be enabled again.
--
-- Both keys start with the text of the old EXTRA_FARE_MITIGATION_WARNING overlay, written
-- here rather than copied, because not every environment has that row. English only:
-- overlays have no English fallback, so add each city's other languages in the CC overlay
-- editor before its rulebook goes live (one line per language in the VALUES list below if
-- they are added here later).
-- Other columns take their defaults. merchant_id is required; Enable overwrites it when it
-- copies the row into a city, so any real merchant works.
-- Idempotent: rows that already exist under "default" are left alone.
INSERT INTO atlas_driver_offer_bpp.merchant_overlay
  (id, merchant_id, merchant_operating_city_id, overlay_key, language, title, description, image_url, ok_button_text)
SELECT gen_random_uuid()::text,
       (SELECT merchant_id FROM atlas_driver_offer_bpp.merchant_operating_city ORDER BY id LIMIT 1),
       'default', keys.overlay_key, texts.language, texts.title, texts.description,
       'https://assets.moving.tech/beckn/common/driver/images/ny_ic_asked_extra_fare.png', texts.ok_button_text
FROM (VALUES ('EXTRA_FARE_NUDGE_EVENTS'), ('EXTRA_FARE_WARN_EVENTS')) AS keys(overlay_key)
CROSS JOIN (VALUES
    ('ENGLISH', 'Warning!', 'Do not ask customers for extra payment. Continuing to do so may result in getting blocked', 'Ok, Got it')
) AS texts(language, title, description, ok_button_text)
WHERE NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.merchant_overlay existing
    WHERE existing.merchant_operating_city_id = 'default'
      AND existing.overlay_key = keys.overlay_key
      AND existing.language = texts.language
      AND existing.udf1 IS NULL
      AND existing.vehicle_category IS NULL
)
-- On an empty database (CI, fresh dev box) this runs before config-sync loads any city, so the
-- merchant_id subquery above is NULL; skip the insert there instead of failing NOT NULL.
AND EXISTS (SELECT 1 FROM atlas_driver_offer_bpp.merchant_operating_city);
