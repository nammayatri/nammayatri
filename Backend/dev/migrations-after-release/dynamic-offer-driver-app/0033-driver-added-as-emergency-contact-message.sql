-- What a contact gets when a driver adds them through PUT /driver/personDefaultEmergencyContacts (IRH-116,
-- rider app parity), for at most 3 newly added contacts per save:
--   * a contact who is a driver of the same merchant and city with a device token gets the FCM push
--     'DriverPush.Safety.EmergencyContactAdded' (merchant_push_notification, second insert below);
--   * any other contact, or a driver contact when the city has no push row, gets the ADDED_AS_EMERGENCY_CONTACT
--     SMS (merchant_message, first insert below).
-- The rows are the per-city switches: a city without the SMS row sends no SMS (info log only), a city without
-- the push row sends driver contacts the SMS instead. Each city needs an ENGLISH SMS row: the SMS is built with no
-- language (language Nothing), so only the ENGLISH row is read. The push is read in the contact's language, else
-- ENGLISH, so the ENGLISH push row is enough.
--
-- BEFORE RUNNING: fill every <...> placeholder in both params lists below, one ENGLISH line per city.
--   merchant_short_id / city : the operating city (merchant_operating_city.merchant_short_id / city)
--   message                  : SMS text; {#userName#} = driver's full name, {#appUrl#} = app_link below.
--                              In India it must match the DLT-registered template word for word.
--   template_id              : the SMS provider / DLT template id registered for that exact text
--   sender_header            : the registered sender id (header); '' falls back to the service's smsCfg.sender
--   app_link                 : link put in {#appUrl#} (stored in json_data.var1): the brand's driver app link,
--                              https://<domain>/link?app=driver (e.g. https://nammayatri.in/link?app=driver)
-- Until every placeholder is filled an insert matches nothing (the '<' guard), so the file is a no-op.
-- Re-runnable: an existing (city, key, language) row is left as it is.

-- 1. SMS
WITH params (merchant_short_id, city, language, message, template_id, sender_header, app_link) AS (
  VALUES
    ('<MERCHANT_SHORT_ID>', '<CITY>', 'ENGLISH', '<MESSAGE_TEXT with {#userName#} and {#appUrl#}>', '<DLT_TEMPLATE_ID>', '<SENDER_HEADER>', '<APP_LINK>')
)
INSERT INTO atlas_driver_offer_bpp.merchant_message (
  merchant_id,
  merchant_operating_city_id,
  message_key,
  language,
  message,
  template_id,
  sender_header,
  json_data,
  contains_url_button,
  created_at,
  updated_at
)
SELECT
  moc.merchant_id,
  moc.id,
  'ADDED_AS_EMERGENCY_CONTACT',
  p.language,
  p.message,
  p.template_id,
  NULLIF(p.sender_header, ''),
  json_build_object('var1', p.app_link),
  false,
  now(),
  now()
FROM params p
JOIN atlas_driver_offer_bpp.merchant_operating_city moc
  ON moc.merchant_short_id = p.merchant_short_id
 AND moc.city::text = p.city
WHERE position('<' IN p.merchant_short_id || p.city || p.message || p.template_id || p.sender_header || p.app_link) = 0
  AND NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.merchant_message existing
    WHERE existing.merchant_operating_city_id = moc.id
      AND existing.message_key = 'ADDED_AS_EMERGENCY_CONTACT'
      AND existing.language = p.language
  );

-- 2. Push: title/body are the rider app's English text; {#userName#} = the driver's full name.
-- fcm_notification_type must stay EMERGENCY_CONTACT_ADDED (the type the backend sends).
WITH params (merchant_short_id, city) AS (
  VALUES
    ('<MERCHANT_SHORT_ID>', '<CITY>')
)
INSERT INTO atlas_driver_offer_bpp.merchant_push_notification (
  id,
  merchant_id,
  merchant_operating_city_id,
  key,
  language,
  title,
  body,
  fcm_notification_type,
  fcm_sub_category,
  trip_category,
  created_at,
  updated_at
)
SELECT
  md5(random()::text || clock_timestamp()::text)::uuid,
  moc.merchant_id,
  moc.id,
  'DriverPush.Safety.EmergencyContactAdded',
  'ENGLISH',
  'Emergency Contact Added',
  '{#userName#} has added you as the emergency contact.',
  'EMERGENCY_CONTACT_ADDED',
  NULL,
  NULL,
  now(),
  now()
FROM params p
JOIN atlas_driver_offer_bpp.merchant_operating_city moc
  ON moc.merchant_short_id = p.merchant_short_id
 AND moc.city::text = p.city
WHERE position('<' IN p.merchant_short_id || p.city) = 0
  AND NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.merchant_push_notification existing
    WHERE existing.merchant_operating_city_id = moc.id
      AND existing.key = 'DriverPush.Safety.EmergencyContactAdded'
      AND existing.language = 'ENGLISH'
      AND existing.trip_category IS NULL
  );

-- Verify (run by hand): one ENGLISH SMS row per configured city.
-- SELECT moc.merchant_short_id, moc.city, mm.language, mm.message, mm.template_id, mm.sender_header, mm.json_data
-- FROM atlas_driver_offer_bpp.merchant_message mm
-- JOIN atlas_driver_offer_bpp.merchant_operating_city moc ON moc.id = mm.merchant_operating_city_id
-- WHERE mm.message_key = 'ADDED_AS_EMERGENCY_CONTACT';
-- and one ENGLISH push row per configured city:
-- SELECT moc.merchant_short_id, moc.city, pn.language, pn.title, pn.body, pn.fcm_notification_type
-- FROM atlas_driver_offer_bpp.merchant_push_notification pn
-- JOIN atlas_driver_offer_bpp.merchant_operating_city moc ON moc.id = pn.merchant_operating_city_id
-- WHERE pn.key = 'DriverPush.Safety.EmergencyContactAdded';

-- Rollback (run by hand; stops the SMS in that city; for the push, the same on merchant_push_notification
-- with pn.key = 'DriverPush.Safety.EmergencyContactAdded'):
-- DELETE FROM atlas_driver_offer_bpp.merchant_message mm
-- USING atlas_driver_offer_bpp.merchant_operating_city moc
-- WHERE moc.id = mm.merchant_operating_city_id
--   AND mm.message_key = 'ADDED_AS_EMERGENCY_CONTACT'
--   AND moc.merchant_short_id = '<MERCHANT_SHORT_ID>'
--   AND moc.city::text = '<CITY>';
-- Caching (SMS): an empty lookup isn't cached, so a city that had no ADDED_AS_EMERGENCY_CONTACT row picks up a newly
-- inserted row on the next request. Edits to (or deletes of) existing rows are cached in Redis and show up only
-- once that cache entry expires or is cleared.
