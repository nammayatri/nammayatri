-- Local/dev seed for what a contact gets when a driver newly adds them through
-- PUT /driver/personDefaultEmergencyContacts (rider app parity): a contact who is a driver of the same merchant
-- and city with a device token gets the DriverPush.Safety.EmergencyContactAdded push (merchant_push_notification
-- row, second insert); any other contact gets the ADDED_AS_EMERGENCY_CONTACT SMS (MessageKey in
-- dynamic-offer-driver-app spec/Storage/Merchant.yaml, merchant_message row, first insert). A city without the
-- push row falls back to the SMS; a city without the SMS row sends no SMS.
--
-- SMS: each city's SEND_SOS_ALERT row is cloned so the new row keeps that city's merchant, language, sender
-- header and SMS settings; the text is replaced with dev copy and json_data.var1 holds the link that fills
-- {#appUrl#}: the brand's driver app link https://<domain>/link?app=driver, picked by the city's
-- merchant_operating_city.merchant_short_id (Namma Yatri link for any other merchant). domain/channel are cleared because this SMS is not
-- tied to either, and vehicle_category is cleared because the lookup reads only rows without one. The cloned template_id belongs to the SOS text, so DLT providers will reject
-- this dev copy: production rows come from migrations-after-release/dynamic-offer-driver-app/
-- 0033-driver-added-as-emergency-contact-message.sql with a registered template.
INSERT INTO atlas_driver_offer_bpp.merchant_message
SELECT (json_populate_record(mm, json_build_object(
  'message_key', 'ADDED_AS_EMERGENCY_CONTACT',
  'message', '{#userName#} has added you as their emergency contact. {#appUrl#}',
  'json_data', json_build_object('var1', CASE moc.merchant_short_id
    WHEN 'BRIDGE_FINLAND_PARTNER' THEN 'https://lynx.taxi/link?app=driver'
    WHEN 'BRIDGE_NETHERLANDS_PARTNER' THEN 'https://bridge.cab/link?app=driver'
    WHEN 'BRIDGE_CABS_PARTNER' THEN 'https://bridge.cab/link?app=driver'
    WHEN 'JATRI_SAATHI_PARTNER' THEN 'https://yatrisathi.in/link?app=driver'
    WHEN 'BHARAT_TAXI_PARTNER' THEN 'https://bharattaxiapp.com/link?app=driver'
    -- Kerala Savaari: merchant short id not confirmed, check it before relying on this branch.
    WHEN 'KERALA_SAVAARI_PARTNER' THEN 'https://keralasavaari.kerala.gov.in/link?app=driver'
    ELSE 'https://nammayatri.in/link?app=driver'
  END),
  'domain', NULL,
  'channel', NULL,
  'vehicle_category', NULL,
  'created_at', now(),
  'updated_at', now()
))).*
FROM atlas_driver_offer_bpp.merchant_message mm
JOIN atlas_driver_offer_bpp.merchant_operating_city moc ON moc.id = mm.merchant_operating_city_id
WHERE mm.message_key = 'SEND_SOS_ALERT'
  AND NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.merchant_message existing
    WHERE existing.merchant_operating_city_id = mm.merchant_operating_city_id
      AND existing.message_key = 'ADDED_AS_EMERGENCY_CONTACT'
      AND existing.language = mm.language
  );

-- Push: one ENGLISH row per city ({#userName#} = the driver's full name). fcm_notification_type is the
-- FCMNotificationType the backend sends (Notification.EMERGENCY_CONTACT_ADDED). Re-runnable.
INSERT INTO atlas_driver_offer_bpp.merchant_push_notification (
  id, merchant_id, merchant_operating_city_id, key, language, title, body, fcm_notification_type, fcm_sub_category, trip_category, created_at, updated_at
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
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.merchant_push_notification existing
    WHERE existing.merchant_operating_city_id = moc.id
      AND existing.key = 'DriverPush.Safety.EmergencyContactAdded'
      AND existing.language = 'ENGLISH'
      AND existing.trip_category IS NULL
  );
