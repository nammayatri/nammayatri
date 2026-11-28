-- Add Kaleyra SMS service config for MSIL_PARTNER
-- Replace <ENCRYPTED_API_KEY> and <ENCRYPTED_SID> with actual encrypted values

-- ============================================================
-- Rider App (atlas_app)
-- ============================================================

UPDATE atlas_app.merchant_service_config msc
SET config_json = json_build_object(
      'apiKey', '<ENCRYPTED_API_KEY>',
      'sid', '<ENCRYPTED_SID>',
      'url', 'https://api.in.kaleyra.io'
    )::jsonb,
    updated_at = now()
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_short_id = 'MSIL'
  AND msc.merchant_operating_city_id = moc.id
  AND msc.service_name = 'Sms_KaleyraSms';

INSERT INTO atlas_app.merchant_service_config (merchant_id, merchant_operating_city_id, service_name, config_json, created_at, updated_at)
SELECT
  moc.merchant_id,
  moc.id,
  'Sms_KaleyraSms',
  json_build_object(
    'apiKey', '<ENCRYPTED_API_KEY>',
    'sid', '<ENCRYPTED_SID>',
    'url', 'https://api.in.kaleyra.io'
  )::jsonb,
  now(),
  now()
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_short_id = 'MSIL'
  AND NOT EXISTS (
    SELECT 1 FROM atlas_app.merchant_service_config msc
    WHERE msc.merchant_operating_city_id = moc.id
      AND msc.service_name = 'Sms_KaleyraSms'
  );

UPDATE atlas_app.merchant_service_usage_config
SET sms_providers_priority_list = array_prepend('KaleyraSms', array_remove(sms_providers_priority_list, 'KaleyraSms')),
    updated_at = now()
WHERE merchant_operating_city_id IN (
  SELECT id FROM atlas_app.merchant_operating_city
  WHERE merchant_short_id = 'MSIL'
);

UPDATE atlas_app.merchant_message mm
SET message = '{#otp#} is your OTP for login to SmartRide App. {#hash#} - SmartRide',
    sender_header = 'SMARID',
    template_id = NULL,
    message_type = 'TXN',
    updated_at = now()
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_short_id = 'MSIL'
  AND mm.merchant_operating_city_id = moc.id
  AND mm.message_key = 'SEND_OTP'
  AND mm.language = 'ENGLISH';

INSERT INTO atlas_app.merchant_message
  (merchant_id, merchant_operating_city_id, message_key, message, sender_header, template_id, message_type, created_at, updated_at)
SELECT
  moc.merchant_id,
  moc.id,
  'SEND_OTP',
  '{#otp#} is your OTP for login to SmartRide App. {#hash#} - SmartRide',
  'SMARID',
  NULL,
  'TXN',
  now(),
  now()
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_short_id = 'MSIL'
  AND NOT EXISTS (
    SELECT 1 FROM atlas_app.merchant_message mm
    WHERE mm.merchant_operating_city_id = moc.id
      AND mm.message_key = 'SEND_OTP'
      AND mm.language = 'ENGLISH'
  );

-- ============================================================
-- Driver App (atlas_driver_offer_bpp)
-- ============================================================

UPDATE atlas_driver_offer_bpp.merchant_service_config msc
SET config_json = json_build_object(
      'apiKey', '<ENCRYPTED_API_KEY>',
      'sid', '<ENCRYPTED_SID>',
      'url', 'https://api.in.kaleyra.io'
    )::jsonb,
    updated_at = now()
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE moc.merchant_short_id = 'MSIL_PARTNER'
  AND msc.merchant_operating_city_id = moc.id
  AND msc.service_name = 'Sms_KaleyraSms';

INSERT INTO atlas_driver_offer_bpp.merchant_service_config (merchant_id, merchant_operating_city_id, service_name, config_json, created_at, updated_at)
SELECT
  moc.merchant_id,
  moc.id,
  'Sms_KaleyraSms',
  json_build_object(
    'apiKey', '<ENCRYPTED_API_KEY>',
    'sid', '<ENCRYPTED_SID>',
    'url', 'https://api.in.kaleyra.io'
  )::jsonb,
  now(),
  now()
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE moc.merchant_short_id = 'MSIL_PARTNER'
  AND NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.merchant_service_config msc
    WHERE msc.merchant_operating_city_id = moc.id
      AND msc.service_name = 'Sms_KaleyraSms'
  );

UPDATE atlas_driver_offer_bpp.merchant_service_usage_config
SET sms_providers_priority_list = array_prepend('KaleyraSms', array_remove(sms_providers_priority_list, 'KaleyraSms')),
    updated_at = now()
WHERE merchant_operating_city_id IN (
  SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city
  WHERE merchant_short_id = 'MSIL_PARTNER'
);

UPDATE atlas_driver_offer_bpp.merchant_message mm
SET message = '{#otp#} is your OTP for login to SmartRide App. {#hash#} - SmartRide',
    sender_header = 'SMARID',
    template_id = NULL,
    message_type = 'TXN',
    updated_at = now()
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE moc.merchant_short_id = 'MSIL_PARTNER'
  AND mm.merchant_operating_city_id = moc.id
  AND mm.message_key = 'SEND_OTP'
  AND mm.language = 'ENGLISH';

INSERT INTO atlas_driver_offer_bpp.merchant_message
  (merchant_id, merchant_operating_city_id, message_key, message, sender_header, template_id, message_type, created_at, updated_at)
SELECT
  moc.merchant_id,
  moc.id,
  'SEND_OTP',
  '{#otp#} is your OTP for login to SmartRide App. {#hash#} - SmartRide',
  'SMARID',
  NULL,
  'TXN',
  now(),
  now()
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE moc.merchant_short_id = 'MSIL_PARTNER'
  AND NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.merchant_message mm
    WHERE mm.merchant_operating_city_id = moc.id
      AND mm.message_key = 'SEND_OTP'
      AND mm.language = 'ENGLISH'
  );
