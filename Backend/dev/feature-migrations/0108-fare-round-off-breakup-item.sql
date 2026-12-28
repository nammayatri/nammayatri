-- Run after the driver app that knows FareRoundOffComponent is live everywhere: older code can't read the name
-- and would drop the whole config.

UPDATE atlas_driver_offer_bpp.transporter_config
SET customer_payable_fare_breakup_sub_items_config =
  (customer_payable_fare_breakup_sub_items_config::jsonb || '[{"key": "FARE_ROUND_OFF", "node": ["FareRoundOffComponent"]}]'::jsonb)::json
WHERE json_typeof(customer_payable_fare_breakup_sub_items_config) = 'array'
  AND customer_payable_fare_breakup_sub_items_config::text NOT LIKE '%FareRoundOffComponent%'
  AND merchant_operating_city_id NOT IN (
    SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city WHERE merchant_short_id LIKE 'BRIDGE%'
  );

UPDATE atlas_driver_offer_bpp.transporter_config
SET customer_payable_fare_breakup_sub_items_dashboard_config =
  (customer_payable_fare_breakup_sub_items_dashboard_config::jsonb || '[{"key": "FARE_ROUND_OFF", "node": ["FareRoundOffComponent"]}]'::jsonb)::json
WHERE json_typeof(customer_payable_fare_breakup_sub_items_dashboard_config) = 'array'
  AND customer_payable_fare_breakup_sub_items_dashboard_config::text NOT LIKE '%FareRoundOffComponent%'
  AND merchant_operating_city_id NOT IN (
    SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city WHERE merchant_short_id LIKE 'BRIDGE%'
  );

INSERT INTO atlas_driver_offer_bpp.translations (id, message_key, language, message, created_at, updated_at)
SELECT md5(t.message_key || '-' || t.language), t.message_key, t.language, t.message, now(), now()
FROM (VALUES
  ('FARE_ROUND_OFF', 'ENGLISH', 'Round Off'),
  ('FARE_ROUND_OFF', 'HINDI', 'राउंड ऑफ'),
  ('FARE_ROUND_OFF', 'KANNADA', 'ರೌಂಡ್ ಆಫ್'),
  ('FARE_ROUND_OFF', 'TAMIL', 'ரவுண்ட் ஆஃப்'),
  ('FARE_ROUND_OFF', 'MALAYALAM', 'റൗണ്ട് ഓഫ്'),
  ('FARE_ROUND_OFF', 'BENGALI', 'রাউন্ড অফ'),
  ('FARE_ROUND_OFF', 'FRENCH', 'Arrondi'),
  ('FARE_ROUND_OFF', 'TELUGU', 'రౌండ్ ఆఫ్'),
  ('FARE_ROUND_OFF', 'ODIA', 'ରାଉଣ୍ଡ ଅଫ୍'),
  ('FARE_ROUND_OFF', 'DUTCH', 'Afronding'),
  ('FARE_ROUND_OFF', 'GERMAN', 'Rundung'),
  ('FARE_ROUND_OFF', 'FINNISH', 'Pyöristys'),
  ('FARE_ROUND_OFF', 'SWEDISH', 'Avrundning'),
  ('FARE_ROUND_OFF', 'GUJARATI', 'રાઉન્ડ ઑફ'),
  ('FARE_ROUND_OFF', 'ARABIC', 'التقريب'),
  ('FARE_ROUND_OFF', 'SOMALI', 'Isku soo dhoweyn'),
  ('FARE_ROUND_OFF', 'SPANISH', 'Redondeo'),
  ('FARE_ROUND_OFF', 'ITALIAN', 'Arrotondamento'),
  ('FARE_ROUND_OFF', 'ASSAMESE', 'ৰাউণ্ড অফ'),
  ('FARE_ROUND_OFF', 'RUSSIAN', 'Округление'),
  ('FARE_ROUND_OFF', 'PUNJABI', 'ਰਾਊਂਡ ਆਫ਼'),
  ('FARE_ROUND_OFF', 'MARATHI', 'राउंड ऑफ'),
  ('FARE_ROUND_OFF', 'KHASI', 'Round Off')
) AS t(message_key, language, message)
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.translations existing
  WHERE existing.message_key = t.message_key AND existing.language = t.language AND existing.merchant_operating_city_id IS NULL
);

INSERT INTO atlas_app.translations (id, message_key, language, message, created_at, updated_at)
SELECT md5(t.message_key || '-' || t.language), t.message_key, t.language, t.message, now(), now()
FROM (VALUES
  ('FareBreakup.Title.FareRoundOff', 'ENGLISH', 'Round Off'),
  ('FareBreakup.Title.FareRoundOff', 'HINDI', 'राउंड ऑफ'),
  ('FareBreakup.Title.FareRoundOff', 'KANNADA', 'ರೌಂಡ್ ಆಫ್'),
  ('FareBreakup.Title.FareRoundOff', 'TAMIL', 'ரவுண்ட் ஆஃப்'),
  ('FareBreakup.Title.FareRoundOff', 'MALAYALAM', 'റൗണ്ട് ഓഫ്'),
  ('FareBreakup.Title.FareRoundOff', 'BENGALI', 'রাউন্ড অফ'),
  ('FareBreakup.Title.FareRoundOff', 'FRENCH', 'Arrondi'),
  ('FareBreakup.Title.FareRoundOff', 'TELUGU', 'రౌండ్ ఆఫ్'),
  ('FareBreakup.Title.FareRoundOff', 'ODIA', 'ରାଉଣ୍ଡ ଅଫ୍'),
  ('FareBreakup.Title.FareRoundOff', 'DUTCH', 'Afronding'),
  ('FareBreakup.Title.FareRoundOff', 'GERMAN', 'Rundung'),
  ('FareBreakup.Title.FareRoundOff', 'FINNISH', 'Pyöristys'),
  ('FareBreakup.Title.FareRoundOff', 'SWEDISH', 'Avrundning'),
  ('FareBreakup.Title.FareRoundOff', 'GUJARATI', 'રાઉન્ડ ઑફ'),
  ('FareBreakup.Title.FareRoundOff', 'ARABIC', 'التقريب'),
  ('FareBreakup.Title.FareRoundOff', 'SOMALI', 'Isku soo dhoweyn'),
  ('FareBreakup.Title.FareRoundOff', 'SPANISH', 'Redondeo'),
  ('FareBreakup.Title.FareRoundOff', 'ITALIAN', 'Arrotondamento'),
  ('FareBreakup.Title.FareRoundOff', 'ASSAMESE', 'ৰাউণ্ড অফ'),
  ('FareBreakup.Title.FareRoundOff', 'RUSSIAN', 'Округление'),
  ('FareBreakup.Title.FareRoundOff', 'PUNJABI', 'ਰਾਊਂਡ ਆਫ਼'),
  ('FareBreakup.Title.FareRoundOff', 'MARATHI', 'राउंड ऑफ'),
  ('FareBreakup.Title.FareRoundOff', 'KHASI', 'Round Off')
) AS t(message_key, language, message)
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_app.translations existing
  WHERE existing.message_key = t.message_key AND existing.language = t.language AND existing.merchant_operating_city_id IS NULL
);
