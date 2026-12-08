-- Overlay for a driver whose driving license was taken over by another driver (SharedLogic.DLTransferNotice),
-- the DL counterpart of RC_TRANSFERRED_TO_ANOTHER_ACCOUNT (0075, 0077). Sent once as a DRIVER_NOTIFY push
-- (driver_notification_payload); nothing is stored or re-shown. show_push_notification = true, so the app also
-- posts a tray notification.
-- {#dlNumber#} is filled with the full license number (the previous holder's own license; logs stay masked). The
-- new holder is never named.
-- req_body {"overlayKey": ...} only tells the driver app which overlay layout to use. end_point and method stay
-- NULL and CALL_API is never in actions, so the body is never sent anywhere. Older APKs that don't know this key
-- show the generic overlay with the same text and buttons.
-- actions: OPEN_APP brings the app up, where onboarding shows the license as missing.
-- Support: contact_support_number is left NULL; the backend sends merchant_operating_city.support_number at
-- runtime (a number set on the overlay row wins). cancel_button_text labels the app's call-support button; the
-- backend sends it only when there is a number, so cities without a support_number show no button.
-- A city or language without a row: the backend falls back to the ENGLISH row; with no row at all it logs a
-- warning and sends nothing (the takeover itself still succeeds).
--
-- Idempotent: each INSERT is guarded by NOT EXISTS on the generic row (merchant_operating_city_id, overlay_key,
-- language, udf1 NULL, vehicle_category NULL).
--
-- Rollback:
--   DELETE FROM atlas_driver_offer_bpp.merchant_overlay WHERE overlay_key = 'DL_TRANSFERRED_TO_ANOTHER_ACCOUNT';

-- ENGLISH, every city.
INSERT INTO atlas_driver_offer_bpp.merchant_overlay
  (id, language, merchant_id, merchant_operating_city_id, overlay_key, title, description, ok_button_text,
   cancel_button_text, actions, secondary_actions, req_body, show_push_notification)
SELECT
  md5(moc.id || '-DL_TRANSFERRED_TO_ANOTHER_ACCOUNT-ENGLISH'),
  'ENGLISH',
  moc.merchant_id,
  moc.id,
  'DL_TRANSFERRED_TO_ANOTHER_ACCOUNT',
  'DL linked to another account',
  'Driving license {#dlNumber#} is now linked to another account.',
  'Open app',
  'Call Support',
  ARRAY['OPEN_APP'],
  ARRAY[]::text[],
  '{"overlayKey": "DL_TRANSFERRED_TO_ANOTHER_ACCOUNT"}'::json,
  true
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.merchant_overlay mo
  WHERE mo.merchant_operating_city_id = moc.id
    AND mo.overlay_key = 'DL_TRANSFERRED_TO_ANOTHER_ACCOUNT'
    AND mo.language = 'ENGLISH'
    AND mo.udf1 IS NULL
    AND mo.vehicle_category IS NULL
);

-- Other languages, copied from each city's ENGLISH row (actions, req_body, ...). {#dlNumber#} and "DL" stay in
-- Latin script.
INSERT INTO atlas_driver_offer_bpp.merchant_overlay
  (id, language, merchant_id, merchant_operating_city_id, overlay_key, udf1, vehicle_category,
   title, description, ok_button_text, cancel_button_text,
   actions, actions2, secondary_actions, secondary_actions2, link, method, req_body, end_point,
   delay, contact_support_number, toast_message, show_push_notification, social_media_links, image_url)
SELECT
  md5(en.merchant_operating_city_id || '-' || en.overlay_key || '-' || t.language),
  t.language,
  en.merchant_id,
  en.merchant_operating_city_id,
  en.overlay_key,
  en.udf1,
  en.vehicle_category,
  t.title,
  t.description,
  t.ok_button_text,
  t.cancel_button_text,
  en.actions,
  en.actions2,
  en.secondary_actions,
  en.secondary_actions2,
  en.link,
  en.method,
  en.req_body,
  en.end_point,
  en.delay,
  en.contact_support_number,
  en.toast_message,
  en.show_push_notification,
  en.social_media_links,
  en.image_url
FROM atlas_driver_offer_bpp.merchant_overlay en
JOIN (VALUES
  ('HINDI',
   'DL दूसरे अकाउंट से लिंक हो गया है',
   'ड्राइविंग लाइसेंस {#dlNumber#} अब दूसरे अकाउंट से लिंक हो गया है।',
   'ऐप खोलें',
   'सपोर्ट को कॉल करें'),
  ('KANNADA',
   'DL ಬೇರೆ ಖಾತೆಗೆ ಲಿಂಕ್ ಆಗಿದೆ',
   'ಡ್ರೈವಿಂಗ್ ಲೈಸೆನ್ಸ್ {#dlNumber#} ಈಗ ಬೇರೆ ಖಾತೆಗೆ ಲಿಂಕ್ ಆಗಿದೆ.',
   'ಆಪ್ ತೆರೆಯಿರಿ',
   'ಸಪೋರ್ಟ್‌ಗೆ ಕರೆ ಮಾಡಿ'),
  ('TAMIL',
   'DL வேறொரு கணக்குடன் இணைக்கப்பட்டுள்ளது',
   'ஓட்டுநர் உரிமம் {#dlNumber#} இப்போது வேறொரு கணக்குடன் இணைக்கப்பட்டுள்ளது.',
   'ஆப்பைத் திற',
   'உதவி மையத்தை அழைக்கவும்'),
  ('TELUGU',
   'DL మరొక ఖాతాకు లింక్ అయింది',
   'డ్రైవింగ్ లైసెన్స్ {#dlNumber#} ఇప్పుడు మరొక ఖాతాకు లింక్ అయింది.',
   'యాప్ తెరవండి',
   'సపోర్ట్‌కు కాల్ చేయండి'),
  ('MALAYALAM',
   'DL മറ്റൊരു അക്കൗണ്ടുമായി ബന്ധിപ്പിച്ചു',
   'ഡ്രൈവിംഗ് ലൈസൻസ് {#dlNumber#} ഇപ്പോൾ മറ്റൊരു അക്കൗണ്ടുമായി ബന്ധിപ്പിച്ചിരിക്കുന്നു.',
   'ആപ്പ് തുറക്കുക',
   'സപ്പോർട്ടിനെ വിളിക്കുക'),
  ('BENGALI',
   'DL অন্য অ্যাকাউন্টের সাথে লিঙ্ক হয়েছে',
   'ড্রাইভিং লাইসেন্স {#dlNumber#} এখন অন্য একটি অ্যাকাউন্টের সাথে লিঙ্ক করা হয়েছে।',
   'অ্যাপ খুলুন',
   'সাপোর্টে কল করুন'),
  ('ODIA',
   'DL ଅନ୍ୟ ଏକ ଆକାଉଣ୍ଟ ସହ ଲିଙ୍କ ହୋଇଛି',
   'ଡ୍ରାଇଭିଂ ଲାଇସେନ୍ସ {#dlNumber#} ବର୍ତ୍ତମାନ ଅନ୍ୟ ଏକ ଆକାଉଣ୍ଟ ସହ ଲିଙ୍କ ହୋଇଛି।',
   'ଆପ୍ ଖୋଲନ୍ତୁ',
   'ସପୋର୍ଟକୁ କଲ୍ କରନ୍ତୁ'),
  ('FRENCH',
   'Permis associé à un autre compte',
   'Le permis de conduire {#dlNumber#} est désormais associé à un autre compte.',
   'Ouvrir l''app',
   'Appeler le support')
) AS t(language, title, description, ok_button_text, cancel_button_text) ON TRUE
WHERE en.language = 'ENGLISH'
  AND en.overlay_key = 'DL_TRANSFERRED_TO_ANOTHER_ACCOUNT'
  AND en.udf1 IS NULL
  AND en.vehicle_category IS NULL
  AND NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.merchant_overlay mo
    WHERE mo.merchant_operating_city_id = en.merchant_operating_city_id
      AND mo.overlay_key = en.overlay_key
      AND mo.language = t.language
      AND mo.udf1 IS NULL
      AND mo.vehicle_category IS NULL
  );
