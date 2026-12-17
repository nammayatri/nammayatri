-- IRH-117 Lynx emergency-contact SMS shows the wrong brand.
--
-- The Lynx consumer app logs in as merchant BRIDGE_FINLAND, whose only operating city is Helsinki.
-- Its ADDED_AS_EMERGENCY_CONTACT row was Namma Yatri-branded (sender 'NMYTRI', "...Namma Yatri rides...")
-- and the SMS was disabled in rider_config.
--   1. merchant_message ADDED_AS_EMERGENCY_CONTACT -> Lynx sender header and copy (mirrors the BRIDGE_CABS text).
--   2. rider_config.enable_emergency_contact_added_message -> true, so the SMS is actually sent.
-- Idempotent (fixed-value UPDATEs), so re-running is harmless. template_id and app_url are left unchanged.
-- Clear the rider-app config cache after deploy so the new values are picked up.

-- 1. ADDED_AS_EMERGENCY_CONTACT SMS: Lynx sender header and copy (keeps the {#userName#} / {#appUrl#} tokens).
UPDATE atlas_app.merchant_message mm
SET sender_header = 'LYNX',
    message = '{#userName#} has chosen you as their trusted emergency contact for their Lynx rides. Ensure seamless tracking and safety by installing the app today {#appUrl#} -Lynx',
    updated_at = now()
FROM atlas_app.merchant_operating_city moc
WHERE moc.id = mm.merchant_operating_city_id
  AND moc.merchant_short_id = 'BRIDGE_FINLAND'
  AND moc.city = 'Helsinki'
  AND mm.message_key = 'ADDED_AS_EMERGENCY_CONTACT';

-- 2. Enable the emergency-contact-added SMS for Lynx (Helsinki).
UPDATE atlas_app.rider_config rc
SET enable_emergency_contact_added_message = true,
    updated_at = now()
FROM atlas_app.merchant_operating_city moc
WHERE moc.id = rc.merchant_operating_city_id
  AND moc.merchant_short_id = 'BRIDGE_FINLAND'
  AND moc.city = 'Helsinki';
