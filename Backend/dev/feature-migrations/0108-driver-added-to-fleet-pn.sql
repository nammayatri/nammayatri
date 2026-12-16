-- Push sent to a driver when a fleet owner adds them to their fleet (dashboard Add Driver,
-- consent link, bus QR, or an onboarding-type change to FLEET_DRIVER with an active fleet).
-- The code has no fallback text: only merchants with a DRIVER_ADDED_TO_FLEET row send it.
-- Seeded for MSIL (ENGLISH, HINDI) and Lynx / BRIDGE_FINLAND_PARTNER (ENGLISH, FINNISH, SWEDISH).
-- {#fleetOwnerName#} is the fleet owner's full name; {#driverName#} and {#driverNo#} are also available.
-- Idempotent: merchant_push_notification has no unique key, so existing rows are skipped explicitly.

INSERT INTO atlas_driver_offer_bpp.merchant_push_notification (
    fcm_notification_type, key, merchant_id, merchant_operating_city_id, title, body, language, created_at, updated_at
)
SELECT
    'DRIVER_NOTIFY',
    'DRIVER_ADDED_TO_FLEET',
    moc.merchant_id,
    moc.id,
    t.title,
    t.body,
    t.language,
    CURRENT_TIMESTAMP,
    CURRENT_TIMESTAMP
FROM atlas_driver_offer_bpp.merchant_operating_city moc
JOIN (
    VALUES
        ('MSIL_PARTNER', 'ENGLISH', 'Added to Fleet', 'You have been added to {#fleetOwnerName#}''s Fleet'),
        ('MSIL_PARTNER', 'HINDI', 'फ़्लीट में जोड़ा गया', 'आपको {#fleetOwnerName#} के फ़्लीट में जोड़ दिया गया है'),
        ('BRIDGE_FINLAND_PARTNER', 'ENGLISH', 'Added to Fleet', 'You have been added to {#fleetOwnerName#}''s Fleet'),
        ('BRIDGE_FINLAND_PARTNER', 'FINNISH', 'Lisätty kalustoon', 'Sinut on lisätty kalustoon: {#fleetOwnerName#}'),
        ('BRIDGE_FINLAND_PARTNER', 'SWEDISH', 'Tillagd i flotta', 'Du har lagts till i flottan hos {#fleetOwnerName#}')
) AS t(merchant_short_id, language, title, body)
    ON t.merchant_short_id = moc.merchant_short_id
WHERE NOT EXISTS (
    SELECT 1
    FROM atlas_driver_offer_bpp.merchant_push_notification existing
    WHERE existing.merchant_operating_city_id = moc.id
      AND existing.key = 'DRIVER_ADDED_TO_FLEET'
      AND existing.language = t.language
);
