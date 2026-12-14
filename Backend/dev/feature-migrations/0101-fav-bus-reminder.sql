-- Favourite bus reminder with live bus card: switched on for Chennai One only. Every other city stays off
-- (favourite_bus_card_enabled empty means off). To turn another city on later, set it to true in that city's rider_config.
--
-- Scope: ONLY merchant_operating_city_id = c7e3c3eb-cc15-46d4-ba04-5af55ac87874
-- (merchant_id = 4b17bd06-ae7e-48e9-85bf-282fb310209c).
-- Prod: run with merchant_operating_city_id = fc87c15e-29aa-492b-835f-bda8ff00c840
-- (merchant_id = 19dded4d-51dd-4dcd-a07d-d353649d8595) in place of the ids above.
--
-- Idempotent: safe to re-run.

------------------------------------------------------------------------------------------------------
-- City switch: card on. Live buses up to 1 hour away, scheduled trips up to 2 hours away.
------------------------------------------------------------------------------------------------------
UPDATE atlas_app.rider_config
SET favourite_bus_card_enabled = true,
    bus_card_live_eta_threshold_secs = 3600,
    bus_card_schedule_eta_threshold_secs = 7200,
    updated_at = CURRENT_TIMESTAMP
WHERE merchant_operating_city_id = 'c7e3c3eb-cc15-46d4-ba04-5af55ac87874'
  AND merchant_id = '4b17bd06-ae7e-48e9-85bf-282fb310209c';

------------------------------------------------------------------------------------------------------
-- Push: favourite bus reminder, sent to iOS riders whose phone cannot start the card remotely (below iOS 17.2).
-- One static sentence per card mode. {#etaText#} is e.g. "3 mins, 5 mins", {#timeText#} e.g. "8:15 AM, 8:40 AM".
-- English only.
------------------------------------------------------------------------------------------------------
INSERT INTO atlas_app.merchant_push_notification (
    fcm_notification_type,
    key,
    merchant_id,
    merchant_operating_city_id,
    title,
    body,
    language,
    should_trigger,
    created_at,
    updated_at
)
SELECT
    'BUS_REMINDER',
    v.key,
    moc.merchant_id,
    moc.id,
    v.title,
    v.body,
    'ENGLISH',
    true,
    CURRENT_TIMESTAMP,
    CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
CROSS JOIN (VALUES
    ('FAV_BUS_REMINDER_LIVE', 'Bus {#routeName#} is arriving', 'Arrives at {#stopName#} in {#etaText#}. Tap to track it live.'),
    ('FAV_BUS_REMINDER_SCHEDULED', 'Bus {#routeName#} is scheduled', 'Scheduled at {#stopName#}: {#timeText#}. Tap to track it.'),
    ('FAV_BUS_REMINDER_NO_BUS', 'No buses currently found on route {#routeName#}', 'Try another route. Tap to search.')
) AS v(key, title, body)
WHERE moc.id = 'c7e3c3eb-cc15-46d4-ba04-5af55ac87874'
  AND moc.merchant_id = '4b17bd06-ae7e-48e9-85bf-282fb310209c'
  AND NOT EXISTS (
    SELECT 1
    FROM atlas_app.merchant_push_notification mpn
    WHERE mpn.key = v.key
      AND mpn.merchant_operating_city_id = moc.id
      AND mpn.language = 'ENGLISH'
);
