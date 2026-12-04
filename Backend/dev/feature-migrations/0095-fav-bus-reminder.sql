-- Favourite bus card: show live buses up to 1 hour away and scheduled trips up to 2 hours away, in every city.
-- Only fills cities that have no value yet, so a value ops already set is kept. Idempotent: safe to re-run.
UPDATE atlas_app.rider_config
SET bus_card_live_eta_threshold_secs = 3600,
    updated_at = CURRENT_TIMESTAMP
WHERE bus_card_live_eta_threshold_secs IS NULL;

UPDATE atlas_app.rider_config
SET bus_card_schedule_eta_threshold_secs = 7200,
    updated_at = CURRENT_TIMESTAMP
WHERE bus_card_schedule_eta_threshold_secs IS NULL;

-- Favourite bus reminder push, sent to iOS riders whose phone cannot start the card remotely (below iOS 17.2).
-- One static sentence per card mode. {#etaText#} is e.g. "3 mins, 5 mins", {#timeText#} e.g. "8:15 AM, 8:40 AM".
-- English only, for every operating city that has no row for the key yet. Idempotent: safe to re-run.

INSERT INTO atlas_app.merchant_push_notification (fcm_notification_type, key, merchant_id, merchant_operating_city_id, title, body, language, should_trigger, created_at, updated_at)
SELECT 'BUS_REMINDER', v.key, moc.merchant_id, moc.id, v.title, v.body, 'ENGLISH', true, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
CROSS JOIN (VALUES
    ('FAV_BUS_REMINDER_LIVE', 'Bus {#routeName#} is arriving', 'Arrives at {#stopName#} in {#etaText#}. Tap to track it live.'),
    ('FAV_BUS_REMINDER_SCHEDULED', 'Bus {#routeName#} is scheduled', 'Scheduled at {#stopName#}: {#timeText#}. Tap to track it.'),
    ('FAV_BUS_REMINDER_NO_BUS', 'No buses currently found on route {#routeName#}', 'Try another route. Tap to search.')
) AS v(key, title, body)
WHERE NOT EXISTS (
    SELECT 1 FROM atlas_app.merchant_push_notification mpn
    WHERE mpn.key = v.key AND mpn.merchant_operating_city_id = moc.id AND mpn.language = 'ENGLISH'
);
