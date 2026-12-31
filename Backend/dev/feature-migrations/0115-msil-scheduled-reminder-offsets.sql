-- A RideRelatedNotificationConfig row is one reminder at one time; a row no longer repeats (repeat_interval is not read,
-- and is dropped after the release). MSIL's hourly SCHEDULED_RIDE_UPCOMING_REMINDER (0058: anchored to the assignment,
-- every hour until the pickup, for everyone) becomes fixed times before the pickup instead: a day, three hours and one
-- hour before. A reminder whose time has passed when the driver is assigned is not sent, so a ride taken two hours
-- ahead gets only the one-hour reminder. Adjust the offsets below to taste; each VALUES row is one reminder.
-- Idempotent.
DELETE FROM atlas_driver_offer_bpp.ride_related_notification_config
WHERE notification_key = 'SCHEDULED_RIDE_UPCOMING_REMINDER' AND time_diff_event = 'RIDE_ASSIGNED';

INSERT INTO atlas_driver_offer_bpp.ride_related_notification_config
  (id, merchant_id, merchant_operating_city_id, notification_key, notification_type,
   only_if_offline, time_diff, time_diff_event, on_booking_status, on_scheduled_booking, event_time, created_at, updated_at)
SELECT DISTINCT ON (rrnc.merchant_operating_city_id, m.td)
  md5(rrnc.merchant_operating_city_id::text || '-SCHEDULED_RIDE_UPCOMING_REMINDER-' || m.td::text),
  rrnc.merchant_id, rrnc.merchant_operating_city_id, 'SCHEDULED_RIDE_UPCOMING_REMINDER', 'PN',
  false, m.td, 'PICKUP_TIME', rrnc.on_booking_status, true, 'PreEvent', now(), now()
FROM atlas_driver_offer_bpp.ride_related_notification_config rrnc
JOIN atlas_driver_offer_bpp.merchant_operating_city moc ON moc.id = rrnc.merchant_operating_city_id
CROSS JOIN (VALUES (86400), (10800), (3600)) AS m(td)
WHERE rrnc.notification_key = 'GO_ONLINE_REMINDER' AND moc.merchant_short_id = 'MSIL_PARTNER'
  AND NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.ride_related_notification_config x
    WHERE x.merchant_operating_city_id = rrnc.merchant_operating_city_id
      AND x.notification_key = 'SCHEDULED_RIDE_UPCOMING_REMINDER' AND x.time_diff_event = 'PICKUP_TIME' AND x.time_diff = m.td);
