-- Rider pushes for parking: the stay is about to end, a booking moved to another bay, and each step of a violation of a plate the rider parked.
-- Code side: SharedLogic.ParkingNotification (keys RiderPush_Parking_* in Domain.Types.TranslationKeys).
-- The row is read in the rider's own city, which need not be the city they parked in, so every city of a merchant with parking
-- gets the English rows; a city that already has a key keeps its row. Idempotent.

INSERT INTO atlas_app.merchant_push_notification (fcm_notification_type, key, merchant_id, merchant_operating_city_id, title, body, language, should_trigger, created_at, updated_at)
SELECT 'TRIGGER_FCM', 'RiderPush.Parking.StayEndingSoon', moc.merchant_id, moc.id, 'Parking ends at {#endTime#}', '{#vehicleNumber#} at {#placeName#}. Extend now to avoid a fine.', 'ENGLISH', true, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_id IN (SELECT pc.merchant_id FROM atlas_app.merchant_operating_city pc JOIN atlas_app.rider_config rc ON rc.merchant_operating_city_id = pc.id WHERE rc.parking_config IS NOT NULL)
  AND NOT EXISTS (SELECT 1 FROM atlas_app.merchant_push_notification mpn WHERE mpn.key = 'RiderPush.Parking.StayEndingSoon' AND mpn.merchant_operating_city_id = moc.id);

INSERT INTO atlas_app.merchant_push_notification (fcm_notification_type, key, merchant_id, merchant_operating_city_id, title, body, language, should_trigger, created_at, updated_at)
SELECT 'TRIGGER_FCM', 'RiderPush.Parking.Warned', moc.merchant_id, moc.id, 'Parking warning for {#vehicleNumber#}', 'Your vehicle was found parked wrongly at {#placeName#}.', 'ENGLISH', true, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_id IN (SELECT pc.merchant_id FROM atlas_app.merchant_operating_city pc JOIN atlas_app.rider_config rc ON rc.merchant_operating_city_id = pc.id WHERE rc.parking_config IS NOT NULL)
  AND NOT EXISTS (SELECT 1 FROM atlas_app.merchant_push_notification mpn WHERE mpn.key = 'RiderPush.Parking.Warned' AND mpn.merchant_operating_city_id = moc.id);

INSERT INTO atlas_app.merchant_push_notification (fcm_notification_type, key, merchant_id, merchant_operating_city_id, title, body, language, should_trigger, created_at, updated_at)
SELECT 'TRIGGER_FCM', 'RiderPush.Parking.FineApproved', moc.merchant_id, moc.id, 'Fine of ₹{#amount#} for {#vehicleNumber#}', 'Your vehicle was found parked wrongly at {#placeName#}. Open the app to see the fine.', 'ENGLISH', true, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_id IN (SELECT pc.merchant_id FROM atlas_app.merchant_operating_city pc JOIN atlas_app.rider_config rc ON rc.merchant_operating_city_id = pc.id WHERE rc.parking_config IS NOT NULL)
  AND NOT EXISTS (SELECT 1 FROM atlas_app.merchant_push_notification mpn WHERE mpn.key = 'RiderPush.Parking.FineApproved' AND mpn.merchant_operating_city_id = moc.id);

INSERT INTO atlas_app.merchant_push_notification (fcm_notification_type, key, merchant_id, merchant_operating_city_id, title, body, language, should_trigger, created_at, updated_at)
SELECT 'TRIGGER_FCM', 'RiderPush.Parking.Clamped', moc.merchant_id, moc.id, '{#vehicleNumber#} is clamped', 'Pay the fine of ₹{#amount#} in the app to have the clamp removed.', 'ENGLISH', true, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_id IN (SELECT pc.merchant_id FROM atlas_app.merchant_operating_city pc JOIN atlas_app.rider_config rc ON rc.merchant_operating_city_id = pc.id WHERE rc.parking_config IS NOT NULL)
  AND NOT EXISTS (SELECT 1 FROM atlas_app.merchant_push_notification mpn WHERE mpn.key = 'RiderPush.Parking.Clamped' AND mpn.merchant_operating_city_id = moc.id);

INSERT INTO atlas_app.merchant_push_notification (fcm_notification_type, key, merchant_id, merchant_operating_city_id, title, body, language, should_trigger, created_at, updated_at)
SELECT 'TRIGGER_FCM', 'RiderPush.Parking.Towed', moc.merchant_id, moc.id, '{#vehicleNumber#} was towed', 'It is at {#yardName#}. Pay ₹{#amount#} in the app to collect it.', 'ENGLISH', true, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_id IN (SELECT pc.merchant_id FROM atlas_app.merchant_operating_city pc JOIN atlas_app.rider_config rc ON rc.merchant_operating_city_id = pc.id WHERE rc.parking_config IS NOT NULL)
  AND NOT EXISTS (SELECT 1 FROM atlas_app.merchant_push_notification mpn WHERE mpn.key = 'RiderPush.Parking.Towed' AND mpn.merchant_operating_city_id = moc.id);

INSERT INTO atlas_app.merchant_push_notification (fcm_notification_type, key, merchant_id, merchant_operating_city_id, title, body, language, should_trigger, created_at, updated_at)
SELECT 'TRIGGER_FCM', 'RiderPush.Parking.Paid', moc.merchant_id, moc.id, 'Fine paid for {#vehicleNumber#}', 'Payment of ₹{#amount#} received. Your receipt is in the app.', 'ENGLISH', true, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_id IN (SELECT pc.merchant_id FROM atlas_app.merchant_operating_city pc JOIN atlas_app.rider_config rc ON rc.merchant_operating_city_id = pc.id WHERE rc.parking_config IS NOT NULL)
  AND NOT EXISTS (SELECT 1 FROM atlas_app.merchant_push_notification mpn WHERE mpn.key = 'RiderPush.Parking.Paid' AND mpn.merchant_operating_city_id = moc.id);

INSERT INTO atlas_app.merchant_push_notification (fcm_notification_type, key, merchant_id, merchant_operating_city_id, title, body, language, should_trigger, created_at, updated_at)
SELECT 'TRIGGER_FCM', 'RiderPush.Parking.Waived', moc.merchant_id, moc.id, 'Fine waived for {#vehicleNumber#}', 'You do not need to pay this fine.', 'ENGLISH', true, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_id IN (SELECT pc.merchant_id FROM atlas_app.merchant_operating_city pc JOIN atlas_app.rider_config rc ON rc.merchant_operating_city_id = pc.id WHERE rc.parking_config IS NOT NULL)
  AND NOT EXISTS (SELECT 1 FROM atlas_app.merchant_push_notification mpn WHERE mpn.key = 'RiderPush.Parking.Waived' AND mpn.merchant_operating_city_id = moc.id);

INSERT INTO atlas_app.merchant_push_notification (fcm_notification_type, key, merchant_id, merchant_operating_city_id, title, body, language, should_trigger, created_at, updated_at)
SELECT 'TRIGGER_FCM', 'RiderPush.Parking.Cancelled', moc.merchant_id, moc.id, 'Fine cancelled for {#vehicleNumber#}', 'No action was taken, and nothing is due.', 'ENGLISH', true, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_id IN (SELECT pc.merchant_id FROM atlas_app.merchant_operating_city pc JOIN atlas_app.rider_config rc ON rc.merchant_operating_city_id = pc.id WHERE rc.parking_config IS NOT NULL)
  AND NOT EXISTS (SELECT 1 FROM atlas_app.merchant_push_notification mpn WHERE mpn.key = 'RiderPush.Parking.Cancelled' AND mpn.merchant_operating_city_id = moc.id);

INSERT INTO atlas_app.merchant_push_notification (fcm_notification_type, key, merchant_id, merchant_operating_city_id, title, body, language, should_trigger, created_at, updated_at)
SELECT 'TRIGGER_FCM', 'RiderPush.Parking.Released', moc.merchant_id, moc.id, '{#vehicleNumber#} is released', 'Your vehicle is free to go.', 'ENGLISH', true, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_id IN (SELECT pc.merchant_id FROM atlas_app.merchant_operating_city pc JOIN atlas_app.rider_config rc ON rc.merchant_operating_city_id = pc.id WHERE rc.parking_config IS NOT NULL)
  AND NOT EXISTS (SELECT 1 FROM atlas_app.merchant_push_notification mpn WHERE mpn.key = 'RiderPush.Parking.Released' AND mpn.merchant_operating_city_id = moc.id);

INSERT INTO atlas_app.merchant_push_notification (fcm_notification_type, key, merchant_id, merchant_operating_city_id, title, body, language, should_trigger, created_at, updated_at)
SELECT 'TRIGGER_FCM', 'RiderPush.Parking.BayChanged', moc.merchant_id, moc.id, 'Your parking bay is now {#bayName#}', '{#vehicleNumber#} at {#placeName#} from {#startTime#}: please park in bay {#bayName#}. Your time and price are the same.', 'ENGLISH', true, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.merchant_id IN (SELECT pc.merchant_id FROM atlas_app.merchant_operating_city pc JOIN atlas_app.rider_config rc ON rc.merchant_operating_city_id = pc.id WHERE rc.parking_config IS NOT NULL)
  AND NOT EXISTS (SELECT 1 FROM atlas_app.merchant_push_notification mpn WHERE mpn.key = 'RiderPush.Parking.BayChanged' AND mpn.merchant_operating_city_id = moc.id);
