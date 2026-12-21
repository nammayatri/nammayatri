-- ids are for master: NAMMA_YATRI_PARTNER (merchant_id 7f7896dd-787e-4a0b-8675-e9e6fe93bb8f, merchant_operating_city_id f8e9db0a-96c8-49e4-942a-3e3f7265d2da)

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
    'FAV_BUS_ARRIVING',
    'FAV_BUS_REMINDER_ARRIVING',
    moc.merchant_id,
    moc.id,
    'Bus {#routeName#} arrives in {#etaMinutes#} min',
    'Bus {#vehicleNumber#} is almost at {#stopName#}. Get ready to board.',
    'ENGLISH',
    true,
    CURRENT_TIMESTAMP,
    CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.id = 'f8e9db0a-96c8-49e4-942a-3e3f7265d2da'
  AND moc.merchant_id = '7f7896dd-787e-4a0b-8675-e9e6fe93bb8f'
  AND NOT EXISTS (
    SELECT 1
    FROM atlas_app.merchant_push_notification mpn
    WHERE mpn.key = 'FAV_BUS_REMINDER_ARRIVING'
      AND mpn.merchant_operating_city_id = moc.id
      AND mpn.language = 'ENGLISH'
  );

INSERT INTO atlas_app.notification_sounds_config (
    blind_sound,
    default_sound,
    merchant_id,
    merchant_operating_city_id,
    notification_type,
    created_at,
    updated_at
)
SELECT
    'premium_bus_almost_arrived.mp3',
    'premium_bus_almost_arrived.mp3',
    moc.merchant_id,
    moc.id,
    'FAV_BUS_ARRIVING',
    CURRENT_TIMESTAMP,
    CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.id = 'f8e9db0a-96c8-49e4-942a-3e3f7265d2da'
  AND moc.merchant_id = '7f7896dd-787e-4a0b-8675-e9e6fe93bb8f'
  AND NOT EXISTS (
    SELECT 1
    FROM atlas_app.notification_sounds_config nsc
    WHERE nsc.notification_type = 'FAV_BUS_ARRIVING'
      AND nsc.merchant_operating_city_id = moc.id
  );
