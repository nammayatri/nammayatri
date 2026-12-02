-- Local only: turn on stop changes for one-way rides (#17992) in Namma Yatri Bangalore, for
-- integration-tests/collections/TaxiRideFlow/07-CabStopChangeFlow.json. Applied by run-tests.sh sync_config
-- with the other local-testing-data seeds (Redis is flushed afterwards). Idempotent.
-- Driver answers go through the real overlay: run-tests.sh seeds mock FCM tokens so pushes reach the mock FCM.
UPDATE atlas_app.rider_config rc
SET enable_one_way_stop_edits = true,
    max_stops_on_one_way_ride = 2
FROM atlas_app.merchant_operating_city moc
JOIN atlas_app.merchant m ON m.id = moc.merchant_id
WHERE rc.merchant_operating_city_id = moc.id
  AND m.short_id = 'NAMMA_YATRI'
  AND moc.city = 'Bangalore';
