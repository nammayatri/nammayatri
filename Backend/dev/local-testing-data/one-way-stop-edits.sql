-- Local only: turn on stop changes for one-way rides (#17992) in Namma Yatri Bangalore, for
-- integration-tests/collections/TaxiRideFlow/07-CabStopChangeFlow.json. Applied by run-tests.sh sync_config
-- with the other local-testing-data seeds (Redis is flushed afterwards). Idempotent.
-- Driver answers go through the real overlay: run-tests.sh seeds mock FCM tokens so pushes reach the mock FCM.
UPDATE atlas_app.rider_config rc
SET enable_one_way_stop_edits = true,
    max_stops_on_one_way_ride = 2,
    min_distance_between_stops = 40
FROM atlas_app.merchant_operating_city moc
JOIN atlas_app.merchant m ON m.id = moc.merchant_id
WHERE rc.merchant_operating_city_id = moc.id
  AND m.short_id = 'NAMMA_YATRI'
  AND moc.city = 'Bangalore';

-- 07-CabStopChangeFlow and 08-CabStopChangeEdgeCases each confirm 8 changes on one booking; every confirmed
-- stop change or destination edit uses one of the merchant's edit attempts. Master data now has 3 (it had 10),
-- which rejects the 4th change with EDIT_LOCATION_ATTEMPTS_EXHAUSTED, so keep 10 locally.
UPDATE atlas_app.merchant
SET num_of_allowed_edit_location_attempts_threshold = 10
WHERE short_id = 'NAMMA_YATRI';

-- Ride edit charge (#17992) for the same city's driver side: any mid-ride change in distance is charged,
-- 10% of the accepted ride fare when shorter and 5% when longer, so 07-CabStopChangeFlow's mid-ride
-- stop changes and 08-CabStopChangeEdgeCases' mid-ride destination edit get a RIDE_EDIT_CHARGE line. It covers
-- DESTINATION too so both change types are tested (the production default is STOPS only). Fixed id keeps the
-- seed idempotent.
INSERT INTO atlas_driver_offer_bpp.ride_edit_charge_config
  (id, merchant_id, merchant_operating_city_id, vehicle_service_tier, enabled, change_types, slabs, max_charge, created_at, updated_at)
SELECT 'local-ride-edit-charge-ny-blr', m.id, moc.id, NULL, true, '["STOPS","DESTINATION"]',
       '[{"direction":"SHORTER","minChangeMeters":0,"maxChangeMeters":null,"percentage":10},{"direction":"LONGER","minChangeMeters":0,"maxChangeMeters":null,"percentage":5}]',
       1000, now(), now()
FROM atlas_driver_offer_bpp.merchant_operating_city moc
JOIN atlas_driver_offer_bpp.merchant m ON m.id = moc.merchant_id
WHERE m.short_id = 'NAMMA_YATRI_PARTNER'
  AND moc.city = 'Bangalore'
ON CONFLICT (id) DO UPDATE
SET enabled = EXCLUDED.enabled,
    change_types = EXCLUDED.change_types,
    slabs = EXCLUDED.slabs,
    max_charge = EXCLUDED.max_charge,
    updated_at = now();
