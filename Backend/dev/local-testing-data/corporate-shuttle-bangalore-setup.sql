-- Corporate shuttle in NY Bangalore, LOCAL ONLY (docs/backend/design/recurring-trips.md; the integration suites in
-- dev/integration-tests/collections/CorporateShuttleFlow run here). The local database built from the international
-- config bundle has the companies but not the driver-side Bangalore config the shuttle's runs need, nor the Bangalore
-- rider platform in the mock registry; this adds exactly that, idempotently. The cities are looked up by
-- name: their ids differ from one config bundle to another.
--
-- 1. The rider platform of Bangalore in the mock registry, keyed as the rider app signs (merchant.bap_unique_key_id and its
--    signing key): without it every Beckn call from the rider app to the driver platform is SIGNATURE_VERIFICATION_FAILURE.
INSERT INTO atlas_registry.subscriber (unique_key_id, subscriber_id, subscriber_url, type, domain, city, country, status, signing_public_key, encr_public_key, valid_from, valid_until)
SELECT m.bap_unique_key_id, m.bap_id, 'http://localhost:8013/beckn/cab/v1/' || m.id, 'BAP', 'MOBILITY', r.city, r.country, r.status, m.signing_public_key, r.encr_public_key, r.valid_from, r.valid_until
FROM atlas_app.merchant m, atlas_registry.subscriber r
WHERE m.id = '4b17bd06-ae7e-48e9-85bf-282fb310209c' AND r.unique_key_id = '50'
  AND NOT EXISTS (SELECT 1 FROM atlas_registry.subscriber s WHERE s.subscriber_id = m.bap_id AND s.unique_key_id = m.bap_unique_key_id)
ON CONFLICT DO NOTHING;

-- 1b. The driver platform treats the Bangalore rider platform as a value-add participant: only then does its confirm
--     read the order id (the run's key) instead of looking the booking up by the seat's transaction id, which finds no run.
INSERT INTO atlas_driver_offer_bpp.value_add_np (subscriber_id, enabled)
SELECT m.bap_id, true FROM atlas_app.merchant m WHERE m.id = '4b17bd06-ae7e-48e9-85bf-282fb310209c'
  AND NOT EXISTS (SELECT 1 FROM atlas_driver_offer_bpp.value_add_np v WHERE v.subscriber_id = m.bap_id);

-- 2. Run fare policy and a SharedRoute fare product per vehicle (as shared-route-extra-setup.sql does for Chennai).
DO $$
DECLARE src_policy text;
BEGIN
  SELECT fare_policy_id INTO src_policy FROM atlas_driver_offer_bpp.fare_product
   WHERE merchant_operating_city_id = (SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city WHERE merchant_short_id = 'NAMMA_YATRI_PARTNER' AND city = 'Bangalore') AND trip_category = 'OneWay_OneWayOnDemandDynamicOffer' AND enabled AND vehicle_variant = 'AUTO_RICKSHAW'
   ORDER BY id LIMIT 1;
  IF src_policy IS NOT NULL THEN
    CREATE TEMP TABLE tmp_corp_run_fp_blr AS SELECT * FROM atlas_driver_offer_bpp.fare_policy WHERE id = src_policy;
    UPDATE tmp_corp_run_fp_blr SET id = md5('e2e-corp-run-fare-policy-blr')::uuid::text, fare_policy_type = 'SharedRoute', description = 'corporate shuttle (Bangalore): run and seat fares';
    INSERT INTO atlas_driver_offer_bpp.fare_policy SELECT * FROM tmp_corp_run_fp_blr ON CONFLICT DO NOTHING;
    DROP TABLE tmp_corp_run_fp_blr;
  END IF;
END $$;
INSERT INTO atlas_driver_offer_bpp.fare_policy_shared_route_details
  (fare_policy_id, base_fare, per_km_rate, per_min_rate, per_seat_charge, min_seats, seat_base_fare, per_km_seat_rate, per_stop_seat_rate, max_seat_fare, seat_occupancy_discounts, currency)
VALUES
  (md5('e2e-corp-run-fare-policy-blr')::uuid::text, 300, 18, NULL, 25, 4, 20, 4, NULL, 60, '[{"minSeatsSold":4,"discountPercentage":10},{"minSeatsSold":8,"discountPercentage":20}]', 'INR')
ON CONFLICT DO NOTHING;
INSERT INTO atlas_driver_offer_bpp.fare_product (id, area, enabled, fare_policy_id, merchant_id, merchant_operating_city_id, time_bounds, trip_category, vehicle_variant, search_source)
SELECT md5('e2e-corp-run-fare-product-blr-' || tier)::uuid::text, fp.area, true, md5('e2e-corp-run-fare-policy-blr')::uuid::text, fp.merchant_id, fp.merchant_operating_city_id, 'Unbounded', 'SharedRoute_OnDemandStaticOffer', tier, fp.search_source
FROM (SELECT * FROM atlas_driver_offer_bpp.fare_product
      WHERE merchant_operating_city_id = (SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city WHERE merchant_short_id = 'NAMMA_YATRI_PARTNER' AND city = 'Bangalore') AND trip_category = 'OneWay_OneWayOnDemandDynamicOffer' AND enabled
      ORDER BY (area = 'Default') DESC, id LIMIT 1) fp,
     unnest(ARRAY['AUTO_RICKSHAW', 'SEDAN', 'SUV']) AS tier
ON CONFLICT DO NOTHING;

-- 3. The vehicles a run may be made with (the run's quote needs the tier's row), and the city's exophone (the run's booking needs one).
INSERT INTO atlas_driver_offer_bpp.vehicle_service_tier (id, merchant_id, merchant_operating_city_id, name, service_tier_type, allowed_vehicle_variant, default_for_vehicle_variant, auto_selected_vehicle_variant, special_zone_queue_callout_variants, priority, created_at, updated_at)
SELECT md5('e2e-corp-blr-vst-' || t.tier)::uuid::text, '7f7896dd-787e-4a0b-8675-e9e6fe93bb8f', (SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city WHERE merchant_short_id = 'NAMMA_YATRI_PARTNER' AND city = 'Bangalore'), t.label, t.tier, ARRAY[t.tier], ARRAY[t.tier], ARRAY[t.tier], '{}', t.prio, now(), now()
FROM (VALUES ('AUTO_RICKSHAW', 'Auto', 1), ('SEDAN', 'Sedan', 2), ('SUV', 'SUV', 3)) AS t (tier, label, prio)
WHERE NOT EXISTS (SELECT 1 FROM atlas_driver_offer_bpp.vehicle_service_tier v WHERE v.merchant_operating_city_id = (SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city WHERE merchant_short_id = 'NAMMA_YATRI_PARTNER' AND city = 'Bangalore') AND v.service_tier_type = t.tier)
ON CONFLICT DO NOTHING;
INSERT INTO atlas_driver_offer_bpp.exophone (id, backup_phone, call_service, exophone_type, is_primary_down, merchant_id, merchant_operating_city_id, primary_phone, created_at, updated_at)
SELECT md5('e2e-corp-blr-exophone')::uuid::text, '8044444444', 'Exotel', 'CALL_RIDE', false, '7f7896dd-787e-4a0b-8675-e9e6fe93bb8f', (SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city WHERE merchant_short_id = 'NAMMA_YATRI_PARTNER' AND city = 'Bangalore'), '8044444444', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_driver_offer_bpp.exophone WHERE merchant_operating_city_id = (SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city WHERE merchant_short_id = 'NAMMA_YATRI_PARTNER' AND city = 'Bangalore'))
ON CONFLICT DO NOTHING;

-- 3b. The corporate feed as an integrated BPP config of its own platform type, so the app reads the programme's stops with
--     the generic GET /frfs/stations (vehicleType BUS, platformType CORPORATE, routeCode CORP-<ORG>-…) and nothing of it
--     reaches the public bus listings. No ticketing goes through it: the DIRECT provider config is a placeholder (its cipher key is 32 bytes of x).
INSERT INTO atlas_app.integrated_bpp_config (id, agency_key, domain, feed_key, merchant_id, merchant_operating_city_id, platform_type, config_json, vehicle_category, provider_name, created_at, updated_at)
SELECT md5('e2e-corp-blr-integrated-bpp-config')::uuid::text, 'CORP', 'FRFS', 'corp_bangalore', '4b17bd06-ae7e-48e9-85bf-282fb310209c', (SELECT id FROM atlas_app.merchant_operating_city WHERE merchant_short_id = 'NAMMA_YATRI' AND city = 'Bangalore'), 'CORPORATE',
       '{"tag": "DIRECT", "contents": {"cipherKey": "eHh4eHh4eHh4eHh4eHh4eHh4eHh4eHh4eHh4eHh4eHg="}}', 'BUS', 'Corporate shuttle', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_app.integrated_bpp_config WHERE merchant_operating_city_id = (SELECT id FROM atlas_app.merchant_operating_city WHERE merchant_short_id = 'NAMMA_YATRI' AND city = 'Bangalore') AND feed_key = 'corp_bangalore');

-- 3c. Business email verification needs its email template on the city's rider_config; on the dev stack the OTP is the
--     fixed one (useFakeSms in rider-app.dhall, 7891) and no email is sent.
UPDATE atlas_app.rider_config
   SET email_business_verification_config = '{"bodyTemplate": "Please verify your business email by clicking the link below: <link> or enter the OTP: <otp> in the app valid for 30 minutes.", "fromEmail": "no-reply@lynx.taxi", "subject": "Verify your business email", "verificationUrlTemplate": "http://localhost:8013/pilot/app/v2/auth/business-email/verify-redirect?token=<token>"}'::json
 WHERE merchant_operating_city_id = (SELECT id FROM atlas_app.merchant_operating_city WHERE merchant_short_id = 'NAMMA_YATRI' AND city = 'Bangalore') AND email_business_verification_config IS NULL;

-- 3d. Local companies let a rider name any location (the planner makes the stop); with the city default (GIMS stops only)
--     the app shows the company's stop list instead of the search screen.
UPDATE atlas_app.pass_organization SET shuttle_allow_any_location = true
 WHERE merchant_operating_city_id = (SELECT id FROM atlas_app.merchant_operating_city WHERE merchant_short_id = 'NAMMA_YATRI' AND city = 'Bangalore') AND shuttle_allow_any_location IS NULL;

-- 3e. The city's corporate shuttle config (the integration suites install the same through a Config Pilot rollout and
--     restore it after; the app needs it standing): sessions finalised an hour before their first departure, no
--     subscription needed, any location, an auto (3 seats) and an SUV (6 seats), planner in test mode.
UPDATE atlas_app.rider_config
   SET corporate_shuttle_config = '{"finaliseBeforeSec": 3600, "requireSubscription": false, "allowNewStops": true, "vehicles": [{"serviceTier": "AUTO_RICKSHAW", "seats": 3, "minRiders": 1}, {"serviceTier": "SUV", "seats": 6, "minRiders": 4}], "planner": {"maxWalkMeters": null, "maxRideMinutes": null, "stopWaitSec": null, "defaultPlan": null, "minRidersToRun": null, "maxPickupShiftMinutes": null, "bufferWarnMinutes": null, "bufferMaxMinutes": null, "slotGapMinutes": null, "mergeStopsMeters": null, "endStopDetourSec": null, "testMode": true}}'::json
 WHERE merchant_operating_city_id = (SELECT id FROM atlas_app.merchant_operating_city WHERE merchant_short_id = 'NAMMA_YATRI' AND city = 'Bangalore') AND corporate_shuttle_config IS NULL;

-- 3f. The dev dashboard admin keeps several sessions: a dashboard login is single-session by default and would delete
--     the integration suites' static token (local-admin-token-bangalore-namma-yatri) every time someone logs into the
--     control centre as that user.
UPDATE atlas_dashboard.person SET allow_multi_session = true WHERE id = '3680f4b5-dce4-4d03-aa8c-5405690e87bd';

-- After applying on a running stack, clear the caches the apps keep of these rows (Redis cluster, every node):
--   ConfigPilot:Exophone, CachedQueries:RegistryMapFallback:*4b17bd06*, *VehicleServiceTier*<driver city>*,
--   *ValueAddNP*4b17bd06*
