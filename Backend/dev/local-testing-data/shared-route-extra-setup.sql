-- ****************** --
-- NOT FOR PRODUCTION --
-- ****************** --


-- Shared-route (corporate shuttle) extra setup for LOCAL testing: the config every shuttle module integrates against, on top of
-- the seeded dev stack. LOCAL ONLY. The corporate feed is hosted on the imported Chennai NAMMA_YATRI city, so the ids below are the
-- local seed's (rider city c7e3c3eb-…, driver city f8e9db0a-…). Run by hand, after the stack is up:
--   psql -h localhost -p 5434 -U atlas_superuser -d atlas_dev -f Backend/dev/local-testing-data/shared-route-extra-setup.sql
-- then clear the apps' Redis config caches and restart the processes. Idempotent.
--
-- Schema is not here: the columns come from the storage YAML (migrations-read-only): ride.trip_id / route_code /
-- integrated_bpp_config_id, frfs_ticket_booking.ride_id.
--
-- The fixture is in three pieces; this file is the config piece, pure SQL so the dev stack's context API can apply it with the
-- other local-testing-data files. The other two live in dev/scripts/shared-route-fixture/ (README there):
--   1. GTFS feed `corp_chennai`: corp_chennai.gtfs/, loaded into the local GIMS by hand. Agency `corp_chennai`; route CORP-ACME-1
--      with stops CORP_ACME_S1 … CORP_ACME_S5; trips CORP-ACME-1-0830 (S1 to S5) and CORP-ACME-1-1800 (S5 to S1), Monday to
--      Friday, stop times 10 minutes apart. Module C's publish tool replaces the hand-made folder later with the same ids.
--   2. People and vehicle: apply-fixture-data.sh (needs the dev passetto for the encrypted columns). One fleet owner (the NY-owned
--      entity, "ACME shuttle fleet"), two drivers under it (the second tagged DCO), one BUS_NON_AC bus bound to route CORP-ACME-1
--      (vehicle_route_mapping), three riders. Phones 99999001xx, OTP 7891.
--
-- Convention this fixture follows (Plan tab, "GTFS convention"): feed key corp_<city>, agency key = the integrated bpp
-- config's agency key, route code CORP-<org>-<n>, trip id <route>-<HHMM>, calendar = service days.

-- ════════════════════════════════════════════════════════════════════════════════════════════════════════════
-- 1. Feed config: integrated_bpp_config rows for the corporate feed (rider APPLICATION, driver APPLICATION),
--    with the demand knobs on the rider rows' DIRECT provider config.
-- ════════════════════════════════════════════════════════════════════════════════════════════════════════════
-- Module C: the city's OTP and GIMS endpoints point at the local servers that serve the corp_chennai feed (OTP on 8089, GIMS on
-- 8090), as shared-cab-extra-setup.sql does for its feed. The feed itself is published from the control centre.
UPDATE atlas_app.merchant_service_config SET config_json = jsonb_set(config_json::jsonb,'{baseUrl}','"http://localhost:8089/otp/gtfs/v1/"')::json
 WHERE service_name='MultiModal_OTPTransit' AND merchant_operating_city_id='c7e3c3eb-cc15-46d4-ba04-5af55ac87874';
UPDATE atlas_app.merchant_service_config SET config_json = jsonb_set(config_json::jsonb,'{baseUrl}','"http://localhost:8090"')::json
 WHERE service_name='MultiModalStaticData_OTPTransit' AND merchant_operating_city_id='c7e3c3eb-cc15-46d4-ba04-5af55ac87874';

-- rider APPLICATION row (routeServiceability and the driver-side lookups read this platform type), cloned from the imported
-- Chennai bus DIRECT row so the OTP/GTFS endpoints and cipher key carry over. The shuttle planner itself reads GIMS by the
-- feed key corp_<city> and needs no row here.
INSERT INTO atlas_app.integrated_bpp_config (id, agency_key, domain, feed_key, merchant_id, merchant_operating_city_id, platform_type, config_json, vehicle_category, created_at, updated_at)
SELECT md5('e2e-corp-shuttle-ibc-app')::uuid::text, 'corp_chennai', 'FRFS', 'corp_chennai', '4b17bd06-ae7e-48e9-85bf-282fb310209c', 'c7e3c3eb-cc15-46d4-ba04-5af55ac87874', 'APPLICATION', config_json, 'BUS', now(), now()
FROM atlas_app.integrated_bpp_config WHERE agency_key = 'chennai_data_bus' AND merchant_operating_city_id = 'c7e3c3eb-cc15-46d4-ba04-5af55ac87874' LIMIT 1
ON CONFLICT DO NOTHING;

-- driver side: same id and agency key (they must match across the two DBs), BUS category
INSERT INTO atlas_driver_offer_bpp.integrated_bpp_config (id, agency_key, domain, feed_key, merchant_id, merchant_operating_city_id, platform_type, config_json, vehicle_category, city, created_at, updated_at)
SELECT md5('e2e-corp-shuttle-ibc')::uuid::text, 'corp_chennai', 'FRFS', 'corp_chennai', '7f7896dd-787e-4a0b-8675-e9e6fe93bb8f', 'f8e9db0a-96c8-49e4-942a-3e3f7265d2da', 'APPLICATION', config_json, 'BUS', 'Chennai', now(), now()
FROM atlas_driver_offer_bpp.integrated_bpp_config WHERE agency_key = 'chennai_bus' LIMIT 1
ON CONFLICT DO NOTHING;

-- ════════════════════════════════════════════════════════════════════════════════════════════════════════════
-- 4. Run fare policy and product (driver side): one SharedRoute fare policy prices the run (the driver's fare: a base, per km,
--    and 25 INR per seat sold with 4 seats paid for at least) and every seat (20 INR plus 4 INR per km of the rider's own
--    leg, 10% off once the run sold 4 seats and 20% once 8, never above 60 INR). Everything else on the policy (commission,
--    taxes, waiting) is cloned from the city's on-demand policy. A SharedRoute fare product per vehicle (auto, sedan, SUV)
--    names it: the run is made with the product of the vehicle the route runs with.
-- ════════════════════════════════════════════════════════════════════════════════════════════════════════════
DO $$
DECLARE src_policy text;
BEGIN
  SELECT fare_policy_id INTO src_policy FROM atlas_driver_offer_bpp.fare_product
   WHERE merchant_operating_city_id = 'f8e9db0a-96c8-49e4-942a-3e3f7265d2da' AND trip_category = 'OneWay_OneWayOnDemandDynamicOffer' AND enabled
   ORDER BY id LIMIT 1;
  IF src_policy IS NOT NULL THEN
    CREATE TEMP TABLE tmp_corp_run_fp AS SELECT * FROM atlas_driver_offer_bpp.fare_policy WHERE id = src_policy;
    UPDATE tmp_corp_run_fp SET id = md5('e2e-corp-run-fare-policy')::uuid::text, fare_policy_type = 'SharedRoute', description = 'corporate shuttle: run and seat fares';
    INSERT INTO atlas_driver_offer_bpp.fare_policy SELECT * FROM tmp_corp_run_fp ON CONFLICT DO NOTHING;
    DROP TABLE tmp_corp_run_fp;
  END IF;
END $$;
INSERT INTO atlas_driver_offer_bpp.fare_policy_shared_route_details
  (fare_policy_id, base_fare, per_km_rate, per_min_rate, per_seat_charge, min_seats, seat_base_fare, per_km_seat_rate, per_stop_seat_rate, max_seat_fare, seat_occupancy_discounts, currency)
VALUES
  (md5('e2e-corp-run-fare-policy')::uuid::text, 300, 18, NULL, 25, 4, 20, 4, NULL, 60, '[{"minSeatsSold":4,"discountPercentage":10},{"minSeatsSold":8,"discountPercentage":20}]', 'INR')
ON CONFLICT DO NOTHING;
-- one SharedRoute fare product per vehicle a route may run with (the rider platform's route decides it and the run is made
-- with that tier's product), all on the one policy
INSERT INTO atlas_driver_offer_bpp.fare_product (id, area, enabled, fare_policy_id, merchant_id, merchant_operating_city_id, time_bounds, trip_category, vehicle_variant, search_source)
SELECT md5('e2e-corp-run-fare-product-' || tier)::uuid::text, fp.area, true, md5('e2e-corp-run-fare-policy')::uuid::text, fp.merchant_id, fp.merchant_operating_city_id, 'Unbounded', 'SharedRoute_OnDemandStaticOffer', tier, fp.search_source
FROM (SELECT * FROM atlas_driver_offer_bpp.fare_product
      WHERE merchant_operating_city_id = 'f8e9db0a-96c8-49e4-942a-3e3f7265d2da' AND trip_category = 'OneWay_OneWayOnDemandDynamicOffer' AND enabled
      ORDER BY id LIMIT 1) fp,
     unnest(ARRAY['AUTO_RICKSHAW', 'SEDAN', 'SUV']) AS tier
ON CONFLICT DO NOTHING;

-- ════════════════════════════════════════════════════════════════════════════════════════════════════════════
-- 5. The company (rider side): one pass organization for ACME. pass_enum reuses RegularPass until module C decides whether a
--    corporate pass type is needed; the admin person is the first seeded rider of the city. Email domains: set below (module C).
-- ════════════════════════════════════════════════════════════════════════════════════════════════════════════
INSERT INTO atlas_app.pass_organization (id, name, pass_enum, person_id, merchant_id, merchant_operating_city_id, address, created_at, updated_at)
SELECT md5('e2e-corp-org-acme')::uuid::text, 'ACME Corp', 'RegularPass', p.id, '4b17bd06-ae7e-48e9-85bf-282fb310209c', 'c7e3c3eb-cc15-46d4-ba04-5af55ac87874', 'ACME campus, OMR, Chennai', now(), now()
FROM atlas_app.person p WHERE p.merchant_operating_city_id = 'c7e3c3eb-cc15-46d4-ba04-5af55ac87874' ORDER BY p.created_at LIMIT 1
ON CONFLICT DO NOTHING;

-- Module C: ACME's work-email domain. A rider whose verified business email is @acme.example belongs to ACME
-- (SharedLogic.CorporateMembership); the dashboard sets this through passOrganization/update's emailDomains.
UPDATE atlas_app.pass_organization SET email_domains = '{acme.example}' WHERE id = md5('e2e-corp-org-acme')::uuid::text;
-- and its office (the drop of every to-office trip; every planned route ends there): without it no routes are planned
UPDATE atlas_app.pass_organization SET office_lat = 12.8251, office_lon = 80.2182 WHERE id = md5('e2e-corp-org-acme')::uuid::text;

-- ════════════════════════════════════════════════════════════════════════════════════════════════════════════
-- 6. Check: what corporate runs need before a session's trips can become runs (RunLink.sendConfirmedTrips and the
--    driver side's materialisePlannedRuns fail without each one). Sections 1 and 4 clone their rows from other seed rows
--    and insert nothing when those are missing, so a gap is reported here instead of at the first confirmed session.
--    WARNING, not an error, so the stack's automatic apply of local-testing-data is not stopped.
-- ════════════════════════════════════════════════════════════════════════════════════════════════════════════
DO $$
BEGIN
  IF NOT EXISTS (SELECT 1 FROM atlas_driver_offer_bpp.fare_product
                 WHERE merchant_operating_city_id = 'f8e9db0a-96c8-49e4-942a-3e3f7265d2da'
                   AND trip_category LIKE 'SharedRoute%' AND enabled) THEN
    RAISE WARNING 'corporate runs: no enabled SharedRoute fare_product in driver city f8e9db0a-… (section 4 found no OneWay_OneWayOnDemandDynamicOffer row to clone)';
  END IF;
  IF NOT EXISTS (SELECT 1 FROM atlas_driver_offer_bpp.integrated_bpp_config
                 WHERE merchant_operating_city_id = 'f8e9db0a-96c8-49e4-942a-3e3f7265d2da' AND feed_key = 'corp_chennai') THEN
    RAISE WARNING 'corporate runs: no driver-side integrated_bpp_config for feed corp_chennai in city f8e9db0a-… (section 1 found no chennai_bus row to clone)';
  END IF;
  IF NOT EXISTS (SELECT 1 FROM atlas_app.merchant_operating_city
                 WHERE id = 'c7e3c3eb-cc15-46d4-ba04-5af55ac87874'
                   AND driver_offer_merchant_operating_city_id = 'f8e9db0a-96c8-49e4-942a-3e3f7265d2da') THEN
    RAISE WARNING 'corporate runs: rider city c7e3c3eb-… has no driver_offer_merchant_operating_city_id f8e9db0a-… (the seed sets it; check the config sync)';
  END IF;
END $$;

-- ════════════════════════════════════════════════════════════════════════════════════════════════════════════
-- 7. ACME's plans (docs/backend/design/recurring-trips.md, phase 4): the corporate shuttle pass type and one monthly plan
--    of ACME's catalogue (pass.pass_organization_id). A rider buys it with POST /shuttle/subscribe like any pass; the
--    local stack's mock gateway (isMockPayment) activates it.
-- ════════════════════════════════════════════════════════════════════════════════════════════════════════════
INSERT INTO atlas_app.pass_category (id, name, description, merchant_id, merchant_operating_city_id, created_at, updated_at)
VALUES (md5('e2e-corp-pass-category')::uuid::text, 'Corporate shuttle', 'Seats on the company shuttle', '4b17bd06-ae7e-48e9-85bf-282fb310209c', 'c7e3c3eb-cc15-46d4-ba04-5af55ac87874', now(), now())
ON CONFLICT DO NOTHING;
INSERT INTO atlas_app.pass_type (id, pass_category_id, title, name, "order", pass_enum, enable, merchant_id, merchant_operating_city_id, created_at, updated_at)
VALUES (md5('e2e-corp-pass-type')::uuid::text, md5('e2e-corp-pass-category')::uuid::text, 'Corporate shuttle', 'Corporate shuttle', 1, 'RegularPass', true, '4b17bd06-ae7e-48e9-85bf-282fb310209c', 'c7e3c3eb-cc15-46d4-ba04-5af55ac87874', now(), now())
ON CONFLICT DO NOTHING;
INSERT INTO atlas_app.pass (id, pass_type_id, pass_organization_id, code, name, description, amount, benefit_description, applicable_vehicle_service_tiers, documents_required, purchase_eligibility_json_logic, redeem_eligibility_json_logic, max_valid_days, "order", enable, auto_apply, merchant_id, merchant_operating_city_id, created_at, updated_at)
VALUES (md5('e2e-corp-plan-monthly')::uuid::text, md5('e2e-corp-pass-type')::uuid::text, md5('e2e-corp-org-acme')::uuid::text, 'ACME_SHUTTLE_MONTHLY', 'Monthly shuttle', 'Every working day for 30 days', 2400, 'Corporate shuttle', '{}', '{}', '{}'::jsonb[], '{}'::jsonb[], 30, 1, true, false, '4b17bd06-ae7e-48e9-85bf-282fb310209c', 'c7e3c3eb-cc15-46d4-ba04-5af55ac87874', now(), now())
ON CONFLICT DO NOTHING;
