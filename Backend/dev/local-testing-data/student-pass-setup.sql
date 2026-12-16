-- Student pass setup for LOCAL testing, for every Chennai rider city. LOCAL ONLY: the UMIS key is a placeholder; ops set the real
-- one, encrypted with passetto, and it never goes in git. Run by hand, then clear the rider app's Redis config caches. Idempotent.
--   psql -h localhost -p 5434 -U atlas_superuser -d atlas_dev -f Backend/dev/local-testing-data/student-pass-setup.sql

-- 1. Stage fare policy: 1 stage 100 INR, then 20 INR more per stage up to 10 (above 10, the 10-stage fare applies).
INSERT INTO atlas_app.frfs_fare_policy (id, type, description, merchant_id, merchant_operating_city_id, created_at, updated_at)
SELECT md5('student-pass-fare-policy-' || moc.id)::uuid::text, 'StageBased', 'Student pass', moc.merchant_id, moc.id, now(), now()
FROM atlas_app.merchant_operating_city moc
WHERE moc.city = 'Chennai'
ON CONFLICT DO NOTHING;

INSERT INTO atlas_app.frfs_stage_fare (fare_policy_id, stage, amount, currency, merchant_id, merchant_operating_city_id, created_at, updated_at)
SELECT md5('student-pass-fare-policy-' || moc.id)::uuid::text, s.stage, 80 + 20 * s.stage, 'INR', moc.merchant_id, moc.id, now(), now()
FROM atlas_app.merchant_operating_city moc
CROSS JOIN generate_series(1, 10) AS s(stage)
WHERE moc.city = 'Chennai'
ON CONFLICT DO NOTHING;

-- 2. The StudentPass passes of those cities point at the policy; the stage fare is the price, never the FRFS override.
UPDATE atlas_app.pass p
SET pass_extra_config = jsonb_build_object(
      'tag', 'StudentPass',
      'contents', jsonb_build_object(
        'stage_fare_policy_id', md5('student-pass-fare-policy-' || p.merchant_operating_city_id)::uuid::text,
        'max_route_pairs', 3,
        'allowed_student_statuses', jsonb_build_array('Studying in this institute'),
        'distance_threshold_meters', 200,
        'min_matching_stops', 2)),
    frfs_price_override_applicable = false,
    updated_at = now()
FROM atlas_app.pass_type pt, atlas_app.merchant_operating_city moc
WHERE p.pass_type_id = pt.id
  AND pt.pass_enum = 'StudentPass'
  AND moc.id = p.merchant_operating_city_id
  AND moc.city = 'Chennai';

-- 3. UMIS service config; baseUrl is the UMIS mock on the local mock server (dev/mock-servers/services/umis.py).
INSERT INTO atlas_app.merchant_service_config (merchant_id, merchant_operating_city_id, service_name, config_json, created_at, updated_at)
SELECT moc.merchant_id, moc.id, 'StudentVerification_UMIS',
  json_build_object(
    'baseUrl', 'http://localhost:8080/umis/',
    'apiKey', '<ENCRYPTED_UMIS_API_KEY>',
    'maxMobileChanges', 5,
    'mobileChangeWindowDays', 30,
    'otpExpirySeconds', 300,
    'otpMaxAttempts', 3,
    'sendOtpRateLimit', json_build_object('limit', 5, 'limitResetTimeInSec', 10800),
    'verifyOtpFailureRateLimit', json_build_object('limit', 5, 'limitResetTimeInSec', 3600),
    'umisRecordsRateLimit', json_build_object('limit', 10, 'limitResetTimeInSec', 3600)),
  now(), now()
FROM atlas_app.merchant_operating_city moc
WHERE moc.city = 'Chennai'
  AND NOT EXISTS (
    SELECT 1 FROM atlas_app.merchant_service_config msc
    WHERE msc.merchant_operating_city_id = moc.id AND msc.service_name = 'StudentVerification_UMIS');
