-- Picnic permits for Guwahati: the settings row, how each document is handled, and the
-- Assam SOP limits as rules. Run after the generated permit_config, document_verification_config
-- and permit_rule migrations. Safe to run again: existing rows are left as they are.
-- The driver app caches a city's permit settings in Redis for an hour; after changing these
-- rows, delete the key dynamic-offer-driver-app:permit:settings:<merchant_operating_city_id>:PICNIC.

WITH city AS (
  SELECT id, merchant_id
  FROM atlas_driver_offer_bpp.merchant_operating_city
  WHERE merchant_short_id = 'NAMMA_YATRI_PARTNER' AND city = 'Guwahati'
)
INSERT INTO atlas_driver_offer_bpp.permit_config
  (merchant_id, merchant_operating_city_id, permit_type, enabled, reference_prefix, rejection_reasons, emergency_contacts, max_resubmissions, created_at, updated_at)
SELECT city.merchant_id, city.id, 'PICNIC', true, 'PMT',
  ARRAY['Documents are unclear or cannot be read', 'A document has expired or is not valid on the travel date', 'Details do not match the documents', 'The vehicle is not suitable or is over capacity', 'The driver is not eligible', 'Unpaid challans or too many challans', 'The route or timing is not allowed', 'Other'],
  '[{"name":"Police","number":"112"},{"name":"Ambulance","number":"108"}]'::json,
  0, now(), now()
FROM city
ON CONFLICT DO NOTHING;

WITH city AS (
  SELECT id, merchant_id
  FROM atlas_driver_offer_bpp.merchant_operating_city
  WHERE merchant_short_id = 'NAMMA_YATRI_PARTNER' AND city = 'Guwahati'
)
INSERT INTO atlas_driver_offer_bpp.document_verification_config
  (merchant_id, merchant_operating_city_id, vehicle_category, document_type, permit_type, title,
   is_mandatory, is_disabled, is_hidden, dependency_document_type, check_extraction, check_expiry,
   supported_vehicle_classes_json, vehicle_class_check_type, rc_number_prefix_list, max_retry_count,
   is_default_enabled_on_manual_verification, "order", document_fields_json, created_at, updated_at)
SELECT city.merchant_id, city.id, 'CAR', d.document_type, 'PICNIC', d.title,
   d.is_mandatory, false, false, '{}', false, d.check_expiry,
   '[]'::json, 'Infix', '{}', 0,
   true, d.display_order, CASE WHEN d.document_type = 'RoadTax' THEN '[{"_type":"FieldBool","isMandatory":false,"name":"Lifetime","requestKey":"lifetime"}]'::json END, now(), now()
FROM city, (VALUES
  ('VehicleRegistrationCertificate', 'Registration certificate', true, true, 1),
  ('VehicleInsurance', 'Insurance', true, true, 2),
  ('VehiclePUC', 'Pollution under control certificate', true, true, 3),
  ('RoadTax', 'Road tax', true, true, 4),
  ('DriverLicense', 'Driving licence', true, true, 5),
  ('ChallanStatus', 'Challan status', true, false, 6),
  ('ApplicantAadhaar', 'Applicant photo ID', true, false, 7),
  ('DriverAadhaar', 'Driver photo ID', true, false, 8),
  ('VehicleFitnessCertificate', 'Fitness certificate', false, true, 9),
  ('VehiclePermit', 'Vehicle permit', false, true, 10),
  ('SpeedLimiter', 'Speed limiter certificate', false, true, 11)
) AS d(document_type, title, is_mandatory, check_expiry, display_order)
ON CONFLICT DO NOTHING;

-- Times are minutes of the day in IST: 420 is 07:00, 1080 is 18:00.
WITH city AS (
  SELECT id, merchant_id
  FROM atlas_driver_offer_bpp.merchant_operating_city
  WHERE merchant_short_id = 'NAMMA_YATRI_PARTNER' AND city = 'Guwahati'
)
INSERT INTO atlas_driver_offer_bpp.permit_rule
  (id, merchant_id, merchant_operating_city_id, permit_type, code, stages, conditions, outcome, outcome_value, clause, priority, enabled, created_at, updated_at)
SELECT md5(city.id || ':PICNIC:' || r.code)::uuid::text, city.merchant_id, city.id, 'PICNIC', r.code, r.stages, r.conditions::json,
  r.outcome, r.outcome_value, r.clause, r.priority, true, now(), now()
FROM city, (VALUES
  ('LEAD_TIME', '{SUBMIT}'::text[], '{"<":[{"var":"trip.daysAhead"},7]}', 'BLOCK', NULL::text, '§3.1'::text, 10),
  ('TOO_FAR_AHEAD', '{SUBMIT}'::text[], '{">":[{"var":"trip.monthsAhead"},6]}', 'BLOCK', NULL::text, '§3.1'::text, 20),
  ('EARLY_DEPARTURE', '{SUBMIT,REVIEW}'::text[], '{"<":[{"var":"trip.departureMinutes"},420]}', 'BLOCK', NULL::text, '§2'::text, 30),
  ('LATE_RETURN', '{SUBMIT,REVIEW}'::text[], '{">":[{"var":"trip.returnMinutes"},1080]}', 'BLOCK', NULL::text, '§2'::text, 40),
  ('RETURN_TOO_SOON', '{SUBMIT,REVIEW}'::text[], '{"<":[{"var":"trip.minutesAtSpot"},0]}', 'BLOCK', NULL::text, '§2'::text, 50),
  ('TOO_MANY_PASSENGERS', '{SUBMIT}'::text[], '{">":[{"var":"group.passengers"},80]}', 'BLOCK', NULL::text, '§2'::text, 60),
  ('EXCLUDED_VEHICLE', '{SUBMIT,REVIEW}'::text[], '{"in":[{"var":"vehicle.category"},["GOODS","TRUCK","TRACTOR","TRAILER"]]}', 'BLOCK', NULL::text, '§1'::text, 70),
  ('OVER_CAPACITY', '{SUBMIT,REVIEW}'::text[], '{">":[{"var":"group.peopleOnBoard"},{"var":"vehicle.seatingCapacity"}]}', 'BLOCK', NULL::text, '§2'::text, 80),
  ('UNPAID_CHALLAN', '{SUBMIT,REVIEW}'::text[], '{">":[{"var":"challans.unpaid"},0]}', 'BLOCK', NULL::text, '§3.2'::text, 90),
  ('CHALLAN_COUNT', '{SUBMIT,REVIEW}'::text[], '{">=":[{"var":"challans.onRecord"},3]}', 'BLOCK', NULL::text, '§3.2'::text, 100),
  ('LICENCE_CLASS_CAR', '{SUBMIT,REVIEW}'::text[], '{"and":[{"==":[{"var":"vehicle.category"},"CAR"]},{"==":[{"var":"driver.licenceClassKnown"},true]},{"!":[{"in":[{"var":"driver.licenceClass"},["LMV","LMV-NT","LMV-TR","TRANS"]]}]}]}', 'BLOCK', NULL::text, '§3.3'::text, 110),
  ('LICENCE_CLASS_SUV_VAN', '{SUBMIT,REVIEW}'::text[], '{"and":[{"==":[{"var":"vehicle.category"},"SUV_VAN"]},{"==":[{"var":"driver.licenceClassKnown"},true]},{"!":[{"in":[{"var":"driver.licenceClass"},["LMV","LMV-NT","LMV-TR","TRANS"]]}]}]}', 'BLOCK', NULL::text, '§3.3'::text, 120),
  ('LICENCE_CLASS_TRAVELLER', '{SUBMIT,REVIEW}'::text[], '{"and":[{"==":[{"var":"vehicle.category"},"TRAVELLER"]},{"==":[{"var":"driver.licenceClassKnown"},true]},{"!":[{"in":[{"var":"driver.licenceClass"},["LMV-TR","TRANS","MPV","PSV BUS"]]}]}]}', 'BLOCK', NULL::text, '§3.3'::text, 130),
  ('LICENCE_CLASS_BUS', '{SUBMIT,REVIEW}'::text[], '{"and":[{"==":[{"var":"vehicle.category"},"BUS"]},{"==":[{"var":"driver.licenceClassKnown"},true]},{"!":[{"in":[{"var":"driver.licenceClass"},["TRANS","HPMV","HMV","PSV BUS"]]}]}]}', 'BLOCK', NULL::text, '§3.3'::text, 140),
  ('LICENCE_NOT_COVERED', '{SUBMIT,REVIEW}'::text[], '{"and":[{"==":[{"var":"driver.licenceClassKnown"},false]},{"==":[{"var":"driver.licenceClassCovers"},false]}]}', 'BLOCK', NULL::text, '§3.3'::text, 150),
  ('LICENCE_SUSPENDED', '{SUBMIT,REVIEW}'::text[], '{"==":[{"var":"driver.suspended"},true]}', 'BLOCK', NULL::text, '§3.3'::text, 160),
  ('DRIVER_CONVICTION', '{SUBMIT,REVIEW}'::text[], '{"==":[{"var":"driver.recentConviction"},true]}', 'BLOCK', NULL::text, '§3.3'::text, 170),
  ('DRIVER_UNFIT', '{SUBMIT,REVIEW}'::text[], '{"==":[{"var":"driver.medicallyFit"},false]}', 'BLOCK', NULL::text, '§3.3'::text, 180),
  ('ROUTE_UNFAMILIAR', '{SUBMIT,REVIEW}'::text[], '{"==":[{"var":"driver.knowsRoute"},false]}', 'BLOCK', NULL::text, '§3.3'::text, 190),
  ('NEEDS_FITNESS', '{SUBMIT,REVIEW}'::text[], '{"==":[{"var":"vehicle.fitnessRequired"},true]}', 'REQUIRE_DOCUMENT', 'FITNESS'::text, '§3.2'::text, 200),
  ('NEEDS_VEHICLE_PERMIT', '{SUBMIT,REVIEW}'::text[], '{"==":[{"var":"vehicle.permitRequired"},true]}', 'REQUIRE_DOCUMENT', 'VEHICLE_PERMIT'::text, '§3.2'::text, 210),
  ('NEEDS_SPEED_LIMITER', '{SUBMIT,REVIEW}'::text[], '{"==":[{"var":"vehicle.speedLimiterRequired"},true]}', 'REQUIRE_DOCUMENT', 'SPEED_LIMITER'::text, '§3.2'::text, 220),
  ('DC_ROUTE', '{SUBMIT}'::text[], '{">":[{"var":"trip.driveMinutes"},60]}', 'ESCALATE', 'DC'::text, '§3.7'::text, 235),
  ('LONG_DRIVE', '{SUBMIT}'::text[], '{">":[{"var":"trip.driveMinutes"},90]}', 'BLOCK', NULL::text, '§2'::text, 240),
  ('DEPARTURE_PASSED', '{REVIEW}'::text[], '{"<=":[{"var":"trip.minutesToDeparture"},0]}', 'BLOCK', NULL::text, '§2'::text, 250),
  ('NOT_APPROVED', '{SCAN}'::text[], '{"!=":[{"var":"application.status"},"APPROVED"]}', 'BLOCK', NULL::text, NULL::text, 260),
  ('WRONG_DATE', '{SCAN}'::text[], '{"==":[{"var":"scan.isTravelDate"},false]}', 'BLOCK', NULL::text, NULL::text, 270),
  ('SCAN_EARLY_DEPARTURE', '{SCAN}'::text[], '{"and":[{"==":[{"var":"scan.isTravelDate"},true]},{"<":[{"var":"scan.minutes"},420]}]}', 'BLOCK', NULL::text, '§2'::text, 280),
  ('SCAN_LATE_RETURN', '{SCAN}'::text[], '{"and":[{"==":[{"var":"scan.isTravelDate"},true]},{">":[{"var":"scan.minutes"},1080]}]}', 'BLOCK', NULL::text, '§2'::text, 290),
  ('MANUAL_LOOKUP', '{SCAN}'::text[], '{"==":[{"var":"scan.fromQr"},false]}', 'WARN', NULL::text, NULL::text, 300),
  ('BEFORE_DEPARTURE', '{SCAN}'::text[], '{"and":[{"==":[{"var":"scan.isTravelDate"},true]},{">=":[{"var":"scan.minutes"},420]},{"<=":[{"var":"scan.minutes"},1080]},{"<":[{"var":"scan.minutes"},{"var":"trip.departureMinutes"}]}]}', 'WARN', NULL::text, NULL::text, 310),
  ('AFTER_PLANNED_RETURN', '{SCAN}'::text[], '{"and":[{"==":[{"var":"scan.isTravelDate"},true]},{">=":[{"var":"scan.minutes"},420]},{"<=":[{"var":"scan.minutes"},1080]},{">":[{"var":"scan.minutes"},{"var":"trip.returnMinutes"}]}]}', 'WARN', NULL::text, NULL::text, 320),
  ('NEAR_DEADLINE', '{SCAN}'::text[], '{"and":[{"==":[{"var":"scan.isTravelDate"},true]},{">=":[{"var":"scan.minutes"},1050]},{"<=":[{"var":"scan.minutes"},1080]}]}', 'WARN', NULL::text, '§2'::text, 330),
  ('INTENSIFIED_CHECK', '{SCAN}'::text[], '{"and":[{">=":[{"var":"scan.minutes"},900]},{"<=":[{"var":"scan.minutes"},1260]}]}', 'FLAG', NULL::text, '§3.6'::text, 340)
) AS r(code, stages, conditions, outcome, outcome_value, clause, priority)
ON CONFLICT DO NOTHING;
