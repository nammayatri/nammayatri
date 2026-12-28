-- Permit unification: each city's picnic permit document settings become PICNIC car rows of
-- document_verification_config. Run only once every pod is on the release: older pods read
-- these rows as driver onboarding settings. Safe to run again.
-- Afterwards delete the permit settings cache, dynamic-offer-driver-app:permit:settings:<merchant_operating_city_id>:PICNIC.

INSERT INTO atlas_driver_offer_bpp.document_verification_config
  (merchant_id, merchant_operating_city_id, vehicle_category, document_type, permit_type, title,
   is_mandatory, is_disabled, is_hidden, dependency_document_type, check_extraction, check_expiry,
   supported_vehicle_classes_json, vehicle_class_check_type, rc_number_prefix_list, max_retry_count,
   is_default_enabled_on_manual_verification, "order", document_fields_json, created_at, updated_at)
SELECT pdc.merchant_id, pdc.merchant_operating_city_id, 'CAR', d.dvc_type, pdc.permit_type, d.title,
   pdc.is_mandatory, false, false, '{}', false, pdc.check_expiry,
   '[]'::json, 'Infix', '{}', 0,
   true, pdc.display_order, CASE WHEN pdc.lifetime_allowed THEN '[{"_type":"FieldBool","isMandatory":false,"name":"Lifetime","requestKey":"lifetime"}]'::json END, now(), now()
FROM atlas_driver_offer_bpp.permit_document_config pdc
JOIN (VALUES
  ('RC', 'VehicleRegistrationCertificate', 'Registration certificate'),
  ('INSURANCE', 'VehicleInsurance', 'Insurance'),
  ('PUC', 'VehiclePUC', 'Pollution under control certificate'),
  ('ROAD_TAX', 'RoadTax', 'Road tax'),
  ('FITNESS', 'VehicleFitnessCertificate', 'Fitness certificate'),
  ('VEHICLE_PERMIT', 'VehiclePermit', 'Vehicle permit'),
  ('SPEED_LIMITER', 'SpeedLimiter', 'Speed limiter certificate'),
  ('DRIVING_LICENCE', 'DriverLicense', 'Driving licence'),
  ('CHALLAN_STATUS', 'ChallanStatus', 'Challan status'),
  ('APPLICANT_AADHAAR', 'ApplicantAadhaar', 'Applicant photo ID'),
  ('DRIVER_AADHAAR', 'DriverAadhaar', 'Driver photo ID')
) AS d(permit_type_doc, dvc_type, title) ON d.permit_type_doc = pdc.document_type
ON CONFLICT DO NOTHING;
