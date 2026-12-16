-- Rental fleet (Rent a cab): the FINOMAD business agreement is the only document a RENTAL_FLEET uploads.
-- A fleet-owner config row tagged fleet_type = 'Fleet_RENTAL_FLEET' (untagged rows are 'AnyFleet'); when a city has tagged rows, a rental fleet
-- gets only those, and other fleets never see them (VehicleDocs.fleetConfigsForFleetType). Needs the generated migration that adds
-- fleet_type to the primary key. Image-only: approved / rejected on the dashboard.
INSERT INTO atlas_driver_offer_bpp.fleet_owner_document_verification_config (
    document_type, merchant_id, merchant_operating_city_id, role, fleet_type,
    title, description, is_mandatory, is_mandatory_for_enabling, is_disabled, is_hidden,
    dependency_document_type, check_extraction, check_expiry, document_category,
    is_default_enabled_on_manual_verification, is_image_validation_required, do_strict_verifcation,
    "order", max_retry_count, document_fields_json, is_approval_supported, document_onboarding_stage,
    created_at, updated_at
)
SELECT
    'BusinessAgreement', moc.merchant_id, moc.id, 'FLEET_OWNER', 'Fleet_RENTAL_FLEET',
    'Business Agreement (FINOMAD)', 'Signed business agreement with FINOMAD', true, true, false, false,
    '{}', false, false, NULL,
    false, false, false,
    1, 4, '[{"name": "Business Agreement (FINOMAD)", "_type": "FieldImage", "isMandatory": true}]', true, 'CompanyOnboarding',
    CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE (moc.merchant_short_id, moc.city) IN (
    ('BRIDGE_FINLAND_PARTNER', 'Helsinki'), ('BRIDGE_CABS_PARTNER', 'Amsterdam'), ('BRIDGE_NETHERLANDS_PARTNER', 'Amsterdam')
)
ON CONFLICT (document_type, merchant_operating_city_id, role, fleet_type) DO UPDATE SET
    title = EXCLUDED.title,
    description = EXCLUDED.description,
    is_mandatory = EXCLUDED.is_mandatory,
    is_mandatory_for_enabling = EXCLUDED.is_mandatory_for_enabling,
    "order" = EXCLUDED."order",
    updated_at = EXCLUDED.updated_at,
    document_fields_json = EXCLUDED.document_fields_json,
    is_approval_supported = EXCLUDED.is_approval_supported,
    document_onboarding_stage = EXCLUDED.document_onboarding_stage;

-- Rental fleet (Rent a cab) drivers in Helsinki and Amsterdam get the documents of individual drivers there, required of them
-- as fleet drivers. Copies every individual row of the city (applicable_to FLEET_AND_INDIVIDUAL or
-- INDIVIDUAL) as a Fleet_RENTAL_FLEET row with applicable_to FLEET. A rental driver, and a
-- rental fleet adding a vehicle, read only these rows for each vehicle category that has them.
--
-- Needs the generated migration that adds onboarding_type to the primary key. Independent of 0097. Safe to re-run.
-- Clear the document config cache of the city after.

CREATE TEMP TABLE dvc_rental_fleet_copies AS
SELECT dvc.*
  FROM atlas_driver_offer_bpp.document_verification_config dvc
  JOIN atlas_driver_offer_bpp.merchant_operating_city moc ON moc.id = dvc.merchant_operating_city_id
 WHERE (moc.merchant_short_id, moc.city) IN (('BRIDGE_FINLAND_PARTNER', 'Helsinki'), ('BRIDGE_CABS_PARTNER', 'Amsterdam'), ('BRIDGE_NETHERLANDS_PARTNER', 'Amsterdam'))
   AND dvc.onboarding_type = 'Individual_Commercial_DriverOwned_NoCompany'
   AND COALESCE(dvc.applicable_to, 'FLEET_AND_INDIVIDUAL') <> 'FLEET';

UPDATE dvc_rental_fleet_copies
   SET onboarding_type = 'Fleet_RENTAL_FLEET',
       applicable_to = 'FLEET',
       created_at = CURRENT_TIMESTAMP,
       updated_at = CURRENT_TIMESTAMP;

INSERT INTO atlas_driver_offer_bpp.document_verification_config
SELECT * FROM dvc_rental_fleet_copies
ON CONFLICT DO NOTHING;

DROP TABLE dvc_rental_fleet_copies;
