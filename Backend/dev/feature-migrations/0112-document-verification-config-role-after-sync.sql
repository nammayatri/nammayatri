-- Local/dev only, runs after the config import.
--
-- The master config snapshot's document_verification_config rows come with role = '' (the column is
-- there but empty). The driver app looks the configs up with role = DRIVER (findDocConfigsOfType), so it
-- finds nothing and addVehicle fails with ONBOARDING_DOCUMENT_CONFIG_NOT_FOUND. Give those rows the
-- DRIVER role, as migrations-after-release 0034-document-verification-config-role does for NULL.
--
-- The import also replaces the whole table after 0035-copy-fleet-owner-document-verification-config-into-dvc
-- has run, so the fleet owner configs are copied in again here (same statement as 0035).
--
-- Safe to re-run.

-- An empty-role row whose DRIVER twin already exists (e.g. added by an earlier seed) is a duplicate.
DELETE FROM atlas_driver_offer_bpp.document_verification_config dvc
 WHERE COALESCE(dvc.role, '') = ''
   AND EXISTS (
         SELECT 1 FROM atlas_driver_offer_bpp.document_verification_config other
          WHERE other.role = 'DRIVER'
            AND other.document_type = dvc.document_type
            AND other.merchant_operating_city_id = dvc.merchant_operating_city_id
            AND other.onboarding_type = dvc.onboarding_type
            AND other.permit_type IS NOT DISTINCT FROM dvc.permit_type
            AND other.vehicle_category = dvc.vehicle_category);

UPDATE atlas_driver_offer_bpp.document_verification_config
   SET role = 'DRIVER'
 WHERE COALESCE(role, '') = '';

INSERT INTO atlas_driver_offer_bpp.document_verification_config
  ( check_expiry, check_extraction, created_at, dependency_document_type, description, disable_warning,
    do_strict_verifcation, document_category, document_fields_json, document_onboarding_stage, document_type,
    is_approval_supported, is_default_enabled_on_manual_verification, is_default_verified_on_manual_verification,
    is_disabled, is_hidden, is_image_validation_required, is_mandatory, is_mandatory_for_enabling,
    mark_image_valid_on_validation_skip, max_retry_count, merchant_id, merchant_operating_city_id,
    only_image_verification_status_lookup_required, "order", role, roles_allowed_to_upload_document_text, title, updated_at,
    onboarding_type, vehicle_category, supported_vehicle_classes_json, vehicle_class_check_type, rc_number_prefix_list )
SELECT
    check_expiry, check_extraction, created_at, dependency_document_type, description, disable_warning,
    do_strict_verifcation, document_category, document_fields_json, document_onboarding_stage, document_type,
    is_approval_supported, is_default_enabled_on_manual_verification, is_default_verified_on_manual_verification,
    is_disabled, is_hidden, is_image_validation_required, is_mandatory, is_mandatory_for_enabling,
    mark_image_valid_on_validation_skip, max_retry_count, merchant_id, merchant_operating_city_id,
    only_image_verification_status_lookup_required, "order", role, roles_allowed_to_upload_document_text, title, updated_at,
    fleet_type, 'CAR', '[]'::json, 'Infix', '{}'::text[]
FROM atlas_driver_offer_bpp.fleet_owner_document_verification_config
-- A fleet row with no role would be turned into DRIVER by the UPDATE on the next run.
WHERE COALESCE(role, '') <> ''
ON CONFLICT DO NOTHING;
