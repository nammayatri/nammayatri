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
ON CONFLICT DO NOTHING;
