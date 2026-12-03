-- Rental fleet (Rent a cab): the FINOMAD business agreement is the only document a RENTAL_FLEET uploads.
-- A fleet-owner config row tagged fleet_type = RENTAL_FLEET; when a city has tagged rows, a rental fleet gets only those,
-- and other fleets never see them (VehicleDocs.fleetConfigsForFleetType). Image-only: approved / rejected on the dashboard.
INSERT INTO atlas_driver_offer_bpp.fleet_owner_document_verification_config (
    document_type, merchant_id, merchant_operating_city_id, role, fleet_type,
    title, description, is_mandatory, is_mandatory_for_enabling, is_disabled, is_hidden,
    dependency_document_type, check_extraction, check_expiry, document_category,
    is_default_enabled_on_manual_verification, is_image_validation_required, do_strict_verifcation,
    "order", max_retry_count, created_at, updated_at
)
SELECT
    'BusinessAgreement', moc.merchant_id, moc.id, 'FLEET_OWNER', 'RENTAL_FLEET',
    'Business Agreement (FINOMAD)', 'Signed business agreement with FINOMAD', true, true, false, false,
    '{}', false, false, NULL,
    false, false, false,
    1, 4, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE (moc.merchant_short_id, moc.city) IN (('BRIDGE_FINLAND_PARTNER', 'Helsinki'), ('BRIDGE_CABS_PARTNER', 'Amsterdam'))
ON CONFLICT DO NOTHING;
