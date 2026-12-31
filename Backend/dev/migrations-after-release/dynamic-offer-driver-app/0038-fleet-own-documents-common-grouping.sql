UPDATE atlas_driver_offer_bpp.document_verification_config
SET document_flow_grouping = 'COMMON', updated_at = now()
WHERE role IN ('FLEET_OWNER', 'FLEET_BUSINESS')
  AND COALESCE(document_flow_grouping, 'STANDARD') = 'STANDARD'
  AND COALESCE(only_image_verification_status_lookup_required, false) = false
  AND document_type NOT IN (
    'DriverLicense',
    'VehicleRegistrationCertificate',
    'AadhaarCard',
    'PanCard',
    'VehiclePUC',
    'VehiclePermit',
    'VehicleInsurance',
    'VehicleFitnessCertificate',
    'VehicleNOC',
    'DriverVehicleNOC',
    'SocialSecurityNumber',
    'BackgroundVerification',
    'GSTCertificate',
    'UDYAMCertificate'
  );
