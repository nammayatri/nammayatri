UPDATE atlas_driver_offer_bpp.document_verification_config
SET document_flow_grouping = 'IMAGE', updated_at = now()
WHERE only_image_verification_status_lookup_required = true
  AND COALESCE(document_flow_grouping, 'STANDARD') = 'STANDARD'
  AND document_type NOT IN ('InspectionHub', 'VehicleInspectionForm', 'DriverInspectionHub');
