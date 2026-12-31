UPDATE atlas_driver_offer_bpp.document_verification_config dvc
SET use_latest_image_for_status = true,
    updated_at = NOW()
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE dvc.merchant_operating_city_id = moc.id
  AND moc.merchant_short_id = 'MSIL_PARTNER'
  AND dvc.document_type = 'BusinessLicense';
