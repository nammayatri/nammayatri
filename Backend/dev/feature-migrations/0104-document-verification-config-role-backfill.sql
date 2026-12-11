UPDATE atlas_driver_offer_bpp.document_verification_config
SET role = 'DRIVER'
WHERE role IS NULL;
