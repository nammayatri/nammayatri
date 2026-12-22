ALTER TABLE atlas_driver_offer_bpp.document_verification_config ALTER COLUMN role SET DEFAULT 'DRIVER';
UPDATE atlas_driver_offer_bpp.document_verification_config SET role = 'DRIVER' WHERE role IS NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ALTER COLUMN role SET NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config DROP CONSTRAINT document_verification_config_pkey;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD PRIMARY KEY (document_type, merchant_operating_city_id, onboarding_type, permit_type, role, vehicle_category);
