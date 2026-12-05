-- ************************************************************************************************************
-- **  DO NOT RUN THIS IN PROD.                                                                                 **
-- **  It needs the Control Center prod release first; it will be run separately after that release is live.     **
-- ************************************************************************************************************

-- Splits document configs into an individual set and an AnyFleet set; no FLEET_AND_INDIVIDUAL is left.
-- Safe to re-run. Clear the document config cache after.

UPDATE atlas_driver_offer_bpp.document_verification_config dvc
   SET onboarding_type = 'AnyFleet'
 WHERE onboarding_type = 'Individual_Commercial_DriverOwned_NoCompany'
   AND applicable_to = 'FLEET'
   AND NOT EXISTS (
         SELECT 1 FROM atlas_driver_offer_bpp.document_verification_config other
          WHERE other.merchant_operating_city_id = dvc.merchant_operating_city_id
            AND other.document_type = dvc.document_type
            AND other.vehicle_category = dvc.vehicle_category
            AND other.onboarding_type = 'AnyFleet');

CREATE TEMP TABLE dvc_fleet_copies AS
SELECT * FROM atlas_driver_offer_bpp.document_verification_config
 WHERE onboarding_type = 'Individual_Commercial_DriverOwned_NoCompany'
   AND COALESCE(applicable_to, 'FLEET_AND_INDIVIDUAL') <> 'FLEET';

UPDATE dvc_fleet_copies
   SET onboarding_type = 'AnyFleet',
       applicable_to = CASE WHEN applicable_to = 'INDIVIDUAL' THEN 'INDIVIDUAL' ELSE 'FLEET' END,
       created_at = CURRENT_TIMESTAMP,
       updated_at = CURRENT_TIMESTAMP;

INSERT INTO atlas_driver_offer_bpp.document_verification_config
SELECT * FROM dvc_fleet_copies
ON CONFLICT DO NOTHING;

DROP TABLE dvc_fleet_copies;

UPDATE atlas_driver_offer_bpp.document_verification_config
   SET applicable_to = CASE WHEN onboarding_type LIKE 'Individual\_%' THEN 'INDIVIDUAL' ELSE 'FLEET' END,
       updated_at = CURRENT_TIMESTAMP
 WHERE COALESCE(applicable_to, 'FLEET_AND_INDIVIDUAL') = 'FLEET_AND_INDIVIDUAL';
