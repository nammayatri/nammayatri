-- Permit unification: these permit tables are no longer written or read. Their data moved to
-- person, image, common_driver_onboarding_documents, document_verification_config and
-- application_event. Runs after 0028, which copies permit_document_config.
-- Applications made before the release belong to permit_applicant ids, which no longer exist.
DO $$
BEGIN
  IF to_regclass('atlas_driver_offer_bpp.permit_applicant') IS NOT NULL THEN
    DELETE FROM atlas_driver_offer_bpp.permit_application
    WHERE applicant_id IN (SELECT id FROM atlas_driver_offer_bpp.permit_applicant);
  END IF;
END $$;
DROP TABLE IF EXISTS atlas_driver_offer_bpp.permit_applicant;
DROP TABLE IF EXISTS atlas_driver_offer_bpp.permit_application_document;
DROP TABLE IF EXISTS atlas_driver_offer_bpp.permit_application_event;
DROP TABLE IF EXISTS atlas_driver_offer_bpp.permit_document_config;
