-- old student pass design: no longer written or read (student_pass_details and pass.pass_extra_config replace it)
DROP TABLE IF EXISTS atlas_app.pass_details;
ALTER TABLE atlas_app.rider_config DROP COLUMN IF EXISTS student_pass_verify_config;
ALTER TABLE atlas_app.pass DROP COLUMN IF EXISTS pricing_tiers;
ALTER TABLE atlas_app.pass DROP COLUMN IF EXISTS min_fare;
ALTER TABLE atlas_app.pass DROP COLUMN IF EXISTS max_fare;
ALTER TABLE atlas_app.pass DROP COLUMN IF EXISTS form_verification_config;
ALTER TABLE atlas_app.pass_organization DROP COLUMN IF EXISTS depot_person_id;
ALTER TABLE atlas_app.pass_organization DROP COLUMN IF EXISTS depot_id;
