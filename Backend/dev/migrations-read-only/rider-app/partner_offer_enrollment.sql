CREATE TABLE atlas_app.partner_offer_enrollment ();

ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN external_ref text ;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN mobile_number_hash text NOT NULL;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN offer_code text NOT NULL;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN outcome text NOT NULL;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN partner_org_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN person_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN request_id text NOT NULL;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN tag text NOT NULL;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN tag_expires_at timestamp with time zone NOT NULL;
ALTER TABLE atlas_app.partner_offer_enrollment ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.partner_offer_enrollment ADD PRIMARY KEY ( id);
