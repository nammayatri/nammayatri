CREATE TABLE atlas_driver_offer_bpp.driver_govt_scheme ();

ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN consent_status text ;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN driver_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN pan_number_encrypted character varying(255)  default NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN pan_number_hash bytea  default NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN pran_number_encrypted character varying(255)  default NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN pran_number_hash bytea  default NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN scheme text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN uan_number_encrypted character varying(255)  default NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN uan_number_hash bytea  default NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.driver_govt_scheme ADD PRIMARY KEY ( id);
