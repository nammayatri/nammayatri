CREATE TABLE atlas_driver_offer_bpp.permit_rule ();

ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN clause text ;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN code text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN conditions json NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN enabled boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN outcome text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN outcome_value text ;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN permit_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN priority integer NOT NULL default 0;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN stages text[] NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD PRIMARY KEY ( id);
ALTER TABLE atlas_driver_offer_bpp.permit_rule ADD CONSTRAINT permit_rule_unique_idx_code_merchant_operating_city_id_permit_type UNIQUE (code, merchant_operating_city_id, permit_type);