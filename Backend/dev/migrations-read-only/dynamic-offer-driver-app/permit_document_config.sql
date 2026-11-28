CREATE TABLE atlas_driver_offer_bpp.permit_document_config ();

ALTER TABLE atlas_driver_offer_bpp.permit_document_config ADD COLUMN check_expiry boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.permit_document_config ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.permit_document_config ADD COLUMN display_order integer NOT NULL default 0;
ALTER TABLE atlas_driver_offer_bpp.permit_document_config ADD COLUMN document_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_document_config ADD COLUMN is_mandatory boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.permit_document_config ADD COLUMN lifetime_allowed boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.permit_document_config ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_document_config ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_document_config ADD COLUMN permit_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_document_config ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.permit_document_config ADD PRIMARY KEY ( document_type, merchant_operating_city_id, permit_type);
