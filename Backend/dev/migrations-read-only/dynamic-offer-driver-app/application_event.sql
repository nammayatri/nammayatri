CREATE TABLE atlas_driver_offer_bpp.application_event ();

ALTER TABLE atlas_driver_offer_bpp.application_event ADD COLUMN actor_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.application_event ADD COLUMN actor_name text ;
ALTER TABLE atlas_driver_offer_bpp.application_event ADD COLUMN actor_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.application_event ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.application_event ADD COLUMN entity_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.application_event ADD COLUMN entity_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.application_event ADD COLUMN event_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.application_event ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.application_event ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.application_event ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.application_event ADD COLUMN reason text ;
ALTER TABLE atlas_driver_offer_bpp.application_event ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.application_event ADD PRIMARY KEY ( id);
