CREATE TABLE atlas_driver_offer_bpp.driver_preference_lock ();

ALTER TABLE atlas_driver_offer_bpp.driver_preference_lock ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_preference_lock ADD COLUMN locker_id character varying (255) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_preference_lock ADD COLUMN locker_type character varying (255) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_preference_lock ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_preference_lock ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_preference_lock ADD COLUMN policy jsonb NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_preference_lock ADD COLUMN priority integer NOT NULL default 0;
ALTER TABLE atlas_driver_offer_bpp.driver_preference_lock ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.driver_preference_lock ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.driver_preference_lock ADD PRIMARY KEY ( id);
