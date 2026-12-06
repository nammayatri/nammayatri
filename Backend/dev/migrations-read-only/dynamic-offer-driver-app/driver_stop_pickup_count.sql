CREATE TABLE atlas_driver_offer_bpp.driver_stop_pickup_count ();

ALTER TABLE atlas_driver_offer_bpp.driver_stop_pickup_count ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.driver_stop_pickup_count ADD COLUMN driver_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_stop_pickup_count ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_stop_pickup_count ADD COLUMN pickup_count integer NOT NULL default 0;
ALTER TABLE atlas_driver_offer_bpp.driver_stop_pickup_count ADD COLUMN stop_code text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_stop_pickup_count ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.driver_stop_pickup_count ADD COLUMN merchant_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.driver_stop_pickup_count ADD PRIMARY KEY ( driver_id, stop_code);
