CREATE TABLE atlas_driver_offer_bpp.ride_edit_charge_config ();

ALTER TABLE atlas_driver_offer_bpp.ride_edit_charge_config ADD COLUMN change_types json  default '["STOPS"]';
ALTER TABLE atlas_driver_offer_bpp.ride_edit_charge_config ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.ride_edit_charge_config ADD COLUMN enabled boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.ride_edit_charge_config ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.ride_edit_charge_config ADD COLUMN max_charge double precision ;
ALTER TABLE atlas_driver_offer_bpp.ride_edit_charge_config ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.ride_edit_charge_config ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.ride_edit_charge_config ADD COLUMN slabs json ;
ALTER TABLE atlas_driver_offer_bpp.ride_edit_charge_config ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.ride_edit_charge_config ADD COLUMN vehicle_service_tier character varying (255) ;
ALTER TABLE atlas_driver_offer_bpp.ride_edit_charge_config ADD PRIMARY KEY ( id);



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.ride_edit_charge_config ADD COLUMN ac_upgrade_charge json ;