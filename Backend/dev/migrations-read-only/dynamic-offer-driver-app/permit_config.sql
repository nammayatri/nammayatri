CREATE TABLE atlas_driver_offer_bpp.permit_config ();

ALTER TABLE atlas_driver_offer_bpp.permit_config ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.permit_config ADD COLUMN emergency_contacts json NOT NULL default '[]';
ALTER TABLE atlas_driver_offer_bpp.permit_config ADD COLUMN enabled boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.permit_config ADD COLUMN max_resubmissions integer NOT NULL default 0;
ALTER TABLE atlas_driver_offer_bpp.permit_config ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_config ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_config ADD COLUMN permit_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.permit_config ADD COLUMN reference_prefix text NOT NULL default 'PMT';
ALTER TABLE atlas_driver_offer_bpp.permit_config ADD COLUMN rejection_reasons text[] NOT NULL default '{}';
ALTER TABLE atlas_driver_offer_bpp.permit_config ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.permit_config ADD PRIMARY KEY ( merchant_operating_city_id, permit_type);



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.permit_config ADD COLUMN record_events boolean  default true;