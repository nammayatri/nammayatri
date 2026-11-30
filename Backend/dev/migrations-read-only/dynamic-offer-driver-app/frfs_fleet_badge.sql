CREATE TABLE atlas_driver_offer_bpp.frfs_fleet_badge ();

ALTER TABLE atlas_driver_offer_bpp.frfs_fleet_badge ADD COLUMN badge_count integer NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.frfs_fleet_badge ADD COLUMN badge_key text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.frfs_fleet_badge ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.frfs_fleet_badge ADD COLUMN fleet_number text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.frfs_fleet_badge ADD COLUMN gtfs_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.frfs_fleet_badge ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.frfs_fleet_badge ADD COLUMN merchant_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.frfs_fleet_badge ADD COLUMN merchant_operating_city_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.frfs_fleet_badge ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.frfs_fleet_badge ADD PRIMARY KEY ( id);
ALTER TABLE atlas_driver_offer_bpp.frfs_fleet_badge ADD CONSTRAINT frfs_fleet_badge_unique_idx_badge_key_fleet_number_gtfs_id UNIQUE (badge_key, fleet_number, gtfs_id);