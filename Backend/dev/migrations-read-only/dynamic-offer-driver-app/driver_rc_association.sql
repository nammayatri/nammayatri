CREATE TABLE atlas_driver_offer_bpp.driver_rc_association ();

ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN associated_on timestamp with time zone NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN associated_till timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN consent boolean NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN consent_timestamp timestamp with time zone NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN driver_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN is_rc_active boolean NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN rc_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN merchant_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN merchant_operating_city_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD PRIMARY KEY ( id);


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN error_message text ;


------- SQL updates -------

CREATE INDEX CONCURRENTLY driver_rc_association_idx_driver_id ON atlas_driver_offer_bpp.driver_rc_association USING btree (driver_id);
CREATE INDEX CONCURRENTLY driver_rc_association_idx_rc_id ON atlas_driver_offer_bpp.driver_rc_association USING btree (rc_id);


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN takeover_verify_response json ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.driver_rc_association ADD COLUMN takeover_verify_status text ;