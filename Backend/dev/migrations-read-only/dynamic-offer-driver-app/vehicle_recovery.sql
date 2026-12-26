CREATE TABLE atlas_driver_offer_bpp.vehicle_recovery ();

ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN agency_entity_id text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN agent_id text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN assigned_at timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN assigned_by text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN cancel_reason text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN cancelled_at timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN cash_received_at timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN cash_received_by text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN closed_at timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN delivered_at timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN destination_lat double precision ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN destination_lon double precision ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN destination_name text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN parking_fine double precision NOT NULL default 0;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN payment_order_id text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN payment_status text NOT NULL default 'NotRequired';
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN photos json NOT NULL default '[]';
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN pickup_lat double precision ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN pickup_lon double precision ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN receipt_number text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN recovery_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN released_to_id_number_encrypted text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN released_to_id_number_hash text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN released_to_id_type text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN released_to_name text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN released_to_phone_encrypted text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN released_to_phone_hash text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN released_to_relation text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN source_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN source_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN status text NOT NULL default 'Requested';
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN storage_fee_per_day double precision NOT NULL default 0;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN ticket_place_id text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN total_fee double precision NOT NULL default 0;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN towing_fee double precision NOT NULL default 0;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN truck_registration text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN vehicle_number text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN vehicle_type text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN waive_reason text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN waived_by text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD PRIMARY KEY ( id);



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN agency_id text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN accepted_at timestamp with time zone ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_recovery ADD COLUMN paid_at timestamp with time zone ;