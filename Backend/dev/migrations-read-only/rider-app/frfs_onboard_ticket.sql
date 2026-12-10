CREATE TABLE atlas_app.frfs_onboard_ticket ();

ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN booking_id character varying(36) ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN client_txn_id text NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN conductor_id text NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN depot_no text ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN device_fare double precision NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN device_id text NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN driver_id text ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN driver_name text ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN fare_mismatch boolean NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN from_source text ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN from_stop_code text NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN from_stop_name text ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN issued_at timestamp with time zone NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN pack_version text ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN payer_person_id character varying(36) ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN payment_mode text NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN payment_reference text ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN quantity integer NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN receipt_no text NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN route_code text NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN server_fare double precision ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN service_tier text ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN status text NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN synced_at timestamp with time zone NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN to_stop_code text NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN to_stop_name text ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN trip_id text NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN trip_verified boolean NOT NULL;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN vehicle_number text ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN void_flagged boolean ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN void_reason text ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN voided_at timestamp with time zone ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD COLUMN waybill_no text ;
ALTER TABLE atlas_app.frfs_onboard_ticket ADD PRIMARY KEY ( id);
CREATE INDEX CONCURRENTLY frfs_onboard_ticket_idx_client_txn_id ON atlas_app.frfs_onboard_ticket USING btree (client_txn_id);
ALTER TABLE atlas_app.frfs_onboard_ticket ADD CONSTRAINT frfs_onboard_ticket_unique_idx_client_txn_id UNIQUE (client_txn_id);
CREATE INDEX CONCURRENTLY frfs_onboard_ticket_idx_trip_id ON atlas_app.frfs_onboard_ticket USING btree (trip_id);


------- SQL updates -------

CREATE INDEX CONCURRENTLY frfs_onboard_ticket_idx_payment_reference ON atlas_app.frfs_onboard_ticket USING btree (payment_reference);