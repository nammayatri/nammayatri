CREATE TABLE atlas_driver_offer_bpp.finance_ledger_entry ();

ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN amount double precision NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN currency text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN entry_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN from_account_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN from_ending_balance double precision ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN from_starting_balance double precision ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN merchant_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN merchant_operating_city_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN metadata text ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN reference_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN reference_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN reversal_of character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN settled_at timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN status text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN timestamp timestamp with time zone NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN to_account_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN to_ending_balance double precision ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN to_starting_balance double precision ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN void_reason text ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD PRIMARY KEY ( id);



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN reconciliation_status text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN settlement_timestamp timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN settlement_status text ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN settlement_id text ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN concerned_individual_id text ;


------- SQL updates -------

CREATE INDEX CONCURRENTLY finance_ledger_entry_idx_concerned_individual_id ON atlas_driver_offer_bpp.finance_ledger_entry USING btree (concerned_individual_id);
CREATE INDEX CONCURRENTLY finance_ledger_entry_idx_from_account_id ON atlas_driver_offer_bpp.finance_ledger_entry USING btree (from_account_id);
CREATE INDEX CONCURRENTLY finance_ledger_entry_idx_to_account_id ON atlas_driver_offer_bpp.finance_ledger_entry USING btree (to_account_id);


------- SQL updates -------

CREATE INDEX CONCURRENTLY finance_ledger_entry_idx_concerned_individual_id_timestamp ON atlas_driver_offer_bpp.finance_ledger_entry USING btree (concerned_individual_id, timestamp);
CREATE INDEX CONCURRENTLY finance_ledger_entry_idx_from_account_id_timestamp ON atlas_driver_offer_bpp.finance_ledger_entry USING btree (from_account_id, timestamp);
CREATE INDEX CONCURRENTLY finance_ledger_entry_idx_to_account_id_timestamp ON atlas_driver_offer_bpp.finance_ledger_entry USING btree (to_account_id, timestamp);


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN updated_by_id text ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN updated_by text ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN created_by_id text ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN created_by text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN entity_reference_type text ;
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN entity_reference_id text ;
CREATE INDEX CONCURRENTLY finance_ledger_entry_idx_entity_reference_id ON atlas_driver_offer_bpp.finance_ledger_entry USING btree (entity_reference_id);


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN metadata_v2 json ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ALTER COLUMN to_starting_balance TYPE numeric(30,15);
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ALTER COLUMN to_ending_balance TYPE numeric(30,15);
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ALTER COLUMN from_starting_balance TYPE numeric(30,15);
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ALTER COLUMN from_ending_balance TYPE numeric(30,15);
ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ALTER COLUMN amount TYPE numeric(30,15);

------- SQL updates -------

CREATE INDEX CONCURRENTLY finance_ledger_entry_idx_settlement_id ON atlas_driver_offer_bpp.finance_ledger_entry USING btree (settlement_id);


------- SQL updates -------

CREATE INDEX CONCURRENTLY finance_ledger_entry_idx_timestamp_to_account_id ON atlas_driver_offer_bpp.finance_ledger_entry USING btree (timestamp, to_account_id);


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN reversed_by character varying(36) ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN is_online boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_ledger_entry ADD COLUMN expires_at timestamp with time zone ;
