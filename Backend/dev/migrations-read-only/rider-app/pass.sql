CREATE TABLE atlas_app.pass ();
ALTER TABLE atlas_app.pass ADD COLUMN amount double precision NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN applicable_vehicle_service_tiers text[] NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN auto_apply boolean NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN benefit text ;
ALTER TABLE atlas_app.pass ADD COLUMN benefit_description text NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN code text NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN documents_required text[] NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN enable boolean NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN max_valid_days integer ;
ALTER TABLE atlas_app.pass ADD COLUMN max_valid_trips integer ;
ALTER TABLE atlas_app.pass ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN name text ;
ALTER TABLE atlas_app.pass ADD COLUMN "order" integer NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN pass_type_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN purchase_eligibility_json_logic jsonb[] NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN redeem_eligibility_json_logic jsonb[] NOT NULL;
ALTER TABLE atlas_app.pass ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.pass ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.pass ADD PRIMARY KEY ( id);
------- SQL updates -------
ALTER TABLE atlas_app.pass ADD COLUMN payment_valid_till integer ;


------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN description text ;


------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN verification_validity integer ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN max_switch_count integer ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN pricing_tiers jsonb ;
ALTER TABLE atlas_app.pass ADD COLUMN min_fare double precision ;
ALTER TABLE atlas_app.pass ADD COLUMN max_fare double precision ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN form_verification_config jsonb ;


------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN vehicle_type text ;


------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN frfs_price_override_applicable boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN override_benefit_config_json jsonb ;


------- SQL updates -------


------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN frfs_cancel_limit integer ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN min_trips_allowing_overlap integer ;
ALTER TABLE atlas_app.pass ADD COLUMN min_days_to_suggest_renewal integer ;


------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN time_overlapping_frfs_bookings_limit integer ;


------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN dynamic_day_count boolean ;
ALTER TABLE atlas_app.pass ADD COLUMN day_count_recommendations integer[] ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN pass_organization_id character varying(36) ;


------- SQL updates -------

ALTER TABLE atlas_app.pass ADD COLUMN terms_url text ;
ALTER TABLE atlas_app.pass ADD COLUMN tags text[] ;
ALTER TABLE atlas_app.pass ADD COLUMN rules jsonb ;
CREATE INDEX CONCURRENTLY pass_idx_merchant_operating_city_id ON atlas_app.pass USING btree (merchant_operating_city_id);