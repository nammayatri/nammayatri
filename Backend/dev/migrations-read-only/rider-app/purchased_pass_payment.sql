CREATE TABLE atlas_app.purchased_pass_payment ();

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN amount double precision NOT NULL;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN end_date date NOT NULL;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN order_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN pass_code text NOT NULL;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN pass_name text ;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN person_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN purchased_pass_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN start_date date NOT NULL;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN status text NOT NULL;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.purchased_pass_payment ADD PRIMARY KEY ( id);



------- SQL updates -------

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN profile_picture text ;


------- SQL updates -------

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN benefit_value double precision ;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN benefit_type text ;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN benefit_description text ;


------- SQL updates -------

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN is_dashboard boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN pass_enum text ;


------- SQL updates -------

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN pass_photo_media_id character varying(36) ;


------- SQL updates -------

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN client_sdk_version text ;


------- SQL updates -------

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN pass_id character varying(36) ;


------- SQL updates -------

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN available_trip_count integer ;



------- SQL updates -------

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN pass_photo_change_count integer ;


------- SQL updates -------

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN activated_at timestamp with time zone ;


------- SQL updates -------

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN validity_days integer ;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN source_stop_code text ;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN override_benefit_config_json jsonb ;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN maximum_overrideable_fare_per_ticket double precision ;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN destination_stop_code text ;


------- SQL updates -------

ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN student_route_pairs jsonb ;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN student_pass_details_id character varying(36) ;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN student_number_of_stages integer ;
ALTER TABLE atlas_app.purchased_pass_payment ADD COLUMN student_applicable_route_ids text[] ;