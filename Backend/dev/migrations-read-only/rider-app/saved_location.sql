CREATE TABLE atlas_app.saved_location ();

ALTER TABLE atlas_app.saved_location ADD COLUMN area character varying(500) ;
ALTER TABLE atlas_app.saved_location ADD COLUMN area_code character varying(500) ;
ALTER TABLE atlas_app.saved_location ADD COLUMN building character varying(500) ;
ALTER TABLE atlas_app.saved_location ADD COLUMN city character varying(500) ;
ALTER TABLE atlas_app.saved_location ADD COLUMN country character varying(500) ;
ALTER TABLE atlas_app.saved_location ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.saved_location ADD COLUMN door character varying(500) ;
ALTER TABLE atlas_app.saved_location ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.saved_location ADD COLUMN is_moved boolean ;
ALTER TABLE atlas_app.saved_location ADD COLUMN lat double precision NOT NULL;
ALTER TABLE atlas_app.saved_location ADD COLUMN lon double precision NOT NULL;
ALTER TABLE atlas_app.saved_location ADD COLUMN place_id text ;
ALTER TABLE atlas_app.saved_location ADD COLUMN rider_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.saved_location ADD COLUMN state character varying(500) ;
ALTER TABLE atlas_app.saved_location ADD COLUMN street character varying(500) ;
ALTER TABLE atlas_app.saved_location ADD COLUMN tag character varying(255) NOT NULL;
ALTER TABLE atlas_app.saved_location ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.saved_location ADD COLUMN ward character varying(255) ;
ALTER TABLE atlas_app.saved_location ADD PRIMARY KEY ( id);


------- SQL updates -------

ALTER TABLE atlas_app.saved_location ADD COLUMN location_name character varying(500) ;


------- SQL updates -------

ALTER TABLE atlas_app.saved_location ADD COLUMN preferred_service_tier_type character varying(60) ;


------- SQL updates -------

ALTER TABLE atlas_app.saved_location ADD COLUMN route_code character varying(255) ;
ALTER TABLE atlas_app.saved_location ADD COLUMN reminder_time character varying(5) ;
ALTER TABLE atlas_app.saved_location ADD COLUMN recurrence_rule_days integer[] ;
ALTER TABLE atlas_app.saved_location ADD COLUMN kind character varying(30)  default 'PLACE';
ALTER TABLE atlas_app.saved_location ADD COLUMN from_stop_code character varying(255) ;


------- SQL updates -------

ALTER TABLE atlas_app.saved_location ADD COLUMN merchant_operating_city_id character varying(36) ;
ALTER TABLE atlas_app.saved_location ADD COLUMN merchant_id character varying(36) ;


------- SQL updates -------

ALTER TABLE atlas_app.saved_location ADD COLUMN activity_started_at timestamp with time zone ;
ALTER TABLE atlas_app.saved_location ADD COLUMN activity_push_token text ;
ALTER TABLE atlas_app.saved_location ADD COLUMN rider_geo_hash character varying(12) ;



------- SQL updates -------

ALTER TABLE atlas_app.saved_location ADD COLUMN reminder_schedule_version integer ;


------- SQL updates -------

ALTER TABLE atlas_app.saved_location ADD COLUMN reminder_window_mins integer ;


------- SQL updates -------

ALTER TABLE atlas_app.saved_location ADD COLUMN notify_once boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.saved_location ADD COLUMN live_shard integer ;


------- SQL updates -------

ALTER TABLE atlas_app.saved_location ADD COLUMN notify_once_date timestamp with time zone ;


------- SQL updates -------

ALTER TABLE atlas_app.saved_location ADD COLUMN reminder_service_tiers text[] ;