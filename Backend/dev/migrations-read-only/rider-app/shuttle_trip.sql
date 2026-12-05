CREATE TABLE atlas_app.shuttle_trip ();

ALTER TABLE atlas_app.shuttle_trip ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN person_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN route_id text ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN service_date date NOT NULL;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN session text NOT NULL;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN status text NOT NULL;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN stop_code text ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN trip_id text ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.shuttle_trip ADD PRIMARY KEY ( id);



------- SQL updates -------

ALTER TABLE atlas_app.shuttle_trip ADD COLUMN time_slot text ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN stop_time text ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN stop_name text ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN stop_lon double precision ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN stop_lat double precision ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN office_time text ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN office_stop_code text ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN office_name text ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN office_lon double precision ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN office_lat double precision ;


------- SQL updates -------

ALTER TABLE atlas_app.shuttle_trip ADD COLUMN chosen_plan text ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN bpp_ride_id text ;