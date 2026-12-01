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
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN ticket_id text ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN trip_id text ;
ALTER TABLE atlas_app.shuttle_trip ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.shuttle_trip ADD PRIMARY KEY ( id);
