CREATE TABLE atlas_app.shuttle_session_event ();

ALTER TABLE atlas_app.shuttle_session_event ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.shuttle_session_event ADD COLUMN details text ;
ALTER TABLE atlas_app.shuttle_session_event ADD COLUMN event text NOT NULL;
ALTER TABLE atlas_app.shuttle_session_event ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.shuttle_session_event ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.shuttle_session_event ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.shuttle_session_event ADD COLUMN plan text ;
ALTER TABLE atlas_app.shuttle_session_event ADD COLUMN service_date date NOT NULL;
ALTER TABLE atlas_app.shuttle_session_event ADD COLUMN session text NOT NULL;
ALTER TABLE atlas_app.shuttle_session_event ADD COLUMN summary text NOT NULL;
ALTER TABLE atlas_app.shuttle_session_event ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.shuttle_session_event ADD PRIMARY KEY ( id);
