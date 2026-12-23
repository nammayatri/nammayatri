CREATE TABLE atlas_app.cancellation_reason_template ();

ALTER TABLE atlas_app.cancellation_reason_template ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.cancellation_reason_template ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.cancellation_reason_template ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.cancellation_reason_template ADD COLUMN reasons jsonb NOT NULL;
ALTER TABLE atlas_app.cancellation_reason_template ADD COLUMN vehicle_service_tier character varying(60) NOT NULL;
ALTER TABLE atlas_app.cancellation_reason_template ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.cancellation_reason_template ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.cancellation_reason_template ADD PRIMARY KEY ( id);
