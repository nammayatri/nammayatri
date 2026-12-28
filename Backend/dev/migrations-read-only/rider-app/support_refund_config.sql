CREATE TABLE atlas_app.support_refund_config ();

ALTER TABLE atlas_app.support_refund_config ADD COLUMN bands json NOT NULL;
ALTER TABLE atlas_app.support_refund_config ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.support_refund_config ADD COLUMN enabled boolean NOT NULL;
ALTER TABLE atlas_app.support_refund_config ADD COLUMN held_max_days integer NOT NULL;
ALTER TABLE atlas_app.support_refund_config ADD COLUMN hold_threshold numeric NOT NULL;
ALTER TABLE atlas_app.support_refund_config ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.support_refund_config ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.support_refund_config ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.support_refund_config ADD COLUMN step_timer_hours integer NOT NULL;
ALTER TABLE atlas_app.support_refund_config ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.support_refund_config ADD PRIMARY KEY ( id);
