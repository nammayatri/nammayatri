CREATE TABLE atlas_app.support_refund_event ();

ALTER TABLE atlas_app.support_refund_event ADD COLUMN actor_id text ;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN actor_name text ;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN deadline timestamp with time zone ;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN decision_reason text ;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN details text ;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN escalated_from_pool text ;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN event_type text NOT NULL;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN pool text ;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN request_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN step_no integer ;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.support_refund_event ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.support_refund_event ADD PRIMARY KEY ( id);
