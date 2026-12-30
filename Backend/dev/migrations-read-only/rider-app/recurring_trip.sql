CREATE TABLE atlas_app.recurring_trip ();

ALTER TABLE atlas_app.recurring_trip ADD COLUMN active_from date ;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN active_until date ;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN committed_at timestamp with time zone ;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN days_of_week text[] NOT NULL;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN paused_from date ;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN paused_until date ;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN program_id character varying(36) ;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN replaces character varying(36) ;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN review_note text ;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN reviewed_at timestamp with time zone ;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN rider_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN status text NOT NULL;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.recurring_trip ADD COLUMN vehicle_preference text ;
ALTER TABLE atlas_app.recurring_trip ADD PRIMARY KEY ( id);



------- SQL updates -------

ALTER TABLE atlas_app.recurring_trip ADD COLUMN discontinue_reason text ;