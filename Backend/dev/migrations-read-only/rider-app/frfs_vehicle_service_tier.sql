CREATE TABLE atlas_app.frfs_vehicle_service_tier ();

ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN type text NOT NULL;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN description text NOT NULL;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN integrated_bpp_config_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN long_name text NOT NULL;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN provider_code text NOT NULL;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN short_name text NOT NULL;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD PRIMARY KEY ( id);



------- SQL updates -------

ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN is_air_conditioned boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN train_type text ;


------- SQL updates -------

ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN is_cancellable boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN max_cancellation_count integer ;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN cancellation_window_seconds integer ;


------- SQL updates -------



------- SQL updates -------

ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN max_reschedule_time_after_start integer ;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN max_reschedule_days_ahead integer ;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN max_reschedule_count integer ;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN is_reschedule_allowed boolean ;

------- SQL updates -------

ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN cancellation_delay_threshold_seconds integer ;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN use_live_for_cancellation_and_rescheduling boolean ;



------- SQL updates -------

ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN pay_on_board boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN dashboard_reschedule_grace_days integer ;
ALTER TABLE atlas_app.frfs_vehicle_service_tier ADD COLUMN dashboard_cancellation_grace_days integer ;