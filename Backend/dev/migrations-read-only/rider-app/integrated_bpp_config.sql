CREATE TABLE atlas_app.integrated_bpp_config ();

ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN agency_key text NOT NULL default 'UNKNOWN';
ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN domain text NOT NULL;
ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN feed_key text NOT NULL default 'UNKNOWN';
ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN platform_type text NOT NULL default 'APPLICATION';
ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN config_json json NOT NULL;
ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN vehicle_category text NOT NULL default 'BUS';
ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.integrated_bpp_config ADD PRIMARY KEY ( id);



------- SQL updates -------

ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN provider_name text ;


------- SQL updates -------

ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN is_ticket_valid_on_multiple_routes boolean ;


------- SQL updates -------

CREATE INDEX integrated_bpp_config_idx_agency_key ON atlas_app.integrated_bpp_config USING btree (agency_key);
ALTER TABLE atlas_app.integrated_bpp_config ADD CONSTRAINT integrated_bpp_config_unique_idx_agency_key UNIQUE (agency_key);


------- SQL updates -------

ALTER TABLE atlas_app.integrated_bpp_config DROP CONSTRAINT integrated_bpp_config_unique_idx_agency_key;


------- SQL updates -------

ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN pass_override_applicable boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN sort_quotes_by_route_service_tiers boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN operator_config jsonb ;


------- SQL updates -------

ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN ondc_registry_public_key text ;
ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN ondc_encryption_private_key text ;



------- SQL updates -------

ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN auto_enforce_frfs_pass boolean  default true;


------- SQL updates -------

ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN payment_gateway_reference_id text ;


------- SQL updates -------

ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN pass_ticket_overlap_warning_time integer ;


------- SQL updates -------

ALTER TABLE atlas_app.integrated_bpp_config ADD COLUMN signing_private_key text ;


------- SQL updates -------

CREATE INDEX CONCURRENTLY integrated_bpp_config_idx_feed_key ON atlas_app.integrated_bpp_config USING btree (feed_key);
ALTER TABLE atlas_app.integrated_bpp_config ALTER COLUMN sort_quotes_by_route_service_tiers SET DEFAULT false;
ALTER TABLE atlas_app.integrated_bpp_config ALTER COLUMN pass_override_applicable SET DEFAULT false;
ALTER TABLE atlas_app.integrated_bpp_config ALTER COLUMN is_ticket_valid_on_multiple_routes SET DEFAULT true;
