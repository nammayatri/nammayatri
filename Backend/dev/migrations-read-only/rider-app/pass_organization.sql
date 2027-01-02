CREATE TABLE atlas_app.pass_organization ();

ALTER TABLE atlas_app.pass_organization ADD COLUMN address text ;
ALTER TABLE atlas_app.pass_organization ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.pass_organization ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.pass_organization ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.pass_organization ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.pass_organization ADD COLUMN name text NOT NULL;
ALTER TABLE atlas_app.pass_organization ADD COLUMN pass_enum text NOT NULL;
ALTER TABLE atlas_app.pass_organization ADD COLUMN person_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.pass_organization ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.pass_organization ADD PRIMARY KEY ( id);
CREATE INDEX pass_organization_idx_person_id ON atlas_app.pass_organization USING btree (person_id);


------- SQL updates -------

ALTER TABLE atlas_app.pass_organization ADD CONSTRAINT pass_organization_unique_idx_merchant_operating_city_id_name_pass_enum UNIQUE (merchant_operating_city_id, name, pass_enum);


------- SQL updates -------

ALTER TABLE atlas_app.pass_organization ADD COLUMN depot_person_id character varying(36) ;
ALTER TABLE atlas_app.pass_organization ADD COLUMN depot_id text ;
CREATE INDEX CONCURRENTLY pass_organization_idx_depot_person_id ON atlas_app.pass_organization USING btree (depot_person_id);


------- SQL updates -------

ALTER TABLE atlas_app.pass_organization ADD COLUMN email_domains text[] ;


------- SQL updates -------

ALTER TABLE atlas_app.pass_organization ADD COLUMN office_lon double precision ;
ALTER TABLE atlas_app.pass_organization ADD COLUMN office_lat double precision ;


------- SQL updates -------

ALTER TABLE atlas_app.pass_organization ADD COLUMN shuttle_allow_any_location boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.pass_organization ADD COLUMN company_code text ;
ALTER TABLE atlas_app.pass_organization ADD COLUMN cluster_code text ;