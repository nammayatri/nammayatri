CREATE TABLE atlas_app.student_pass_details ();

ALTER TABLE atlas_app.student_pass_details ADD COLUMN applicable_route_ids text[] ;
ALTER TABLE atlas_app.student_pass_details ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.student_pass_details ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.student_pass_details ADD COLUMN lookup_status text NOT NULL;
ALTER TABLE atlas_app.student_pass_details ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.student_pass_details ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.student_pass_details ADD COLUMN mobile_number_encrypted character varying(255) NOT NULL;
ALTER TABLE atlas_app.student_pass_details ADD COLUMN mobile_number_hash bytea NOT NULL;
ALTER TABLE atlas_app.student_pass_details ADD COLUMN number_of_stages integer ;
ALTER TABLE atlas_app.student_pass_details ADD COLUMN person_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.student_pass_details ADD COLUMN route_pairs jsonb ;
ALTER TABLE atlas_app.student_pass_details ADD COLUMN umis_student_details_id character varying(36) ;
ALTER TABLE atlas_app.student_pass_details ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.student_pass_details ADD PRIMARY KEY ( id);



------- SQL updates -------

ALTER TABLE atlas_app.student_pass_details ADD CONSTRAINT student_pass_details_unique_idx_person_id UNIQUE (person_id);
ALTER TABLE atlas_app.student_pass_details ADD CONSTRAINT student_pass_details_unique_idx_umis_student_details_id UNIQUE (umis_student_details_id);