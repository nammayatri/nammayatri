CREATE TABLE atlas_app.umis_student_details ();

ALTER TABLE atlas_app.umis_student_details ADD COLUMN academic_year_of_joining text ;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN communication_address_district text ;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN communication_address_village text ;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN communication_postal_address text ;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN current_status_of_student text ;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN email_id_encrypted character varying(255) ;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN email_id_hash bytea ;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN gender text ;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN institute_id text ;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN institute_name text ;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN last_fetched_at timestamp with time zone NOT NULL;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN record_hash bytea NOT NULL;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN student_name text ;
ALTER TABLE atlas_app.umis_student_details ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.umis_student_details ADD PRIMARY KEY ( id);



------- SQL updates -------

ALTER TABLE atlas_app.umis_student_details ADD CONSTRAINT umis_student_details_unique_idx_record_hash UNIQUE (record_hash);