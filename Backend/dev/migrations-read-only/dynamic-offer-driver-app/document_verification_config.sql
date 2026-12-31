CREATE TABLE atlas_driver_offer_bpp.document_verification_config ();

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN check_expiry boolean NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN check_extraction boolean NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN dependency_document_type text[] NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN description text ;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN disable_warning text ;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN document_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN is_disabled boolean NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN is_hidden boolean NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN is_mandatory boolean NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN max_retry_count integer NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN rc_number_prefix_list text[] NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN supported_vehicle_classes_json json NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN title text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN vehicle_category text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN vehicle_class_check_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD PRIMARY KEY ( document_type, merchant_operating_city_id, vehicle_category);


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN "order" integer NOT NULL default 0;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN dl_number_verification boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config DROP COLUMN dl_number_verification;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN is_default_enabled_on_manual_verification boolean NOT NULL;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ALTER COLUMN is_default_enabled_on_manual_verification SET DEFAULT true;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN is_image_validation_required boolean NOT NULL default true;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN do_strict_verifcation boolean NOT NULL default true;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN filter_for_old_apks boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN role text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN document_category text ;



------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN is_mandatory_for_enabling boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN document_fields_json json ;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN applicable_to text  default 'FLEET_AND_INDIVIDUAL';


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN allow_license_transfer boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN document_flow_grouping text  default 'STANDARD';



------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------






------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN roles_allowed_to_upload_document_text text[] ;




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN is_reminder_supported boolean ;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN is_approval_supported boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN only_image_verification_status_lookup_required boolean ;



------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN face_match_source_doc text ;


ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN mark_image_valid_on_validation_skip boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN document_onboarding_stage text ;




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN is_default_verified_on_manual_verification boolean ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN do_not_validate_during_onboarding boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN allow_non_transport_vehicle boolean ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN force_image_verification boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN failed_attempt_window_seconds integer ;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN failed_attempt_limit integer ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN ai_image_verification_enabled boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN onboarding_type text NOT NULL default 'Individual_Commercial_DriverOwned_NoCompany';
ALTER TABLE atlas_driver_offer_bpp.document_verification_config DROP CONSTRAINT document_verification_config_pkey;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD PRIMARY KEY ( document_type, merchant_operating_city_id, onboarding_type, vehicle_category);



------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN permit_type text  default 'NONE';
ALTER TABLE atlas_driver_offer_bpp.document_verification_config DROP CONSTRAINT document_verification_config_pkey;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD PRIMARY KEY ( document_type, merchant_operating_city_id, onboarding_type, permit_type, vehicle_category);


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ALTER COLUMN role SET DEFAULT 'DRIVER';
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ALTER COLUMN role SET NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config DROP CONSTRAINT document_verification_config_pkey;
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD PRIMARY KEY ( document_type, merchant_operating_city_id, onboarding_type, permit_type, role, vehicle_category);


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN use_latest_image_for_status boolean ;