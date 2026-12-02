CREATE TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ();

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN certificate_number text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN document_image_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN fitness_expiry timestamp with time zone NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN fleet_owner_id text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN insurance_validity timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN manufacturer_model text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN permit_expiry timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN puc_expiry timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN review_required boolean ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN reviewed_at timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_capacity integer ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_class text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_color text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_energy_type text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_manufacturer text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_model text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_variant text ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN verification_status text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN merchant_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN merchant_operating_city_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD PRIMARY KEY ( id);


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN certificate_number_hash bytea NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN certificate_number_encrypted character varying(255) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate DROP COLUMN certificate_number;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN failed_rules text[] NOT NULL;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_rating double precision ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN luggage_capacity integer ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN air_conditioned boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN user_passed_vehicle_category text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_seat_belts integer ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_doors integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_model_year integer ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN date_of_registration timestamp with time zone ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN ventilator boolean ;
ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN oxygen boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN reject_reason text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN m_y_manufacturing date ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN unencrypted_certificate_number text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN approved boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_image_id character varying(36) ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN docs_verification_status text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN vehicle_rating_remark text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN enable_for_airport boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN verified boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN pending_challan_count integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN pending_challan json ;

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate DROP COLUMN pending_challan_count ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN initiated_by text ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN document_image_id2 character varying(36) ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN is_new boolean;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN rc_vehicle_type text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN docs_verification_status_updated_at timestamp with time zone ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN is_blocked boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.vehicle_registration_certificate ADD COLUMN reject_reason_key text ;



------- SQL updates -------




------- SQL updates -------

