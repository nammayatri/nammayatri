CREATE TABLE atlas_app.booking ();

ALTER TABLE atlas_app.booking ADD COLUMN distance numeric(30,2) ;
ALTER TABLE atlas_app.booking ADD COLUMN fare_product_type character varying(255) NOT NULL default 'ONE_WAY';
ALTER TABLE atlas_app.booking ADD COLUMN otp_code character(4) ;
ALTER TABLE atlas_app.booking ADD COLUMN stop_location_id character varying(36) ;
ALTER TABLE atlas_app.booking ADD COLUMN to_location_id character(36) ;
ALTER TABLE atlas_app.booking ADD COLUMN bpp_booking_id character varying(36) ;
ALTER TABLE atlas_app.booking ADD COLUMN client_id character varying(36) ;
ALTER TABLE atlas_app.booking ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.booking ADD COLUMN discount numeric(30,2) ;
ALTER TABLE atlas_app.booking ADD COLUMN distance_unit character varying(255) ;
ALTER TABLE atlas_app.booking ADD COLUMN distance_value double precision ;
ALTER TABLE atlas_app.booking ADD COLUMN estimated_distance double precision ;
ALTER TABLE atlas_app.booking ADD COLUMN estimated_distance_value double precision ;
ALTER TABLE atlas_app.booking ADD COLUMN estimated_duration integer ;
ALTER TABLE atlas_app.booking ADD COLUMN currency character varying(255) ;
ALTER TABLE atlas_app.booking ADD COLUMN estimated_fare numeric(30,2) NOT NULL;
ALTER TABLE atlas_app.booking ADD COLUMN estimated_total_fare numeric(30,2) NOT NULL;
ALTER TABLE atlas_app.booking ADD COLUMN from_location_id character(36) ;
ALTER TABLE atlas_app.booking ADD COLUMN fulfillment_id text ;
ALTER TABLE atlas_app.booking ADD COLUMN id character(36) NOT NULL;

ALTER TABLE atlas_app.booking ADD COLUMN is_scheduled boolean ;
ALTER TABLE atlas_app.booking ADD COLUMN item_id text NOT NULL default '';
ALTER TABLE atlas_app.booking ADD COLUMN merchant_id character(36) NOT NULL default 'da4e23a5-3ce6-4c37-8b9b-41377c3c1a51';
ALTER TABLE atlas_app.booking ADD COLUMN merchant_operating_city_id character(36) ;
ALTER TABLE atlas_app.booking ADD COLUMN payment_method_id character(36) ;
ALTER TABLE atlas_app.booking ADD COLUMN payment_status text ;
ALTER TABLE atlas_app.booking ADD COLUMN payment_url text ;
ALTER TABLE atlas_app.booking ADD COLUMN primary_exophone character varying(255) NOT NULL;
ALTER TABLE atlas_app.booking ADD COLUMN provider_id character varying(255) NOT NULL;
ALTER TABLE atlas_app.booking ADD COLUMN provider_url character varying(255) NOT NULL;
ALTER TABLE atlas_app.booking ADD COLUMN quote_id character(36) ;
ALTER TABLE atlas_app.booking ADD COLUMN rider_id character(36) NOT NULL;
ALTER TABLE atlas_app.booking ADD COLUMN service_tier_name text ;
ALTER TABLE atlas_app.booking ADD COLUMN service_tier_short_desc text ;
ALTER TABLE atlas_app.booking ADD COLUMN special_location_tag text ;
ALTER TABLE atlas_app.booking ADD COLUMN start_time timestamp with time zone NOT NULL;
ALTER TABLE atlas_app.booking ADD COLUMN status character varying(255) NOT NULL;
ALTER TABLE atlas_app.booking ADD COLUMN rider_transaction_id text NOT NULL;
ALTER TABLE atlas_app.booking ADD COLUMN trip_terms_id character(36) ;
ALTER TABLE atlas_app.booking ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.booking ADD COLUMN vehicle_variant character varying(60) NOT NULL;
ALTER TABLE atlas_app.booking ADD PRIMARY KEY ( id);


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN client_sdk_version text ;
ALTER TABLE atlas_app.booking ADD COLUMN client_os_version text ;
ALTER TABLE atlas_app.booking ADD COLUMN client_os_type text ;
ALTER TABLE atlas_app.booking ADD COLUMN client_config_version text ;
ALTER TABLE atlas_app.booking ADD COLUMN client_bundle_version text ;
ALTER TABLE atlas_app.booking ADD COLUMN backend_config_version text ;
ALTER TABLE atlas_app.booking ADD COLUMN backend_app_version text ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN round_trip boolean ;
ALTER TABLE atlas_app.booking ADD COLUMN return_time timestamp with time zone ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN vehicle_service_tier_seating_capacity integer ;
ALTER TABLE atlas_app.booking ADD COLUMN vehicle_service_tier_air_conditioned double precision ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN special_location_name text ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN estimate_id character varying(36) ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN is_air_conditioned boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ALTER COLUMN payment_method_id TYPE text;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN estimated_application_fee numeric(30,2) ;


------- SQL updates -------


--- Drop columns section begins. Please be careful while running ---
ALTER TABLE atlas_app.booking DROP COLUMN estimate_id;
--- Drop columns section ends ---



------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN is_booking_updated boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN client_model_name text ;
ALTER TABLE atlas_app.booking ADD COLUMN client_manufacturer text ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN is_dashboard_request boolean ;


------- SQL updates -------


ALTER TABLE atlas_app.booking ADD COLUMN trip_category text ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN initiated_by text ;




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN estimated_static_duration integer ;


------- SQL updates -------


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN has_stops boolean ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN is_referred_ride boolean ;
ALTER TABLE atlas_app.booking ADD COLUMN is_upgraded_to_cab boolean ;



------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN vehicle_icon_url character varying(255) ;



------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN disability_tag text ;
ALTER TABLE atlas_app.booking ADD COLUMN journey_leg_order integer ;



------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN is_deleted boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN config_in_experiment_versions json ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN is_skipped boolean ;

------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN parcel_type text ;
ALTER TABLE atlas_app.booking ADD COLUMN parcel_quantity integer ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN journey_id character varying(36) ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN journey_leg_status text ;




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN prefer_safety_plus boolean ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN recent_location_id character varying(36) ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN is_insured boolean ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN insured_amount text ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN driver_insured_amount text ;
ALTER TABLE atlas_app.booking ADD COLUMN is_pet_ride boolean ;



------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN is_multimodal_search boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN journey_leg_id character varying(36) ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN multimodal_search_request_id text ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN payment_instrument text ;



------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN billing_category text ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN commission double precision ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN vehicle_category text ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN payment_mode text ;



------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN dashboard_agent_id text ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN display_booking_id character varying(25) ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN requires_payment_before_confirm boolean  default false;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN driver_preference text[] ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN selected_offer_id text ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN payout_amount double precision ;
ALTER TABLE atlas_app.booking ADD COLUMN discount_amount double precision ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN special_location_support_number text ;


------- SQL updates -------


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN offers_fraud_check_failure_reason text ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN supplier_tax_no text ;
ALTER TABLE atlas_app.booking ADD COLUMN supplier_name text ;
ALTER TABLE atlas_app.booking ADD COLUMN supplier_id text ;
ALTER TABLE atlas_app.booking ADD COLUMN supplier_gstin text ;
ALTER TABLE atlas_app.booking ADD COLUMN supplier_address text ;
ALTER TABLE atlas_app.booking ADD COLUMN issued_by_name text ;
ALTER TABLE atlas_app.booking ADD COLUMN issued_by_id text ;
ALTER TABLE atlas_app.booking ADD COLUMN issued_by_address text ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN fare_settlement_type text ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN vehicle_service_tier_luggage_capacity integer ;



------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN driver_cancellation_not_allowed boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN is_whatsapp_request boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN payment_charge_bearer text ;
ALTER TABLE atlas_app.booking ADD COLUMN payment_charge double precision ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN parent_search_request_location_info jsonb ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN booking_deposit_amount double precision ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN pickup_area text ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN eligible_for_better_driver_search boolean ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN superseded_by_booking_id text ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN better_driver_abort_radius_meters integer ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN rider_tax_rates json ;
ALTER TABLE atlas_app.booking ADD COLUMN issued_by_tax_no text ;
ALTER TABLE atlas_app.booking ADD COLUMN issued_by_gstin text ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN number_of_passengers integer ;
ALTER TABLE atlas_app.booking ADD COLUMN number_of_check_in_bags integer ;
ALTER TABLE atlas_app.booking ADD COLUMN number_of_cabin_bags integer ;



------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN issued_by_logo_url text ;


------- SQL updates -------

ALTER TABLE atlas_app.booking ADD COLUMN slot_time timestamp with time zone ;
ALTER TABLE atlas_app.booking ADD COLUMN route_code text ;