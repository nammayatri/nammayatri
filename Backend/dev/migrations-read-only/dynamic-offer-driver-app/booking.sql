CREATE TABLE atlas_driver_offer_bpp.booking ();

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN area text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN bap_city text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN bap_country text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN bap_id character varying(255) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN bap_uri character varying(255) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN disability_tag text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN distance_to_pickup double precision ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN estimated_distance double precision ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN estimated_duration integer ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN estimated_fare double precision NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN fare_parameters_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN from_location_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN is_scheduled boolean ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN max_estimated_distance double precision ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN merchant_operating_city_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN payment_method_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN payment_url text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN primary_exophone character varying(255) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN provider_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN quote_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN rider_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN rider_name character varying(255) ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN special_location_tag text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN special_zone_otp_code character(4) ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN start_time timestamp with time zone NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN status character varying(255) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN stop_location_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN to_location_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN transaction_id character(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN booking_type character(36) NOT NULL default 'NormalBooking';
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN trip_category text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN vehicle_variant character varying(255) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN vehicle_service_tier_air_conditioned double precision ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN vehicle_service_tier_name text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN vehicle_service_tier_seating_capacity integer ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD PRIMARY KEY ( id);


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN toll_names text[] ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN currency character varying(255) ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN estimate_id character varying(255) ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN round_trip boolean ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN return_time timestamp with time zone ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN payment_id text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN distance_unit character varying(255) ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN is_air_conditioned boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN is_dashboard_request boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN sender_name text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN sender_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN receiver_name text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN receiver_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN initiated_as text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN sender_primary_exophone text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN receiver_primary_exophone text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN from_loc_geohash text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN to_loc_geohash text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN has_stops boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN is_referred_ride boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN dynamic_pricing_logic_version integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN estimated_congestion_charge double precision ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN config_in_experiment_versions json ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN parcel_type text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN parcel_quantity integer ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN is_safety_plus boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN coins_rewarded_on_gold_tier_ride integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN is_insured boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN insured_amount text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN is_pet_ride boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN exotel_declined_call_status_receiving_time timestamp with time zone ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN number_of_luggages integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN billing_category text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN payment_instrument text ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN commission double precision ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN payment_mode text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN toll_ids text[] ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN display_booking_id character varying(25) ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN special_location_name text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN toll_charges double precision ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN search_try_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN dq_duration_to_pickup bigint ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN reconciliation_status text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN pickup_gate_id character varying(36) ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN email_domain text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN ledger_write_mode boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN finance_invoice_id text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN discount_amount double precision ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN business_email_domain text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN is_pickup_or_destination_edited boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN fare_settlement_type text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN customer_language text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN cancellation_commission double precision ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN estimated_static_duration integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN payment_charge_bearer text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN payment_charge double precision ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN preference_match_score double precision ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN is_auto_accepted boolean ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN add_on_data json ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN booking_deposit double precision ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN number_share_consent boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN payment_charge_details json ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN cancellation_dues_commission_tax_breakup json ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN cancellation_dues_commission double precision ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN tax_rates json ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN number_of_check_in_bags integer ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN number_of_cabin_bags integer ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN number_of_passengers integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN rider_call_identity text ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN trip_id text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN route_code text ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN integrated_bpp_config_id text ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN payment_status text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN is_spot_ride boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN fixed_price_included_charges text[] ;
ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN fixed_price_redemption_method text ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.booking ADD COLUMN selected_offer_id text ;