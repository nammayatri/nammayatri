CREATE TABLE atlas_driver_offer_bpp.transporter_config ();

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN aadhaar_image_resize_config json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN aadhaar_verification_required boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN ac_status_check_gap integer NOT NULL default 7;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN actual_ride_distance_diff_threshold double precision NOT NULL default 1200;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN actual_ride_distance_diff_threshold_if_within_pickup_drop double precision NOT NULL default 2500;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_default_plan_allocation boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN approx_ride_distance_diff_threshold double precision NOT NULL default 1200;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN arrived_pickup_threshold double precision  default 50;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN arrived_stop_threshold double precision  default 900;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN automatic_rc_activation_cut_off integer NOT NULL default 432000;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN avg_speed_of_vehicle json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN bad_debt_batch_size integer NOT NULL default 1000;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN bad_debt_reschedule_time bigint NOT NULL default 60;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN bad_debt_scheduler_time bigint NOT NULL default 2592000;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN bad_debt_time_threshold bigint NOT NULL default 45;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN bank_error_expiry bigint NOT NULL default 3600;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN book_any_vehicle_downgrade_level integer NOT NULL default -1;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cache_offer_list_by_driver_id boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN can_add_cancellation_fee boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN can_downgrade_to_hatchback boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN can_downgrade_to_sedan boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN can_downgrade_to_taxi boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN can_suv_downgrade_to_hatchback boolean  default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN can_suv_downgrade_to_taxi boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN can_switch_to_inter_city boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN can_switch_to_rental boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_dist_diff integer NOT NULL default 50;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_fee double precision NOT NULL default 10;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_fee_dispute_limit integer NOT NULL default 3;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_time_diff integer NOT NULL default 120;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN check_image_extraction_for_dashboard boolean NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN coin_conversion_rate double precision NOT NULL default 0.4;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN coin_expire_time integer NOT NULL default 1296000;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN coin_feature boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN consider_drivers_for_search boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN consider_special_zone_ride_charges_in_free_trial boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN consider_special_zone_rides_for_plan_charges boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cross_travel_cities text[] NOT NULL default '{}';
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN currency character varying(255) ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN default_popup_delay integer NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN dl_number_verification boolean ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_auto_pay_execution_time bigint NOT NULL default 104400;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_auto_pay_execution_time_fall_back integer NOT NULL default 93600;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_auto_pay_notification_time bigint NOT NULL default 32400;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_distance_to_pickup_threshold_on_cancel integer NOT NULL default 50;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_distance_travelled_on_pickup_threshold_on_cancel bigint NOT NULL default 500;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_fee_calculation_time bigint ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_fee_calculator_batch_gap bigint ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_fee_calculator_batch_size int ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_fee_mandate_execution_batch_size integer NOT NULL default 20;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_fee_mandate_notification_batch_size integer NOT NULL default 20;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_fee_overlay_sending_time_limit_in_days integer NOT NULL default 15;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_fee_retry_threshold_config integer NOT NULL default 3;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_location_accuracy_buffer integer NOT NULL default 10;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_payment_cycle_buffer int NOT NULL default 14400;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_payment_cycle_duration int NOT NULL default 86400;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_payment_cycle_start_time int NOT NULL default 36000;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_payment_reminder_interval int NOT NULL default 1800;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_sms_receiving_limit json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_time_spent_on_pickup_threshold_on_cancel integer NOT NULL default 600;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN drop_loc_threshold bigint NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN dummy_from_location json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN dummy_to_location json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN edit_loc_driver_permission_needed boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN edit_loc_time_threshold integer NOT NULL default 120;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN email_otp_config text ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_dashboard_sms boolean NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_face_verification boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_udf_for_offers boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fake_otp_emails text[] NOT NULL default '{}';
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fake_otp_mobile_numbers text[] NOT NULL default '{}';
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fcm_service_account text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fcm_token_key_prefix text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fcm_url text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN free_trial_days integer NOT NULL default 0;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN include_driver_currently_on_ride boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN is_avoid_toll boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN is_plan_mandatory boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN kapture_disposition text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN kapture_queue text NOT NULL default '';
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN languages_to_be_translated text[] NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN mandate_execution_reschedule_interval bigint NOT NULL default 60;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN mandate_notification_reschedule_interval bigint NOT NULL default 60;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN mandate_validity int NOT NULL default 5;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN media_file_size_upper_limit integer NOT NULL default 10000000;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN media_file_url_pattern text NOT NULL default 'http://localhost:8016/ui/<DOMAIN>/media?filePath=<FILE_PATH>';
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN min_location_accuracy double precision NOT NULL default 50;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN min_rides_for_cancellation_score integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN min_rides_to_unlist integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN night_safety_end_time integer NOT NULL default 21600;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN night_safety_route_deviation_threshold integer NOT NULL default 1000;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN night_safety_start_time integer NOT NULL default 75600;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN notification_retry_count_threshold integer NOT NULL default 3;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN notification_retry_eligible_error_codes text[] NOT NULL default ARRAY['UC1', 'UC2', 'UC5', 'NU'];
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN notification_retry_time_gap bigint NOT NULL default 900;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN num_of_cancellations_allowed integer NOT NULL default 3;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN onboarding_retry_time_in_hours integer NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN onboarding_try_limit integer NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN open_market_un_blocked boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN order_and_notification_status_check_fall_back_time integer NOT NULL default 43200;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN order_and_notification_status_check_time bigint NOT NULL default 63000;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN order_and_notification_status_check_time_limit bigint NOT NULL default 345600;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN overlay_batch_size integer NOT NULL default 50;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN past_days_ride_counter integer NOT NULL default 3;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN pickup_loc_threshold bigint NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN place_name_cache_expiry_days integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN popup_delay_to_add_as_penalty integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN rating_as_decimal boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN rc_limit integer NOT NULL default 3;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN recompute_if_pickup_drop_not_outside_of_threshold boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN referral_link_password text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN refill_vehicle_model boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN ride_time_estimated_threshold bigint NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN route_deviation_threshold integer NOT NULL default 50;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN schedule_ride_buffer_time integer NOT NULL default 1800;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN search_repeat_limit integer NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN snap_to_road_confidence_threshold double precision NOT NULL default 0.75;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN special_drivers text[] NOT NULL default '{}';
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN special_location_tags text[] NOT NULL default '{}';
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN special_zone_booking_otp_expiry integer NOT NULL default 60;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN step_function_to_convert_coins integer NOT NULL default 250;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN subscription boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN subscription_start_time timestamp with time zone NOT NULL default TIMESTAMP '2023-08-31 00:00:00';
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN threshold_cancellation_percentage_to_unlist integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN threshold_cancellation_score integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN time_diff_from_utc int NOT NULL default 19800;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN update_notification_status_batch_size integer NOT NULL default 20;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN update_order_status_batch_size integer NOT NULL default 20;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN upwards_recompute_buffer double precision NOT NULL default 2000;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN use_offer_list_cache boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN use_with_snap_to_road_fallback boolean NOT NULL default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN variants_to_enable_for_subscription text[] NOT NULL default '{AUTO_RICKSHAW}';
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN volunteer_sms_sending_limit json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD PRIMARY KEY ( merchant_operating_city_id);


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN use_silent_fcm_for_forward_batch boolean NOT NULL default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fare_recompute_weekly_extra_kms_threshold integer NOT NULL default 20000;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fare_recompute_daily_extra_kms_threshold integer NOT NULL default 5000;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN to_notify_driver_for_extra_kms_limit_exceed boolean NOT NULL default True;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN arriving_pickup_threshold double precision NOT NULL default 100;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN distance_unit character varying(255) ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN payout_batch_limit integer NOT NULL default 10;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_toll_crossed_notifications boolean NOT NULL default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN update_payout_status_batch_size integer NOT NULL default 20;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN last_ndays_to_check_for_payout_order_status integer NOT NULL default 2;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN min_ride_distance_threshold_for_referral_payout integer NOT NULL default 1500;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN min_pickup_distance_threshold_for_referral_payout integer NOT NULL default 500;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN min_ride_distance_threshold_for_referral_payout SET DEFAULT 1500.0;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN max_payout_referral_for_a_day integer NOT NULL default 5;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN scheduled_ride_job_reschedule_time integer  default 300;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN scheduled_ride_filter_exclusion_threshold_hours integer  default 2;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN minm_rental_and_scheduled_booking_lead_time_hours integer  default 24;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN grace_time_for_scheduled_ride_pickup integer  default 300;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN exotel_app_id_mapping json ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN create_document_required boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN schedule_payout_for_day integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN is_device_id_checks_required boolean ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN min_pickup_distance_threshold_for_referral_payout SET DEFAULT 10;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN dummy_show_driver_additions boolean ;
------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN exotel_status_check_scheduler_delay integer  default 120;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cached_devices_os_for_search_request text[]  default '{}';



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_rate_window integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_rate_calculation_threshold integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN arrival_time_buffer_of_vehicle json ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN upwards_recompute_buffer_percentage integer ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN demand_hotspots_config json ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN dp_geo_hash_percision integer  default 5;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN scheduled_ride_search_repeat_limit integer  default 10;

--- Now DSL don't allow dropping tables instead we will drop not null constraint if any .Please be careful while running ---
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN min_ride_distance_threshold_for_referral_payout DROP NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN min_pickup_distance_threshold_for_referral_payout DROP NOT NULL;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN dp_white_listed_geohash text[]  default ARRAY[]::TEXT[];
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN dp_black_listed_geohash text[]  default ARRAY[]::TEXT[];



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN weekly_offence_suspension_time_hours integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN weekly_min_rides_for_nudging integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN weekly_min_rides_for_blocking integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN daily_offence_suspension_time_hours integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN daily_min_rides_for_nudging integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN daily_min_rides_for_blocking integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_rate_threshold_weekly integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_rate_threshold_daily integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN weekly_condition_cooldown_time_hours integer  default 168;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN daily_condition_cooldown_time_hours integer  default 24;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_driven_search_req_expiry integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN otp_ride_start_restriction_radius integer ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN disable_list_scheduled_booking_api boolean  default false;

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN issue_breach_config json ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN recent_scheduled_bookings_safe_limit integer  default 50;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN min_distance_for_stop_fcm double precision  default 100;
------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN recompute_distance_thresholds json  default '[{"estimatedDistanceUpper": 5000,"minThresholdPercentage": 40,"minThresholdDistance": 1000},{"estimatedDistanceUpper": 10000,"minThresholdPercentage": 30,"minThresholdDistance": 1000},{"estimatedDistanceUpper": 15000,"minThresholdPercentage": 20,"minThresholdDistance": 1000},{"estimatedDistanceUpper": 9999999,"minThresholdPercentage": 10,"minThresholdDistance": 1000}]' :: json;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN min_threshold_for_pass_through_destination int ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN end_ride_distance_threshold double precision  default 100;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fleet_alert_threshold integer ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN requires_onboarding_inspection boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_overcharging_blocker boolean  default false;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN normal_ride_bulk_loc_update_batch_size integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN meter_ride_bulk_loc_update_batch_size integer ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN dynamic_referral_code_valid_for_minutes integer ;

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN dynamic_referral_code_enabled boolean ;

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allowed_referral_entities text[]  default '{DRIVER}';


ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN qar_cal_radius_in_km double precision ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN is_dynamic_pricing_qar_cal_enabled boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN generate_referral_code_for_operator boolean  default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN generate_referral_code_for_fleet boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN max_allowed_doc_size_in_mb integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN bulk_waive_off_limit integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN rc_expiry_checks boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN require_route_mapping_in_vehicle boolean  default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_existing_vehicle_in_bulk_upload boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN onboarding_docs_count_limit integer  default 50;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN safety_team_numbers text[] ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN local_police_numbers text[] ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN local_ambulance_numbers text[] ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN live_ekd boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN deactivate_rc_on_unlink boolean  default true;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN is_aa_enabled_for_recurring boolean  default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN aa_enabled_client_sdk_version text  default '999.999.999';


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN disable_driver_when_unlinking_vehicle boolean  default true;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN valid_name_compare_percentage integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_duplicate_pan boolean ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_duplicate_gst boolean ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_duplicate_aadhaar boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN max_allowed_video_doc_size_in_mb integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_rate_slab_config json;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN is_ml_based_dynamic_pricing_enabled boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN distance_weightage integer  default 20;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_calling_option text  default 'AnonymousCall';


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN rc_change_threshold_days integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN subscription_config json  default '{"prepaidSubscriptionThreshold": null}' :: json;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_wallet_config json  default '{"enableDriverWallet": false, "driverWalletPayoutThreshold": 0, "gstPercentage": 0.0, "enableWalletPayout": false, "enableWalletTopup": false, "maxWalletPayoutsPerDay": null, "minimumWalletPayoutAmount": 0, "payoutCutOffDays": 7}' :: json;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN analytics_config json  default '{"weekStartMode": 3, "earningsWindowSize": 7, "allowCacheDriverFlowStatus": false, "maxOnlineDurationDays": 10, "onlineDurationCalculateFrom": null}' :: json;


------- SQL updates -------
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN subscription_config SET DEFAULT '{"prepaidSubscriptionThreshold": null,"fleetPrepaidSubscriptionThreshold": null}' :: json;

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_vendor_check_for_collecting_dues boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN analytics_config SET DEFAULT '{"weekStartMode": 3, "earningsWindowSize": 7, "allowCacheDriverFlowStatus": false, "enableFleetOperatorDashboardAnalytics": false, "maxOnlineDurationDays": 10, "onlineDurationCalculateFrom": null}' :: json;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN driver_wallet_config SET DEFAULT '{"enableDriverWallet": false, "driverWalletPayoutThreshold": 0, "gstPercentage": 0.0, "enableWalletPayout": false, "enableWalletTopup": false, "maxWalletPayoutsPerDay": null, "minWalletAmountForCashRides": null, "minimumWalletPayoutAmount": 0, "payoutCutOffDays": 7}' :: json;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_fee_dispute_window integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_fee_cycle integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_fee_vendor text ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN upgrade_tier_drop_retention_time integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN subscription_config SET DEFAULT '{"prepaidSubscriptionThreshold": null,"fleetPrepaidSubscriptionThreshold": null}' :: json;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_driver_to_use_fleet_rcs boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_fare_calculator_v2 boolean ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_mobile_number_validation boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_rc_unlink_when_driver_offline boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_dashboard_to_pass_vehicle_details boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN feedback_notification_config json;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN use_db_for_analytics boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN delete_driver_bank_account_when_link_to_fleet boolean ;


------- SQL updates -------



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN analytics_config SET DEFAULT '{"weekStartMode": 3, "earningsWindowSize": 7, "allowCacheDriverFlowStatus": false, "enableFleetOperatorDashboardAnalytics": false, "maxOnlineDurationDays": 10, "onlineDurationCalculateFrom": null, "useDbForEarningAndMetrics": false}' :: json;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN gps_toll_behavior_window_days int ;

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN digilocker_enabled boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_disable_driver_to_take_special_zone_ride boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN payout_ride_schedule_time_buffer integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN payout_ride_money_to_driver boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allowed_payment_instrument_for_payout text[] ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN vehicle_category_excluded_from_verification text[]  default '{TOTO}';


------- SQL updates -------


ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_multi_fleet_operator_link boolean ;


------- SQL updates -------


ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN missing_mapping_fallback_variant text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN requires_driver_onboarding_inspection boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN separate_driver_vehicle_enablement boolean ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN reminder_system_enabled boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN link_fleet_to_un_verified_existing_rc boolean ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN send_sms_on_enablement boolean ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------



ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN reconciliation_jobs_enabled boolean ;


ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN reconciliation_scheduler_time integer ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN video_file_size_upper_limit integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN tracking_short_url_pattern text  default 'nammayatri.in/t/';
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_support_for_safety boolean  default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN dashboard_media_file_url_pattern text  default 'https://nammayatri.in/t/<FILE_PATH>';


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_schedule_reallocation boolean  default true;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_duplicate_udyam boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_pan_aadhaar_linkage boolean ;


------- SQL updates -------


ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_coins_to_direct_payout boolean ;


------- SQL updates -------


ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN tax_config json;


------- SQL updates -------


ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN airport_entry_fee_enabled boolean ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN max_number_of_luggages integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN min_base_fare double precision ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_fare_policy_update_below_min_base_fare boolean  default true;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_direct_wallet_incentives boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN tracking_short_url_pattern SET DEFAULT 'https://nammayatri.in/p/?vp={#vp#}&rideId=';
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN dashboard_media_file_url_pattern SET DEFAULT 'https://nammayatri.in/p/<FILE_PATH>';


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN knowledge_center_sop_types json  default '[]' :: json;


ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_gps_toll_behavior boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_search_blacklist_duration_seconds integer  default 3600;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_rider_blacklist_duration_seconds integer  default 3600;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN tds_from_email text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN is_driver_name_mandatory_in_bulk_upload boolean  default true;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN recompute_congestion_charge_on_end_ride boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN same_rider_driver_ride_count_lookback_days integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN same_rider_driver_ride_count_threshold integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN require_fleet_owner_registration_for_enablement boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_disable_fleet_on_rejection_doc boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN restrict_mobile_update_to_dashboard boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_pan_reupload boolean  default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_dl_reupload boolean  default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_aadhaar_reupload boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_gst_reupload boolean  default false;

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN communication_channel_char_limits json ;
------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN invoice_config json ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_manual_document_status_check boolean ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN dont_auto_enable_driver boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN send_membership_id_in_profile boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN stcl_config json ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_location_staleness_threshold_seconds integer ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN default_onboarding_as character varying(255) ;
------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN use_category_based_verification_priority_list boolean  default true;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_court_record_check boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_tier_upgrade_feature boolean ;
------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_mobility_billing boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_bot_flow boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN individual_pan_check boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN is_gst_pan_link_check_required boolean  default false;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN supported_map_providers text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN block_driver_own_rc_for_fleet_drivers boolean ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN override_operator_driver_joining_with_deep_link boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_pull_pending_doc_verification boolean ;

--- phone-number auth sliding-window rate limit (two independent windows) ---
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN auth_phone_number_count_threshold1 integer;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN auth_phone_number_count_window1 json;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN auth_phone_number_count_threshold2 integer;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN auth_phone_number_count_window2 json;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN valid_cancellation_penalty_reasons text[] ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN cancellation_fee_payment_method_exceptions text[] ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN default_refund_deduct_from_driver boolean ;



------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fraud_auth_count_window json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fraud_auth_count_threshold integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN auth_ip_blocked_until_in_mins integer ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN mandate_email_verification boolean ;

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_invalid_rc_deletion_on_replacement boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN airport_entry_fee_check_at_start_ride boolean ;


------- SQL updates -------


ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN unified_onboarding_flags_recompute boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN force_direct_calling boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_non_fleet_driver_live_map boolean ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_downward_recompute_for_different_destination boolean ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN stripe_status_refresh_count_window json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN stripe_status_refresh_count_threshold integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fleet_upi_payout_enabled boolean  default true;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fleet_bank_payout_enabled boolean  default true;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN pickup_stall_monitoring_config json ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_ondc_scheduled_ride_support boolean  default false;


------- SQL updates -------




------- SQL updates -------

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN favourite_driver_daily_coin_ride_threshold integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN force_enabled_bypassing_docs_upon_disable_takes_to_onboarding boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN is_drop_loc_qar_cal_enabled boolean ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN drop_qar_cal_radius_in_km double precision ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enforce_upload_file_type_check boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN area_preference_min_cells integer  default 4;


------- SQL updates -------



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN metrics_distance_buckets_km integer[] ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN pre_process_document_identifiers boolean  default true;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN is_strong_name_check_required boolean  default true;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN scheduled_ride_open_to_all_threshold_minutes integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN scheduled_ride_config json  default '{"minLeadTime": null, "maxLeadTime": null, "avgSpeedKmph": null, "maxHoldsPerDriver": 1}' :: json;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN add_driver_count_window json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN add_driver_count_threshold integer ;



------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN trip_start_lead_time integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN trip_start_geofence_radius integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN trip_end_geofence_radius integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN limits_config json ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_estimated_toll_fallback boolean  default false;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN use_surge_config_pricing boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_driver_health_check_debug boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN available_for_rides_tag_validity_minutes integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN available_for_rides_max_search_requests integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN available_for_rides_daily_limit integer ;

ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN analytics_config SET DEFAULT '{"weekStartMode": 3, "earningsWindowSize": 7, "allowCacheDriverFlowStatus": false, "enableFleetOperatorDashboardAnalytics": false, "maxOnlineDurationDays": 10, "onlineDurationCalculateFrom": null, "useDbForEarningAndMetrics": false, "financialYearStartMonth": 4}' :: json;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_onboarding_link_expiry_hours integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_driver_pool_enrichment boolean ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN prefer_ondc_cancellation_reason_id boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN negative_fare_adjustment_min_distance_meters integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN negative_fare_adjustment_max_amount integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN negative_fare_adjustment_congestion_threshold double precision ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_cool_off_period integer  default 30;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN auto_approve_on_admin_upload boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_share_link_template text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_share_link_expiry_hours integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_legal_compliance_documents boolean  default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_go_online_policy_blocker boolean  default false;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN inter_city_drop_loc_threshold integer ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN driver_image_presigned_url_expiry integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN available_for_rides_max_consecutive_rejections integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN available_for_rides_min_idle_minutes integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN downward_recompute_distance_threshold double precision ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN better_driver_proximity_abort_radius_meters double precision ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN scheduled_ride_config SET DEFAULT '{"minLeadTime": null, "maxLeadTime": null, "avgSpeedKmph": null, "maxHoldsPerDriver": 1, "enableScheduledRideActivationChecks": true}' :: json;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN no_recompute_trip_categories text ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN gate_extra_time_charge_by_recompute boolean ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN actual_ride_duration_diff_threshold integer ;

--- Now DSL don't allow dropping tables instead we will drop not null constraint if any .Please be careful while running ---
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN approx_ride_distance_diff_threshold DROP NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN actual_ride_distance_diff_threshold_if_within_pickup_drop DROP NOT NULL;
--- Drop section ends. Please check before running ---


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_bpp_reallocation boolean ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN fare_recompute_policy json ;

--- Now DSL don't allow dropping tables instead we will drop not null constraint if any .Please be careful while running ---
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN upwards_recompute_buffer DROP NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN to_notify_driver_for_extra_kms_limit_exceed DROP NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN recompute_if_pickup_drop_not_outside_of_threshold DROP NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN fare_recompute_weekly_extra_kms_threshold DROP NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN fare_recompute_daily_extra_kms_threshold DROP NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN actual_ride_distance_diff_threshold DROP NOT NULL;
--- Drop section ends. Please check before running ---

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN manual_toll_charge_config json ;

------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN better_driver_search_max_radius_meters double precision ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN looking_for_fleet_supported boolean ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN ride_evidence_config json ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN peer_bap_merchant_short_id text ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_blacklist_driver_on_rating boolean ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN show_route_per_request boolean  default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN auth_email_count_window2 json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN auth_email_count_window1 json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN auth_email_count_threshold2 integer ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN auth_email_count_threshold1 integer ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN route_mismatch_threshold_at_ride_end integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN tds_email_configuration_set text ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN email_event_webhook_token text ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN email_event_sns_topic_arn text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN allow_fleet_to_link_individual_driver boolean ;



------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN trip_config json ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN calling_mode text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN customer_payable_fare_breakup_sub_items_config json ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN shared_cab_trip_earnings_target double precision ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN shared_cab_daily_trip_target integer ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN takeover_scoring json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN require_rc_takeover_photo boolean ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN events_window_size integer NOT NULL default 100;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN enable_manual_arrival boolean  default false;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN shared_run_config json ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN rental_next_stop_lock_threshold double precision ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN sms_otp_allowed_country_codes text[] ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN customer_payable_fare_breakup_sub_items_dashboard_config json ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN use_kapture_as_source_for_ongoing_issues boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN wallet_item_groups_dashboard_config json ;
ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN wallet_item_groups_config json ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN app_attestation_config jsonb ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN max_stops_on_one_way_ride integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN kapture_callback_config jsonb ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN low_rating_threshold integer  default 3;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ALTER COLUMN analytics_config SET DEFAULT '{"weekStartMode": 3, "earningsWindowSize": 7, "allowCacheDriverFlowStatus": false, "enableFleetOperatorDashboardAnalytics": false, "maxOnlineDurationDays": 10, "onlineDurationCalculateFrom": null, "onlineDurationClickhouseFrom": null, "useDbForEarningAndMetrics": false, "financialYearStartMonth": 4, "lowSubscriptionBalanceThreshold": 400, "inactiveAvgLoginHoursPerDayThreshold": 6.0}' :: json;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN show_gross_fares boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.transporter_config ADD COLUMN incentive_ui_config json  default '{"incentiveRewardDisplay": "coins", "journeyRewardDisplay": "coins", "mgCampaignVideoUrl": "https://www.youtube.com/shorts/NUTNKPzslpw", "onlineTimeRefreshInterval": 30, "progressBannerAchievedFooterKey": "free_rides_unlocked_points_added", "progressBannerInProgressFooterKey": "more_rides_to_earn_points", "progressBannerZeroRidesFooterKey": "complete_rides_and_earn_points", "showIncentiveMilestoneBanner": false, "showIncentiveOnBenefits": false, "showOnlineHoursRefreshButton": false, "upiPayout": false}' :: json;