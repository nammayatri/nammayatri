CREATE TABLE atlas_driver_offer_bpp.offer ();

ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN currency text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN description text ;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN discount_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN discount_value double precision NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN is_active boolean NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN max_discount double precision ;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN merchant_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN merchant_operating_city_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN offer_code text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN offer_eligibility_json_logic json ;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN offer_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN sponsored_by text ;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN title text ;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN tnc text ;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.offer ADD PRIMARY KEY ( id);




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN valid_till timestamp with time zone ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN minimum_amount double precision ;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN is_hidden boolean ;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN auto_apply boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN frequency_type text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN max_apply_count integer ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN valid_from timestamp with time zone ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN show_milestone_card boolean ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN fixed_price_included_charges text[] ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN driver_redemption_method text ;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN driver_messages json ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN min_app_versions json ;
ALTER TABLE atlas_driver_offer_bpp.offer ADD COLUMN budget_amount double precision ;
