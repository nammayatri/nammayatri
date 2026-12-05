CREATE TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ();

ALTER TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ADD COLUMN content text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ADD COLUMN icon_url text ;
ALTER TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ADD COLUMN is_hidden boolean NOT NULL default false;
ALTER TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ADD COLUMN onboarding_type text NOT NULL default 'Individual_Commercial_DriverOwned_NoCompany';
ALTER TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ADD COLUMN "order" integer NOT NULL default 0;
ALTER TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ADD COLUMN title text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ADD COLUMN vehicle_category text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.document_onboarding_flow_config ADD PRIMARY KEY ( merchant_operating_city_id, onboarding_type, vehicle_category);
