CREATE TABLE atlas_driver_offer_bpp.wallet_help_request ();

ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN driver_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN issue_report_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN issue_short_id text ;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN line_ref text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN note text ;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN problem text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN question text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN reply_channel text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.wallet_help_request ADD PRIMARY KEY ( id);
