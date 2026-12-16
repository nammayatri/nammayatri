CREATE TABLE atlas_driver_offer_bpp.document_unique_value ();

ALTER TABLE atlas_driver_offer_bpp.document_unique_value ADD COLUMN document_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_unique_value ADD COLUMN field_key text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_unique_value ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_unique_value ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_unique_value ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_unique_value ADD COLUMN owner_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_unique_value ADD COLUMN value_hash text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.document_unique_value ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.document_unique_value ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.document_unique_value ADD PRIMARY KEY ( id);
CREATE INDEX CONCURRENTLY document_unique_value_idx_owner_id ON atlas_driver_offer_bpp.document_unique_value USING btree (owner_id);
CREATE INDEX CONCURRENTLY document_unique_value_idx_value_hash ON atlas_driver_offer_bpp.document_unique_value USING btree (value_hash);