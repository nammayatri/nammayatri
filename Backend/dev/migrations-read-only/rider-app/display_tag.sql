CREATE TABLE atlas_app.display_tag ();

ALTER TABLE atlas_app.display_tag ADD COLUMN entity_type text NOT NULL;
ALTER TABLE atlas_app.display_tag ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_app.display_tag ADD COLUMN label text NOT NULL;
ALTER TABLE atlas_app.display_tag ADD COLUMN merchant_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.display_tag ADD COLUMN merchant_operating_city_id character varying(36) NOT NULL;
ALTER TABLE atlas_app.display_tag ADD COLUMN style jsonb ;
ALTER TABLE atlas_app.display_tag ADD COLUMN tag text NOT NULL;
ALTER TABLE atlas_app.display_tag ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.display_tag ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_app.display_tag ADD PRIMARY KEY ( id);
ALTER TABLE atlas_app.display_tag ADD CONSTRAINT display_tag_unique_idx_entity_type_merchant_operating_city_id_tag UNIQUE (entity_type, merchant_operating_city_id, tag);