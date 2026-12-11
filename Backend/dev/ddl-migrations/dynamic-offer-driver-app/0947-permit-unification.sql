-- Permit unification: permit applicants, documents, events and document settings move into the
-- shared driver app tables. Run before the release; old pods ignore every change here.

-- Per-city switch for the permit's log-only events. The events its state is worked out from are always kept.
ALTER TABLE atlas_driver_offer_bpp.permit_config ADD COLUMN IF NOT EXISTS record_events boolean DEFAULT true;

-- A permit document's row: entity_id is the permit application. Driver rows leave it empty.
ALTER TABLE atlas_driver_offer_bpp.common_driver_onboarding_documents ADD COLUMN IF NOT EXISTS entity_id text;
CREATE INDEX IF NOT EXISTS common_driver_onboarding_documents_idx_entity_id ON atlas_driver_offer_bpp.common_driver_onboarding_documents USING btree (entity_id);

-- Document settings of a permit type sit beside the driver ones, which are NONE.
ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD COLUMN IF NOT EXISTS permit_type text DEFAULT 'NONE';
DO $$
BEGIN
  IF NOT EXISTS (
    SELECT 1
    FROM pg_index i
    JOIN pg_attribute a ON a.attrelid = i.indrelid AND a.attnum = ANY (i.indkey)
    WHERE i.indrelid = 'atlas_driver_offer_bpp.document_verification_config'::regclass
      AND i.indisprimary
      AND a.attname = 'permit_type'
  ) THEN
    ALTER TABLE atlas_driver_offer_bpp.document_verification_config DROP CONSTRAINT document_verification_config_pkey;
    ALTER TABLE atlas_driver_offer_bpp.document_verification_config ADD PRIMARY KEY (document_type, merchant_operating_city_id, onboarding_type, permit_type, vehicle_category);
  END IF;
END $$;

-- Append-only history of an application, replacing permit_application_event.
CREATE TABLE IF NOT EXISTS atlas_driver_offer_bpp.application_event (
  id character varying(36) PRIMARY KEY,
  entity_type text NOT NULL,
  entity_id text NOT NULL,
  event_type text NOT NULL,
  actor_type text NOT NULL,
  actor_id text NOT NULL,
  actor_name text,
  reason text,
  merchant_id character varying(36) NOT NULL,
  merchant_operating_city_id character varying(36) NOT NULL,
  created_at timestamp with time zone NOT NULL DEFAULT CURRENT_TIMESTAMP,
  updated_at timestamp with time zone NOT NULL DEFAULT CURRENT_TIMESTAMP
);
CREATE INDEX IF NOT EXISTS application_event_idx_entity_id_entity_type_created_at ON atlas_driver_offer_bpp.application_event USING btree (entity_id, entity_type, created_at);

-- The permit works out an application's state from its events, so they go to Postgres directly, not through KV.
UPDATE atlas_driver_offer_bpp.system_configs
SET config_value = jsonb_set(
    config_value::jsonb,
    '{disableForKV}',
    (config_value::jsonb -> 'disableForKV')
      || (
        SELECT COALESCE(jsonb_agg(t), '[]'::jsonb)
        FROM (VALUES ('application_event')) AS missing(t)
        WHERE NOT (config_value::jsonb -> 'disableForKV') @> to_jsonb(t)
      )
  )::text
WHERE id = 'kv_configs';
