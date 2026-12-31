-- Toll is a dashboard config table listed by merchant_operating_city_id, which
-- cannot be a KV secondary key. Keep writes on Postgres and read the city list
-- from master so a bulk upload is visible to the immediate refetch. Idempotent.

UPDATE atlas_app.system_configs
SET config_value = jsonb_set(
    jsonb_set(
      config_value::jsonb,
      '{disableForKV}',
      COALESCE(config_value::jsonb -> 'disableForKV', '[]'::jsonb)
        || (
          SELECT COALESCE(jsonb_agg(t), '[]'::jsonb)
          FROM (VALUES ('toll')) AS missing(t)
          WHERE NOT COALESCE(config_value::jsonb -> 'disableForKV', '[]'::jsonb) @> to_jsonb(t)
        )
    ),
    '{readFromMasterDb}',
    COALESCE(config_value::jsonb -> 'readFromMasterDb', '[]'::jsonb)
      || (
        SELECT COALESCE(jsonb_agg(t), '[]'::jsonb)
        FROM (VALUES ('toll')) AS missing(t)
        WHERE NOT COALESCE(config_value::jsonb -> 'readFromMasterDb', '[]'::jsonb) @> to_jsonb(t)
      )
  )::text
WHERE id = 'kv_configs';

UPDATE atlas_driver_offer_bpp.system_configs
SET config_value = jsonb_set(
    jsonb_set(
      config_value::jsonb,
      '{disableForKV}',
      COALESCE(config_value::jsonb -> 'disableForKV', '[]'::jsonb)
        || (
          SELECT COALESCE(jsonb_agg(t), '[]'::jsonb)
          FROM (VALUES ('toll')) AS missing(t)
          WHERE NOT COALESCE(config_value::jsonb -> 'disableForKV', '[]'::jsonb) @> to_jsonb(t)
        )
    ),
    '{readFromMasterDb}',
    COALESCE(config_value::jsonb -> 'readFromMasterDb', '[]'::jsonb)
      || (
        SELECT COALESCE(jsonb_agg(t), '[]'::jsonb)
        FROM (VALUES ('toll')) AS missing(t)
        WHERE NOT COALESCE(config_value::jsonb -> 'readFromMasterDb', '[]'::jsonb) @> to_jsonb(t)
      )
  )::text
WHERE id = 'kv_configs';
