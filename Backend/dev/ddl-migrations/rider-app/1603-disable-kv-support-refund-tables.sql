-- The history and the config of support refunds are written straight to Postgres, never through KV.
-- * The approval queue lists what a person decided from the DB, so a row still in KV would be missed.
-- * A city's config row is listed from the DB, so a row still in KV could be created twice, and a
--   city just switched on could be read (and cached) as having no config.
-- refund_request itself stays on KV.
-- Idempotent. A config with no disableForKV list gets one (a missing list is read as empty, so the
-- update can never null the whole config).
UPDATE atlas_app.system_configs
SET config_value = jsonb_set(
    config_value::jsonb,
    '{disableForKV}',
    COALESCE(config_value::jsonb -> 'disableForKV', '[]'::jsonb)
      || (
        SELECT COALESCE(jsonb_agg(t), '[]'::jsonb)
        FROM (VALUES ('support_refund_event'), ('support_refund_config')) AS missing(t)
        WHERE NOT COALESCE(config_value::jsonb -> 'disableForKV', '[]'::jsonb) @> to_jsonb(t)
      )
  )::text
WHERE id = 'kv_configs';
