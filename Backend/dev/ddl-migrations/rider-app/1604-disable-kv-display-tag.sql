UPDATE atlas_app.system_configs
SET config_value = jsonb_set(
    config_value::jsonb,
    '{disableForKV}',
    COALESCE(config_value::jsonb -> 'disableForKV', '[]'::jsonb)
      || (
        SELECT COALESCE(jsonb_agg(t), '[]'::jsonb)
        FROM (VALUES ('display_tag')) AS missing(t)
        WHERE NOT COALESCE(config_value::jsonb -> 'disableForKV', '[]'::jsonb) @> to_jsonb(t)
      )
  )::text
WHERE id = 'kv_configs';
