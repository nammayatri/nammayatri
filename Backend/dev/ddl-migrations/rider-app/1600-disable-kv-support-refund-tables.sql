-- Support refunds are written straight to Postgres, never through the KV connector.
-- * Their rules are Postgres unique indexes (1599): one open request per ride and reason, one
--   payment per UTR, one request per idempotency key. Through KV, each row drains from its own
--   stream shard, so two requests' writes can reach Postgres out of order; an index violation then
--   fails in the drainer, which stops it for every rider table.
-- * The approval and to-pay queues filter on merchant_operating_city_id and status, which can't
--   be KV secondary keys.
-- Idempotent. A config with no disableForKV list gets one (a missing list is read as empty, so the
-- update can never null the whole config).
UPDATE atlas_app.system_configs
SET config_value = jsonb_set(
    config_value::jsonb,
    '{disableForKV}',
    COALESCE(config_value::jsonb -> 'disableForKV', '[]'::jsonb)
      || (
        SELECT COALESCE(jsonb_agg(t), '[]'::jsonb)
        FROM (VALUES ('support_refund_request'), ('support_refund_event')) AS missing(t)
        WHERE NOT COALESCE(config_value::jsonb -> 'disableForKV', '[]'::jsonb) @> to_jsonb(t)
      )
  )::text
WHERE id = 'kv_configs';
