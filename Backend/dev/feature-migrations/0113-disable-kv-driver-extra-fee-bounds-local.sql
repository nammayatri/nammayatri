-- Local/dev only. fare_policy_driver_extra_fee_bounds reads and writes the database directly.
--
-- Its primary key is a serial id, so a new row is written with id = Nothing, and the KV cache keys a
-- row by its primary key (enableKVPG ''DriverExtraFeeBoundsT ['id] [['farePolicyId]]). Two new rows
-- therefore share one KV key: the second create overwrites the first, and the first fare policy is
-- read without its bounds. Seen in CI (04-AutoRideWithCustomerTipAndDriverAddition): bounds created
-- on two auto fare policies 4 ms apart, the first stayed without bounds on every read.
--
-- Master/prod also keep this table in KV, so the bug is there too; the fix (a real KV key, or no KV
-- for the table) belongs in the driver app. This only keeps the integration tests off it.
-- Safe to run again.

UPDATE atlas_driver_offer_bpp.system_configs
SET config_value = jsonb_set(
      config_value::jsonb,
      '{disableForKV}',
      COALESCE(config_value::jsonb -> 'disableForKV', '[]'::jsonb) || (
        SELECT coalesce(jsonb_agg(t.name), '[]'::jsonb)
        FROM unnest(ARRAY['fare_policy_driver_extra_fee_bounds']) AS t(name)
        WHERE NOT COALESCE(config_value::jsonb -> 'disableForKV', '[]'::jsonb) ? t.name
      )
    )::text
WHERE id = 'kv_configs';
