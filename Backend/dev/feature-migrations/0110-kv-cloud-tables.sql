-- Per-table cloud rules, in kv_configs.kvEnabledTablesWithCondition (table -> conditions). Apply only after the shared-kernel and euler-hs change that reads it is deployed.
-- Global gates live in kv_cloud_configs: kvCloudDigitReadClouds (read by the id's cloud digit; absent = on), kvCloudFallbackClouds (fall back to the other clouds on a miss; absent = off), kvMultiCloudReadClouds (only used while kv_configs has no kvEnabledTablesWithCondition).
-- Once the key is there, a table that has no entry reads and writes only its local cloud's Redis and the DB. A kv_configs row without the key keeps today's behaviour (every table follows the cloud lists).
-- Per table entry:
--   "tableFallbackNeeded": true       on a miss, ask the other clouds (default false).
--   "tableCloudCodePriority": false   ignore the id's cloud digit: local cloud first (default true). Used for rows a webhook may write from either cloud.
--   "tableTtl": <seconds>             per-table Redis TTL; wins over kvTablesTtl.
-- Table names are the snake_case names used by kv_configs. Re-running is safe: clouds already listed in kv_cloud_configs (e.g. NAMMA) are kept and AWS/GCP added, and kv_configs entries keep their existing fields (e.g. tableTtl) with the fields below applied on top.

INSERT INTO atlas_app.system_configs (id, config_value)
VALUES ('kv_cloud_configs', '{"kvCloudFallbackClouds": ["AWS", "GCP"], "kvMultiCloudReadClouds": ["AWS", "GCP"], "kvCloudDigitReadClouds": ["AWS", "GCP"]}')
ON CONFLICT (id) DO UPDATE SET config_value = (
  system_configs.config_value::jsonb || (
    SELECT jsonb_object_agg(k.key, (
      SELECT jsonb_agg(DISTINCT e.val)
      FROM jsonb_array_elements_text(COALESCE(system_configs.config_value::jsonb -> k.key, '[]'::jsonb) || (n.v -> k.key)) AS e(val)
    ))
    FROM (SELECT EXCLUDED.config_value::jsonb AS v) n, LATERAL jsonb_object_keys(n.v) AS k(key)
  )
)::text;

UPDATE atlas_app.system_configs
SET config_value = (
  config_value::jsonb || jsonb_build_object('kvEnabledTablesWithCondition', (
    SELECT jsonb_object_agg(t.key, COALESCE(o.map -> t.key, '{}'::jsonb) || COALESCE(n.map -> t.key, '{}'::jsonb))
    FROM (SELECT COALESCE(config_value::jsonb -> 'kvEnabledTablesWithCondition', '{}'::jsonb) AS map) o,
         (SELECT '{"booking": {"tableFallbackNeeded": true}, "booking_cancellation_reason": {"tableFallbackNeeded": true}, "booking_payment": {"tableFallbackNeeded": true}, "ride": {"tableFallbackNeeded": true}, "search_request": {"tableFallbackNeeded": true}, "estimate": {"tableFallbackNeeded": true}, "estimate_breakup": {"tableFallbackNeeded": true}, "quote": {"tableFallbackNeeded": true}, "quote_breakup": {"tableFallbackNeeded": true}, "special_zone_quote": {"tableFallbackNeeded": true}, "driver_offer": {"tableFallbackNeeded": true}, "fare_breakup": {"tableFallbackNeeded": true}, "refund_request": {"tableFallbackNeeded": true}, "payment_order": {"tableFallbackNeeded": true}, "payment_transaction": {"tableFallbackNeeded": true}, "purchased_pass_payment": {"tableFallbackNeeded": true}, "frfs_search": {"tableFallbackNeeded": true}, "frfs_quote": {"tableFallbackNeeded": true}, "frfs_quote_category": {"tableFallbackNeeded": true}, "frfs_ticket_booking": {"tableFallbackNeeded": true}, "frfs_ticket_booking_payment": {"tableFallbackNeeded": true}, "frfs_ticket_booking_payment_category": {"tableFallbackNeeded": true}, "frfs_ticket": {"tableFallbackNeeded": true}, "journey": {"tableFallbackNeeded": true}, "journey_leg": {"tableFallbackNeeded": true}, "journey_leg_mapping": {"tableFallbackNeeded": true}, "route_details": {"tableFallbackNeeded": true}, "finance_ledger_entry": {"tableFallbackNeeded": true}, "finance_invoice": {"tableFallbackNeeded": true}, "finance_account": {"tableFallbackNeeded": true}, "finance_invoice_ledger_link": {"tableFallbackNeeded": true}, "person_flow_status": {"tableCloudCodePriority": false, "tableFallbackNeeded": true}}'::jsonb AS map) n,
         LATERAL jsonb_object_keys(o.map || n.map) AS t(key)
  ))
)::text
WHERE id = 'kv_configs';

INSERT INTO atlas_driver_offer_bpp.system_configs (id, config_value)
VALUES ('kv_cloud_configs', '{"kvCloudFallbackClouds": ["AWS", "GCP"], "kvMultiCloudReadClouds": ["AWS", "GCP"], "kvCloudDigitReadClouds": ["AWS", "GCP"]}')
ON CONFLICT (id) DO UPDATE SET config_value = (
  system_configs.config_value::jsonb || (
    SELECT jsonb_object_agg(k.key, (
      SELECT jsonb_agg(DISTINCT e.val)
      FROM jsonb_array_elements_text(COALESCE(system_configs.config_value::jsonb -> k.key, '[]'::jsonb) || (n.v -> k.key)) AS e(val)
    ))
    FROM (SELECT EXCLUDED.config_value::jsonb AS v) n, LATERAL jsonb_object_keys(n.v) AS k(key)
  )
)::text;

UPDATE atlas_driver_offer_bpp.system_configs
SET config_value = (
  config_value::jsonb || jsonb_build_object('kvEnabledTablesWithCondition', (
    SELECT jsonb_object_agg(t.key, COALESCE(o.map -> t.key, '{}'::jsonb) || COALESCE(n.map -> t.key, '{}'::jsonb))
    FROM (SELECT COALESCE(config_value::jsonb -> 'kvEnabledTablesWithCondition', '{}'::jsonb) AS map) o,
         (SELECT '{"booking": {"tableFallbackNeeded": true}, "booking_cancellation_reason": {"tableFallbackNeeded": true}, "booking_location": {"tableFallbackNeeded": true}, "booking_update_request": {"tableFallbackNeeded": true}, "cancellation_charges": {"tableFallbackNeeded": true}, "estimate": {"tableFallbackNeeded": true}, "estimate_breakup": {"tableFallbackNeeded": true}, "fare_breakup": {"tableFallbackNeeded": true}, "fare_parameters": {"tableFallbackNeeded": true}, "fare_parameters_ambulance_details": {"tableFallbackNeeded": true}, "fare_parameters_inter_city_details": {"tableFallbackNeeded": true}, "fare_parameters_progressive_details": {"tableFallbackNeeded": true}, "fare_parameters_rental_details": {"tableFallbackNeeded": true}, "fare_parameters_slab_details": {"tableFallbackNeeded": true}, "driver_quote": {"tableFallbackNeeded": true}, "quote": {"tableFallbackNeeded": true}, "quote_special_zone": {"tableFallbackNeeded": true}, "search_request": {"tableFallbackNeeded": true}, "search_request_for_driver": {"tableFallbackNeeded": true}, "search_try": {"tableFallbackNeeded": true}, "ride": {"tableFallbackNeeded": true}, "ride_details": {"tableFallbackNeeded": true}, "rider_details": {"tableFallbackNeeded": true}, "payment_order": {"tableFallbackNeeded": true}, "payment_order_offer": {"tableFallbackNeeded": true}, "payment_order_split": {"tableFallbackNeeded": true}, "payment_transaction": {"tableFallbackNeeded": true}, "refunds": {"tableFallbackNeeded": true}, "subscription_transaction": {"tableFallbackNeeded": true}, "coin_history": {"tableFallbackNeeded": true}, "trip_transaction": {"tableFallbackNeeded": true}, "special_zone_queue_request": {"tableFallbackNeeded": true}, "feedback": {"tableFallbackNeeded": true}, "rating": {"tableFallbackNeeded": true}, "call_feedback": {"tableFallbackNeeded": true}, "finance_ledger_entry": {"tableFallbackNeeded": true}, "finance_invoice": {"tableFallbackNeeded": true}, "finance_audit_entry": {"tableFallbackNeeded": true}, "finance_account": {"tableFallbackNeeded": true}, "finance_invoice_ledger_link": {"tableFallbackNeeded": true}, "driver_information": {"tableCloudCodePriority": false, "tableFallbackNeeded": true}, "driver_stats": {"tableCloudCodePriority": false, "tableFallbackNeeded": true}}'::jsonb AS map) n,
         LATERAL jsonb_object_keys(o.map || n.map) AS t(key)
  ))
)::text
WHERE id = 'kv_configs';
