-- Support refunds: the approval rules of every city that charges in rupees, switched off. Ops turn a
-- city on (enabled) and change its rules in Config Pilot, SupportRefundConfig.
INSERT INTO atlas_app.support_refund_config
  (id, merchant_id, merchant_operating_city_id, enabled, bands,
   step_timer_hours, hold_threshold, held_max_days, created_at, updated_at)
SELECT
  md5(random()::text || clock_timestamp()::text || moc.id),
  moc.merchant_id,
  moc.id,
  false,
  '[
    {"band": "B1", "upTo": 300, "steps": ["TL"], "proofRequired": false, "raisedByOpsManager": false},
    {"band": "B2", "upTo": 1000, "steps": ["TL"], "proofRequired": true, "raisedByOpsManager": false},
    {"band": "B3", "upTo": 2500, "steps": ["TL", "OPS_OR_FINANCE"], "proofRequired": true, "raisedByOpsManager": false},
    {"band": "B4", "upTo": 10000, "steps": ["FINANCE_MANAGER"], "proofRequired": true, "raisedByOpsManager": true}
  ]'::json,
  72,
  300,
  30,
  now(),
  now()
FROM atlas_app.merchant_operating_city moc
WHERE moc.country = 'India'
  AND NOT EXISTS (
    SELECT 1
    FROM atlas_app.support_refund_config src
    WHERE src.merchant_operating_city_id = moc.id
  );
