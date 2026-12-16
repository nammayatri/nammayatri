-- Per-city rider Charge policy (SharedLogic.RiderPayment.Policy), managed through Config Pilot
-- (ConfigType RiderChargePolicy). The table itself is created by the generated read-only migration
-- (dev/migrations-read-only/rider-app/rider_charge_policy.sql).
--
-- Every payment knob a city used to carry on rider_config moves into a row here, with its value,
-- so no city changes behaviour:
--   execute_payment_delay                   -> RideFare.settle_delay_sec
--   enable_online_payment_ride              -> RideFare.funding_mode left open (the rider's instrument decides)
--   enable_payment_refunds                  -> RideFare.refunds_enabled and CancellationFee.refunds_enabled
--   cancellation_payment_delay              -> CancellationFee.settle_delay_sec
--   settle_cancellation_fee_before_next_ride -> CancellationFee.enabled (the platform collects when the BPP sends no mode)
--   immediate_capture_rider_cancellation_fee -> CancellationFee.shortfall (TopUpAlongsideHold / AllowNegative)
--   immediate_capture_driver_cancellation_fee -> CancellationFee.driver_cancel_shortfall
-- A city with every knob at its default gets no row: the code defaults reproduce the old behaviour
-- (fare settled after 60 s, payment terms always sent, no refund requests, cancellation fee settled
-- after 60 s and captured now, not platform-collected when the BPP leaves the mode open).
-- Whether dues block the next ride is not a charge policy but the rider wallet class's own setting,
-- finance_account_config.enforce_min_balance (the rider wallet's minimum is zero); it was always on.
-- dues_excluded_payment_purposes and valid_cancellation_reason_codes_for_immediate_charge had no
-- reader left and are dropped without replacement.
--
-- The rider_config columns stay until the release after this one (the running binary still reads
-- them during a rolling deploy); drop them then.

INSERT INTO atlas_app.rider_charge_policy
  (id, merchant_id, merchant_operating_city_id, purpose, vehicle_category, is_scheduled, payment_instrument, enabled,
   funding_mode, timing, shortfall, driver_cancel_shortfall, top_up_shape, grace_seconds, hold_grace_seconds,
   settle_delay_sec, order_expiry_minutes, auto_refund_unspent_top_up,
   refunds_enabled, created_at, updated_at)
SELECT
  md5(random()::text || clock_timestamp()::text || rc.merchant_operating_city_id || 'RideFare'),
  moc.merchant_id,
  rc.merchant_operating_city_id,
  'RideFare',
  NULL,
  NULL,
  NULL,
  true,
  NULL,
  'AtAssign',
  'TopUpAlongsideHold',
  NULL,
  NULL,
  NULL,
  NULL,
  rc.execute_payment_delay,
  NULL,
  false,
  COALESCE(rc.enable_payment_refunds, false),
  now(),
  now()
FROM atlas_app.rider_config rc
JOIN atlas_app.merchant_operating_city moc ON moc.id = rc.merchant_operating_city_id
WHERE ((rc.execute_payment_delay IS NOT NULL AND rc.execute_payment_delay <> 60)
   OR rc.enable_online_payment_ride = true
   OR rc.enable_payment_refunds = true)
  -- re-runnable: the migration runner may apply this file again on a rebuilt local stack
  AND NOT EXISTS (
    SELECT 1 FROM atlas_app.rider_charge_policy p
    WHERE p.merchant_operating_city_id = rc.merchant_operating_city_id AND p.purpose = 'RideFare'
      AND p.vehicle_category IS NULL AND p.is_scheduled IS NULL AND p.payment_instrument IS NULL
  );

INSERT INTO atlas_app.rider_charge_policy
  (id, merchant_id, merchant_operating_city_id, purpose, vehicle_category, is_scheduled, payment_instrument, enabled,
   funding_mode, timing, shortfall, driver_cancel_shortfall, top_up_shape, grace_seconds, hold_grace_seconds,
   settle_delay_sec, order_expiry_minutes, auto_refund_unspent_top_up,
   refunds_enabled, created_at, updated_at)
SELECT
  md5(random()::text || clock_timestamp()::text || rc.merchant_operating_city_id || 'CancellationFee'),
  moc.merchant_id,
  rc.merchant_operating_city_id,
  'CancellationFee',
  NULL,
  NULL,
  NULL,
  COALESCE(rc.settle_cancellation_fee_before_next_ride, false),
  NULL,
  'OnEvent',
  CASE WHEN COALESCE(rc.immediate_capture_rider_cancellation_fee, true) THEN 'TopUpAlongsideHold' ELSE 'AllowNegative' END,
  CASE WHEN COALESCE(rc.immediate_capture_driver_cancellation_fee, true) THEN 'TopUpAlongsideHold' ELSE 'AllowNegative' END,
  NULL,
  NULL,
  NULL,
  rc.cancellation_payment_delay,
  NULL,
  false,
  COALESCE(rc.enable_payment_refunds, false),
  now(),
  now()
FROM atlas_app.rider_config rc
JOIN atlas_app.merchant_operating_city moc ON moc.id = rc.merchant_operating_city_id
WHERE ((rc.cancellation_payment_delay IS NOT NULL AND rc.cancellation_payment_delay <> 60)
   OR rc.settle_cancellation_fee_before_next_ride = true
   OR rc.immediate_capture_rider_cancellation_fee = false
   OR rc.immediate_capture_driver_cancellation_fee = false
   OR rc.enable_payment_refunds = true)
  AND NOT EXISTS (
    SELECT 1 FROM atlas_app.rider_charge_policy p
    WHERE p.merchant_operating_city_id = rc.merchant_operating_city_id AND p.purpose = 'CancellationFee'
      AND p.vehicle_category IS NULL AND p.is_scheduled IS NULL AND p.payment_instrument IS NULL
  );

-- Dues block the next ride: the rider wallet class enforces its (zero) minimum, as the code did before.
UPDATE atlas_app.finance_account_config
SET enforce_min_balance = true,
    updated_at = now()
WHERE account_type = 'Liability'
  AND counterparty_type = 'RIDER'
  AND sub_ledger IS NULL
  AND enforce_min_balance IS DISTINCT FROM true;
