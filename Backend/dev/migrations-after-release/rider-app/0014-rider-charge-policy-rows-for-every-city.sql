-- Every city gets an explicit rider_charge_policy row for each purpose the code has a default for, so
-- ops see and edit the effective policy in Config Pilot instead of reading code defaults. Each row is
-- the exact default SharedLogic.RiderPayment.Policy.defaultPolicy produces, taking the value a city's
-- rider_config carried where one exists, so no city changes behaviour. Rows 0013 already created
-- (cities with non-default rider_config knobs) are left alone: every INSERT is guarded by NOT EXISTS
-- on the row's dimensions.
--
-- Rows written here, per merchant_operating_city:
--   BookingDeposit   is_scheduled = true          wallet, before confirm, pay-now sheet, 1200 s / 600 s,
--                                                  30 min order, unspent top-up refunded
--   CancellationFee  (no dimension)               on the event, settled 60 s later (or the city's
--                                                  cancellation_payment_delay), captured now for rider and
--                                                  driver cancels unless the city said otherwise, the platform
--                                                  collects when the BPP sends no mode only if the city had
--                                                  settle_cancellation_fee_before_next_ride
--   Tip              (no dimension)               on the event, settled at once, card
--   RideFare         payment_instrument=BoothOnline booth rider prepays the platform's slice before confirm
--                                                  on the terminal, 300 s / 600 s, unspent money refunded
--
-- NOT written here: a RideFare row without an instrument. Its funding_mode left NULL is how a city says
-- "the rider's instrument decides and the Beckn payment terms follow it" (Policy.instrumentDecidesFunding),
-- which is the old enable_online_payment_ride = true behaviour; a NULL row for every city would switch
-- that on everywhere. Cities that had the flag already got their row in 0013; the rest keep the code
-- default (platform payment terms whatever the instrument) by having no row.
--
-- A deposit is only ever taken on scheduled rides, so the non-scheduled case needs no row: with no
-- matching row the default policy is disabled for is_scheduled = false.

-- BookingDeposit, scheduled rides
INSERT INTO atlas_app.rider_charge_policy
  (id, merchant_id, merchant_operating_city_id, purpose, vehicle_category, is_scheduled, payment_instrument, enabled,
   funding_mode, timing, shortfall, driver_cancel_shortfall, top_up_shape, grace_seconds, hold_grace_seconds,
   settle_delay_sec, order_expiry_minutes, auto_refund_unspent_top_up, refunds_enabled, created_at, updated_at)
SELECT
  md5(random()::text || clock_timestamp()::text || moc.id || 'BookingDeposit'),
  moc.merchant_id, moc.id, 'BookingDeposit', NULL, true, NULL, true,
  'ViaWallet', 'BeforeConfirm', 'TopUpBeforeHold', NULL, 'PayNowOrder', 1200, 600,
  NULL, 30, true, false, now(), now()
FROM atlas_app.merchant_operating_city moc
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_app.rider_charge_policy p
  WHERE p.merchant_operating_city_id = moc.id AND p.purpose = 'BookingDeposit'
    AND p.vehicle_category IS NULL AND p.is_scheduled = true AND p.payment_instrument IS NULL
);

-- CancellationFee, from the city's old knobs where it had them
INSERT INTO atlas_app.rider_charge_policy
  (id, merchant_id, merchant_operating_city_id, purpose, vehicle_category, is_scheduled, payment_instrument, enabled,
   funding_mode, timing, shortfall, driver_cancel_shortfall, top_up_shape, grace_seconds, hold_grace_seconds,
   settle_delay_sec, order_expiry_minutes, auto_refund_unspent_top_up, refunds_enabled, created_at, updated_at)
SELECT
  md5(random()::text || clock_timestamp()::text || moc.id || 'CancellationFee'),
  moc.merchant_id, moc.id, 'CancellationFee', NULL, NULL, NULL,
  COALESCE(rc.settle_cancellation_fee_before_next_ride, false),
  NULL, 'OnEvent',
  CASE WHEN COALESCE(rc.immediate_capture_rider_cancellation_fee, true) THEN 'TopUpAlongsideHold' ELSE 'AllowNegative' END,
  CASE WHEN COALESCE(rc.immediate_capture_driver_cancellation_fee, true) THEN 'TopUpAlongsideHold' ELSE 'AllowNegative' END,
  'CardIntent', NULL, NULL,
  COALESCE(rc.cancellation_payment_delay, 60), 30, false,
  COALESCE(rc.enable_payment_refunds, false), now(), now()
FROM atlas_app.merchant_operating_city moc
LEFT JOIN atlas_app.rider_config rc ON rc.merchant_operating_city_id = moc.id
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_app.rider_charge_policy p
  WHERE p.merchant_operating_city_id = moc.id AND p.purpose = 'CancellationFee'
    AND p.vehicle_category IS NULL AND p.is_scheduled IS NULL AND p.payment_instrument IS NULL
);

-- Tip
INSERT INTO atlas_app.rider_charge_policy
  (id, merchant_id, merchant_operating_city_id, purpose, vehicle_category, is_scheduled, payment_instrument, enabled,
   funding_mode, timing, shortfall, driver_cancel_shortfall, top_up_shape, grace_seconds, hold_grace_seconds,
   settle_delay_sec, order_expiry_minutes, auto_refund_unspent_top_up, refunds_enabled, created_at, updated_at)
SELECT
  md5(random()::text || clock_timestamp()::text || moc.id || 'Tip'),
  moc.merchant_id, moc.id, 'Tip', NULL, NULL, NULL, true,
  NULL, 'OnEvent', 'TopUpAlongsideHold', NULL, 'CardIntent', NULL, NULL,
  0, 30, false, false, now(), now()
FROM atlas_app.merchant_operating_city moc
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_app.rider_charge_policy p
  WHERE p.merchant_operating_city_id = moc.id AND p.purpose = 'Tip'
    AND p.vehicle_category IS NULL AND p.is_scheduled IS NULL AND p.payment_instrument IS NULL
);

-- RideFare for a booth-paid ride: the platform's slice prepaid on the Paytm EDC terminal before confirm
INSERT INTO atlas_app.rider_charge_policy
  (id, merchant_id, merchant_operating_city_id, purpose, vehicle_category, is_scheduled, payment_instrument, enabled,
   funding_mode, timing, shortfall, driver_cancel_shortfall, top_up_shape, grace_seconds, hold_grace_seconds,
   settle_delay_sec, order_expiry_minutes, auto_refund_unspent_top_up, refunds_enabled, created_at, updated_at)
SELECT
  md5(random()::text || clock_timestamp()::text || moc.id || 'RideFare-BoothOnline'),
  moc.merchant_id, moc.id, 'RideFare', NULL, NULL, 'BoothOnline', true,
  'ViaWallet', 'BeforeConfirm', 'TopUpBeforeHold', NULL, 'PayNowOrder', 300, 600,
  NULL, 30, true, false, now(), now()
FROM atlas_app.merchant_operating_city moc
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_app.rider_charge_policy p
  WHERE p.merchant_operating_city_id = moc.id AND p.purpose = 'RideFare'
    AND p.vehicle_category IS NULL AND p.is_scheduled IS NULL AND p.payment_instrument = 'BoothOnline'
);
