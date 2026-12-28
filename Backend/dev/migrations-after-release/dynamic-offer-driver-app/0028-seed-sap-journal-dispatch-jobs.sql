-- Seed SAP Journal Dispatch scheduler jobs (one per group, per merchant operating city).
--
-- Groups dispatchCategories by related business flow so each job processes its
-- related SAP JV entries in a single run:
--   Group 1 — Ride Revenue        (Entries 1, 2, 3, 4)
--   Group 2 — Payout Events       (Entries 5, 6, 7, 8)
--   Group 3 — TDS                 (Entries 9, 10)
--   Group 4 — Subscription        (Subscription Purchase + Ride/Expiry Revenue Recognition)
--   Group 5 — PG Settlement       (PG Order / Refund / Chargeback)
--
-- Runs are staggered in 15-minute slots starting 06:00 IST so the five groups
-- don't fire at the exact same instant. 06:00 IST = 00:30 UTC.

DO $$
DECLARE
  first_run_utc timestamp;
  window_start  timestamp;
  window_end    timestamp;
BEGIN
  first_run_utc := (
    CASE
      WHEN date_trunc('day', NOW() + interval '5 hours 30 minutes') + interval '6 hours'
           > NOW() + interval '5 hours 30 minutes'
      THEN date_trunc('day', NOW() + interval '5 hours 30 minutes') + interval '6 hours'
      ELSE date_trunc('day', NOW() + interval '5 hours 30 minutes') + interval '1 day 6 hours'
    END
  ) - interval '5 hours 30 minutes';
  window_start := first_run_utc - interval '1 day 6 hours';
  window_end   := window_start + interval '23 hours 59 minutes 59 seconds';

  -- ---------------------------------------------------------------------------
  -- Group 1 — Ride Revenue (06:00 IST / 00:30 UTC)
  -- ---------------------------------------------------------------------------
  INSERT INTO atlas_driver_offer_bpp.scheduler_job (
      id,
      job_type,
      job_data,
      shard_id,
      scheduled_at,
      created_at,
      updated_at,
      max_errors,
      curr_errors,
      status,
      parent_job_id,
      merchant_id,
      merchant_operating_city_id
  )
  SELECT
      t.job_id,
      'SAPJournalDispatch',
      json_build_object(
          'merchantId', t.merchant_id,
          'merchantOperatingCityId', t.moc_id,
          'scheduledTime', '06:00:00',
          'timeDiffFromUtc', 19800,
          'maxApiRetries', 3,
          'startTime', to_char(window_start, 'YYYY-MM-DD"T"HH24:MI:SS"Z"'),
          'endTime',   to_char(window_end,   'YYYY-MM-DD"T"HH24:MI:SS"Z"'),
          'scheduleNextJob', true,
          'dispatchCategories', json_build_array(
              'OnlineRideRevRecDispatch',
              'OfflineCashRideDispatch',
              'BuyerAppSettlementDispatch',
              'DriverEarningAccrualDispatch'
          )
      )::text,
      0,
      first_run_utc,
      NOW(),
      NOW(),
      5,
      0,
      'Pending',
      t.job_id,
      t.merchant_id,
      t.moc_id
  FROM (
      SELECT
          moc.id AS moc_id,
          moc.merchant_id,
          md5(random()::text || clock_timestamp()::text)::uuid AS job_id
      FROM atlas_driver_offer_bpp.merchant_operating_city moc
      WHERE moc.merchant_short_id = 'MSIL_PARTNER'
  ) t;

  -- ---------------------------------------------------------------------------
  -- Group 2 — Payout Events (06:15 IST / 00:45 UTC)
  -- ---------------------------------------------------------------------------
  INSERT INTO atlas_driver_offer_bpp.scheduler_job (
      id,
      job_type,
      job_data,
      shard_id,
      scheduled_at,
      created_at,
      updated_at,
      max_errors,
      curr_errors,
      status,
      parent_job_id,
      merchant_id,
      merchant_operating_city_id
  )
  SELECT
      t.job_id,
      'SAPJournalDispatch',
      json_build_object(
          'merchantId', t.merchant_id,
          'merchantOperatingCityId', t.moc_id,
          'scheduledTime', '06:15:00',
          'timeDiffFromUtc', 19800,
          'maxApiRetries', 3,
          'startTime', to_char(window_start, 'YYYY-MM-DD"T"HH24:MI:SS"Z"'),
          'endTime',   to_char(window_end,   'YYYY-MM-DD"T"HH24:MI:SS"Z"'),
          'scheduleNextJob', true,
          'dispatchCategories', json_build_array(
              'PayoutInitiatedDispatch',
              'PayoutSettledDispatch',
              'PayoutFailedDispatch',
              'PayoutReversedDispatch'
          )
      )::text,
      0,
      first_run_utc + interval '15 minutes',
      NOW(),
      NOW(),
      5,
      0,
      'Pending',
      t.job_id,
      t.merchant_id,
      t.moc_id
  FROM (
      SELECT
          moc.id AS moc_id,
          moc.merchant_id,
          md5(random()::text || clock_timestamp()::text)::uuid AS job_id
      FROM atlas_driver_offer_bpp.merchant_operating_city moc
      WHERE moc.merchant_short_id = 'MSIL_PARTNER'
  ) t;

  -- ---------------------------------------------------------------------------
  -- Group 3 — TDS (06:30 IST / 01:00 UTC)
  --   LedgerAdjustmentDispatch handles TDS Threshold Deduction (Entry 9).
  --   TdsReimbursementDispatch handles TDS Reimbursement to FO (Entry 10).
  -- ---------------------------------------------------------------------------
  INSERT INTO atlas_driver_offer_bpp.scheduler_job (
      id,
      job_type,
      job_data,
      shard_id,
      scheduled_at,
      created_at,
      updated_at,
      max_errors,
      curr_errors,
      status,
      parent_job_id,
      merchant_id,
      merchant_operating_city_id
  )
  SELECT
      t.job_id,
      'SAPJournalDispatch',
      json_build_object(
          'merchantId', t.merchant_id,
          'merchantOperatingCityId', t.moc_id,
          'scheduledTime', '06:30:00',
          'timeDiffFromUtc', 19800,
          'maxApiRetries', 3,
          'startTime', to_char(window_start, 'YYYY-MM-DD"T"HH24:MI:SS"Z"'),
          'endTime',   to_char(window_end,   'YYYY-MM-DD"T"HH24:MI:SS"Z"'),
          'scheduleNextJob', true,
          'dispatchCategories', json_build_array(
              'LedgerAdjustmentDispatch',
              'TdsReimbursementDispatch'
          )
      )::text,
      0,
      first_run_utc + interval '30 minutes',
      NOW(),
      NOW(),
      5,
      0,
      'Pending',
      t.job_id,
      t.merchant_id,
      t.moc_id
  FROM (
      SELECT
          moc.id AS moc_id,
          moc.merchant_id,
          md5(random()::text || clock_timestamp()::text)::uuid AS job_id
      FROM atlas_driver_offer_bpp.merchant_operating_city moc
      WHERE moc.merchant_short_id = 'MSIL_PARTNER'
  ) t;

  -- ---------------------------------------------------------------------------
  -- Group 4 — Subscription (06:45 IST / 01:15 UTC)
  -- ---------------------------------------------------------------------------
  INSERT INTO atlas_driver_offer_bpp.scheduler_job (
      id,
      job_type,
      job_data,
      shard_id,
      scheduled_at,
      created_at,
      updated_at,
      max_errors,
      curr_errors,
      status,
      parent_job_id,
      merchant_id,
      merchant_operating_city_id
  )
  SELECT
      t.job_id,
      'SAPJournalDispatch',
      json_build_object(
          'merchantId', t.merchant_id,
          'merchantOperatingCityId', t.moc_id,
          'scheduledTime', '06:45:00',
          'timeDiffFromUtc', 19800,
          'maxApiRetries', 3,
          'startTime', to_char(window_start, 'YYYY-MM-DD"T"HH24:MI:SS"Z"'),
          'endTime',   to_char(window_end,   'YYYY-MM-DD"T"HH24:MI:SS"Z"'),
          'scheduleNextJob', true,
          'dispatchCategories', json_build_array(
              'SubscriptionPurchaseDispatch',
              'SubscriptionRideRevenueDispatch',
              'SubscriptionExpiryRevenueDispatch'
          )
      )::text,
      0,
      first_run_utc + interval '45 minutes',
      NOW(),
      NOW(),
      5,
      0,
      'Pending',
      t.job_id,
      t.merchant_id,
      t.moc_id
  FROM (
      SELECT
          moc.id AS moc_id,
          moc.merchant_id,
          md5(random()::text || clock_timestamp()::text)::uuid AS job_id
      FROM atlas_driver_offer_bpp.merchant_operating_city moc
      WHERE moc.merchant_short_id = 'MSIL_PARTNER'
  ) t;

  -- ---------------------------------------------------------------------------
  -- Group 5 — PG Settlement (07:00 IST / 01:30 UTC)
  --   All three (Order / Refund / Chargeback) post Dr BANK_INCOMING / Cr PG_CLEARING;
  --   labels stay distinct so finance can drill down by line item.
  -- ---------------------------------------------------------------------------
  INSERT INTO atlas_driver_offer_bpp.scheduler_job (
      id,
      job_type,
      job_data,
      shard_id,
      scheduled_at,
      created_at,
      updated_at,
      max_errors,
      curr_errors,
      status,
      parent_job_id,
      merchant_id,
      merchant_operating_city_id
  )
  SELECT
      t.job_id,
      'SAPJournalDispatch',
      json_build_object(
          'merchantId', t.merchant_id,
          'merchantOperatingCityId', t.moc_id,
          'scheduledTime', '07:00:00',
          'timeDiffFromUtc', 19800,
          'maxApiRetries', 3,
          'startTime', to_char(window_start, 'YYYY-MM-DD"T"HH24:MI:SS"Z"'),
          'endTime',   to_char(window_end,   'YYYY-MM-DD"T"HH24:MI:SS"Z"'),
          'scheduleNextJob', true,
          'dispatchCategories', json_build_array(
              'PGOrderDispatch',
              'PGRefundDispatch',
              'PGChargebackDispatch'
          )
      )::text,
      0,
      first_run_utc + interval '60 minutes',
      NOW(),
      NOW(),
      5,
      0,
      'Pending',
      t.job_id,
      t.merchant_id,
      t.moc_id
  FROM (
      SELECT
          moc.id AS moc_id,
          moc.merchant_id,
          md5(random()::text || clock_timestamp()::text)::uuid AS job_id
      FROM atlas_driver_offer_bpp.merchant_operating_city moc
      WHERE moc.merchant_short_id = 'MSIL_PARTNER'
  ) t;
END $$;
