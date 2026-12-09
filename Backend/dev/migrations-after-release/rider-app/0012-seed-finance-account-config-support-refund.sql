-- Support refunds (phase 1): what the company owes a customer for a refund approved in
-- Control Center sits in a (Liability, RIDER, sub_ledger 'SUPPORT_REFUND') account. Finance
-- pays it by hand and records the UTR; nothing may pay it out automatically.
--
-- The config ladder (Lib.Finance.AccountConfig.resolveRow) lets a row with NULL sub_ledger
-- match every sub-ledger, and scores exact city 4 + counterparty 2 + sub-ledger 1. The rider
-- wallet rows (0006) are (Liability, RIDER, NULL) with transfer_out_enabled = true: a
-- merchant-wide one (score 2) and per-city ones (score 6). So this class needs
--   * a merchant-wide '*' row (score 3) — beats the merchant-wide wallet row; and
--   * a row per existing city (score 7) — beats the per-city wallet rows.
-- Both keep every transfer off. A city added later is covered by the '*' row only until it
-- gets its own wallet row (score 6, which wins): give it a SUPPORT_REFUND row too, by running
-- this seed again (it skips rows that exist). Nothing in support refunds calls a transfer, so
-- these rows are a second guard, not the only one.
-- allow_negative_balance = false makes a "paid" entry that would drive the payable below zero
-- fail instead.
-- The kernel caches config per merchant; rows are picked up when that cache expires.

INSERT INTO atlas_app.finance_account_config
  (id, merchant_id, merchant_operating_city_id, account_type, counterparty_type, sub_ledger,
   allow_negative_balance, min_retained_balance, redeemable_cutoff,
   transfer_out_enabled, instant_transfer_out_enabled, min_transfer_out_amount,
   max_transfer_out_per_day, transfer_out_fee, transfer_in_enabled, auto_transfer_out,
   created_at, updated_at)
SELECT
  md5(random()::text || clock_timestamp()::text || m.id),
  m.id,
  '*',
  'Liability',
  'RIDER',
  'SUPPORT_REFUND',
  false,
  0,
  NULL,
  false,
  false,
  0,
  NULL,
  NULL,
  false,
  NULL,
  now(),
  now()
FROM atlas_app.merchant m
WHERE NOT EXISTS (
  SELECT 1
  FROM atlas_app.finance_account_config fac
  WHERE fac.merchant_id = m.id
    AND fac.merchant_operating_city_id = '*'
    AND fac.account_type = 'Liability'
    AND fac.counterparty_type = 'RIDER'
    AND fac.sub_ledger = 'SUPPORT_REFUND'
);

INSERT INTO atlas_app.finance_account_config
  (id, merchant_id, merchant_operating_city_id, account_type, counterparty_type, sub_ledger,
   allow_negative_balance, min_retained_balance, redeemable_cutoff,
   transfer_out_enabled, instant_transfer_out_enabled, min_transfer_out_amount,
   max_transfer_out_per_day, transfer_out_fee, transfer_in_enabled, auto_transfer_out,
   created_at, updated_at)
SELECT
  md5(random()::text || clock_timestamp()::text || moc.id),
  moc.merchant_id,
  moc.id,
  'Liability',
  'RIDER',
  'SUPPORT_REFUND',
  false,
  0,
  NULL,
  false,
  false,
  0,
  NULL,
  NULL,
  false,
  NULL,
  now(),
  now()
FROM atlas_app.merchant_operating_city moc
WHERE NOT EXISTS (
  SELECT 1
  FROM atlas_app.finance_account_config fac
  WHERE fac.merchant_operating_city_id = moc.id
    AND fac.account_type = 'Liability'
    AND fac.counterparty_type = 'RIDER'
    AND fac.sub_ledger = 'SUPPORT_REFUND'
);
