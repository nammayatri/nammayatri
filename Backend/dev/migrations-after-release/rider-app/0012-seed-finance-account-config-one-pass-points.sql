-- One Pass: the class config for a pass term's points purse (RideCredit, RIDER).
--
-- This row is load-bearing, not tuning. The kernel's defaultAccountConfig sets
-- allow_negative_balance = TRUE (deliberately, as its own comment says, because that is its
-- historical behaviour), so WITHOUT this row a One Pass purse inherits an overdraft and a rider can
-- redeem tickets past a zero balance. holdForBooking's available check is the primary gate, but this
-- row is what makes the kernel refuse a settle or an adjustment that would cross zero.
--
-- sub_ledger is NULL on purpose: a purse's sub_ledger is its purchased_pass_payment id, and
-- resolveRow treats a NULL sub_ledger as a wildcard, so this one merchant-wide row covers every term
-- of every rider. A per-city row would still beat it in the resolution ladder if a city ever needs
-- different limits.
--
-- transfer_out_enabled stays FALSE: points buy tickets, they are never paid out as cash. Leaving it
-- true would expose the purse to the cashback / payout transfer verbs.
--
-- points_conversion_rate stays NULL: points are denominated 1:1 in INR, so there is nothing to
-- convert. (The kernel field exists but is read by no logic today; relying on it would be relying on
-- a conversion that is not implemented.)
--
-- Idempotent: guarded by NOT EXISTS on the class key, so a re-run inserts nothing.

INSERT INTO atlas_app.finance_account_config
  (id, merchant_id, merchant_operating_city_id, account_type, counterparty_type, sub_ledger,
   allow_negative_balance, min_retained_balance, redeemable_cutoff,
   transfer_out_enabled, instant_transfer_out_enabled, min_transfer_out_amount,
   max_transfer_out_per_day, transfer_out_fee, transfer_in_enabled, auto_transfer_out,
   points_conversion_rate, subscription_from_balance, enforce_min_balance,
   created_at, updated_at)
SELECT
  md5(random()::text || clock_timestamp()::text || m.id),
  m.id,
  '*',
  'RideCredit',
  'RIDER',
  NULL,
  false, -- the whole point of this row
  0,     -- every granted point is spendable; nothing is retained
  NULL,  -- redeemable the instant they are granted, so no cutoff
  false, -- never payable out as cash
  false,
  0,
  NULL,
  NULL,
  false, -- a purse is funded by its own grant, not by an inbound transfer
  NULL,
  NULL,  -- 1:1 with INR
  false,
  false,
  now(),
  now()
FROM atlas_app.merchant m
WHERE NOT EXISTS (
  SELECT 1
  FROM atlas_app.finance_account_config fac
  WHERE fac.merchant_id = m.id
    AND fac.merchant_operating_city_id = '*'
    AND fac.account_type = 'RideCredit'
    AND fac.counterparty_type = 'RIDER'
    AND fac.sub_ledger IS NULL
);
