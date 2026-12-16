-- The rider wallet is the finance-kernel account class (Liability, RIDER) (SharedLogic.RiderPayment.Wallet).
-- Two of its class settings are now load-bearing for every city, not only the deposit cities that had
-- them:
--
--   transfer_in_enabled   a gateway top-up (a deposit or booth pay-now order, the fare's card intent)
--                         is a kernel INBOUND transfer; with the gate off the kernel refuses the row and
--                         SharedLogic.RiderPayment.TopUp.mintPayNowOrder returns "unavailable", so a
--                         deposit or booth booking in such a city can never be paid
--   transfer_out_enabled  a top-up sent back to source when its booking ends (a deposit returned, a
--                         booth prepayment of a cancelled booking) is a kernel OUTBOUND transfer on
--                         the refund rail (SharedLogic.RiderPayment.Charge.refundToSource); with the
--                         gate off the kernel refuses it and the money stays in the wallet
--   enforce_min_balance   a negative balance (dues) blocks the next ride (Wallet.duesBlock); 0013 set it
--                         on the rows that existed, this makes sure every city has a row at all
--
-- Cities with no (Liability, RIDER) row fell back to the kernel's in-code defaults (all off). One row
-- per city is created where missing, and the three flags are set on every rider class row. Nothing else
-- about the class is touched: a city that configured a payout fee, a cutoff or a retained minimum keeps it.

INSERT INTO atlas_app.finance_account_config
  (id, merchant_id, merchant_operating_city_id, account_type, counterparty_type, sub_ledger,
   allow_negative_balance, min_retained_balance, transfer_in_enabled, transfer_out_enabled,
   instant_transfer_out_enabled, min_transfer_out_amount, enforce_min_balance, created_at, updated_at)
SELECT
  md5(random()::text || clock_timestamp()::text || moc.id || 'Liability-RIDER'),
  moc.merchant_id, moc.id, 'Liability', 'RIDER', NULL,
  true, 0, true, true,
  false, 0, true, now(), now()
FROM atlas_app.merchant_operating_city moc
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_app.finance_account_config c
  WHERE c.merchant_operating_city_id = moc.id
    AND c.account_type = 'Liability' AND c.counterparty_type = 'RIDER' AND c.sub_ledger IS NULL
);

UPDATE atlas_app.finance_account_config
SET transfer_in_enabled = true,
    transfer_out_enabled = true,
    enforce_min_balance = true,
    updated_at = now()
WHERE account_type = 'Liability'
  AND counterparty_type = 'RIDER'
  AND sub_ledger IS NULL
  AND (transfer_in_enabled IS DISTINCT FROM true OR transfer_out_enabled IS DISTINCT FROM true OR enforce_min_balance IS DISTINCT FROM true);
