-- Remove the Juspay loyalty wallet integration (rider-side points wallet).
--
-- The code that read these tables and the JuspayWallet_Juspay service config
-- is gone: Lib.Payment.Wallet.*, the person_wallet / wallet_reward_posting /
-- wallet / wallet_payments / wallet_history tables, the /payment/wallet/*
-- and /wallet/loyaltyInfo endpoints, and the JuspayWalletService
-- MerchantServiceConfig constructor. Finance-kernel wallets (finance_account
-- rows, ledger entries, booking deposits, cashback) are unaffected.
--
-- Idempotent. Drops only tables/rows that belong to the removed feature.

DO $$
DECLARE
  r RECORD;
BEGIN
  FOR r IN
    SELECT DISTINCT schemaname
    FROM pg_tables
    WHERE schemaname IN ('atlas_app', 'atlas_driver_offer_bpp')
  LOOP
    EXECUTE format('DROP TABLE IF EXISTS %I.wallet_history', r.schemaname);
    EXECUTE format('DROP TABLE IF EXISTS %I.wallet_payments', r.schemaname);
    EXECUTE format('DROP TABLE IF EXISTS %I.wallet', r.schemaname);
    EXECUTE format('DROP TABLE IF EXISTS %I.wallet_reward_posting', r.schemaname);
    EXECUTE format('DROP TABLE IF EXISTS %I.person_wallet', r.schemaname);

    -- Service-config rows the removed ServiceName parser can no longer read.
    -- (rider schema spelled it JuspayWallet_<svc>, driver schema JuspayWalletService_<svc>)
    EXECUTE format(
      $f$DELETE FROM %I.merchant_service_config
         WHERE service_name LIKE 'JuspayWallet_%%' OR service_name LIKE 'JuspayWalletService_%%'$f$,
      r.schemaname);
  END LOOP;
END $$;
