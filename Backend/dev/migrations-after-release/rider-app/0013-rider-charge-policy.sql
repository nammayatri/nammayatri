-- Per-city rider Charge policy (SharedLogic.RiderPayment.Policy), managed through Config Pilot
-- (ConfigType RiderChargePolicy). The table is created by the generated read-only migration
-- (dev/migrations-read-only/rider-app/rider_charge_policy.sql); no rows are seeded: a city with no
-- rows keeps the defaults that reproduce today's behaviour (wallet-first deposit before confirm,
-- card-authorized fare at assign settled after RiderConfig.executePaymentDelay, dues blocking select).
--
-- The rider wallet class already allows negative balances (finance_account_config seed 0006,
-- allow_negative_balance = true): a settled fare the wallet could not fund is the rider's dues.
SELECT 1;
