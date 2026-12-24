-- atlas_app.payment_order.amount was created as integer (1128-juspay-payments-integration), while
-- the payment library reads and writes it as HighPrecMoney and the driver schema has numeric(30,2).
-- Postgres rounded every stored order amount to whole units (a 6.20 EUR dues order read 6, a
-- 27.91 fare 28), so anything that trusted order.amount (wallet credits, refund caps, the
-- dashboard's transaction amount) was off by the rounding. Stripe itself was charged the exact
-- amount, so no money moved wrongly; only the stored copy was wrong.
ALTER TABLE atlas_app.payment_order ALTER COLUMN amount TYPE numeric(30,2);
