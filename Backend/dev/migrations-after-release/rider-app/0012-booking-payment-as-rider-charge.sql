-- booking_payment becomes the rider Charge row (SharedLogic.RiderPayment.Charge): one row per
-- (booking or ride, purpose) carrying the plan, the deadlines, the latest top-up order and a status.
-- Existing rows are booking-deposit payment attempts; they read as BookingDeposit Charges whose
-- orders are found through payment_order.domain_entity_id (the booking id), so nothing else moves.

ALTER TABLE atlas_app.booking_payment ADD COLUMN IF NOT EXISTS ride_id character varying(36);
ALTER TABLE atlas_app.booking_payment ADD COLUMN IF NOT EXISTS purpose text NOT NULL DEFAULT 'BookingDeposit';
ALTER TABLE atlas_app.booking_payment ADD COLUMN IF NOT EXISTS amount numeric(30,2);
ALTER TABLE atlas_app.booking_payment ADD COLUMN IF NOT EXISTS currency character varying(255);
ALTER TABLE atlas_app.booking_payment ADD COLUMN IF NOT EXISTS funding_mode text;
ALTER TABLE atlas_app.booking_payment ADD COLUMN IF NOT EXISTS timing text;
ALTER TABLE atlas_app.booking_payment ADD COLUMN IF NOT EXISTS charge_status text;
ALTER TABLE atlas_app.booking_payment ADD COLUMN IF NOT EXISTS expires_at timestamp with time zone;
ALTER TABLE atlas_app.booking_payment ADD COLUMN IF NOT EXISTS settle_at timestamp with time zone;

-- a wallet-covered Charge has no top-up order
ALTER TABLE atlas_app.booking_payment ALTER COLUMN payment_order_id DROP NOT NULL;

-- Legacy attempt rows: the deposit of their booking, funded through the wallet before confirm, with the
-- order's own status as the Charge's one-word status. Multiple attempt rows per booking stay; the newest
-- is the Charge (Storage.Queries.BookingPaymentExtra.findByBookingIdAndPurpose).
UPDATE atlas_app.booking_payment bp
SET amount = b.booking_deposit_amount,
    currency = 'INR',
    funding_mode = 'ViaWallet',
    timing = 'BeforeConfirm',
    charge_status = CASE bp.status
      WHEN 'SUCCESS' THEN 'CHARGE_HELD'
      WHEN 'PENDING' THEN 'CHARGE_HOLD_PENDING_FUNDS'
      WHEN 'FAILED' THEN 'CHARGE_HOLD_PENDING_FUNDS'
      WHEN 'REFUNDED' THEN 'CHARGE_REFUNDED'
      WHEN 'REFUND_PENDING' THEN 'CHARGE_REFUNDED'
      WHEN 'REFUND_INITIATED' THEN 'CHARGE_REFUNDED'
      WHEN 'REFUND_FAILED' THEN 'CHARGE_RELEASED'
      ELSE NULL
    END
FROM atlas_app.booking b
WHERE b.id = bp.booking_id
  AND bp.purpose = 'BookingDeposit'
  AND bp.charge_status IS NULL;

CREATE INDEX IF NOT EXISTS idx_booking_payment_ride_id ON atlas_app.booking_payment USING btree (ride_id);
