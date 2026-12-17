-- A rider Charge (the fare, the booking deposit, a cancellation fee, a tip) is a finance-kernel
-- INTERNAL transfer row on the rider's wallet account (Lib.Finance.Charge); its holds are ledger
-- entries and its top-ups payment orders. booking_payment never went live and has no readers left.
DROP TABLE IF EXISTS atlas_app.booking_payment;
