# BookingDepositFlow collections

The booking deposit (`SharedLogic/RiderPayment/BeforeConfirm`, purpose `BookingDeposit`) on a scheduled
ride. Bangalore (Juspay) environment: the deposit's pay-now order is a Juspay order under the
`DepositPayment_Juspay` service configuration, paid through the mock server.

## Why a rental

The deposit reaches the BAP only on an **on_search quote**: the BPP puts the fare policy's
`BOOKING_DEPOSIT` conditional charge in the quote's tags, and `rideSearch/quotes/{quoteId}/confirm`
takes `supportsBookingDeposit=true`. Estimate-based products (one-way dynamic offers) go through
select, and the on_select quote carries no deposit (`Domain.Action.Beckn.OnSelect` builds it with
`bookingDeposit = Nothing`; the estimate row has no deposit column), so a deposit can never be planned
on them. Rentals are quote-based, so the test uses a scheduled rental (start in two hours).

## 01-ScheduledRentalDeposit

Setup (snapshotted first, restored last):

- `farePolicyV2/bulkReplace` adds a `BOOKING_DEPOSIT` conditional charge (50) to the city's rental
  fare policies.
- `configPilot/MerchantServiceConfig/createRow` clones the city's `Payment_Juspay` service config under
  `DepositPaymentServiceConfig` if the city has none (a deposit top-up is minted under
  `DepositPaymentService Juspay`, see `Tools.Payment`). This row is left in place.

Flow and assertions:

1. Scheduled rental search, quote, confirm with `supportsBookingDeposit=true`: `bookingDepositAmount = 50`,
   `bookingFeePending = true`.
2. `bookingDeposit/{id}/status` is `PAYABLE`; `paymentIntent` issues the Juspay order.
3. The Juspay mock is overridden to `CHARGED` for the order; the status call syncs it, credits the
   wallet, holds the deposit and sends the withheld confirm: status `COVERED`, booking no longer `NEW`,
   `bookingDeposit.status = COVERED` on the booking.
4. The driver accepts the scheduled booking, starts and ends the ride.
5. On completion the deposit is unwound: `bookingDeposit.status` is `REFUND_IN_PROGRESS`, `REFUNDED` or
   `RETURNED_TO_WALLET`, never `FORFEITED`.

Run: `./run-tests.sh booking-deposit`.

## Prerequisites on the local stack

- The rider wallet class row for the city with `transfer_in_enabled = true` (migration 0015): a deposit
  order is a kernel INBOUND transfer and is refused without it.
- The driver-app `scheduledRideConfig` lead-time window must admit a ride two hours out.

## Follow-ups

- Forfeit: a fee-bearing cancellation of a scheduled ride keeps the deposit (`Deposit.forfeit`) and nets
  it off the fee. Needs the CF1 cancellation-dues seeding on top of this flow.
- Rider cancel before the confirm: the deposit is returned to source through `Charge.unwind`.
