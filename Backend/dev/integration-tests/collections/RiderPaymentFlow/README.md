# RiderPaymentFlow collections

Rider wallet flows of `SharedLogic/RiderPayment` that no other suite reaches. Helsinki (Stripe) environment;
each collection onboards its own driver and rider and is API-only (no DB or Redis access).

| # | covers |
|---|---|
| 01 | dues after a declined capture: the fare settles into a negative wallet balance, select is blocked, `clearDues` on a working card clears it, the ride flips to paid |
| 02 | Bangalore cash terms (pinned to `NY_Bangalore`): a ride with no card and no wallet funding leaves the driver collecting the whole fare in cash, nothing settled online, no dues, nothing refundable online, `clearDues` rejected |

## 01-DuesAfterCaptureFailure

The rider's default card is the Stripe mock's `pm_card_captureFail` (authorizes, declines on capture). The
ride is held at assign and authorized on the card; the settle after ride end (the city's `settleDelay`,
60 s in prod, 5 s locally via feature migration 0106, run by the `RiderChargeDeadline` job) captures, is declined, and settles the holds anyway.
The wallet goes negative by the fare and that negative balance is the rider's dues; nothing else records
a due.

Asserted in order:

1. `rideBooking/list`: ride `paymentStatus = Failed` (polled; lands in ~15 s locally, 45 s guard).
2. `payment/getDueAmount`: `totalDueAmount > 0`, the ride is itemised, `rideFareDue > 0`.
3. A fresh search's `select2` is rejected with 400 and the message names the dues (the rider wallet
   class enforces its minimum: `finance_account_config.enforce_min_balance`).
4. `payment/methods/pm_card_visa/makeDefault`, then `payment/clearDues` returns `SUCCESS` with
   `amountCleared` equal to the due and the ride in `ridesCleared`.
5. `getDueAmount` reads zero; the ride's `paymentStatus` is `Completed`.
6. A new search's `select2` (no auto-assign) succeeds; the search is cancelled so no driver is pulled in.

Run: `./run-tests.sh rider-payment BF_Helsinki 01-DuesAfterCaptureFailure` (or from the test dashboard).

## 02-BangaloreCashTerms

The unification routes every rider charge through `SharedLogic/RiderPayment`, and select / init / confirm
are shared by every city. This suite is the regression guard for the cities that pay in cash: a Bangalore
auto ride booked with no payment method must look exactly as before the change.

Asserted in order:

1. The booking carries no pay-now link, no card, no instrument other than Cash; the ride is not an online payment.
2. After the ride ends, the driver's `ride/{id}?financeData=true` shows `amountToCollectInCash` equal to the
   final fare and nothing in `amountToBeSettledOnline`.
3. `payment/getDueAmount` is zero with no rides listed; `payment/{rideId}/fareBreakup` has nothing refundable
   online; `payment/clearDues` is rejected with 400.

Pinned to one city with the `_suite_env` collection variable: `run-tests.sh rider-payment` skips it under
the Helsinki environment and runs it only under `Local_NY_Bangalore.postman_environment.json`.

Run: `./run-tests.sh rider-payment NY_Bangalore 02-BangaloreCashTerms`. Needs the master or prod config bundle
imported: the prod_international bundle has no Bangalore fare or dispatch config, so the search returns no estimates there.

## Not covered here (follow-ups)

- **Booth prepay (Paytm EDC).** Needs a dashboard-agent booking (`rideBooking/...` dashboard routes with
  `paymentInstrument=BoothOnline`), an `edcMachine/assign` mapping for the dashboard user, and a
  `BoothOnline` row in the city's `merchant_payment_method`; none of the local cities carry the last two.
  The Paytm mock answers every call `SUCCESS`, so once the setup exists the prepaid Charge should land on
  the first status poll.
- **Tip after the fare settled** (the tip as its own Charge, captured at once).
- **A top-up landing after cancel** (refund to source through the webhook's terminal-booking path).
