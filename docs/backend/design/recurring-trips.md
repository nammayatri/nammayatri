# Recurring trips

A recurring trip is a rider's standing order for rides: from A to B at a time, on given days, for a while, under a
programme that approves and may pay. The corporate shuttle is the first programme; a school bus, a fixed commuter pool
and a daily private cab are the same order fulfilled differently. This doc is the model; `corporate-shuttle-as-rides.md`
is the shared-route spine it rides on.

## Nouns

| Noun | What it is | Table |
|---|---|---|
| Programme | who approves and may pay: a company, a school, nobody | `pass_organization` (generalised later) |
| Recurring trip | the standing order: rider, programme, days, window, status, versions | `recurring_trip` |
| Leg | one direction: origin, destination, depart-at, the rider's stop, the placement | `recurring_trip_leg` |
| Plan and term | what the rider pays for a period, and the bought period | `pass`, `purchased_pass` |
| Ride | one booking on one day | `search_request`, `quote`, `booking`, `ride` |

Places are `location` rows. Routes, stops and timetables are GIMS (feed `corp_<city>`); a route's vehicle is its GIMS
route tag.

## Lifecycle

1. **Request**: the rider submits legs, days and a vehicle preference. REQUESTED. A change while a version is approved is
   a new row with `replaces`; the approved one stays in force until the change is approved, which supersedes it.
2. **Approval**: ops (the programme) approve or reject with a note. APPROVED or REJECTED.
3. **Offer**: the planner places each leg: on a shared route, trip and stop (the corporate shuttle), with a vehicle tier.
   The placement is on the leg (`base*`, `ops*`); the rider's stop is `stopCode`, chosen in GIMS or planned.
4. **Commitment**: the rider accepts the offer, `committedAt` and `activeFrom`. Where the programme requires payment, they
   buy a plan from its catalogue (a pass term), paid from the wallet.
5. **Finalisation**: a session (one date, morning or evening) is finalised `finaliseBeforeSec` before its first shuttle
   leaves (the city's `corporateShuttleConfig`; the `FinaliseShuttleSessions` job), or earlier by ops from the control
   centre (`POST .../corporateShuttle/session/finalise`). Each leg of a committed trip whose rider rides that weekday, is
   not paused and is covered (or needs no cover) becomes a booking on its base leg of the GIMS routes: a seat on the run
   of its trip (`SharedLogic.CorporateShuttle.Trips`), CONFIRMED, entered at Beckn `init`; the rider is pushed their
   stop and time. Before finalisation a date has no rows: a change goes through the recurring trip. From here the
   booking is the unit of everything. A session whose first shuttle has left is never finalised.
6. **Day changes**: after finalisation the seat is a scheduled ride. Reschedule (to another trip of the session with a
   free seat), cancel and no-show are the day's booking rows, open until the rider boards; a cancel takes the seat alone,
   and the last seat on a run takes the run with it on the driver platform (`Trips.cancelSeatOrRun`). A run nobody drives
   is cancelled by the driver platform at departure (`CancelUnassignedScheduledBooking`), and its `on_cancel` cancels the
   seats. Pause and leave are on the trip. A rider who discontinues ends it (`DISCONTINUED`, their reason in `discontinueReason`).
7. **End**: `activeUntil`, or the programme ends it: ENDED. The rider discontinues: DISCONTINUED.

Who rides on a date is one rule (`enrolledOn`): approved, committed, riding that weekday, not paused, and covered or
not required.

## Where state lives

Facts are rows; Redis holds locks and caches. The trip rows of a session are where its riders ride (a reschedule and an
ops move both write the row); a form change clears the rider's open rows so the plan places them afresh. Ops' hand
placement is on the leg. Route edits are in GIMS. The fixed plan of a session is its confirmed rows, with Redis keeping
the plan object (shapes, metrics) while the session lives and rebuilding it from rows after.

## Modules

- `SharedLogic/RecurringTrip/Store.hs`: the generic read model (a rider's trip with its legs and places) and the writes:
  request, approve, reject, commit, pause, placements.
- `SharedLogic/CorporateShuttle/*`: the product. Planning (routes from legs), Sessions (finalise, runs; FR and DR kept unused),
  Trips (a date's seats), Config, TripRules, TripStops, Routes.
- `Domain/Action/UI/RecurringTrip.hs`: the rider's standing order, `/recurringTrip/*`: request or change (one POST; days,
  directions and the chosen stop are fields of the form), read (with the rider's `program`: the organisation of their
  verified work email, its hub and the prefix of its route codes), commit, pause, resume, and one ride action, reschedule
  (`/recurringTrip/ride/reschedule`, kept separate by decision). Nothing else is shuttle-specific on the rider side:
  - the rides are bookings: `rideBooking/list` and `rideBooking/{id}` show them with `sharedRun` (stop, trip, times,
    reschedule options; `Domain.Action.UI.Booking.withSharedRun`), `rideBooking/{id}/cancel` cancels a seat until the
    rider boards (`API.UI.Cancel`, `Sessions.cancelSeat`); no undo-cancel;
  - the programme's stops are its GTFS feed's: `GET /frfs/stations` with `platformType=CORPORATE` and a route code of the
    programme (the corporate feed is an `integrated_bpp_config` of platform type CORPORATE, so it never joins the public
    bus listings);
  - its plans and the subscription are passes: `multimodal/pass/availablePasses` lists a programme's plan (a pass with
    `passOrganizationId`) only to the programme's members, `pass/v2/{passId}/select` buys it with the stop as
    `sourceStopCode`, `pass/list` shows the term;
  - whether to show the shuttle entry is the app's to derive from the profile (work email verified) and the trip read.
  A rider's reschedule of a seat the driver platform holds ends the seat RESCHEDULED with a replacement booking, as a
  scheduled ride's reschedule does (`Seats.rescheduleSeat`); a seat not yet sent moves in place.
- Dashboard `RecurringTrip` (list, map, requests, review) and `CorporateShuttle` (routes, sessions, rides, manual runs,
  decisions).

## Phases

1. Tables, store, planner and materialiser on legs, `shuttle_interest` gone. Done (2026-12-18): `recurring_trip`,
   `recurring_trip_leg`, `SharedLogic/RecurringTrip/Store.hs`, `SharedLogic/CorporateShuttle/Riders.hs` (the shuttle's
   view of a rider: a leg per session), the engine moved from the dashboard module to
   `SharedLogic/CorporateShuttle/Sessions.hs`. Data migration `dev/migrations-after-release/rider-app/0018-recurring-trip.sql`.
2. Rider API over the store, versions as rows. Done: `/recurringTrip/*` (`Domain/Action/UI/RecurringTrip.hs`), the shuttle's
   own endpoints under `/shuttle/*` (`Domain/Action/UI/CorporateShuttle.hs`). A request identical to the trip in force
   withdraws the pending change (the app re-sends the approved trip before committing; a planner's stop left out, at the
   same place, counts as sent back). A different request replaces one waiting for
   ops (the old one is superseded, so ops can no longer review it); a first request is withdrawn by pausing it.
3. Dashboard split in two modules over the store. Done: `RecurringTrip` (list, map, requests, review by trip id) and
   `CorporateShuttle` (routes, sessions, rides, manual runs, decisions). The control centre and the consumer app were
   moved to the new contracts (control-center `shuttle-interest/api/recurringTrips.ts` adapts the legs back to the
   console's one-row-per-rider view).
4. The pass as a real plan. Done in part: a catalogue row (`pass`) carries its programme (`passOrganizationId`; the
   dashboard pass catalogue sets it), `GET /shuttle/plans` lists the company's plans, and `POST /shuttle/subscribe` buys
   one through the pass purchase everyone uses (`postMultimodalPassSelectUtil`: a payment order, Active once paid; the
   local stack's mock gateway with `isMockPayment`), the term's source stop being the stop subscribed for. The mock pass
   rows are gone. Left: paying a term from the rider wallet (a Charge today is anchored on a booking,
   `SharedLogic/RiderPayment/Charge.hs`; a term needs its own anchor), and the FRFS columns of `pass` / `purchased_pass`
   (`vehicleType`, `applicableVehicleServiceTiers`) made optional, which touches the FRFS pass flows.
5. PRIVATE fulfilment: a leg materialised as a scheduled ride instead of a seat. Not started. It needs a decision on how
   a ride is priced and accepted for the rider (a scheduled search on their behalf and an estimate taken without them,
   or a daily offer they accept), and who pays when the programme does not; the materialiser then lives beside
   `Trips.hs`, keyed by the programme's fulfilment mode.

## Tests

`cabal run rider-app:test:rider-app-test` (the store's pause and start rules, the ride card rules) and
`dev/integration-tests/run-tests.sh shuttle NY_Bangalore`, three suites against a running stack:

- `01-RecurringTripLifecycle`: request, review, change, withdrawal, pause, resume, the ops lists and a plan of the
  programme in the pass catalogue. Needs no GIMS.
- `02a-RoutesToGims`: the planner publishes the company's routes as the feed `corp_bangalore`; the runner seeds the zip
  into a local GIMS (`dev/integration-tests/shuttle-gims.sh`: the `gtfs_feed` CLI into GIMS's editor database, the
  feed switched to `data_source = 'db'`).
- `02b-SessionsAndRuns`: the base read from GIMS, the rider's stop and commitment, ops finalising the next weekday's
  morning, the rider's confirmed ride, and the run on the driver platform (the runner checks the driver platform holds a
  live run).

The local Bangalore prerequisites the stack's config bundle lacks are `dev/local-testing-data/corporate-shuttle-bangalore-setup.sql`.

## A dropped run keeps its key, not its booking

A run's key (`sharedRunKey`: route, trip, service date) is the driver platform's transaction id for the run and the
seats' fulfillment id on the rider platform (`Seats.runKey`); the run's booking and quote have an id of their own
(`SharedLogic/SharedRoute/Run.hs`, `createRun`). When the rider platform drops a run (`dropSessionRuns`: a tier change,
a plan reset in test mode) the driver platform cancels the booking, which stays, and the next seat init for the same
trip and day finds no live booking for the key and makes the run again (`ensureRun` reads the key's bookings and takes
the one not ended). Before 2026-12-18 the booking id was the key itself, so a re-made run was handed the cancelled
booking: the seats were acknowledged on a dead run no driver saw (found by running `02b` twice on one day; the runner's
driver-side check catches it).
