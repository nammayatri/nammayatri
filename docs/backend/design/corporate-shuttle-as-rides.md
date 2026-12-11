# Corporate shuttle as rides

A corporate shuttle run (a car or auto on a fixed route, many riders) is served with the ride-hailing
rows, trip category `SharedRoute`. No new tables, columns or internal APIs.

## One run, many seats

| Side | Rows per run | Rows per rider |
|---|---|---|
| BPP (driver app) | one search request, quote, booking and ride: the run | none |
| BAP (rider app) | the run's stops, once, in `location_mapping` under the run key | one search request, quote, booking and ride: the seat |

The run key is `sharedRunKey routeCode tripId day` (`lib/beckn-spec`, `Domain/Types/SharedRoute.hs`), a
UUID v5. On the BPP it is the run's quote id, booking id and transaction id. On the BAP it is the seat's
Beckn fulfillment id (`booking.fulfillmentId`, read with `Seats.runKey`) and, once the BPP has acknowledged
the seat, its `bppBookingId`. The seat's item (`quote.itemId`, `booking.bppEstimateId`) is the GTFS trip id.

A stop's code travels in the location's `address.extras`, on the run's stops and on the seat's pickup and
drop alike, so a seat is matched to a stop by code (`SharedLogic/SharedRoute/Seats.hs`).

## Flow

1. The planner (`Domain/Action/Dashboard/AppManagement/ShuttleInterest.hs`) writes trips through
   `SharedLogic/CorporateShuttle/Trips.hs`. A trip is the rider's search request (slot in `startTime`,
   route and stop codes), quote and booking (`NEW` while scheduled, `CONFIRMED` once the session's plan is
   fixed, `CANCELLED`). Mornings are before noon local time, evenings from noon.
2. When the plan is confirmed, `Trips.sendConfirmedTrips` saves the run's stops under the key and sends a
   Beckn init per seat, as `API/UI/Confirm.confirm'` does for a ride. The init item carries tag group
   `SHARED_RUN_INFO` (route, trip, date, stops, driver mobile for manual runs).
3. BPP `Init`: the first seat's init creates the run (`Run.ensureRunFromInit`); every seat's init validates
   to `ValidatedSharedRun` (the run's quote and booking), as a static quote validates to `ValidatedQuote`, and
   the handler prices the seat off the seat fare product (`SharedLogic/SharedRoute/Fare.hs`). Every seat's init is
   bound to the run booking. The run's rows are built by the ordinary search, quote and init builders
   (`Search.buildSearchRequest`, `Search.buildQuote`, `Init.buildBooking`) from a search the spec describes,
   only their ids being the run key; its legs and each seat are priced on the maps distance as any ride is.
   On the BAP, a trip's search, quote and init payload come from the same builders a rider's own search,
   on_search and confirm use (`Search.buildSearchRequest`, `OnSearch.buildQuote`, `Confirm.mkDConfirmRes`).
   BPP `Confirm`: a seat's confirm validates to `SharedRunQuote`, beside the static and dynamic quote kinds, and
   the first seat hands the run to its driver through the accept a
   dashboard assignment of a scheduled booking uses (`Driver.acceptScheduledBookingWithPreFetched`, mode
   `AssignedByOps` for the driver ops named in manual mode (the run's search carries them as its dedicated
   driver, `driverIdForSearch`, as a referred ride does), `AssignedByFleetOwner` for the drivers of the
   vehicles bound to the route), falling back to the static-offer scheduled search; later seats are
   acknowledged and the driver, when there is one, is re-sent. The run is only ever made from a seat's init:
   there is no GTFS materialiser, no daily job and no supply config on the BPP.
4. Every run callback (on_update, on_cancel, on_track, stop events, arrival notifications) reaches the BAP
   as for any ride and is applied to each seat it concerns (`Domain/Action/Beckn/OnUpdate.hs`,
   through `Seats.deliver`): a callback has an audience, the one booking of a plain ride or the seats of a run
   it concerns (`Seats.Concern`: boarding at the first stop, on board, everyone, unassigned), and each seat gets
   the same request retargeted at it. Assignment gives each seat its ride, the first stop's departure boards the seats
   waiting there, the run's end drops the seats on board and marks the rest no-show, a cancel cancels all.
5. A rider's ride follows the run's stops, through the stop events every ride with stops already has. The
   arrive-stop event answers how many seats board and alight there, so the driver platform leaves a stop
   nobody uses at once without a second call. Leaving
   the stop before theirs puts them on "driver on the way"; the location service's stop detection puts them on
   "reaching"; the driver's arrive-stop on "reached"; the driver's depart-stop starts their ride (and ends the
   rides of those getting off there) through the same `rideStartedReqHandler` / `rideCompletedReqHandler` an
   on_update start or end runs, the seat's own ride standing in for the BPP's booking details. Riders who were not at the stop travel on that same depart-stop call
   (query `noShowBookingIds`) and its stop event, and are cancelled by the driver. The driver calls a rider
   through the ordinary customer-call endpoint with the seat's booking id (query `bookingId`); the BAP's one
   internal endpoint for runs is the passenger list.
6. A rider cancels a seat through the ordinary booking cancel, which hands a seat to the session's rules
   (its cancellation window) and cancels it through the ordinary cancellation transaction, locally only: a
   Beckn cancel from a seat would cancel the run for
   everyone. The BPP reads the live passenger list from the BAP, so it needs no message. A seat the plan
   moves to another run is superseded by its replacement (`supersededByBookingId`, as a swapped booking is)
   and cancelled without a push; a run ops drop is cancelled on the BPP and its on_cancel cancels every seat.

## Reading a seat

A seat is a one-way booking (`OneWayDetails`, trip category `SharedRoute`); its `stops` are the run's copy,
read from the run key, never mapped under the seat. Stop progress
is kept once under the run's BPP ride (`stop_information.rideId = cast bppRideId`), which the booking
status API reads for a seat.

## Fares

One fare policy, the `SharedRoute` fare product's, with a `SharedRouteDetails` detail beside the progressive,
slab, rental, intercity and ambulance details. The one row describes both sides of the money: the run side is
the driver's fare (a base, per km, per minute, and a charge per seat sold, never below `minSeats`), the seat
side is each rider's fare (a base plus their own leg by km or by stops passed, less the occupancy discount the
seats sold have reached, capped at `maxSeatFare`). The one calculator prices both: `CalculateFareParametersParams`
carries an optional `SharingParams` naming the side and the occupancy, and `processFPSharedRouteDetails` is one
more arm of it. Without the params a shared-route policy prices the run with no seats sold, which is how the
run's quote is made at creation.

The BPP knows the occupancy: every seat's confirm adds one to the run booking's `numberOfPassengers`, the no-shows
on a depart-stop call take theirs off, and the capacity is the service tier's. A seat is priced in its `on_init`
by the run's policy with `SeatFare` and the seats sold so far, on the maps distance of the rider's leg, and
written on the seat booking by the BAP's `OnInit` as for any booking. The seat's fare is fixed then. The run's
fare is recomputed at ride end through the ordinary path with `RunFare` and the final count. Breakups show the
distance, time, seat charge and occupancy discount lines; the dashboard reads and writes the detail through the
fare policy API (`FPV2SharedRoute`), not the CSV.
