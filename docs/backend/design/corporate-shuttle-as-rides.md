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
3. BPP `Init`: the first seat's init creates the run (`Materialise.ensureRunFromInit`); every seat's init is
   bound to the run booking. BPP `Confirm`: the first seat starts the driver search (manual driver, bound
   vehicle, or the static-offer scheduled search); later seats are acknowledged and the driver, when there
   is one, is re-sent.
4. Every run callback (on_update, on_cancel, on_track, stop events, arrival notifications) reaches the BAP
   as for any ride and is applied to each seat it concerns (`Domain/Action/Beckn/OnUpdate.hs`,
   `onRunUpdate`): assignment gives each seat its ride, the first stop's departure boards the seats
   waiting there, the run's end drops the seats on board and marks the rest no-show, a cancel cancels all.
5. A rider's ride follows the run's stops, through the stop events every ride with stops already has. Leaving
   the stop before theirs puts them on "driver on the way"; the location service's stop detection puts them on
   "reaching"; the driver's arrive-stop on "reached"; the driver's depart-stop starts their ride (and ends the
   rides of those getting off there). Riders who were not at the stop travel on that same depart-stop call
   (query `noShowBookingIds`) and its stop event, and are cancelled by the driver. The only extra driver verb
   is `rideRun/passenger/{id}/call`; the BAP's one internal endpoint for runs is the passenger list.
6. A rider leaving a run is a local cancel only: a Beckn cancel from a seat would cancel the run for
   everyone. The BPP reads the live passenger list from the BAP, so it needs no message.

## Reading a seat

`SharedRouteDetails {toLocation, distance, stops}` on the booking; `stops` is the run's copy. Stop progress
is kept once under the run's BPP ride (`stop_information.rideId = cast bppRideId`), which the booking
status API reads for a seat. The seat's fare is its booked fare (0 today); the BPP's run fare is the sum of
the seats' fares it reads from the passenger list.
