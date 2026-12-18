# Slab Subscription Flow

Integration tests for slab-based subscription plans (`plan.slab_config`). Design: `docs/rentACab/slab-subscription-postman.md`, cases: `docs/rentACab/slab-subscription-test-cases.md`.

| Collection | Env | Cases |
|---|---|---|
| `01-PlanValidation.json` | Helsinki | V1-V22: create / upsert with valid and invalid slab configs |
| `02-SlabRideScenario.json` | Helsinki, Amsterdam | D*, T*, S*: driver pays, wallet debit |
| `03-FleetSlabScenario.json` | Helsinki | F*: fleet pays, fleet wallet debit |
| `04-IndiaSlabScenario.json` | NY Bangalore | B*: manual postpaid, `currentPlan` dues |

Run: `./run-slab-tests.sh` (all), `./run-slab-tests.sh D2 S3`, `./run-slab-tests.sh validation`. Scenarios live in `scenarios.json`.

## How a ride scenario works

1. Creates `plan_a` (and `plan_b` for switches) through `planManagement/create`, reads the city ids from `planManagement/list`, clears the plan cache.
2. Onboards a fresh driver and rider (one `driver_fee` row per driver per day, so every scenario needs its own driver).
3. Driver selects `plan_a`, does `rides_a` rides; then selects `plan_b` and does `rides_b` rides when set.
4. After each ride, `Ride Details (Driver)` reads `actualRideDistance` (= `ride.traveledDistance`) or trip start / end and adds the ride's charge using the plan active at that ride.
5. `Trigger Nightly Fee` schedules `DriverFeeCalculationTrigger` 60 s ahead for a window of now +-2 days, and checks the computed fee equals the scenario's `expected_fee`.
6. The fee check polls every 5 s (up to 3 minutes) until the debit / dues match, then deprecates the test plans.

Duration scenarios (T*) and S3/S4 run in Helsinki locally: the local location-tracking service does not serve Amsterdam (LOCATION_NOT_SERVICEABLE), and the duration logic does not depend on the city.

Band edges are extreme (1 m / 1,000 km, 1 s / 1 day) so the band does not depend on the local route.

## Preconditions

- Local stack running with the generator migration applied (`plan.slab_config`).
- `dev/local-testing-data/slab-subscription.sql` applied (done by test-context-api with the other seeds): gives Amsterdam a `YATRI_SUBSCRIPTION` config, bills `CAR` rides in Helsinki and Amsterdam, turns off the free trial in the three cities, and adds the individual RC document config the synced data lacks.
- F* scenarios create a new Helsinki fleet owner each (fresh wallet); with a Stripe account (local mock); the driver is moved to it with changeFleetOwner and the fleet owner approves. Set `KEEP_FLEET=1` with `FLEET_OWNER_ID` + `FLEET_TOKEN` to reuse one.
- EU rides are booked as cash; the slab fee does not depend on the rider's payment.
- Fleet scenarios: fleet-pays on (FLEET_OWNER wallet class `subscriptionFromBalance`).

## Not automated

D7 (replayed ride end), D8 (ride exactly on a band edge), T5 (cron-ended ride), F3 (two drivers in one fleet), B4 (waive-off), B5 (special zone), B7 (fee row from before the deploy). Steps are in the design doc.
