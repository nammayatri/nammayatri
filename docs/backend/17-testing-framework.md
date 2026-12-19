# Testing Framework

Complete architecture of the NammaYatri local testing infrastructure: config sync, integration tests, mock servers, and test tools.

## Overview

```
Backend/dev/
├── config-sync/          # Export config from master DB → patch → import to local
├── integration-tests/    # Newman/Postman collections for E2E testing
├── mock-servers/         # Unified Python mock for all external services
└── test-tool/            # Dashboard UI + context API for manual testing
```

---

## 1. Config Sync (`dev/config-sync/`)

Syncs configuration tables from a master (staging/prod) database to local dev, with URL and credential patching.

### Flow

```
Master DB ──export──→ JSON files ──patch──→ Patched JSON ──import──→ Local DB
              │                      │                          │
         config.json            patches.json              passetto (encrypt)
         (table list)     (URL replacements,             feature-migrations/*.sql
                          dimension overrides,            (post-import SQL)
                          ENCRYPT: re-encryption)
```

### Modes

| Mode | Storage | Config | Usage |
|------|---------|--------|-------|
| `DEV=true` | Local filesystem (`assets/data/`) | `assets/environments.json` | Local dev |
| `DEV=false` | S3 bucket | Environment variables | CI/CD |

### Commands

```bash
# Export raw config from master to JSON files
python config_transfer.py export --from master

# Patch the export for local (URL rewrites, re-encryption, overrides)
python config_transfer.py patch --from master --to local

# Import the patched files into the local DB
python config_transfer.py import --from master --to local

# List tables being synced (optionally with row counts in an env)
python config_transfer.py list --schema atlas_app
python config_transfer.py list --env master

# Inspect the patch set for a direction without running it
python config_transfer.py show-patches --from master --to local
```

### Key Files

| File | Purpose | Git tracked? |
|------|---------|-------------|
| `config.json` | Lists all config tables per schema | Yes |
| `environments.json` | DB connection strings per environment | **No** (has real hosts) |
| `environments.json.example` | Template for environments.json | Yes |
| `patches.json` | URL replacements, dimension overrides, ENCRYPT: rules | **No** (has ENCRYPT: values) |
| `patches.json.example` | Template for patches.json | Yes |
| `../feature-migrations/*.sql` | Ordered SQL files run after import (e.g., dashboard access) | Yes |
| `assets/data/` | Exported/patched JSON data files | **No** (master config data) |

### Patching System (`patches.json`)

#### Global Replacements
String find/replace on raw JSON file content:
```json
{"find": "https://api.juspay.in", "replace": "http://localhost:8080/juspay"}
```

#### Dimension Overrides
Per-table, per-row field overrides applied at import time:
```json
{
  "atlas_app": {
    "merchant_service_config": [{
      "where": {"service_name": "Payment_Juspay"},
      "merge_json": {
        "config_json": {
          "url": "http://localhost:8080/juspay",
          "apiKey": "ENCRYPT:S\"mock-api-key\"",
          "password": "ENCRYPT:S\"mock-password\""
        }
      }
    }]
  }
}
```

#### ENCRYPT: Prefix
Values prefixed with `ENCRYPT:` are encrypted via local passetto at import time:
- Format: `ENCRYPT:S"plaintext"` (the `S""` wrapper is passetto's expected format)
- Ensures credentials work with the local encryption key, not master's

---

## 2. Integration Tests (`dev/integration-tests/`)

Newman/Postman collections for automated E2E testing of all booking flows.

### Structure

```
integration-tests/
├── run-tests.sh                      # Test runner
├── Rules.md                          # Guidelines for writing collections
├── collections/
│   ├── RideBookingFlow/              # Cash ride flows (4 cities × 6 suites)
│   │   ├── 01-AutoRideFlow.json
│   │   ├── 02-AutoUserCancellation.json
│   │   ├── 03-AutoDriverCancellation.json
│   │   ├── 04-CabRideFlow.json
│   │   ├── 05-CabUserCancellation.json
│   │   ├── 06-CabDriverCancellation.json
│   │   ├── Local_NY_Bangalore.postman_environment.json
│   │   ├── Local_YS_Kolkata.postman_environment.json
│   │   ├── Local_NY_Chennai.postman_environment.json
│   │   └── Local_BT_Delhi.postman_environment.json
│   ├── OnlineRideBookingFlow/        # Stripe payment rides
│   │   ├── 01-StripeRideFlow.json
│   │   └── Local_BF_Helsinki.postman_environment.json
│   ├── BusTicketBookingFlow/         # FRFS bus tickets
│   │   ├── 01-DirectBusBooking.json
│   │   ├── 02-AutoRefunded.json
│   │   ├── Local_FRFS_Chennai.postman_environment.json
│   │   └── Local_FRFS_Bhubaneshwar.postman_environment.json
│   ├── MetroTicketBookingFlow/       # FRFS metro tickets
│   │   ├── 01-DirectMetroBooking.json
│   │   ├── 02-TechnicalFailure.json
│   │   ├── 03-AutoRefunded.json
│   │   ├── Local_FRFS_Chennai.postman_environment.json
│   │   └── Local_FRFS_Bangalore.postman_environment.json
│   └── SubwayTicketBookingFlow/      # FRFS subway tickets
│       ├── 01-DirectSubwayBooking.json
│       ├── 02-TechnicalFailure.json
│       ├── 03-AutoRefunded.json
│       └── Local_FRFS_Chennai.postman_environment.json
```

### Running Tests

```bash
./run-tests.sh                          # All ride suites for all cities
./run-tests.sh rides                    # All ride suites
./run-tests.sh rides NY_Bangalore       # Rides for Bangalore only
./run-tests.sh online                   # Stripe payment rides
./run-tests.sh bus                      # All bus ticket flows
./run-tests.sh metro FRFS_Chennai       # Metro for Chennai only
./run-tests.sh subway                   # All subway flows
./run-tests.sh --list                   # List all suites
```

Or via nix:
```bash
, run-mobility-stack-test               # Full stack: start services → import config → run all tests → stop
, run-mobility-stack-test rides         # Only ride tests
```

### Collection Design Principles

See `Rules.md` for full guidelines. Key rules:

1. **All identifiers are random per run** — mobile numbers, vehicle registrations, etc. generated in collection prerequest
2. **City/merchant config comes from environment files** — never hardcoded in collections
3. **Collections are shared across cities** — one collection, multiple environment files
4. **Dashboard access via switchMerchantAndCity** — one admin token, switched dynamically per city

### Adding a New City

1. Create `Local_<PREFIX>_<City>.postman_environment.json` with city-specific values
2. No collection changes needed — just add the environment file

### Adding a New Flow

1. Create `<NN>-<FlowName>.json` in the appropriate directory
2. Add collection prerequest for random number generation
3. Use mock server status/override APIs to control external service behavior

### Helsinki E2E (Onboarding → Rides → Invoices)

Multi-collection e2e for the **BRIDGE_FINLAND_PARTNER / Helsinki** environment,
chained via `dev/integration-tests/run-helsinki-e2e.sh`. Unlike single-collection
flows above, this exercises onboarding from scratch (fleet owner registration,
doc verification, Stripe Connect, driver/vehicle add) feeding into ride combos
feeding into invoice verification — env propagated via newman
`--export-environment` between steps.

Directories:
- `collections/HelsinkiOnboarding/` — 5 collections (`01-FleetOwnerOnboarding`,
  `02-StripeOnboarding`, `03-AddDriver_AdminPath`, `04-AddVehicle_AdminPath`,
  + FLEET-role probes for 03/04 that are run non-gating). Outputs
  `fleet_owner_id`, `driver_id`, `driver_token`, `vehicle_reg_no` for downstream.
- `collections/InternationalRideBookingFlow/` — ride combos consumed as Phase B.
  Matrix: Cash/Online × Cancel/Complete × NoDisc/Disc = **8/8 covered**. The
  three cancel-with-discount / cash-cancel variants (09/10/11) are derived by
  splicing the offer-setup items from 05/07 + the cash-select item from 06 onto
  the cancellation spine of 02 (see commit history for the build script).
- `collections/HelsinkiInvoices/` — `01-VerifyInvoices.json` runs after each
  ride combo; checks Customer/Driver/FleetOwner/AggregatedCommission invoices
  via `/financeManagement/financeInvoiceList`.

Auth model: the dev `JUSPAY_ADMIN` (`local-testing-data/dashboard.sql`
seed, token `local-admin-token-bangalore-namma-yatri`) already has cross-merchant
+ cross-city access (via `merchant_access CROSS JOIN
unnest(supported_operating_cities)`). No separate "Admin Fleet" persona — that
role is the same JUSPAY_ADMIN scoped to BRIDGE_FINLAND_PARTNER via
`/user/switchMerchantAndCity`, which every collection calls first.

Run:
```
cd Backend/dev/integration-tests
./run-helsinki-e2e.sh                  # full chain incl. config-sync
./run-helsinki-e2e.sh --skip-sync      # skip config-sync if already done
./run-helsinki-e2e.sh --only onboarding
./run-helsinki-e2e.sh --dry-run
```

Reports land under `dev/integration-tests/reports/helsinki-e2e-<TS>/`, one
`env-after-<step>.json` per step (debug-friendly — inspect what the run learned).

Why this is separate from single-collection flows: ride collections (e.g.
`InternationalRideBookingFlow/01-StripeRideFlow.json`) currently bootstrap a
one-shot driver inline via OTP. The Helsinki E2E flow instead **chains** a
fleet-owner-led onboarding into the ride collection, so the same driver is
verified against `/fleet/addVehicle?fleetOwnerId=...` linkage and fleet-level
finance assertions (Phase C). Per-collection details live in each directory's
`Rules.md`.

---

### Corporate shuttle suite (`./run-tests.sh shuttle NY_Bangalore`)

`collections/CorporateShuttleFlow/01-RecurringTripLifecycle.json` covers a rider's recurring trip end to end without GIMS:
request → ops review → change, withdrawal, pause and resume → ops lists, subscriptions and map → a plan of the
programme in the pass catalogue (`passOrganizationId`) offered under `/shuttle/plans`. The runner logs a fresh rider in,
sets their work email on the profile and marks it verified in the database (the real verification is an email OTP only
AWS SES delivers), and the suite rolls the city's `corporateShuttleConfig` out through Config Pilot and restores the
rollouts it found (`cleanup/SnapshotShuttleRollouts.json`, `RestoreShuttleRollouts.json`). Enum query parameters of
the dashboard (`status`, `session`) are JSON-encoded: `status=%22REQUESTED%22`.

The suites use no shuttle-specific rider endpoint but `/recurringTrip/*`: the programme comes with GET `/recurringTrip`,
stops from `GET /frfs/stations?vehicleType=BUS&platformType=CORPORATE&routeCode=…` (the corporate feed's
`integrated_bpp_config` row is in the Bangalore fixture), plans from `multimodal/pass/availablePasses`. The rider's rides in these suites go through the ride-hailing booking APIs (`rideBooking/list`, `rideBooking/{id}`,
`rideBooking/{id}/cancel`), picking the seat booking by its `sharedRun`; only the reschedule is a `/recurringTrip`
endpoint. `, run-generator` may leave generated files staged: check `git diff --cached` before committing.

A session has one step: it is finalised at `finaliseBeforeSec` (the only timing key of `corporateShuttleConfig`; the
suites roll out 3600) before its first departure by the `FinaliseShuttleSessions` job, or earlier by ops with
`POST …/corporateShuttle/session/finalise?serviceDate=…&session=%22MORNING%22`. Before that a rider has no booking for
the date; the finalisation writes every enrolled rider's seat (a CONFIRMED scheduled booking with `sharedRun`) on their
base leg of the GIMS routes and sends the runs to the driver platform. The runner prepares two riders for the GIMS-backed
group (`shuttle_rider_*` and `shuttle_rider2_*` env vars): both ask for a trip at the same home in `02a`, so the planner
puts them at one stop and they share one run. `02b` picks the next weekday (its morning departure is in the future, so it
can be finalised), checks `sessionStatus` before (`finalised` false, `departsAt` and `finaliseAt` set, `routes` empty) and
after the ops finalise (`finalised` true, `confirmed` 2, `routes` carrying the route), that a second finalise is refused,
and polls `runsPending` down to 0 once the driver platform acknowledges the run. Then rider 2 cancels their seat through
`rideBooking/{id}/cancel`: their booking goes CANCELLED, `sessionStatus` shows one confirmed and one cancelled seat with
the route still there, and rider 1 stays CONFIRMED, because only a run's last seat cancels the run; the runner then
checks the driver platform still holds that live run. `session/reset` (test mode) drops the runs and the seats so the
same date can be finalised again on a rerun.

The GIMS-backed suites (`02a`, `02b`) need a local GIMS: `shuttle-gims.sh` expects it at `GIMS_URL` (default
`http://localhost:8090`, the port the shared-route fixture points the rider app at) with its editor database at
`GIMS_EDITOR_DB` and the `gtfs_feed` CLI of the GIMS checkout; the runner skips them with a message otherwise. GIMS is
started from its own checkout with a dhall config that sets `internal_database_url` (the editor schema from
`db/gtfs_editor/*.sql`), `gtfs_editor_enabled` and a `gtfs_editor_totp_key`; the published feed is seeded with
`gtfs_feed import --seed` and served once `gtfs_feed.data_source` is `db`. GIMS reloads a feed when its
`gtfs_feed.version` differs from the one it loaded, so `gims_seed_feed` sets the version past any earlier one (the wipe
deletes the row and the import makes it anew at its first version, the one GIMS already holds), then waits until GIMS
serves every route and trip of the zip at the zip's stops: a trip both feeds hold is served before the reload too. When
that wait times out, GIMS's version poll has died (`gtfs_feed poll failed … pool timed out` in its log): restart GIMS.
The Bangalore driver-side rows the runs need are `dev/local-testing-data/corporate-shuttle-bangalore-setup.sql`.

### Stale read-only migrations after a `git pull`

The apps refuse to start when a `dev/migrations-read-only/<app>/*.sql` file changed since the local database recorded
its checksum (`Fail: <file>.sql`). `./refresh-readonly-migrations.sh` applies the statements git added since the
database was created and records the current checksums, so the database need not be recreated.

## 3. Mock Servers (`dev/mock-servers/`)

Unified Python HTTP server that mocks all external service integrations.

### Architecture

```
server.py                    # Router + middleware (override system)
status_store.py              # In-memory store + override matching engine
services/
├── juspay.py               # Payment orders, offers, refunds
├── stripe.py               # Full Stripe v1 API (21 endpoints, stateful)
├── paytm.py                # PayTM payment
├── cmrl.py                 # Chennai Metro (AES-CBC encrypted, auth tokens)
├── cris.py                 # Delhi Subway (AES-ECB encrypted, agent key derivation)
├── ebix.py                 # Kolkata Bus (ticket QR)
├── exotel.py               # Calls
├── acko.py                 # Insurance
├── sos.py                  # SOS/ERSS
├── kapture.py              # Ticketing
├── whatsapp.py             # GupShup/Karix/Tata
├── mmi.py                  # MapMyIndia
├── nextbillion.py          # Maps
├── gridline.py             # Aadhaar verification
├── hyperverge.py           # Document verification
├── gullak.py               # Tokenization
├── transit.py              # Nandi/GTFS
└── openai.py               # LLM
```

### Running

```bash
python dev/mock-servers/server.py --port 8080
```

Automatically started by `run-mobility-stack-dev` via process-compose.

### Override System (`POST /mock/override`)

The only mock-control mechanism. Matches incoming requests by extracting a field
value and deep-merging the configured `response` into the handler's default response.

```json
POST /mock/override
{
  "service": "juspay",
  "extract": "path.2",
  "value": "order-uuid-123",
  "match": "/orders",
  "response": {
    "status": "CHARGED",
    "amount": 150.0,
    "refunds": [{"id": "rfnd-1", "amount": 50, "status": "REFUND_SUCCESS"}]
  }
}
```

```json
POST /mock/override
{
  "service": "cris",
  "extract": "body.mob",
  "value": "7461059507",
  "response": {"agentTicketData": 12345, "encrypted": 12345}
}
```

- `value` is matched exactly against the extracted field (strict equality)
- `match` (optional) is a path-substring gate — the rule fires only when the request path contains it
- `response` is deep-merged into the handler's default response
- Entries auto-expire after 5 minutes
- `GET /mock/override` lists all active rules
- `DELETE /mock/override` (with body `{service, extract, value}`) removes one rule

**Extract syntax:**
| Syntax | Source | Example |
|--------|--------|---------|
| `body.<path>` | JSON request body | `body.mob`, `body.data.customer.phone` |
| `path.<index>` | URL path segment (0-based) | `path.2` = 3rd segment |
| `query.<param>` | Query parameter | `query.vehicleType` |
| `header.<name>` | Request header | `header.authorization` |

**Encrypted body support:**
For services with encrypted request bodies (CRIS uses AES-ECB, CMRL uses AES-CBC), register a **body decoder**:
```python
# In services/cris.py
register_body_decoder("cris", _decode_cris_body)
```
The middleware calls the decoder before matching, so `body.mob` extracts from the decrypted inner payload.

**Delete specific override:**
```json
DELETE /mock/override
{"service": "cris", "extract": "body.mob", "value": "7461059507"}
```

### Handler Pattern

Every service handler follows the same pattern:
```python
def handle(handler, path, body):
    path_ids = extract_path_ids(path)
    override_status, extra = handler._get_override("service_name", *path_ids)
    # _get_override merges: status store (by ID) + middleware override (by request matching)

    base = {"default": "response"}
    if extra:
        base = deep_merge(base, extra)
    handler._json(base)
```

### Adding a New Service Mock

1. Create `services/<name>.py` with `handle(handler, path, body)` function
2. Add route to `ROUTES` in `server.py`: `("/prefix", module, "service_name")`
3. If the service has encrypted requests, register a body decoder via `register_body_decoder()`

---

## 4. Test Tools (`dev/test-tool/`)

### Dashboard (`dev/test-tool/dashboard/`)

React web UI for manually running test flows (ride booking, Stripe payments, etc.)

```bash
# Build (one-time)
cd dev/test-tool/dashboard && npm install && npm run build

# Start (auto-started by run-mobility-stack-dev)
# Or manually:
cd dev/test-tool && ./start.sh
```

- **Dashboard**: http://localhost:7070
- **Context API**: http://localhost:7082 (DB queries for test data)
- **Mock Stripe**: Now served by unified mock server at http://localhost:8080/stripe

### Context API (`dev/test-tool/context-api/`)

Python server that provides DB query access for the dashboard:
- Queries test entities (drivers, riders, bookings)
- Proxies requests to rider-app/driver-app

### Full Stack Test (`run-mobility-stack-test`)

Single command to start everything, import config, and run tests:

```bash
, run-mobility-stack-test               # All tests
, run-mobility-stack-test rides         # Specific flow
, run-mobility-stack-test bus FRFS_Chennai  # Specific city
```

Steps:
1. Check ports are free (waits up to 5 min)
2. Start `run-mobility-stack-dev` in background
3. Wait for rider-app (8013) and driver-app (8016) health
4. Import config from master (`config_transfer.py`)
5. Run post-import setup SQL
6. Flush Redis
7. Run integration tests
8. Cleanup (kill all services)

---

## 5. Service Port Reference

| Service | Port | Type |
|---------|------|------|
| rider-app | 8013 | Haskell |
| driver-app | 8016 | Haskell |
| beckn-gateway | 8015 | Haskell |
| mock-google | 8019 | Haskell |
| mock-registry | 8020 | Haskell |
| mock-sms | 4343 | Haskell |
| mock-fcm | 4545 | Haskell |
| mock-idfy | 6235 | Haskell |
| mock-server (unified) | 8080 | Python |
| location-tracking-service | 8081 | External |
| PostgreSQL | 5434 | Infrastructure |
| Redis | 6379 | Infrastructure |
| Redis Cluster | 30001-30006 | Infrastructure |
| Kafka | 29092 | Infrastructure |
| OSRM | 5001 | Infrastructure |
| Passetto | 8079 | Infrastructure |
| Test Dashboard | 7070 | Test tool |
| Context API | 7082 | Test tool |
