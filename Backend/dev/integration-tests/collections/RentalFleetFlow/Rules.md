# Rental Fleet Flow

End-to-end check of the rental fleet ("Rent a cab") flow on **BRIDGE_FINLAND_PARTNER / Helsinki**.

## 01-RentalFleetJoinRequest.json

| # | Step | Checks |
|---|---|---|
| 01–05 | Admin switches city; a new fleet owner logs in (fleet v2 OTP) and registers with `fleetType = RENTAL_FLEET` | 200s; fleet owner id via `driver/fleetOperatorInfo` (the dashboard login-OTP response carries no id) |
| 05a | Fleet document configs `role=RENTAL_FLEET` | only `BusinessAgreement` (the row tagged `RENTAL_FLEET` wins over untagged rows) |
| 07–09 | A new driver signs up and onboards as self-employed | 200s |
| 06 | Driver fleet list with `fleetType="RENTAL_FLEET"` | the rental fleet is listed, every row is `RENTAL_FLEET` |
| 10 | Driver asks to join (`POST /ui/driver/linkToFleet`) | 200 |
| 11 | Driver profile | `FLEET_DRIVER`, `fleetType = RENTAL_FLEET`, `companyOwnership = DriverOwned` (read off the pending rental link), pending `fleetRequest` with `requestedBy = Driver` |
| 12 | `/ui/onboarding/configs` | no `Vehicle` documents for a rental driver |
| 13 | Fleet: `driver/list?consentPending=true` | driver listed as pending, `requestedBy = Driver`, `companyOwnership = DriverOwned` |
| 14–16 | Fleet rejects with a reason | driver back to `INDIVIDUAL` / `NoCompany`, no fleet type; onboarding status has no `recentFleetInfo` (a rejection ends the link; the reason goes out only in the push) |
| 17–20 | Driver asks again, fleet accepts | active rental fleet link with `requestedBy = Driver`, `fleetType = RENTAL_FLEET`, still `DriverOwned`; nothing left pending |

## 02-NormalFleetRegression.json

Non-rental fleets behave as before.

| # | Step | Checks |
|---|---|---|
| 01–04 | Admin switches city; a new fleet owner logs in | fleet owner exists as an enabled `NORMAL_FLEET` after login |
| 05 | Register without a PAN | 400 `PAN not uploaded` — the PAN/Aadhaar skip is rental-only |
| 05a | Fleet document configs `role=NORMAL_FLEET` | no `BusinessAgreement` (rental-tagged rows are never offered to other fleets) |
| 06–07 | A new driver signs up | 200s |
| 08–09 | Driver fleet list | the fleet is listed under `fleetType="NORMAL_FLEET"`, absent under `"RENTAL_FLEET"` |
| 10–11 | Fleet adds the driver (joining OTP, fleet owner's own token) | 200s |
| 12 | Driver profile | `FLEET_DRIVER`, `NORMAL_FLEET`, `companyOwnership = FleetOwned`, active link to this fleet with `requestedBy = Fleet` |
| 13 | `/ui/onboarding/configs` | vehicle documents still present (no rental scoping) |
| 14–15 | Fleet: `driver/list?consentPending=false/true` | driver under active links, not under consent pending |

## 03-RentalFleetEdgeCases.json

Join-request rules for a rental fleet and a self-employed driver.

| # | Step | Checks |
|---|---|---|
| 01–08 | Rental fleet registers; a new driver signs up as self-employed | 200s |
| 09 | Fleet approves with nothing pending | 400 `No pending fleet association found` |
| 10 | Driver revokes with nothing to revoke | 400 `No fleet association found to revoke` |
| 11–12 | Driver asks to join, then asks again | 200, then 400 `Driver already has a pending fleet association request with this fleet` |
| 13–14 | Driver consents to / declines their own request | 400: only the fleet decides a `requestedBy = Driver` link |
| 15–18 | Driver withdraws the request | back to `INDIVIDUAL` / `NoCompany`, no fleet type or request; gone from the pending list; fleet approve → 400 |
| 19–21 | Driver asks again, fleet accepts, fleet accepts again | 200, 200, then 400 `No pending fleet association found` |
| 22–24 | While linked: join request, revoke, consent | 400 each (`Driver is already linked to this fleet`, `Direct revoke is not allowed for active fleet associations`) |
| 25 | Driver profile | still the active rental fleet link, `requestedBy = Driver`, `RENTAL_FLEET`, `DriverOwned` |

Not covered: a fleet-requested link from a rental fleet (`addDrivers` takes a CSV upload, which can't carry the random per-run phone numbers).

## Running

```bash
# env placeholders (${VAR:default}) are resolved the same way run-tests.sh does
perl -pe 's/\$\{([A-Z_][A-Z0-9_]*)(?::([^}]*))?\}/defined $ENV{$1} && $ENV{$1} ne "" ? $ENV{$1} : (defined $2 ? $2 : "")/ge' \
  Local/Local_BF_Helsinki.postman_environment.json > /tmp/rental-env.json
for c in 01-RentalFleetJoinRequest 02-NormalFleetRegression 03-RentalFleetEdgeCases; do newman run $c.json -e /tmp/rental-env.json --bail; done
```

## Prerequisites

- Local stack up (`, run-mobility-stack-dev`) with master config imported (`config_transfer.py import --from master --to local`).
- Dashboard users seeded: `dev/local-testing-data/dashboard.sql` (re-apply before each run — `switchMerchantAndCity` rotates the admin token).
- Feature migration `0096-rental-fleet-business-agreement-doc-config-seed.sql` applied (runs with the config import): the `BusinessAgreement` fleet-owner row tagged `RENTAL_FLEET` for Helsinki and Amsterdam.
- Fake SMS OTP `7891` for BRIDGE_FINLAND_PARTNER / Helsinki (`login_otp`).

## Notes

- Identities (driver and fleet owner mobiles, fleet name) are random per run, so the suite can run repeatedly.
- Rental step 12 asserts the rental driver has documents and none of them are vehicle documents. A rental driver keeps the rows applicable to self-employed drivers; a vehicle category with only `applicable_to = FLEET` rows (local Helsinki from master) falls back to its fleet-driver rows, so the set is never empty.
- Fleet actions use the fleet owner's own token; admin-token fleet calls pass the dashboard admin as the requestor, which the driver app cannot resolve.
- Vehicle ownership (`Owned` / `Rented`) is on the vehicle (`linkedVehicle.vehicleOwnership`, from the fleet's RC link), not on the driver. These suites link no vehicle, so they don't assert it.
