# Rental Fleet: task status

Branch `rent-a-cab-fleet` · first commit `0e6b5ff485`; later changes uncommitted.
Docs: `rental-fleet-plan.md` (analysis), `rental-fleet-api-flow.md` (flows and API table).

## ✅ Done

- **DB:**
  - DI: `fleet_type`, `vehicle_ownership`, `company_ownership`.
  - FDA: `initiated_by`, `consent_status`.
  - FVC: `fleet_types`.
  - New doc type `BusinessAgreement`.
- **Ownership:** RENTAL → RENT / DRIVER_OWNED; NORMAL and BUSINESS → OWN / FLEET_OWNED; self-employed → OWN / DRIVER_OWNED. Synced whenever `onboardingAs` or the fleet link changes.
- **Consent:**
  - `consent_status` and `initiated_by` are written on request, invite, accept, reject and decline.
  - The pending filter and resend use existing APIs.
- **API fields:**
  - Fleet configs `role=RENTAL_FLEET`.
  - Driver profile and `FleetInfo`.
  - Dashboard driver info and driver list (+ `recentFleetInfo`).
  - `/fleetOwner/list` `vehicleOwnership` (filter + field).
  - `/fleet/driverAssociation` `consentStatus` / `consentBy`.
- **Spec migrations** to the translation rule: `FleetOwnerList`, `RideBooking/Driver`, `Management/Driver`.
- **Rental driver documents:**
  - Individual doc set without vehicle docs, keyed on `vehicle_ownership = RENT`.
  - Applies to the status handler, flag refresh, `/onboarding/configs`, and the legacy enablement line.
  - The subscription plan is left as-is (non-mandatory in NY prod).
- **Rental fleet enablement:**
  - Fleet status/flags use rows tagged `RENTAL_FLEET`, falling back to existing rows until FINOMAD rows are seeded.
  - `RegistrationV2` skips the PAN/Aadhaar hard check for `RENTAL_FLEET`.
- **Add driver:** a `RENTAL_FLEET` may add a self-employed driver (guard exception).
- **Rejected status page:** the driver-app onboarding status API returns the latest link if it was rejected. Dashboards and profile are unchanged.
- **Consent gate on the legacy path:** a renting driver is not enabled until the fleet accepts.
- **All `[RENTAL_TODO]`s resolved:**
  - Self-employed drivers get OWN / DRIVER_OWNED.
  - Direct OTP/admin links: no `consentStatus`, because there was no request.
  - Projected configs are untagged and follow the fallback rule.
- **Backward compatibility checked** against real configs:
  - MSIL_PARTNER (master).
  - BRIDGE_NETHERLANDS_PARTNER Amsterdam and BRIDGE_FINLAND_PARTNER Helsinki/Tampere/Turku (EU prod).

## ⏳ Not done

### Finish this change set
- [x] `cabal build all` green after the last edits.
- [x] Formatting-only churn (45 generated files) and the `Analytics.hs` / `DriverPool.hs` edits restored in the working tree; still needs staging + amend.
- [ ] Untrack `rental-fleet-plan.md` / `rental-fleet-api-flow.md` from the PR (keep locally).
- [ ] Integration pipeline: MSIL fleet owner onboarding and operator suites.

### Dashboard, ops, data
- [ ] Rental fleet dashboard = City Operations only: trim the `RENTAL_FLEET` role capabilities. Mahila Shakti's users have this role.
- [ ] Approve/reject only for rental: decided to keep the backend open (EU fleets use it). Hide in the UI if needed.
- [ ] Backfill ownership for existing fleet drivers: one-off SQL (check KV/Redis) or self-heal on read.
- [ ] **Mahila Shakti** (existing `RENTAL_FLEET` in NY prod): reclassify, or accept the rental behaviour.
- [ ] Seed the FINOMAD `BusinessAgreement` FVC row per city (`fleet_types = {RENTAL_FLEET}`).
- [ ] Run the migrations **before deploying** (DI ×3, FDA ×2, FVC ×1). Beam reads every column.
- [ ] Onboard Rentacab as `RENTAL_FLEET` and attach its drivers via bulk add (not raw SQL).
- [ ] Later: move the fleet-level `RENTAL_FLEET` checks out of registration (as planned).

### Out of scope
- Finance: company ownership deciding where ride money goes.
