# Rental Fleet — implementation plan & production impact

_Prepared 2026-12-02. Code refs are relative to `Backend/app/provider-platform/dynamic-offer-driver-app/Main/` unless noted. Prod numbers come from Metabase: NY prod (ClickHouse replica), EU prod and master (Postgres)._

---

## Status as built (2026-12-03)

Branch `rent-a-cab-fleet` as of `726a5382e3` (ownership/consent fields moved; see `rental-fleet-api-flow.md` §9). Flows and the full API list: `rental-fleet-api-flow.md`. Frontend (control-center, RN) parked.
Sections §0–§6 below are the original analysis; where the build differs, this table wins.

| Plan item | Built | Differs from the proposals below |
|---|---|---|
| A. Rental fleet type + FINOMAD doc | `RENTAL_FLEET` role in fleet configs (→ FVC role `FLEET_OWNER`); FVC `fleet_type` (single, nullable, outside PK); `BusinessAgreement` doc type with status check and dashboard approve (`BusinessAgreementImg`) / reject; RegistrationV2 skips PAN/Aadhaar for rental | §A proposed `fleetTypes` array → built as a single `fleet_type`. FINOMAD seed row not written (ops) |
| B1. DVC by fleet type | Runtime scoping (`scopeRentalDriverConfigs`) for rental fleet drivers = `onboardingAs = FLEET_DRIVER` + active-or-pending link to a `RENTAL_FLEET` (read live, `findDriverFleetType`): self-employed docs minus vehicle docs (fallback per vehicle category: fleet-driver docs minus vehicle docs); used in status handler, flag refresh, `/onboarding/configs`, legacy enablement (+ consent gate) | §B1 proposed `DriverFleetKind` in `docAppliesToDriver`; built as config scoping instead. Dedicated rental DVC rows need `fleet_type` in DVC's PK: **team decision pending** |
| B2. Ownership fields | Not on `driver_information`. Fleet type read live from the link; `company_ownership` (`SelfEmployed` / `UnderCompany`) stored on `fleet_driver_association` at link creation; `vehicle_ownership` (`Owned` / `Rented`) stored on `fleet_rc_association` and shown on the vehicle | §B2 proposed DI columns; moved in `726a5382e3`. No backfill: NULLs resolve to non-rental values |
| 3. Fleet owner list | Existing `fleetType` filter + field (`?fleetType="RENTAL_FLEET"`) | `vehicleOwnership` param/field removed in `726a5382e3` |
| 4. Control centre | Dashboard driver info: `fleetType`, `companyOwnership`, RC `vehicleOwnership`; driver list: `companyOwnership`. Control-center UI parked | — |
| 5. Which API | `POST /driver/linkToFleet` | — |
| 6/7. Rentacab + drivers | Not done (ops) | Use bulk add; raw SQL must set onboarding_as + the link's `company_ownership = SelfEmployed` |
| 8. Approve/reject rental-only | Backend open to all fleets, only on `requestedBy = Driver` links; reject takes an optional reason (→ `responseReason`). Control-center Accept / Reject UI parked | Restriction is UI-only (EU fleets use the endpoint) |
| 9. Dashboard modules | Not done (role capabilities). Control-center hides Add Driver / bulk add for `RENTAL_FLEET` logins on the international fleet dashboard only | Role trim affects Mahila Shakti |
| 9. Add-driver rules | Rental exception in `driverOnboardingSettableByFleet` | — |
| 9. Consent Status / Consent By | FDA `requested_by` (`Driver` / `Fleet`), on `FleetInfo` / `DriverAssociationInfo` as `requestedBy`. Consent By = who must act (Driver-requested → fleet). Status = isActive + associatedTill (no stored consent status) | §9 proposed `consentStatus` + new resend endpoint → no stored status after `726a5382e3`, so "Rejected" can't be shown after the fact; resend = re-call addDrivers |
| 10. Pending filter | Fleet API: existing `isActive=false` (+ `hasRequestReason=true`). Management `/driver/list`: new `consentPending` query param | §10 proposed new params on getAllDriver → built as one param on the management list; `isActive=false` rows are pending only (every deactivation also expires the row) |
| 11. Status page | Onboarding status API returns the pending (or active) link in `recentFleetInfo`; a rejected link is not returned (the rejection ends it; the reason goes out by push) | §11 proposed a new `fleetConsentStatus` field → reused `recentFleetInfo`; rejected-link fallback removed in `726a5382e3` |
| 10. Ownership sync | No sync: fleet type read live; ownership values stamped when the driver link / fleet RC link is created | Values on existing links don't follow a later fleet type change |
| 3 (driver side). Rent a cab | Onboarding webview (control-center, driver surface): self-employed driver sees a **Rent a cab** card where the city config offers `RENTAL_FLEET` → rental fleets from `/ui/fleetOwner/list?fleetType="RENTAL_FLEET"` → `POST /ui/driver/linkToFleet` (webview built on the old param; parked). Native RN app: a driver's own pending request no longer opens the fleet-invitation Accept/Decline popup (`hasPendingFleetInvitation`) | Plan said "onboarding > self employed > vehicle > rent"; built as a hub card because Bridge onboarding runs in the webview |
| Finance | Not done | Out of scope |

---

## 0. TL;DR

- `RENTAL_FLEET` **already exists**. It is in the enum, the dashboard role `RENTAL_FLEET` (access type `RENTAL_FLEET_OWNER`) and registration. It is **live in NY prod** as 3 Bangalore fleets, one of them active: **Mahila Shakti**, `6b225046-0bca-426c-be6f-b0922d0820aa`, with hundreds of driver associations updated up to Oct 2026. Every rule below that keys off `RENTAL_FLEET` will hit that fleet on deploy. **Decide its fate first** (see §5).
- Most of the doc is achievable without new config tables:
  - **DVC by fleet type:** no new rows and no primary-key change. Add a "rental fleet driver" notion to `docAppliesToDriver`, and turn off vehicle docs per driver.
  - **FVC (FINOMAD agreement only):** needs one new nullable column on `fleet_owner_document_verification_config`. Today it is keyed by `role`, and rental fleets share role `FLEET_OWNER` with normal fleets.
- **Company Ownership is the dangerous part.** Money flows to whichever fleet the driver is actively linked to (`ride.fleetOwnerId`). Storing the field is harmless. Wiring it into finance changes who gets paid for existing rental-fleet rides. Ship the field in phase 1 and do the finance wiring in phase 2, behind a flag.
- Two items in the doc conflict with current prod behaviour and need product sign-off:
  1. "Approve/Reject only for rental fleets": EU prod normal/business fleets use this flow today.
  2. "Self-employed driver can be added": this is blocked today for fleets in Bangalore, by config.

---

## 1. Current state (verified in code)

| Concept | Where | Today |
|---|---|---|
| Fleet type | `spec/Storage/FleetOwnerInformation.yaml:80` | `RENTAL_FLEET \| NORMAL_FLEET \| BUSINESS_FLEET`. Duplicated in `RegistrationV2.yaml:164`, `Operator/API/Driver.yaml:340` and dashboard `Registration.hs:174` (which also has `BOAT_FLEET`) |
| Driver doc config (DVC) | `spec/Storage/DriverOnboarding.yaml:740-889` | PK `(city, vehicleCategory, documentType)`. `applicableTo ∈ {FLEET, INDIVIDUAL, FLEET_AND_INDIVIDUAL}` is **not** in the key and is never used for fetching. Only `docAppliesToDriver` reads it (`src/SharedLogic/DriverOnboarding/Common.hs:102`) |
| Fleet doc config (FVC) | `DriverOnboarding.yaml:1470-1525` | PK `(city, documentType, role)`. `castFleetTypeToRole RENTAL_FLEET = FLEET_OWNER` (`Domain/Action/Dashboard/Fleet/RegistrationV2.hs:347`), so rental fleets cannot have their own docs |
| Driver onboarding type | `DriverInformation.onboardingAs` | `FLEET_DRIVER \| INDIVIDUAL`. All writes go through `SharedLogic/DriverOnboarding/OnboardingComms.hs:87-133` |
| Fleet type / vehicle ownership / company ownership on the driver | — | **Do not exist** on `driver_information` or `fleet_driver_association` |
| Vehicle docs in enablement | `OnboardingFlags/Flow.hs:213` | `includeVehicleDocs` is **city-wide** (`separateDriverVehicleEnablement`) |
| Join request / consent | `fleet_driver_association` | No status enum. State is inferred from `isActive` / `requestReason` / `responseReason` / `associatedTill` |
| Money flow to fleet | `Domain/Action/Beckn/Confirm.hs:157` and 4 other call sites | `mFleetOwnerId <- QFDA.findByDriverId driver.id True`, then `initializeRide`. Wallet, ledger, prepaid, subscription and cash-hold all follow `ride.fleetOwnerId` |
| Existing RENTAL_FLEET side effects | | Stripe business type `Individual` (`SharedLogic/PersonBankAccount.hs:226`). Never auto-enabled at registration (`enableFleetIfPossible` → `False`). Dashboard role `RENTAL_FLEET` in prod, which the seed gives full `fleet.*` capabilities plus `finance.adjustment.write` |

---

## 2. Requirement-by-requirement plan

### A. Fleet onboarding: Rental Fleet with only the details page and the FINOMAD agreement

**Problem.** FVC is keyed by role, and rental fleets resolve to role `FLEET_OWNER`. On top of that, RegistrationV2 hard-requires PAN and Aadhaar to be VALID for every fleet type (`RegistrationV2.hs:146-166`), and `enableFleetIfPossible` only knows PAN/Aadhaar/GST.

**Proposal**

1. Add `fleetTypes: Maybe [FleetType]` to `FleetOwnerDocumentVerificationConfig`. It is nullable and not part of the key.
   - Rule: a rental fleet uses only rows whose `fleetTypes` contains `RENTAL_FLEET`.
   - Every other fleet uses rows where the column is NULL or contains its own type.
   - Existing rows stay NULL, so nothing changes for current fleets.
2. Add a new `DocumentType` `BusinessAgreement`. Keep the name generic rather than FINOMAD-specific; the title comes from the config row and translations.
3. Seed one FVC row per city: `BusinessAgreement`, `role=FLEET_OWNER`, `fleetTypes={RENTAL_FLEET}`, `isMandatory=true`.
4. Apply the filter in all three places that pick fleet configs:
   - `SharedLogic/DriverOnboarding/Status.hs:918-944`
   - `enableFleetIfPossible` (`RegistrationV2.hs:263-268`)
   - the dashboard config API (`Dashboard/Fleet/Onboarding.hs:83-110`), whose enum currently only has NORMAL/BUSINESS
5. Skip the PAN/Aadhaar hard check for `RENTAL_FLEET` in RegistrationV2. Give `enableFleetIfPossible` a `RENTAL_FLEET` branch: enable when all mandatory rental FVC docs are valid.
6. Fix the existing inconsistency: the PAN/Aadhaar/GST/Udyam verification paths call `enableFleetIfPossible (castRoleToFleetType person.role)`. That always passes `NORMAL_FLEET`, so a rental fleet can currently be auto-enabled through these paths. Read `fleetOwnerInfo.fleetType` instead.

_Rejected alternative: a new `Person.Role` for rental fleets. Too much code branches on `role ∈ {FLEET_OWNER, FLEET_BUSINESS}`._

### B1. Fleet type when fetching DVC: rental fleet drivers get every section except vehicle docs

The doc says to "replicate configs from INDIVIDUAL and FLEET_AND_INDIVIDUAL". **That is not possible as written.** DVC's primary key has no `applicableTo` or fleet type, so you cannot add a second row with the same document type for rental drivers.

**Proposal (no new DVC rows, no PK change)**

1. Replace `docAppliesToDriver :: Maybe Bool -> …` with `Maybe DriverFleetKind`, where `DriverFleetKind = IndividualKind | FleetKind | RentalFleetKind`.
   - `RentalFleetKind` matches `INDIVIDUAL` and `FLEET_AND_INDIVIDUAL`. For driver-side docs, a rental driver is treated as self-employed.
   - Callers to update: `Common.hs:162` and `:298`, `Status.hs:180-184` and `:361-366`, `:1011-1013`, `OnboardingFlags/Flow.hs:196-205`, `Dashboard/Operator/Driver.hs:361`.
   - Fleet kind is resolved from the driver's active or pending association → `fleet_owner_information.fleet_type`. Once B2 lands, read it from the new DI fields instead.
2. Make `includeVehicleDocs` per driver: `separateDriverVehicleEnablement /= Just True && driverKind /= RentalFleetKind`.
   - Primary site: `Flow.hs:213`.
   - Legacy branch: `Status.hs:631-681`.
   - Optionally hide vehicle docs from the list as well: `Status.hs:567` and `Domain/Action/UI/DriverOnboardingV2.hs:296-325`.
3. Expose `applicableTo`-style info to the app so the client stops showing the vehicle section. The client already filters by `applicableTo` (`DriverOnboardingV2.hs:187`).

**Product to confirm:** "all sections except vehicle docs" means rental drivers get exactly the INDIVIDUAL driver-doc set. If they need a *different* mandatory set (for example, RC optional but some other doc mandatory), that does require a DVC key change, which is much bigger.

### B2. Driver Information: Onboarded As, Fleet Type, Vehicle Ownership, Company Ownership

1. New nullable columns on `driver_information`:
   - `fleet_type` (FleetType)
   - `vehicle_ownership` (`OWN | RENT`)
   - `company_ownership` (`DRIVER | FLEET`)
2. Resolution, implemented as one pure function `resolveOwnership :: Maybe FleetType -> (VehicleOwnership, CompanyOwnership)`:
   - `NORMAL_FLEET`, `BUSINESS_FLEET` → `OWN`, `FLEET`
   - `RENTAL_FLEET` → `RENT`, `DRIVER`
   - Individual (no fleet) → **not specified in the doc**. Suggest `OWN`, `DRIVER`; needs a decision.
3. Write it in **one place**: `setOnboardingAs` / `setOnboardingAsWithoutLock` (`OnboardingComms.hs:87-133`). Every path that links or unlinks a fleet already goes through there (17 call sites listed in the investigation). Also re-resolve on association approve (`Dashboard/Fleet/Driver.hs:4550`), consent (`Domain/Action/UI/WMB.hs:541`) and end (`OnboardingComms.hs:110-133`).
4. These are denormalised copies of the fleet's type. If a fleet's type changes (`RegistrationV2.hs:544-546`, `Fleet/Driver.hs:2639` and `:4782`), its drivers must be re-resolved, or the values drift.
5. **Backfill** active `FLEET_DRIVER`s from their active association. In NY prod that is only about 322 drivers updated recently, plus Mahila Shakti's drivers.
6. "Used in status handler": add the four fields to the status response (`Status.hs:711-718`) and use `DriverFleetKind` from B1.

### Company Ownership → finance (keep separate from onboarding)

- Today every active fleet driver's rides settle to the fleet: `ride.fleetOwnerId` from the active fleet driver association. The consumers are cash wallet hold (`SharedLogic/Ride.hs:229`, `Finance/Wallet.hs:686`), the ledger counterparty (`buildFinanceCtx`), prepaid (`Finance/Prepaid.hs:1118, 1182`) and subscription consumption (`Finance/SubscriptionConsumption.hs:132-138`).
- `company_ownership = DRIVER` therefore means "don't settle to the fleet even though the driver is linked to it".
- **Recommendation:** keep `ride.fleetOwnerId` as is. The rental fleet still needs to see its drivers' rides on the dashboard. Add `companyOwnership` to the finance context instead, and branch in the finance consumers. Do **not** null `mFleetOwnerId` at the 5 `initializeRide` call sites.
- **Ship it behind a transporter-config flag.** The day it is turned on in Bangalore, Mahila Shakti's rides switch from fleet settlement to driver settlement. Finance should sign off.

### 3. Fleet owner list API: vehicle ownership `OWN | RENT`

- **API:** `GET /fleetOwner/list` (driver-app token; `Domain/Action/UI/FleetOwnerList.hs`). The dashboard mirror is in `Fleet/Driver.hs:3904-3940`.
- **No new storage.** Derive `vehicleOwnership` from `fleetType` with the same `resolveOwnership`. Add a `vehicleOwnership` query param that maps to a `fleet_type` filter in `Storage/Queries/OnboardingList/FleetList.hs:52`.
- Add the response field to `FleetOwnerListItem` in both specs (`spec/API/FleetOwnerList.yaml`, `spec/ProviderPlatform/Fleet/API/Driver.yaml:~1847`).
- The app's "onboarding > self employed > vehicle > rent" step calls it with `vehicleOwnership=RENT`.
- **Prod impact:** additive. Old clients ignore the new field.

### 4. Control centre: show company ownership and vehicle ownership

- Add the new DI fields to the dashboard driver-info responses that control centre reads (driver info by phone/id; Operator `Driver.hs:1019` already has a `castToApiFleetType`).
- The frontend change is in the control-center repo.
- Additive.

### 5. Which API runs when a driver taps a rental fleet

- **Driver sends the request:** `POST /driver/linkToFleet` with `{fleetOwnerId, onboardingVehicleCategory, requestReason}` (`spec/API/DriverOnboarding.yaml:529`, handler `DriverOnboardingV2.hs:1644-1675`). It:
  - sets `onboardingAs = FLEET_DRIVER`;
  - creates an **inactive** association with `requestReason` set (defaulting to "Driver requested to join fleet").
- **Fleet decides:** `POST /fleet/approveDriver {driverId, approve, reason}` (`Fleet/Driver.hs:4535-4581`). On approve it ends the driver's other associations and activates this one; on reject it sets `associatedTill = now`. A push is sent either way.
- **Driver withdraws:** `linkToFleet` with `isRevoke = true`.

### 6 & 7. Onboard Rentacab and its vehicles; attach a driver list to it

- Onboard Rentacab through RegistrationV2 with `fleetType = RENTAL_FLEET` rather than SQL. That way the dashboard role (`RENTAL_FLEET_OWNER` → prod role `RENTAL_FLEET`) and the FVC flow are set up correctly.
- **Don't attach drivers with raw SQL.** A raw insert into `fleet_driver_association` leaves out:
  - `driver_information.onboarding_as` and the new B2 fields;
  - the onboarding-flags recompute;
  - KV/Redis state, because these tables are written through the KV connector, so direct DB writes can be invisible or overwritten.
- **Instead,** use the bulk add API `POST /fleet/addDrivers` (`Fleet/Driver.hs:3680`) as the Rentacab owner or an admin. Or write a one-off script that calls the same SharedLogic.
  - Bulk add creates **pending** invites (driver consent required, SMS sent).
  - If the drivers should be active immediately, the script must also run the approve path.
- **Prerequisite** (see §9): most of these drivers are self-employed. With current Bangalore config, a fleet actor cannot move an `INDIVIDUAL` driver to `FLEET_DRIVER`.

### 8. Approve/Reject driver join requests from the Fleet Dashboard, rental fleets only

- This already exists (`/fleet/approveDriver`) for **all** fleet types.
- **⚠ Prod conflict:** in EU prod, 4 normal/business fleets use driver-initiated requests today: 95 drivers approved and 14 pending or rejected. Restricting the endpoint to rental fleets would break them.
- **Recommendation:** leave the backend open to all fleet types. Show or hide the UI by fleet type if product insists.
- NY prod ClickHouse shows no driver-initiated requests. The replica may not populate `request_reason`, so verify on NY Postgres before relying on this.

### 9. Fleet Dashboard for a rental fleet

**Business | Rental toggle on the details page**
- The backend already accepts `fleetType = RENTAL_FLEET` in RegistrationV2.
- The docs shown come from §A.

**Module access: City Operations → Driver list and Vehicle list only**
- Access is capability-based (`app/dashboard/Lib/src/Tools/Auth/Capability.hs:155-189`). Prod role `RENTAL_FLEET` (id `31c8df60-84e9-b1ef-b34a-a299aec654d0`) is seeded with all `fleet.*` read/write capabilities, analytics, `finance.fleet.read` and `finance.adjustment.write`.
- Required driver-list actions (consent accept/reject, resend consent, add driver) need `fleet.driver.write` / `fleet.onboarding.write`, not just read.
- **Do not** use the `city-operations.*` capabilities. They are city-scoped and would expose every driver and vehicle in the city.
- **Approach:** reduce the capabilities of the `RENTAL_FLEET` role to `fleet.driver.read`, `fleet.vehicle.read` and the specific write capabilities above. The menu itself is a frontend concern, keyed by access type.
- Capabilities are coarse. Each one also unlocks 6–8 sibling endpoints. Locking down to exactly two screens needs new, narrower capabilities (regenerate with `generate_capability_seed.py`, per `0017-capability-backfill.sql`).
- **⚠ Prod impact:** Mahila Shakti's dashboard users hold this role and lose everything else the moment the role is trimmed.
- `findByDashboardAccessType RENTAL_FLEET_OWNER` picks an arbitrary row if several roles share that access type. NY prod has exactly one today; keep it that way, or look up by name.

**Add driver rules vs today (Bangalore NY: overwrite and unified flags are all off)**

| Rule in doc | Today | Change |
|---|---|---|
| Driver under another fleet → not added | ✅ Already enforced: `ensureNoActiveFleetAssociation` always runs for `LinkToFleet` (`OnboardingFlags/Checks.hs`), and `merchant.overwrite_association = false` for every NY merchant | None. Make sure the error is surfaced per row in bulk upload |
| Self-employed driver → can be added | ❌ Blocked: `driverOnboardingSettableByFleet` rejects a fleet actor setting `onboardingAs` on an `INDIVIDUAL` driver unless `allowFleetToLinkIndividualDriver` is true (NULL in Bangalore) | Add a rental exception in the guard (actor's fleet type is `RENTAL_FLEET`). **Don't** flip the city flag, because that would also let normal fleets take self-employed drivers |
| Non-enabled driver → allowed | ✅ No enabled check on add-driver | None |

**"Fleet status" → "Consent Status", plus "Consent By"**
- The backend has no status field; the frontend derives it.
- Add explicit derived response fields on `GET /fleet/driverAssociation` and `GET /fleet/getAllDriver`:
  - `consentStatus`: `PENDING | ACCEPTED | REJECTED`
  - `consentBy`: `FLEET | DRIVER`
- Derivation:
  - `requestReason` set → the driver initiated → **consent is by the FLEET** → show Accept/Reject.
  - `requestReason` NULL → the fleet invited → **consent is by the DRIVER** → show Resend Consent.
- Using `requestReason` to tell these apart is fragile. A new `initiated_by` column on the association is safer. Existing rows can be backfilled from `requestReason IS NOT NULL`.
- **Resend consent does not exist.** Add `POST /fleet/driver/{driverId}/resendConsent`. It re-sends `sendOnboardingLinkSms` (`SharedLogic/DriverOnboarding/Common.hs:381`) for a pending, fleet-invited row, rate-limited like `checkAndUpdateAddDriverLimit`. Its SMS text goes through a `MessageKey` row (CLAUDE.md rule 12).

### 10. Filter: consent pending only

- `getAllDriver` already has `fleetDriverAssociationConsent`. But `False` means *only* driver-initiated pending requests (`Fleet/Driver.hs:850-855`). Fleet-invited pending rows can't be filtered at all.
- **Don't change that param's meaning.** Prod dashboards use it today.
- Add new `consentStatus` / `consentBy` query params, mirrored on `driverAssociation`. Note that `hasRequestReason = False` is a no-op in one query path (`FleetDriverAssociationExtra.hs:910`).

### 11. Onboarding status page for consent pending or rejected

- There is no state for this today. `CONSENT_DENIED` is DigiLocker-only, and `DisabledReasonFlag` has no consent value.
- Add a `fleetConsentStatus: Maybe (PENDING | REJECTED | ACCEPTED)` field to the status response. Compute it from `recentFleetInfo` (`Status.hs:1698-1724`), which already carries isActive, requestReason, responseReason and associatedTill. Return it only when the driver kind is rental, or for all drivers; it is additive either way.
- The app shows the waiting or rejected screen from that field. Its text uses translation keys.

---

## 3. Production impact matrix

| Change | NY prod | EU prod | Master |
|---|---|---|---|
| New nullable DI / FVC columns, new enum values | Additive (migration only) | Additive | Additive |
| `RENTAL_FLEET` → rental driver kind (no vehicle docs; driver docs as INDIVIDUAL) | **Mahila Shakti drivers' enablement criteria change.** Vehicle docs stop being required. Drivers previously blocked only on vehicle docs could become enabled | None (0 rental fleets) | 1 disabled rental fleet |
| FVC `fleetTypes` filter | Existing 3 rental fleets would need the BusinessAgreement doc to (re)enable. Already-enabled ones are unaffected unless re-evaluated | None | Low |
| Company ownership wired into finance | **Mahila Shakti ride settlement switches fleet → driver.** Behind a flag, needs finance sign-off | None | Test here first |
| `RENTAL_FLEET` role capability trim | **Mahila Shakti dashboard users lose access to other modules** | Role exists? Check the EU dashboard DB (not checked) | — |
| Approve/Reject restricted to rental | — | **Breaks 4 fleets using driver requests** → don't restrict in the backend | — |
| Self-employed exception in the add-driver guard | Rental fleets only | Rental fleets only | — |
| New consent fields, filters and endpoint | Additive | Additive | Additive |

Supporting numbers:
- **NY prod:**
  - Fleets: `NORMAL_FLEET` 958, `BUSINESS_FLEET` 8, `RENTAL_FLEET` 3 (Bangalore, `NAMMA_YATRI_PARTNER`).
  - DVC `applicable_to`: almost entirely `INDIVIDUAL`; `FLEET_AND_INDIVIDUAL` only for CAR in 2 cities.
  - Bangalore `transporter_config` onboarding flags (`unified_onboarding_flags_recompute`, `enable_bot_flow`, `allow_fleet_to_link_individual_driver`, `default_onboarding_as`, `separate_driver_vehicle_enablement`, `looking_for_fleet_supported`): **all NULL**, i.e. the legacy path.
- **EU prod:**
  - Fleets: `BUSINESS_FLEET` 156, `NORMAL_FLEET` 20, no rental.
  - DVC (CAR only): `INDIVIDUAL` 48, `FLEET_AND_INDIVIDUAL` 19.
  - FVC roles: `FLEET_OWNER` / `FLEET_BUSINESS`.
  - Drivers by `onboarding_as`: `FLEET_DRIVER` 544, `INDIVIDUAL` 225, NULL 507.
- **Master:** `NORMAL_FLEET` 2151, `BUSINESS_FLEET` 351, `RENTAL_FLEET` 1 (disabled).

---

## 4. Suggested phasing

1. **Phase 1 (additive, safe):**
   - B2 columns, the resolver and backfill. No finance wiring yet.
   - FVC `fleetTypes` and the BusinessAgreement doc type.
   - Fleet owner list `vehicleOwnership`.
   - Consent fields, filters and the resend endpoint.
   - Status-page `fleetConsentStatus`.
   - Control-centre fields.
2. **Phase 2 (behavioural, gated per city):**
   - Rental driver kind: DVC applicability and per-driver vehicle docs.
   - Rental exception in the add-driver guard.
   - RegistrationV2 PAN/Aadhaar bypass for rental.
   - Trimmed `RENTAL_FLEET` capabilities.
   - Rentacab onboarding plus the driver attach script.
3. **Phase 3 (finance):** company ownership drives settlement, behind a flag, after finance sign-off.

## 5. Decisions needed before coding

1. **Mahila Shakti and the 2 legacy Bangalore rental fleets.** Either reclassify them to `NORMAL_FLEET` (and move their dashboard users to role `FLEET`), or accept the new rental behaviour for them, including the settlement change.
2. Ownership values for self-employed drivers (suggested `OWN` / `DRIVER`).
3. Rental drivers' doc set = exactly the INDIVIDUAL driver docs? (If not, DVC needs a key change.)
4. Keep approve/reject available to all fleets in the backend (EU prod uses it)?
5. Add an explicit `initiated_by` column on the fleet driver association, or derive from `requestReason`?
6. Who triggers the Rentacab driver attach, and should those drivers be active immediately or wait for consent?

---

## 6. API contract (backend ↔ UI) — added 2026-12-02

Legend: **exists** = already in prod, UI can use today · **add** = backend change needed.

| # | UI ask | Endpoint (spec) | Today | Change |
|---|---|---|---|---|
| i | addFleet + fleetType | Fleet self-register `RegistrationV2` (`spec/ProviderPlatform/Fleet/API/RegistrationV2.yaml`, `fleetType: Maybe FleetType`) · Operator add `POST /fleet/register` (`Operator/API/FleetManagement.yaml`) | **exists** — `RENTAL_FLEET` already accepted, role → `RENTAL_FLEET_OWNER` | add: skip PAN/Aadhaar hard-check for RENTAL (`RegistrationV2.hs:146-166`) so "details + FINOMAD agreement only" can complete |
| ii | fleetOperatorInfo + fleetType | `GET /fleetOperatorInfo` → `FleetOwnerInfoRes` (`Fleet/API/Driver.yaml:926, 2246`) | **exists** — `fleetType: "!Text"` already in response | none |
| iii | configs: fleet `role=RENTAL_FLEET`; driver same call | Fleet: `GET /onboarding/document/configs?role=` (`Fleet/API/Onboarding.yaml:25`, enum `:156`) · Driver: `GET /onboarding/configs` | Fleet enum is only `NORMAL_FLEET, BUSINESS_FLEET` | add `RENTAL_FLEET` to enum → role `FLEET_OWNER` + FVC rows with `fleetTypes ∋ RENTAL_FLEET` only. Driver call: **no new param** — server reads caller's `driver_information.fleet_type` and returns rental scope (individual docs, no vehicle docs, `applicableTo` rewritten to `FLEET_AND_INDIVIDUAL`) |
| iv | DriverInfo: onboardingAs + fleetType (+ ownership?) | Driver app driver profile → `DriverInformationRes` (`src/Domain/Action/UI/Driver.hs:429`, has `onboardingAs` at :553) | `onboardingAs` only | add `fleetType`, `vehicleOwnership`, `companyOwnership` (all `Maybe`). UI keys **onboarding** on `vehicleOwnership == RENT` (or `fleetType == RENTAL_FLEET`); `companyOwnership` is for **finance** screens only — needed later, cheap to send now |
| v | fleetOwnerList + fleetType or vehicleOwnership | `GET /fleetOwner/list` (`spec/API/FleetOwnerList.yaml`) | **exists** — `fleetType` query filter + `fleetType` in each item | none required: UI calls `?fleetType=RENTAL_FLEET` for the rent flow. Optional add: `vehicleOwnership` item field + filter (derived from fleetType, no column) |
| vi | driverList + consentStatus + consentBy (+ pending filter, item 10) | Fleet dashboard `GET /fleet/getAllDriver` (`Fleet/API/Driver.yaml:280`; already has `fleetDriverAssociationConsent`) and/or `GET /fleet/driverAssociation` (`:748`) | no status fields; `fleetDriverAssociationConsent=false` returns only **driver-initiated** pending | add to each item: `consentStatus: PENDING\|ACCEPTED\|REJECTED`, `consentBy: FLEET\|DRIVER` (from new `fleet_driver_association.initiated_by`; legacy rows fall back to `requestReason IS NOT NULL ⇒ FLEET`). add query filters `consentStatus`, `consentBy`. Keep existing param semantics unchanged |
| vii | linkToFleet → approveDriver after rental-vehicle selection | `POST /driver/linkToFleet` (`spec/API/DriverOnboarding.yaml:530`) · `POST /fleet/approveDriver` (`Fleet/API/Driver.yaml:1427`, `{driverId, approve, reason}`) | **exists** — linkToFleet already flips `onboardingAs` INDIVIDUAL → FLEET_DRIVER and creates a pending row; approveDriver activates / rejects | add: linkToFleet writes `fleet_type` + ownership and `initiated_by = DRIVER_INITIATED`; approve/reject re-resolve ownership (reject → back to individual values) and trigger flag refresh. Bulk add writes `FLEET_INITIATED` |
| — | Resend consent (consentBy = DRIVER) | — | **does not exist** | add `POST /fleet/driver/{driverId}/resendConsent` (re-sends onboarding-link SMS for a pending fleet-initiated row) |
| — | Status page for pending / rejected consent (item 11) | Driver app status API | no such state | add `fleetConsentStatus: PENDING\|ACCEPTED\|REJECTED` (+ fleet name) to status response, from latest association |

### Rule for item 10 (keep ownership in sync with onboardingAs)
All `onboardingAs` writes go through `setOnboardingAs` (`SharedLogic/DriverOnboarding/OnboardingComms.hs:87-133`). Ownership is written there too:
- `INDIVIDUAL` → `fleetType = Nothing`, `vehicleOwnership = OWN`, `companyOwnership = DRIVER_OWNED` *(individual values not in the product doc — confirm)*.
- `FLEET_DRIVER` → needs the fleet: callers that link a fleet pass `fleetOwnerId` (new variant `setOnboardingAsForFleet`), values from `Domain.Types.FleetType.fleetTypeOwnership` (NORMAL/BUSINESS → OWN/FLEET_OWNED, RENTAL → RENT/DRIVER_OWNED).
- `setOnboardingAs` is called *before* the association row is created in linkToFleet (`DriverOnboardingV2.hs:1669-1671`), so the fleet id must be passed in, not looked up.
