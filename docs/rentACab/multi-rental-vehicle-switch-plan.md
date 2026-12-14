# Multiple rental fleets + own vehicle: switch by vehicle

Status (2026-12-08): plan reviewed, nothing built. Based on `main` at `7b0091c25c`.

## 1. What we are building

- A driver can have **their own vehicle(s)** and be accepted by **several rental fleets** at the same time.
- The driver picks a vehicle, and the mode follows the vehicle:
  - own vehicle → **individual**
  - vehicle of rental fleet X → **driver of fleet X**
- **Normal and business fleets stay exclusive**, as today: no other links and no switching.
- A switch is only allowed into a mode whose documents are complete, so it never disables the driver.

## 2. Decisions

| # | Decision |
|---|---|
| D1 | **One active link.** `isActive = true` is the link the driver drives under right now, and all existing readers of "the driver's fleet" keep working unchanged. |
| D2 | **Standing links use the existing columns.** Standing = `isActive = false`, `consentGiven = Just True`, `associatedTill > now`. No new column. |
| D3 | **Switching happens on vehicle activation.** It goes through the existing `linkRCStatus` activate call. The backend swaps the links and sets `onboardingAs`. |
| D4 | **Only rental fleets can be standing**, checked on the fleet's company ownership `DriverOwned` so future renting fleet types are covered. |
| D5 | **UI has two lists.** (a) vehicles: the existing `getAllLinkedRCs` plus "Add yours" (the existing RC registration). (b) consented rental fleets: new. No browsing of all of a fleet's vehicles; a fleet vehicle appears once the fleet assigns it to the driver. |
| D6 | **Documents are per mode, shared where they overlap.** A mode is ready when its document set (resolved for that mode's onboarding type) is complete. Driver-side documents count once for every mode. |

### Link states (one row per driver and fleet)

| State | isActive | consentGiven | associatedTill |
|---|---|---|---|
| Pending | false | NULL | > now |
| Active | true | Just True, or NULL for old and direct links | > now |
| Standing | false | Just True | > now |
| Ended | false | any | <= now |

## 3. Facts from the code (main)

| Fact | Where |
|---|---|
| A ride's fleet comes from the **active link**, not the vehicle. D1 + D3 keep these in step. | `Domain/Action/UI/Ride.hs:424`, `SharedLogic/Ride.hs:690` |
| 39 call sites in 25 files read the active link with `findByDriverId … True` (limit 1). With D1 none of them change. | `Storage/Queries/FleetDriverAssociationExtra.hs:357` |
| A driver can already have several linked RCs, with one active. `activateRC` swaps the active one and forces the driver offline if the category changes. | `VehicleRegistrationCertificate.hs:904,1165` |
| A fleet RC is usable only if `rc.fleetOwnerId` equals the **active** link's fleet. | `RCTakeoverVerification.hs:251` (`rcLinkCheck`) |
| Required documents are picked by onboarding type (`Individual …`, `FleetOnboarding (Fleet RENTAL_FLEET)`, `AnyFleet`). | `DriverOnboarding/DocConfigs.hs` (`resolveDocConfigs`) |
| An RC registered from the driver app is the driver's own: the fleet tagging only runs for fleet or dashboard calls. | `VehicleRegistrationCertificate.hs:184,317,554` |
| **Accepting a request today ends every active link and activates the new one at once.** The fleet's approve and the driver's consent both call `endDriverAssociationsKeepingInviteFrom` and set `onboardingAs = FLEET_DRIVER`. | `Fleet/Driver.hs:4592` (`acceptDriverRequest`), `WMB.hs:545` |
| **Accepting can also remove the driver's own vehicles.** This happens when `blockDriverOwnRCForFleetDrivers` or `merchant.overwriteAssociation` is set. | `WMB.hs:547`, `Fleet/Driver.hs:4595` |
| **`blockDriverOwnRCForFleetDrivers` blocks a driver with an active fleet link from registering or linking their own RC.** | `VehicleRegistrationCertificate.hs:278`, `SharedLogic/DriverOnboarding.hs:313` |
| `rcLimit` caps how many valid RCs a driver can link (own + assigned fleet RCs). | `VehicleRegistrationCertificate.hs:270` |
| For rental and individual alike, the driver is the finance owner, so a switch doesn't move money. Only the ride's fleet attribution changes. | `resolveFinanceFleetOwnerId` |

## 4. Flows

### 4.1 Switch vehicle (core)
1. The driver taps a vehicle → `linkRCStatus isActivate=true` (existing).
2. The backend works out the target mode from `rc.fleetOwnerId`:
   - `Nothing` → individual
   - fleet X → X must be a standing or active link of the driver
3. If the target mode isn't ready → `MODE_NOT_READY` plus the missing documents.
4. Under the RC activation lock, refusing during a live ride:
   - current active link → standing (write `consentGiven = Just True`)
   - target standing link → active (flip the same row)
   - set `onboardingAs`, then sync LTS and analytics through the existing link helpers
5. The existing RC activation runs, and the flags are recomputed for the new mode.

### 4.2 Join one more rental fleet ("Rent a cab")
1. `linkToFleet` → pending. On main this already leaves `onboardingAs` alone and allows several pending requests to different fleets (the guard checks active links only). A second request to a fleet the driver is pending or standing with is refused (`DriverOnboardingV2.hs:1722`).
2. The fleet approves, or the driver consents to a fleet invite. **Change for rental links when the driver already drives:** the link becomes **standing**:
   - don't end the current active link
   - don't set `FLEET_DRIVER`
   - don't remove their own RCs
3. The fleet now appears in "consented rental fleets". Its vehicles appear once it assigns them.
4. A driver with nothing active yet (first-time rental) works as today: the link becomes active.

### 4.3 Rental driver adds their own vehicle
1. "Add yours" → existing RC registration (own RC). **Change:** `blockDriverOwnRCForFleetDrivers` doesn't apply when the active link is `DriverOwned`.
2. The own-vehicle mode shows the missing individual documents (the individual set minus the documents already verified). For NY Bangalore: RC, Fitness, Insurance, PUC, Permit (+ Permissions).
3. Once ready, it can be selected (4.1).

### 4.4 Link ends
- Ending the **active** rental link (fleet unlinks or driver leaves) while the driver has another ready mode → fall back to it (own vehicle first, then the newest standing link). Otherwise, as today.
- Ending a **standing** link → the row is just ended, and the driver's mode doesn't change.

## 5. Backend build list

| # | Change | Files (main) | Size |
|---|---|---|---|
| B1 | Pending readers skip standing rows: add `consentGiven IS NULL` to the inactive-row queries (`findByDriverId/findAllByDriverId/findByDriverIdAndFleetOwnerId` with `False`, `findAllInactiveDriverByFleetOwnerId(s)`, `findAllDriverByFleetOwnerIdAndMbIsActive (Just False)`, `consentPending`). `findDriverFleetType` prefers pending over standing. | `Storage/Queries/FleetDriverAssociationExtra.hs`, `Management/Driver` list filter | S |
| B2 | New queries `findStandingByDriverId`, `findStandingByDriverIdAndFleetOwnerId`; `activateStanding` / `toStanding` (update in place, LTS sync). | `FleetDriverAssociationExtra.hs` | S |
| B3 | Guard: rental links may coexist with standing rental links. Normal and business links are refused if any active or standing link exists, and the reverse. | `OnboardingFlags/Checks.hs` (`ensureNoActiveFleetAssociation`) | S |
| B4 | Mode readiness: `findDocConfigs` with a **target** onboarding type, plus a "missing documents for mode X" helper reusing the status document evaluation. | `DriverOnboarding/DocConfigs.hs`, `Status.hs` | M |
| B5 | Switch on activation (4.1): target mode, readiness check, link swap + `onboardingAs` under the lock; `rcLinkCheck` accepts a standing link's fleet RC. | `VehicleRegistrationCertificate.hs` (`linkRCStatus`, `validateRCActivation`), `RCTakeoverVerification.hs` | M |
| B6 | Accept as standing (4.2): in `acceptDriverRequest` and the WMB consent, for a `DriverOwned` fleet when the driver already has a usable mode, skip ending links, `FLEET_DRIVER` and RC removal, and set `consentGiven` without activating. (`linkToFleet` needs no change.) | `Fleet/Driver.hs:4586`, `WMB.hs:540`, `OnboardingComms` | M |
| B7 | Own RC for a rental driver (4.3): exempt `DriverOwned` active links from `blockDriverOwnRCForFleetDrivers`. | `VehicleRegistrationCertificate.hs:278`, `SharedLogic/DriverOnboarding.hs:313` | S |
| B8 | Link end fallback (4.4). | `endFleetDriverAssociation` callers / `resetOnboardingAsIfNoFleet` | M |
| B9 | API: `fleetLinks: [FleetInfo + linkState PENDING/ACTIVE/STANDING]` on `/ui/driver/profile` (+ driver/info), keeping `activeFleet`/`fleetRequest` (see `multi-rental-ui-plan.md` U3); mode readiness (`ready`, `missingDocuments`) per own vehicle / fleet; error `MODE_NOT_READY`. | `spec/API/…` + generator, `UI/Driver.hs` | M |
| B10 | Fleet dashboard: standing drivers show as "linked, driving elsewhere", not pending and not inactive. | Fleet driver list / `driverAssociation` | S |
| B11 | Client feature `MULTI_RENTAL` (CLAUDE.md rule 13): accept-as-standing (B6) only for apps that declare it, and old apps keep today's behaviour. Translations for new errors and pushes (rule 12). | `SharedLogic.ClientFeatures`, `TranslationKeys.hs` | S |
| B13 | `/fleet/consent` and `/fleet/consent/decline`: optional `{fleetOwnerId}` body (today the backend takes the newest pending link, `WMB.hs:505,531`, which is ambiguous with several invites). | `spec/API/WMB.yaml`, `WMB.hs` | S |
| B14 | Status `VehicleDocumentItem` += `fleetOwnerId`, `fleetName` so the app can label own vs fleet vehicles. | `Status.hs`, `VehicleDocs.hs`, status API type | S |
| B15 | (optional) `GET /driver/fleet/rcs` += `fleetOwnerId`, limited to Active/Standing links. | `DriverOnboardingV2.hs:1668`, spec | S |
| B12 | Integration suite: switch own ↔ rental A ↔ rental B, accept while driving, not-ready refusal, normal fleet exclusivity, pending vs standing in fleet lists. | `dev/integration-tests/collections/RentalFleetFlow/` | M |

No DDL (D2). No change to finance code: a ride's fleet follows the active link, which now follows the vehicle.

## 6. Frontend (for the UI team)

- **Vehicles:** `getAllLinkedRCs` → group by `rcDetails.fleetOwnerId` (own when null), mark `rcActive`, show readiness from B9. "Add yours" = existing RC registration. Tap = `linkRCStatus` activate; on `MODE_NOT_READY` show the missing documents.
- **Consented rental fleets:** `consentedFleets` from B9, with "Rent a cab" to request one more.
- Send `x-client-features: MULTI_RENTAL`.

## 7. Product answers (2026-12-08)

1. **Several pending requests are allowed.** A driver can have pending requests and standing links with several rental fleets, and every consented fleet's assigned vehicles show in the vehicle list. Works on main today, nothing to build.
2. **A consented fleet isn't necessarily active.** The driver decides which fleet is active by picking a vehicle from that fleet. A consented fleet with no vehicle assigned to the driver just shows in the consented list.
3. **Enabled and onboarding flags keep today's logic.** When the active link ends, the recompute is the same as today, so B8 is only the onboarding-mode fallback and doesn't change the flags. A switch into a mode whose documents aren't complete is still refused (B5), so the flags don't flip because of a switch.
4. **`rcLimit` and fleet-assigned RCs:** to discuss during development.
5. **Rental documents are per fleet type.** This already matches the code: DVC rows are keyed by onboarding type `FleetOnboarding (Fleet RENTAL_FLEET)` (`DocConfigs.resolveDocConfigs`), so every rental fleet in a city shares one document set. B4 resolves the documents for a target mode with that key; no per-fleet dimension.
6. **Standing fleets can't change the driver's state.** Assigning a vehicle only links the RC, and only the driver's own vehicle pick switches the active link. Details to discuss during development.

Also noted: a driver can already withdraw from a fleet whose link isn't active (`linkToFleet isRevoke`, `DriverOnboardingV2.hs:1712`), which covers leaving a standing fleet. After it, `resetOnboardingAsIfNoFleet` must count standing links (B8).
