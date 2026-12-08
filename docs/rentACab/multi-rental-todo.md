# TODO: Multiple rental fleets + own vehicle (switch by vehicle)

Logged 2026-12-08. Parked for later; nothing built.
Detail docs (same folder):
- `multi-rental-vehicle-switch-plan.md`: decisions D1–D6, flows, backend B1–B15
- `multi-rental-api-flow.md`: sequence diagrams, API change table
- `multi-rental-ui-plan.md`: driver app review U1–U13, screen changes, test plan

Base when planned: nammayatri `main` `7b0091c25c`, ny-react-native `origin/main` `85c4be9c3c`. **Re-check both before starting.** Line numbers in the docs may have moved.

## Decided
- [x] One active link (`isActive`); other accepted rental fleets are **standing** (`isActive=false`, `consentGiven=true`, not expired). No DDL.
- [x] The vehicle picks the mode: activating an own RC → individual; activating fleet X's RC → driver of fleet X (link swap + `onboardingAs`).
- [x] Only rental (`DriverOwned`) fleets can be standing; normal and business fleets stay exclusive.
- [x] A switch is allowed only into a mode whose documents are complete; flags keep today's logic.
- [x] Rental documents are per fleet type (existing DVC `onboardingType` key).
- [x] Several pending requests allowed; a standing fleet can't change the driver's state.
- [x] UI: vehicle list + "Add yours" + separate consented fleets list.

## Backend (nammayatri)
Start with B1–B5 (no product dependency).
- [ ] B1 Pending readers skip standing rows (`consentGiven IS NULL` in FDA Extra queries, `consentPending`, `findDriverFleetType`)
- [ ] B2 Standing queries + `toStanding` / `activateStanding` (in place, LTS sync)
- [ ] B3 Guard: rental links coexist; normal/business exclusive (`ensureNoActiveFleetAssociation`)
- [ ] B4 Documents for a target mode (`findDocConfigs` with target onboarding type, missing-docs helper)
- [ ] B5 Switch inside `linkRCStatus` (readiness, swap under lock, `rcLinkCheck` accepts standing fleet RC)
- [ ] B6 Accept as standing when the driver already drives (`acceptDriverRequest`, WMB consent)
- [ ] B7 Own RC allowed for rental drivers (exempt from `blockDriverOwnRCForFleetDrivers`)
- [ ] B8 Active link ends → fall back to own vehicle / newest ready standing; `resetOnboardingAsIfNoFleet` counts standing
- [ ] B9 Profile + driver/info `fleetLinks` (linkState, ready, missingDocuments) + `MODE_NOT_READY` error
- [ ] B10 Fleet dashboard: standing = "linked, driving elsewhere"
- [ ] B11 `MULTI_RENTAL` client feature gate + translations
- [ ] B12 Integration suite (RentalFleetFlow)
- [ ] B13 `/fleet/consent` + decline: optional `fleetOwnerId`
- [ ] B14 Status `VehicleDocumentItem` += `fleetOwnerId`, `fleetName`
- [ ] B15 (optional) `/driver/fleet/rcs` += `fleetOwnerId`

## Driver app (ny-react-native, provider)
- [ ] U1 Go-online / app-open invite popup only for fleet-sent invites; never block a driver with an active vehicle
- [ ] U2 Send `fleetOwnerId` on consent / decline (needs B13)
- [ ] U3 Vehicle tab fleets section from `fleetLinks` (needs B9)
- [ ] U4 Label vehicles own / fleet (needs B14)
- [ ] U5 "Add yours" + "Pick a fleet vehicle" actions
- [ ] U6 Fleet picker per fleet (needs B15)
- [ ] U7 "Upload more documents" per vehicle (own RC), not per driver mode
- [ ] U8 `MODE_NOT_READY` popup → missing docs → upload
- [ ] U9 Refresh profile/status after every switch entry point
- [ ] U12 Send `MULTI_RENTAL` in `x-client-features`
- [ ] U13 Regenerate API types after the backend lands

## Not reviewed yet
- [ ] control-center: onboarding webview ("Rent a cab" hub card, onboarding before go-online) and the fleet dashboard standing-driver view (B10)

## To discuss during development
- [ ] `rcLimit`: count fleet-assigned RCs or only own?
- [ ] Show only assigned fleet vehicles, or all of a consented fleet's vehicles (B15 + takeover rules)?
- [ ] What a standing fleet may do (assign vehicle = link RC only)
- [ ] Go-online subscription gate for rental-mode drivers
- [ ] Fleet dashboard counts for standing drivers
