# Multiple rental fleets + own vehicle: driver app (ny-react-native) plan

Status (2026-12-08): review + plan only, nothing built.
Reviewed: `ny-react-native` **`origin/main` at `85c4be9c3c`** (read via `git show`; the local checkout is on `plasma-NSE-creation-provider` with uncommitted changes and was not touched). App: `provider/`.
Backend side: `multi-rental-vehicle-switch-plan.md` (B1–B12) and `multi-rental-api-flow.md`.

Out of scope here: the onboarding **webview** (control-center). Drivers who aren't onboarded are handed to it (`shouldHandOffToOnboardingWebview`, `driverUtils.ts:56`), and the "Rent a cab" hub card lives there.

---

## 1. How the app works today (relevant parts)

| Area | Today | File |
|---|---|---|
| Vehicle tab list | Built from **`GET /driver/register/status` → `vehicleDocuments`** (`isVerified` only), not from `/rc/all`. `VehicleDocumentItem` has **no fleet id or fleet name**. | `ProfileFlow/.../vehicleContent/VehicleContent.tsx:67` |
| Header above vehicles | One `FleetOwnerDetails`, from `profile.activeFleet`. | `VehicleContent.tsx:167`, `FleetOwnerDetails.tsx` |
| Add button | `profile.fleetOwnerId != null` → "Select vehicle" → `selectFleetVehicle` screen; otherwise "Add vehicle" → `AddVehicleWebview` / RC registration. The button is hidden when the fleet assigns vehicles (`vehicleAssignment = FLEET_OWNER_SELECTION`). | `VehicleContent.tsx:119-141,211` |
| Fleet vehicle picker | `GET /driver/fleet/rcs`: the active fleet only. | `SelectFleetVehicleScreen/View.tsx:50` |
| Activate a vehicle | Tap an inactive card → `ActivateVehiclePopup` → `POST /rc/setStatus`, then **refreshes status and profile**. Errors map `errorPayload.reasonCode` to translated text. | `profileScreen/popups/ActivateVehiclePopup.tsx:43,80`, `utils/rcActivation.ts` |
| Vehicle options | Deactivate / remove; "upload more documents" is **hidden for fleet drivers** (decided by driver mode, not by the vehicle). | `VehicleOptionsPopup.tsx:138` |
| Fleet driver check | `isFleetDriver()` = `onboardingAs == FLEET_DRIVER` && (activeFleet, fleetRequest or a recently ended link). `isFleetFinanceDriver()` = fleet driver && `companyOwnership !== 'DriverOwned'` (finance work merged today, `54c062ccfc`). Used by the drawer, go-online, earnings, payout, ride details, quick actions, popups. | `utils/driverUtils.ts:988-1000` |
| Fleet invite | Popup when `fleetRequest != null && activeFleet == null`, both on app open and **on go-online**. Accept/decline call `POST /fleet/consent` and `/fleet/consent/decline` **with no body**. | `driverOnboardingLinkUtils.ts:65`, `useGoOnlineFunctions.ts:193`, `fleetInvitationUtils.ts` |
| Not-in-fleet popup | `FLEET_DRIVER` && no activeFleet && no fleetRequest && a recently ended link. | `useGoOnlineFunctions.ts:195` |
| Routing on open | `checkAndNavigate`: an enabled driver goes home; `PickFleet` / `WaitingApproval` only when not enabled (MANUAL_FLEET_SELECTION). | `driverUtils.ts:343` |
| Join a fleet by link | Deep link → `POST /driver/linkToFleet`. | `fleetLinkUtils.ts` |
| API types | Generated from `provider/tools/api-codegen/openapi.json` (`yarn api:generate`). | `provider/src/api/generated/*` |

## 2. Issues the new flow will hit

| # | Issue | Severity | Fix |
|---|---|---|---|
| U1 | **A driver who requested a fleet can't go online.** Go-online shows the fleet invite popup whenever `fleetRequest != null && activeFleet == null` (`useGoOnlineFunctions.ts:193`). An individual driver with their own pending "Rent a cab" request (§4a of the API flow) is stopped there, and the popup offers to accept their own request. The `requestReason` check (`hasPendingFleetInvitation`) from the earlier rent-a-cab branch **is not on main**. | High | Show the invite only for fleet-requested links (`requestedBy == 'Fleet'`), and never block go-online when the driver has an active vehicle. |
| U2 | **The consent call doesn't say which fleet.** `/fleet/consent` and `/fleet/consent/decline` have no body; the backend takes the newest pending link (`WMB.hs:505,531`, `findByDriverId False`, limit 1). With several pending invites, the driver may accept a different fleet than the one shown. | High | **Backend B13**: optional `fleetOwnerId` in the consent/decline request; app sends it. |
| U3 | **Only one pending request and one fleet are visible.** The profile has a single `fleetRequest` (newest pending) and a single `activeFleet`. Pending requests to other fleets and standing fleets aren't shown. | High | **Backend B9 (reshaped)**: one list `fleetLinks: [FleetInfo + linkState PENDING/ACTIVE/STANDING]`; the app renders the consented fleets section and pending requests from it. Keep `activeFleet` / `fleetRequest` for old code paths. |
| U4 | **Vehicle cards can't say whose vehicle it is.** The list comes from status `vehicleDocuments`, which has no fleet id. Own and fleet vehicles can't be grouped or labelled. | Medium | **Backend B14**: add `fleetOwnerId` and `fleetName` to `VehicleDocumentItem` (null = own). Alternative: merge with `/rc/all` (`rcDetails.fleetOwnerId`), but that's a second call and a second source of truth. |
| U5 | **Rental drivers can't add their own vehicle.** With a fleet (`fleetOwnerId != null`), the add button opens the fleet picker instead of RC registration, and it's hidden entirely under `FLEET_OWNER_SELECTION`. | High | Two actions: "Add yours" (RC registration, always shown when the active or standing links are rental) and "Pick a fleet vehicle" (per consented fleet). |
| U6 | **The fleet vehicle picker only knows the active fleet.** `/driver/fleet/rcs` has no fleet parameter. | Medium | **Backend B15** (the option in API-flow §8): `fleetOwnerId` query, limited to the driver's Active/Standing links. If not built, the picker covers the active fleet only and other fleets' vehicles appear only once assigned. |
| U7 | **"Upload more documents" is hidden for fleet drivers.** It's decided by driver mode, so a rental driver can't finish documents for their own vehicle, which is exactly the rental → own flow. | High | Decide per vehicle: show it for own vehicles (`fleetOwnerId == null`), hide it for fleet vehicles. |
| U8 | **No handling for the new refusal.** Activation can return `MODE_NOT_READY` with missing documents (B5). `getRcActivationErrorMessage` would only show the generic message. | Medium | Add the reason code to `RC_ACTIVATION_REASON_KEYS`, plus a popup listing the missing documents with a button to the upload screen. |
| U9 | **Mode-dependent screens follow `onboardingAs`.** After a switch, `isFleetDriver()` flips: drawer items, go-online subscription gate (`!fleetDriver`), dues popups, "contact your fleet" texts, `PendingVehicleRegistration`, `refreshStatusResp(makeSelfieAadhaarPanMandatory)`. | Medium | Correct as long as the profile is refreshed after every switch. `ActivateVehiclePopup` already does this; the new entry points (fleet picker, consented fleet list) must too. The go-online subscription gate for an **individual** driver (own vehicle) correctly comes back after a switch; product should confirm that rental-mode drivers skip it. |
| U10 | **Finance screens.** `isFleetFinanceDriver()` is false for rental (`DriverOwned`) and for individual, so earnings and payout screens don't change on a switch. | None | No change; it relies on `companyOwnership` from the refreshed profile. |
| U11 | **The "not in fleet" popup could fire wrongly.** Only if the backend leaves `onboardingAs = FLEET_DRIVER` with no active link while a standing link exists. B8 fallback avoids it. | Low | Backend B8; the app adds no logic. |
| U12 | **Old app versions.** An app without the new flow would see an accepted fleet that isn't active and can't switch to it. | Medium | Backend B11: accept-as-standing only for apps that send `x-client-features: MULTI_RENTAL`. The app adds that feature name to its header. |
| U13 | **Generated types.** The last full regen against a local spec produced 41 TS errors and churn across 309 files (earlier session), so the regen output was thrown away. | Low | Regenerate from the integ spec after the backend lands, or add only the changed types the same way the generator writes them. |

## 3. Backend additions the UI needs (add to the build list)

| # | Change | Why |
|---|---|---|
| B9 (reshaped) | `/driver/profile` (+ `driver/info`) → `fleetLinks: [{fleetOwnerId, fleetName, fleetType, linkState: PENDING/ACTIVE/STANDING, requestedBy, consentGiven, ready, missingDocuments[]}]`. Keep `activeFleet` / `fleetRequest`. | U3 |
| B13 | `POST /fleet/consent` and `/fleet/consent/decline`: optional body `{fleetOwnerId}`; without it, today's behaviour. | U2 |
| B14 | `VehicleDocumentItem` += `fleetOwnerId`, `fleetName` (status API). | U4 |
| B15 | `GET /driver/fleet/rcs` += optional `fleetOwnerId`, limited to Active/Standing links (needs `allowDriverToUseFleetRcs`). | U6 (optional) |

## 4. Screen changes

### 4.1 Profile → Vehicle tab (`VehicleContent.tsx`)
- **Fleets section** (replaces the single `FleetOwnerDetails`): rows from `fleetLinks`.
  - ACTIVE: "Driving for X".
  - STANDING: "Available", with a "Pick vehicle" action.
  - PENDING: "Request sent" / "Invite: Accept or Decline" (U1, U2).
  - Footer: "Rent a cab" → fleet list → `linkToFleet` (existing `/fleetOwner/list?fleetType="RENTAL_FLEET"`).
- **Vehicles section**: status `vehicleDocuments`, labelled "Own" or the fleet name (B14), with the active vehicle marked. A not-ready own vehicle shows "Documents pending".
- **Actions**: "Add yours" (RC registration flow, U5) and, per standing/active fleet, "Pick a fleet vehicle" (picker with `fleetOwnerId`, U6).
- Hide the whole multi-fleet UI unless the driver is individual or rental (`companyOwnership` `NoCompany` or `DriverOwned`, or no active link). Normal and business fleet drivers keep today's screen.

### 4.2 Activate / switch
- Keep `ActivateVehiclePopup` → `/rc/setStatus`. The popup copy says which mode the driver switches into ("You'll drive for X" / "You'll drive your own vehicle").
- `MODE_NOT_READY` → missing documents popup → document upload for that RC (U8).
- After success, refresh status + profile (already done); also refresh the wallet/earnings stores the drawer reads.
- The takeover photo path (`RC_TAKEOVER_PHOTO_REQUIRED`) stays as it is for fleet vehicles held by another driver.

### 4.3 Vehicle options popup
- "Upload more documents" per vehicle (own vehicle only), U7.
- Deactivate: for a fleet vehicle while the driver has another ready mode, the backend B8 fallback decides. The app just refreshes.

### 4.4 Fleet invite and go-online (`useGoOnlineFunctions.ts`, `driverOnboardingLinkUtils.ts`, `FleetInvitationPopup.tsx`)
- The invite popup only for `requestedBy == 'Fleet'` pending links, one at a time, sending `fleetOwnerId` on accept/decline (U1, U2).
- Go-online is blocked by the invite only when the driver has **no** usable vehicle. A driver with an active vehicle and pending requests goes online normally.

### 4.5 Client feature
- Add `MULTI_RENTAL` to the `x-client-features` header list (CLAUDE.md rule 13 on the backend).

## 5. Test plan (driver app)

1. Individual driver, own vehicle active → Rent a cab → request pending → can still go online (U1) → fleet accepts → fleet shows STANDING → pick that fleet's vehicle → switches → profile shows `FLEET_DRIVER`, active fleet X.
2. Rental driver → Add yours → RC uploaded → own vehicle shows "Documents pending" → upload from vehicle options (U7) → activate → `MODE_NOT_READY` before completion (U8), success after → back to individual.
3. Two fleet invites pending → accept the second shown → the right fleet becomes standing or active (U2).
4. Switch own ↔ fleet A ↔ fleet B; after each switch, the drawer, go-online gates and earnings screens match the mode (U9, U10).
5. Normal-fleet driver: screen unchanged and no multi-fleet UI.
6. Old app build (no `MULTI_RENTAL`): accepting behaves as today.
