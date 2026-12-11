# Rental Fleet: flows and API changes

Status (2026-12-03): backend on branch `rent-a-cab-fleet`, as of `726a5382e3` ("enhancements to the spec"), which moved the ownership and consent fields (see §9). Not merged.
Integration suites: `Backend/dev/integration-tests/collections/InternationalOnboardingFlow/` (01 rental fleet, 02 business fleet, 03 self-employed driver; run with `./run-tests.sh intl-onboarding`).
Frontend work (control-center, RN) is parked; §8 describes it against the old contract.
Open items are listed in §7.

---

## 1. Rental fleet onboarding (Fleet dashboard)

```mermaid
flowchart TD
    A[Fleet owner: onboarding > details page<br/>toggle Business / Rental] -->|"RegistrationV2 register<br/>fleetType = RENTAL_FLEET"| B[fleet_owner_information.fleet_type = RENTAL_FLEET<br/>person role = FLEET_OWNER, dashboard role = RENTAL_FLEET]
    B --> R[Registration skips the PAN / Aadhaar upload check for RENTAL_FLEET]
    R --> C["GET /onboarding/document/configs?role=RENTAL_FLEET<br/>(NEW enum value, maps to FVC role FLEET_OWNER)"]
    C --> D{FVC rows with fleet_type = RENTAL_FLEET in this city?}
    D -->|yes| D1[Only those rows<br/>= BusinessAgreement with FINOMAD]
    D -->|"no (not seeded yet)"| D2[Existing FLEET_OWNER rows, unchanged behaviour]
    D1 --> E[Fleet uploads BusinessAgreement image<br/>NEW DocumentType]
    E --> F[Ops approve on dashboard<br/>approve variant BusinessAgreementImg -> image VALID<br/>reject: image-only reject]
    F --> G[Status / flag refresh counts the agreement -> fleet can be enabled]
```

## 2. Driver self-onboards, then picks "Rent a cab" (driver-requested)

```mermaid
sequenceDiagram
    autonumber
    participant D as Driver (onboarding webview)
    participant B as Backend (driver app)
    participant F as Rental fleet dashboard

    Note over D,B: Driver signs up and onboards as self-employed<br/>onboardingAs = INDIVIDUAL, companyOwnership = NoCompany
    D->>B: Stage hub: "Rent a cab" card (city config offers RENTAL_FLEET)<br/>GET /ui/fleetOwner/list?fleetType="RENTAL_FLEET" (existing param)
    B-->>D: rental fleets
    D->>B: POST /ui/driver/linkToFleet {fleetOwnerId, onboardingVehicleCategory} (existing API; backend fills requestReason)
    Note over B: 1. onboardingAs INDIVIDUAL -> FLEET_DRIVER<br/>2. pending link: isActive=false, requested_by = Driver (NEW)<br/>   company ownership = DriverOwned (read from the fleet's type)
    B-->>D: profile: onboardingAs = FLEET_DRIVER, fleetType = RENTAL_FLEET (read from the link),<br/>fleetRequest {requestedBy = Driver}
    Note over D: Hub: "waiting for fleet approval"<br/>doc list = rental set (individual docs, no vehicle docs)<br/>native app: no fleet-invitation popup for the driver's own request
    F->>B: GET /driver/list?fleetOwnerId=..&consentPending=true<br/>or GET /fleet/driverAssociation?isActive=false&hasRequestReason=true
    B-->>F: row: recentFleetInfo.requestedBy = Driver -> fleet must Accept / Reject
    F->>B: POST /fleet/approveDriver {driverId, approve, reason?} (existing API)
    alt Fleet accepts
        Note over B: link active; company ownership DriverOwned (the fleet's type)
        B-->>D: activeFleet {isActive = true, requestedBy = Driver}
    else Fleet rejects
        Note over B: link ended at once (associatedTill = now), responseReason = reason<br/>onboardingAs back to INDIVIDUAL (or stays FLEET_DRIVER where the city lets fleet drivers look for a fleet)
        B-->>D: push "request rejected" + reason. Status API has no recentFleetInfo (the link has ended)
    end
    opt Driver cancels the request
        D->>B: POST /driver/linkToFleet {isRevoke = true}
        Note over B: request withdrawn, onboardingAs back to INDIVIDUAL
    end
```

## 3. Fleet adds a driver (fleet-requested)

```mermaid
sequenceDiagram
    autonumber
    participant F as Fleet dashboard
    participant B as Backend (driver app)
    participant D as Driver app

    F->>B: POST /fleet/addDrivers (bulk / single) or add-driver OTP flow
    Note over B: guard: driver live in another fleet -> blocked<br/>self-employed driver -> allowed only for RENTAL_FLEET actors<br/>pending row, requested_by = Fleet (NEW)
    F->>B: GET /fleet/driverAssociation?isActive=false
    B-->>F: no requestReason -> driver must consent; fleet can resend
    F->>B: Resend consent = POST /fleet/addDrivers again (no new API)
    D->>B: POST /fleet/consent  or  POST /fleet/consent/decline
    Note over B: consent -> link active; decline -> link ended
```

Direct links (joining OTP, admin link) create an active row with `requested_by = Fleet`. A bus driver starting a trip by QR (WMB) creates an active row with `requested_by = Driver`.

## 3b. Link lifecycle (one fleet_driver_association row)

```mermaid
stateDiagram-v2
    [*] --> Pending: driver linkToFleet (requestedBy Driver)<br/>or fleet addDrivers (requestedBy Fleet)
    Pending --> Active: fleet approveDriver (Driver-requested)<br/>or driver consent (Fleet-requested)
    Pending --> Ended: fleet rejects / driver declines / driver revokes
    Active --> Ended: unlinked later
    Ended --> [*]
```

| State | isActive | associatedTill | requestedBy | Who acts |
|---|---|---|---|---|
| Pending, driver asked | false | future | Driver | Fleet: Accept / Reject |
| Pending, fleet invited | false | future | Fleet | Driver: consent / decline (fleet can resend) |
| Active | true | future | either | - |
| Rejected / declined / withdrawn / ended | false | past | either | - (not in pending list) |

There is no stored consent status: a rejection is not distinguishable from a withdrawal or an unlink after the fact, except by `responseReason`.

`approveDriver` refuses a Fleet-requested link; `consent` / `consent/decline` refuse a Driver-requested link. Rows from before `requested_by` existed fall back to `requestReason` (set only on driver requests).

Pending filter = `GET /driver/list?consentPending=true` (management list) or `GET /fleet/driverAssociation?isActive=false` (fleet API). Every write that sets `isActive = false` also expires the row, and the lists return only unexpired rows, so `isActive=false` is pending only.

## 4. How the status handler treats a rental fleet driver (as built)

A **rental fleet driver** is `onboardingAs = FLEET_DRIVER` whose fleet link (the active one, else the newest unexpired pending one) is to a `RENTAL_FLEET` (`FleetDriverAssociationExtra.findDriverFleetType`, read live; nothing is stored on the driver). Documents uploaded as self-employed stay and are reused.

```mermaid
flowchart TD
    S[statusHandler / flag refresh / GET /onboarding/configs] --> K{findDriverFleetType = RENTAL_FLEET?<br/>FLEET_DRIVER and active-or-pending link to a rental fleet}
    K -->|no| N[Unchanged: existing DVC rows and rules]
    K -->|yes| Y["scopeRentalDriverConfigs, per vehicle category:<br/>self-employed rows (applicable_to != FLEET) minus vehicle docs;<br/>if the category has none, its fleet-driver rows minus vehicle docs.<br/>Kept rows marked FLEET_AND_INDIVIDUAL"]
    Y --> P{City onboarding path}
    P -->|"unified / bot flow"| U[Enable on driver docs; consent gate: only after the fleet accepts]
    P -->|"legacy (e.g. Bangalore NY)"| L[Legacy branch treats rental drivers like separate enablement:<br/>enable on driver docs, no RC needed<br/>+ consent gate: needs an active fleet link]
```

| | Everyone else | Rental fleet driver |
|---|---|---|
| Configs | Existing DVC rows | Same rows, scoped at runtime (no new rows) |
| applicableTo | As configured | Self-employed rows (fallback: fleet-driver rows), all treated as applying |
| Vehicle docs | As today | Not required: the rented vehicle is verified on the fleet side |
| Enabled | As today | Driver docs valid **and** fleet accepted |
| Where | `buildVehicleDocsContext` (status screen + flag refresh), `/onboarding/configs`, legacy enablement branch | same |

Dedicated `RENTAL_FLEET` DVC rows (plan B.1 "new configs") are **not** built: they need `fleet_type` in DVC's primary key. Waiting on a team decision (§7).

---

## 5. API changes

| # | API | Where | New field / value |
|---|---|---|---|
| 1 | `GET /onboarding/document/configs` (fleet) | query `role` | accepts `RENTAL_FLEET`; returns FVC rows tagged `fleet_type = RENTAL_FLEET` (falls back to existing rows until seeded) |
| 2 | `GET /onboarding/configs` (driver) and dashboard `GET /onboarding/document/configs` | response | no dimension params: every non-hidden `document_onboarding_flow_config` row (keyed by city, vehicle category, `onboardingType`) is returned, each resolved with that flow's `onboardingType`. Each document carries `onboardingType` (`applicableTo` still sent, derived from it) and `onboardingFlow` (title, markdown content, icon, order); the UI groups by them. No flow rows → the driver's own onboarding type |
| 3 | `GET /ui/driver/profile` | top level | `fleetType` (from the active, else pending link); `onboardingType` (always sent: `Fleet_<fleetType>` / `AnyFleet` for a fleet driver, else the stored individual type, default `Individual_Commercial_DriverOwned_NoCompany`); optional `companyOwnership`: the active link's value, else the stored individual type's |
| 4 | `GET /ui/driver/profile` | `linkedVehicle` | `vehicleOwnership: DriverOwned \| FleetOwned`, `vehicleType: Private \| Commercial`, not stored: from the type of the fleet that owns the RC, else the driver's onboarding type |
| 5 | `GET /ui/driver/profile` | `activeFleet` / `fleetRequest` (`FleetInfo`) | `requestedBy: Driver \| Fleet` |
| 6 | Driver onboarding status | `recentFleetInfo` (`FleetInfo`) | `requestedBy` |
| 7 | Dashboard `GET /driver/info` | top level | `fleetType` (`RegistrationV2.FleetType`), `companyOwnership` |
| 8 | Dashboard `GET /driver/info` | `recentFleetInfo` | `requestedBy` |
| 9 | Dashboard `GET /driver/info` | RC details (`VehicleRegistrationCertificateAPIEntity`) | `vehicleOwnership: DriverOwned \| FleetOwned`, `vehicleType`, derived as in #4 |
| 10 | Dashboard `GET /driver/list` | each row | `companyOwnership` (from the active link's fleet type) |
| 11 | Dashboard `GET /driver/list` | `recentFleetInfo` in each row | `requestedBy` |
| 12 | Dashboard document approve | `ApproveDetails` | new variant `BusinessAgreementImg (Id Image)`; reject supported as image-only |
| 13 | Dashboard document type enums | `DocumentType` | `BusinessAgreement` |
| 14 | Dashboard `GET /driver/list` (management) | query | `consentPending: Bool` (true = pending fleet links, false = active) |

Enum values:

- `requestedBy`: `Driver` (driver asked; the fleet must accept) | `Fleet` (fleet invited or linked directly; the driver must consent).
- `companyOwnership`: `NoCompany` (no company; normal fleet or individual) | `DriverOwned` (rental fleet driver, or an individual who picked it; the driver owns the finances) | `FleetOwned` (business fleet driver; the fleet owns the finances).
- `vehicleOwnership`: `DriverOwned` | `FleetOwned`.
- `vehicleType`: `Private` | `Commercial`.
- `onboardingType`: `Individual_<vehicleType>_<vehicleOwnership>_<companyOwnership>` (individual drivers; the driver app sets it with `updateDriver` `onboardingType`, which also makes the driver `INDIVIDUAL`) | `AnyFleet` | `Fleet_<fleetType>`. A fleet type fixes the other three:

| Fleet type | Vehicle type | Vehicle ownership | Company ownership |
|---|---|---|---|
| `RENTAL_FLEET` | Commercial | FleetOwned | DriverOwned |
| `BUSINESS_FLEET` | Commercial | FleetOwned | FleetOwned |
| `NORMAL_FLEET` | Commercial | FleetOwned | NoCompany |
| `NORMAL_PRIVATE_VEHICLE_FLEET` | Private | FleetOwned | NoCompany |

Filters (no new params besides #14):

- **Rental fleets for "Rent a cab":** driver app `GET /ui/fleetOwner/list?fleetType="RENTAL_FLEET"`.
- **Consent pending:** management `GET /driver/list?consentPending=true` (`false` = only active links), or fleet `GET /fleet/driverAssociation?isActive=false`.
- **Pending, fleet must act:** fleet API `&hasRequestReason=true`, or `recentFleetInfo.requestedBy = Driver` on the management list.

Ownership response fields stay optional. Existing JSON is unchanged. Approve/reject stays open to every fleet type in the backend (EU fleets use it); hiding it for non-rental fleets is a UI change.

## 6. DB changes (all nullable, additive)

| Table | Column |
|---|---|
| `fleet_driver_association` | `requested_by`, `consent_given` |
| `driver_information` | `onboarding_type` (individual drivers only) |
| `document_verification_config` | `onboarding_type` (primary key, default `Individual_Commercial_DriverOwned_NoCompany`) |
| `fleet_owner_document_verification_config` | `fleet_type text` (single value, outside the primary key) |
| document type enum | `BusinessAgreement` |

Run the migrations **before** deploying: Beam selects every column.

Ownership resolution:

| | Stored on | Set when | Value | Missing / legacy |
|---|---|---|---|---|
| Company ownership | not stored for fleet drivers: read from the active link's fleet type; individuals: inside `driver_information.onboarding_type` | `updateDriver` `onboardingType` | the fleet type's value (table above) | active link with NULL -> `FleetOwned` (finance) |
| Vehicle ownership / type | not stored | read live | the type of the fleet that owns the RC, else the driver's onboarding type | individual with no stored type -> `DriverOwned` / `Commercial` |
| Fleet type of a driver | not stored | read live | fleet type of the active, else newest pending, link | not a fleet driver / no link -> none |

Backfill: `0097` moves document configs to `onboarding_type`. Company ownership, vehicle type and vehicle ownership follow the fleet's current type, so changing a fleet's type changes them for all its drivers.

## 7. Open items

1. **Dedicated rental DVC rows (plan B.1):** needs `fleet_type` in DVC's primary key (placeholder default vs nullable + partial unique indexes). Team decision pending; runtime scoping until then.
2. **Ops / config:** seed the FINOMAD `BusinessAgreement` FVC row per city (`fleet_type = RENTAL_FLEET`); onboard Rentacab; attach its drivers via bulk add. A raw SQL attach must set `onboarding_as`.
3. **Rental fleet dashboard = City Operations only:** trim the `RENTAL_FLEET` dashboard role. Mahila Shakti's users share it.
4. **Mahila Shakti** (existing `RENTAL_FLEET` in NY prod): fleet type is read live, so its fleet drivers are rental fleet drivers (`Fleet_RENTAL_FLEET` docs) and their rides settle to the driver (`DriverOwned`) as soon as this deploys. Reclassify the fleet first if that is not wanted.
5. **Rejection visibility:** with no consent status, the driver's status page and the dashboards can't show "rejected" after the fact; the reason reaches the driver only by push. Confirm this is intended.
6. **Frontend (parked):** control-center and RN must move to `requestedBy`, the new enum values and the `fleetType` filter once the frontend work resumes (§8).
7. **Finance (out of scope):** company ownership deciding where ride money goes.

## 8. Frontend changes (parked, built against the pre-`726a5382e3` contract)

**Control-center** (`rent-a-cab-fleet-cc`), needs rework before use:

| Area | Change | Rework needed |
|---|---|---|
| Fleet onboarding | Business / Rental selector (`fleetTypes`); a rental fleet loads `role=RENTAL_FLEET` document configs | none |
| Fleet driver list | Add Driver / bulk add hidden for a `RENTAL_FLEET` login (`hideAddDriverForFleetTypes`) | none |
| Fleet driver list | Consent Status (+ Rejected), Consent By column, Consent filter (`consentPending`) | Consent By from `requestedBy`; no consent status / Rejected state |
| Row actions | Accept / Reject for a rental fleet's own login on a driver-requested pending link; optional reject reason | gate on `requestedBy = Driver` |
| Ops views | Ownership text (driver list, driver detail) | new enum values; vehicle ownership from the vehicle |
| Onboarding webview | Rent a cab hub card -> rental fleet list -> join request | list with `fleetType="RENTAL_FLEET"` (the removed `vehicleOwnership` param is ignored, so every fleet would be listed) |

**Driver app (RN)** (`rent-a-cab-provider`): `hasPendingFleetInvitation` reads `requestReason` only; unaffected.

## 9. What `726a5382e3` changed (vs the first build)

| First build | Now |
|---|---|
| `driver_information.fleet_type / vehicle_ownership / company_ownership`, kept in step by `syncDriverFleetOwnership` | dropped; fleet type read live, company ownership, vehicle ownership and vehicle type from the fleet's type link |
| link `initiated_by` (`DRIVER_INITIATED` / `FLEET_INITIATED`) + `consent_status` | link `requested_by` (`Driver` / `Fleet`); company ownership from the fleet type; no consent status |
| `OWN` / `RENT`, `DRIVER_OWNED` / `FLEET_OWNED` | `Owned` / `Rented`, `DriverOwned` / `FleetOwned` |
| `GET /ui/fleetOwner/list?vehicleOwnership=` + item field | removed; filter with `fleetType` |
| fleet `driverAssociation` items `consentStatus`, `consentBy` | removed |
| management driver list `vehicleOwnership` | removed (on the vehicle / RC now) |
| status page fell back to the last rejected link | removed |
| `requestedBy` inferred from `requestReason` | passed explicitly at every link creation (legacy rows still infer) |
