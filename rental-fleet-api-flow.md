# Rental Fleet: flows and API changes

Status (2026-12-03): backend on branch `rent-a-cab-fleet` (`cabal build all` green), control-center on `rent-a-cab-fleet-cc`, driver app (RN) on `rent-a-cab-provider`. Not merged.
Integration testing (MSIL / fleet / operator / Helsinki suites) in progress. UI built so far is international-only (Bridge); see §8.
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

## 2. Driver self-onboards, then picks "Rent a cab" (driver-initiated)

```mermaid
sequenceDiagram
    autonumber
    participant D as Driver (onboarding webview)
    participant B as Backend (driver app)
    participant F as Rental fleet dashboard

    Note over D,B: Driver signs up and onboards as self-employed<br/>onboardingAs = INDIVIDUAL (vehicle OWN, company DRIVER_OWNED)
    D->>B: Stage hub: "Rent a cab" card (city config offers RENTAL_FLEET)<br/>GET /ui/fleetOwner/list?vehicleOwnership="RENT" (NEW param)
    B-->>D: rental fleets, each with vehicleOwnership = RENT (NEW field)
    D->>B: POST /ui/driver/linkToFleet {fleetOwnerId, onboardingVehicleCategory} (existing API; backend fills requestReason)
    Note over B: 1. onboardingAs INDIVIDUAL -> FLEET_DRIVER<br/>2. pending link: isActive=false, initiated_by = DRIVER_INITIATED (NEW)<br/>3. driver_information synced from the pending link: fleet_type = RENTAL_FLEET,<br/>   vehicle_ownership = RENT, company_ownership = DRIVER_OWNED (NEW)
    B-->>D: profile: onboardingAs = FLEET_DRIVER, fleetRequest {consentStatus = null, initiatedBy = DRIVER_INITIATED}
    Note over D: Hub: "waiting for fleet approval"<br/>doc list = rental set (individual docs, no vehicle docs)<br/>native app: no fleet-invitation popup for the driver's own request
    F->>B: GET /driver/list?fleetOwnerId=..&consentPending=true (control-center)<br/>or GET /fleet/driverAssociation?isActive=false
    B-->>F: row: consentBy = BY_FLEET -> show Accept / Reject (NEW fields)
    F->>B: Accept / Reject row action -> POST /fleet/approveDriver {driverId, approve, reason?} (existing API; reason from the Reject dialog)
    alt Fleet accepts
        Note over B: link active, consent_status = FLEET_ACCEPTED (NEW)<br/>ownership stays RENT / DRIVER_OWNED
        B-->>D: activeFleet {consentStatus = FLEET_ACCEPTED}
    else Fleet rejects
        Note over B: link ended, consent_status = FLEET_REJECTED (NEW), responseReason = reason<br/>onboardingAs back to INDIVIDUAL, ownership re-synced (OWN / DRIVER_OWNED)
        B-->>D: onboarding status API: recentFleetInfo = rejected link + reason (driver app only)
    end
    opt Driver cancels the request
        D->>B: POST /driver/linkToFleet {isRevoke = true}
        Note over B: request withdrawn, onboardingAs back to INDIVIDUAL, ownership re-synced
    end
```

## 3. Fleet adds a driver (fleet-initiated)

```mermaid
sequenceDiagram
    autonumber
    participant F as Fleet dashboard
    participant B as Backend (driver app)
    participant D as Driver app

    F->>B: POST /fleet/addDrivers (bulk / single) or add-driver OTP flow
    Note over B: guard: driver live in another fleet -> blocked<br/>self-employed driver -> allowed only for RENTAL_FLEET actors<br/>pending row, initiated_by = FLEET_INITIATED (NEW), ownership synced
    F->>B: GET /fleet/driverAssociation?isActive=false
    B-->>F: consentBy = BY_DRIVER -> show RESEND CONSENT (no accept/reject)
    F->>B: Resend consent = POST /fleet/addDrivers again (no new API)
    D->>B: POST /fleet/consent  or  POST /fleet/consent/decline
    Note over B: consent_status = DRIVER_ACCEPTED / DRIVER_REJECTED (NEW)
```

Direct links (joining OTP, admin link) create an active row with `initiated_by = FLEET_INITIATED` and no `consent_status` (there was no request to answer).

## 3b. Consent lifecycle (one fleet_driver_association row)

```mermaid
stateDiagram-v2
    [*] --> Pending: driver linkToFleet (DRIVER_INITIATED)<br/>or fleet addDrivers (FLEET_INITIATED)
    Pending --> Active: fleet approveDriver -> FLEET_ACCEPTED<br/>or driver consent -> DRIVER_ACCEPTED
    Pending --> Rejected: fleet rejects -> FLEET_REJECTED<br/>or driver declines -> DRIVER_REJECTED
    Pending --> Withdrawn: driver revokes (consent_status stays null)
    Active --> Ended: unlinked later (consent_status unchanged)
    Rejected --> [*]
    Withdrawn --> [*]
    Ended --> [*]
```

| State | isActive | associatedTill | consentStatus | consentBy (dashboard) | Dashboard action |
|---|---|---|---|---|---|
| Pending, driver asked | false | future | null | BY_FLEET | Accept / Reject |
| Pending, fleet invited | false | future | null | BY_DRIVER | Resend consent (re-call addDrivers) |
| Active | true | future | FLEET_ACCEPTED / DRIVER_ACCEPTED / null (direct link) | - | - |
| Rejected / withdrawn / ended | false | past | FLEET_REJECTED / DRIVER_REJECTED / unchanged | - | not in pending list |

Pending filter = `GET /driver/list?consentPending=true` (management list, used by control-center) or `GET /fleet/driverAssociation?isActive=false` (fleet API). Every write that sets `isActive = false` also expires the row (deactivate, reject, revoke, end), and the list returns only unexpired rows, so `isActive=false` is pending only.

## 4. How the status handler treats a rental fleet driver (as built)

A **rental fleet driver** is `onboardingAs = FLEET_DRIVER` and `driver_information.fleet_type = RENTAL_FLEET` (`VehicleDocs.isRentalFleetDriver`). Documents uploaded as self-employed stay and are reused.

```mermaid
flowchart TD
    S[statusHandler / flag refresh / GET /onboarding/configs] --> K{isRentalFleetDriver?<br/>FLEET_DRIVER and fleet_type = RENTAL_FLEET}
    K -->|no| N[Unchanged: existing DVC rows and rules]
    K -->|yes| Y["scopeRentalDriverConfigs on the existing DVC rows:<br/>drop applicable_to = FLEET-only rows<br/>drop vehicle docs (category Vehicle / legacy vehicle list)<br/>mark the rest FLEET_AND_INDIVIDUAL"]
    Y --> P{City onboarding path}
    P -->|"unified / bot flow"| U[Enable on driver docs; consent gate: only after the fleet accepts]
    P -->|"legacy (e.g. Bangalore NY)"| L[Legacy branch treats rental drivers like separate enablement:<br/>enable on driver docs, no RC needed<br/>+ consent gate: needs an active fleet link]
```

| | Everyone else | Rental fleet driver |
|---|---|---|
| Configs | Existing DVC rows | Same rows, scoped at runtime (no new rows) |
| applicableTo | As configured | INDIVIDUAL + FLEET_AND_INDIVIDUAL docs, all treated as applying |
| Vehicle docs | As today | Not required: the rented vehicle is verified on the fleet side |
| Enabled | As today | Driver docs valid **and** fleet accepted |
| Where | `buildVehicleDocsContext` (status screen + flag refresh), `/onboarding/configs`, legacy enablement branch | same |

Dedicated `RENTAL_FLEET` DVC rows (plan B.1 "new configs") are **not** built: they need `fleet_type` in DVC's primary key. Waiting on a team decision (§7).

---

## 5. API changes

| # | API | Where | New field / value |
|---|---|---|---|
| 1 | `GET /onboarding/document/configs` (fleet) | query `role` | accepts `RENTAL_FLEET`; returns FVC rows tagged `fleet_type = RENTAL_FLEET` (falls back to existing rows until seeded) |
| 2 | `GET /onboarding/configs` (driver) | response | rental fleet drivers get the scoped doc set (no new param) |
| 3 | `GET /ui/driver/profile` | top level | `fleetType`, `vehicleOwnership: OWN \| RENT`, `companyOwnership: DRIVER_OWNED \| FLEET_OWNED` |
| 4 | `GET /ui/driver/profile` | `activeFleet` / `fleetRequest` (`FleetInfo`) | `initiatedBy: DRIVER_INITIATED \| FLEET_INITIATED`, `consentStatus` |
| 5 | Driver onboarding status | `recentFleetInfo` (`FleetInfo`) | `initiatedBy`, `consentStatus`; falls back to the latest **rejected** link (driver app only) |
| 6 | Dashboard `GET /driver/info` | top level | `fleetType`, `vehicleOwnership`, `companyOwnership` |
| 7 | Dashboard `GET /driver/info` | `recentFleetInfo` | `initiatedBy`, `consentStatus`, `responseReason` |
| 8 | Dashboard `GET /driver/list` | each row | `vehicleOwnership`, `companyOwnership` |
| 9 | Dashboard `GET /driver/list` | `recentFleetInfo` in each row | `initiatedBy`, `consentStatus`, `responseReason` |
| 10 | `GET /fleetOwner/list` (driver app) | query + each item | query `vehicleOwnership=OWN\|RENT`; item `vehicleOwnership` (from the fleet's type) |
| 11 | Fleet `GET /fleet/driverAssociation` | each item | `consentStatus`, `consentBy: BY_DRIVER \| BY_FLEET` |
| 12 | Dashboard document approve | `ApproveDetails` | new variant `BusinessAgreementImg (Id Image)`; reject supported as image-only |
| 13 | Dashboard document type enums | `DocumentType` | `BusinessAgreement` |
| 14 | Dashboard `GET /driver/list` (management) | query | `consentPending: Bool` (true = pending fleet links, false = active) |

Enum values:

- `consentStatus`: `DRIVER_ACCEPTED | DRIVER_REJECTED | FLEET_ACCEPTED | FLEET_REJECTED`. `null` + `isActive=false` means **pending**.
- `consentBy`: `BY_FLEET` means the driver requested, so the fleet sees Accept/Reject. `BY_DRIVER` means the fleet invited, so the fleet sees Resend.

Filters (no new params):

- **Consent pending:** management `GET /driver/list?consentPending=true` (NEW param; `false` = only active links), or fleet `GET /fleet/driverAssociation?isActive=false`.
- **Pending, fleet must act:** fleet API `&hasRequestReason=true`; in control-center the Consent By column shows it.

All new fields are optional. Existing JSON is unchanged. Approve/reject stays open to every fleet type in the backend (EU fleets use it); hiding it for non-rental fleets is a UI change.

## 6. DB changes (all nullable, additive)

| Table | Column |
|---|---|
| `driver_information` | `fleet_type`, `vehicle_ownership`, `company_ownership` |
| `fleet_driver_association` | `initiated_by`, `consent_status` |
| `fleet_owner_document_verification_config` | `fleet_type text` (single value, outside the primary key) |
| document type enum | `BusinessAgreement` |

Run the migrations **before** deploying: Beam selects every column.

Ownership resolution:

| Driver | Vehicle ownership | Company ownership |
|---|---|---|
| Fleet driver of `NORMAL_FLEET` / `BUSINESS_FLEET` | `OWN` | `FLEET_OWNED` |
| Fleet driver of `RENTAL_FLEET` | `RENT` | `DRIVER_OWNED` |
| Self-employed (`INDIVIDUAL`) | `OWN` | `DRIVER_OWNED` |

Synced on onboardingAs changes, link, approve/reject, bulk add and change fleet owner. Existing drivers stay NULL until one of those happens; logic treats NULL as non-rental, so no backfill is needed now (only for control-centre display or finance later).

## 7. Open items

1. **Dedicated rental DVC rows (plan B.1):** needs `fleet_type` in DVC's primary key (placeholder default vs nullable + partial unique indexes). Team decision pending; runtime scoping until then.
2. **Ops / config:** seed the FINOMAD `BusinessAgreement` FVC row per city (`fleet_type = RENTAL_FLEET`); onboard Rentacab; attach its drivers via bulk add (a raw SQL attach must also set onboarding_as + the 3 ownership columns).
3. **Rental fleet dashboard = City Operations only:** trim the `RENTAL_FLEET` dashboard role. Mahila Shakti's users share it.
4. **Mahila Shakti** (existing `RENTAL_FLEET` in NY prod): its drivers become rental fleet drivers once their ownership syncs. Reclassify, or accept.
5. **UI for NY:** the control-center consent columns, filter and Add Driver rule are enabled on the international fleet dashboard only; NY needs the same config if NY rental fleets (Rentacab) use it.
6. **Frontend types:** control-center and RN use hand-typed fields for the new API fields until `yarn sync:api` / `yarn api:generate` run against a backend with this branch.
7. **Finance (out of scope):** company ownership deciding where ride money goes.

## 8. Frontend changes (as built)

**Control-center** (`rent-a-cab-fleet-cc`):

| Area | Change | Scope |
|---|---|---|
| Fleet onboarding | Business / Rental selector (`fleetTypes`); a rental fleet loads `role=RENTAL_FLEET` document configs | International driver config |
| Fleet driver list | Add Driver / bulk add hidden for a `RENTAL_FLEET` login (`hideAddDriverForFleetTypes`) | International fleet dashboard |
| Fleet driver list | "Fleet Status" → **Consent Status** (+ Rejected), **Consent By** column, Consent filter (`consentPending`) | International fleet list |
| Row actions | **Accept / Reject request** for a rental fleet's own login on a driver-initiated pending link; Reject asks for an optional reason. Resend consent only when consent is by the driver | All dashboards (actions hidden unless rental fleet login) |
| Ops views | Ownership text under onboarding type (driver list) and an Ownership row (driver detail) | All |
| Onboarding webview | **Rent a cab** hub card for a self-employed driver → rental fleet list → join request (`/ui/driver/linkToFleet`) | Cities whose config offers `RENTAL_FLEET` |

**Driver app (RN)** (`rent-a-cab-provider`): `hasPendingFleetInvitation` — a pending link with a `requestReason` (the driver's own request) no longer opens the fleet-invitation Accept / Decline popup (home go-online check and onboarding-link login).
