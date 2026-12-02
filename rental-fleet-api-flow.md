# Rental Fleet: flows and API changes

Status: API/response and schema changes are coded on branch `rent-a-cab-fleet` (build in progress, not merged).
Logic marked **TBD** below is still to be decided.

---

## 1. Rental fleet onboarding (Fleet dashboard)

```mermaid
flowchart TD
    A[Fleet owner: onboarding > details page<br/>toggle Business / Rental] -->|"RegistrationV2 register<br/>fleetType = RENTAL_FLEET"| B[fleet_owner_information.fleet_type = RENTAL_FLEET<br/>dashboard role = RENTAL_FLEET]
    B --> C["GET /onboarding/document/configs?role=RENTAL_FLEET<br/>(NEW enum value)"]
    C --> D[Returns only FVC rows whose fleet_types contains RENTAL_FLEET<br/>= Business agreement with FINOMAD]
    D --> E[Fleet uploads BusinessAgreement<br/>NEW DocumentType]
    E --> F{{TBD: fleet verified/enabled<br/>on rental-only docs, skip PAN/Aadhaar}}
```

## 2. Driver self-onboards, then picks "Rent a cab" (driver-initiated)

```mermaid
sequenceDiagram
    autonumber
    participant D as Driver app
    participant B as Backend (driver app)
    participant F as Rental fleet dashboard

    Note over D,B: Driver signs up and onboards as self-employed<br/>onboardingAs = INDIVIDUAL, uploads driver docs
    D->>B: Vehicle section: "Rent a cab"<br/>GET /fleetOwner/list?vehicleOwnership=RENT (NEW param)
    B-->>D: rental fleets, each with vehicleOwnership = RENT (NEW field)
    D->>B: POST /driver/linkToFleet {fleetOwnerId, requestReason} (existing API)
    Note over B: 1. onboardingAs INDIVIDUAL -> FLEET_DRIVER (the driver can change it themselves)<br/>2. pending link: isActive=false, initiated_by = DRIVER_INITIATED (NEW)<br/>3. driver_information: fleet_type = RENTAL_FLEET, vehicle_ownership = RENT,<br/>   company_ownership = DRIVER_OWNED (NEW, synced)
    B-->>D: profile: onboardingAs = FLEET_DRIVER, fleetRequest {consentStatus = null, initiatedBy = DRIVER_INITIATED}
    Note over D: App shows "waiting for fleet approval"
    F->>B: GET /fleet/driverAssociation?isActive=false (consent pending)
    B-->>F: row: consentBy = BY_FLEET -> show Accept / Reject (NEW fields)
    F->>B: POST /fleet/approveDriver {driverId, approve, reason} (existing API)
    alt Fleet accepts
        Note over B: link active, consent_status = FLEET_ACCEPTED (NEW)<br/>ownership stays RENT / DRIVER_OWNED
        B-->>D: activeFleet {consentStatus = FLEET_ACCEPTED}
    else Fleet rejects
        Note over B: link ended, consent_status = FLEET_REJECTED (NEW), responseReason = reason<br/>onboardingAs back to INDIVIDUAL, ownership cleared
        B-->>D: status page: rejected + reason (TBD: rejected visible in status API)
    end
    opt Driver cancels the request
        D->>B: POST /driver/linkToFleet {isRevoke = true}
        Note over B: request withdrawn, onboardingAs back to INDIVIDUAL
    end
```

## 3. Fleet adds a driver (fleet-initiated)

```mermaid
sequenceDiagram
    autonumber
    participant F as Fleet dashboard
    participant B as Backend (driver app)
    participant D as Driver app

    F->>B: POST /fleet/addDrivers (bulk / single)
    Note over B: pending row, initiated_by = FLEET_INITIATED (NEW)<br/>onboarding link SMS sent
    F->>B: GET /fleet/driverAssociation?isActive=false
    B-->>F: consentBy = BY_DRIVER -> show RESEND CONSENT (no accept/reject)
    F->>B: Resend consent = POST /fleet/addDrivers again (no new API)
    D->>B: POST /fleet/consent  or  POST /fleet/consent/decline
    Note over B: consent_status = DRIVER_ACCEPTED / DRIVER_REJECTED (NEW)
```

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
| Active | true | future | FLEET_ACCEPTED / DRIVER_ACCEPTED | - | - |
| Rejected | false | past | FLEET_REJECTED / DRIVER_REJECTED | - | not in pending list |

Pending filter = `GET /fleet/driverAssociation?isActive=false` (lists only unexpired links, so rejected rows drop out).

## 4. How the status handler treats a driver who switched to a rental fleet

After the switch the driver has `onboardingAs = FLEET_DRIVER` and `fleet_type = RENTAL_FLEET`.
The documents uploaded as self-employed stay and are reused. Which documents are *required* is decided per city path:

```mermaid
flowchart TD
    S[statusHandler / flag refresh<br/>driver: FLEET_DRIVER, fleet_type = RENTAL_FLEET] --> P{City onboarding path}
    P -->|"unified / bot flow"| U["TODAY: docs filtered by applicableTo as a FLEET driver<br/>(INDIVIDUAL-only docs stop counting, FLEET docs apply)<br/>vehicle docs still required unless city separates them<br/>enable only after fleet accepts (consent gate)"]
    P -->|"legacy (e.g. Bangalore NY)"| L["TODAY: applicableTo ignored, all docs apply<br/>combined mode: needs a valid RC (vehicle docs) to enable<br/>no consent gate"]
    U --> G["GAP: rental driver has no own vehicle docs -> cannot be enabled"]
    L --> G
    G --> PR["PROPOSED (TBD): read driver_information.fleet_type = RENTAL_FLEET<br/>use the individual doc set, drop vehicle docs<br/>legacy path: enable on driver docs only<br/>enable only after fleet accepts"]
```

| | Today (as built) | Proposed for rental drivers (TBD) |
|---|---|---|
| Which configs | Same DVC rows for everyone | Same DVC rows (no new config): individual doc set |
| applicableTo | FLEET driver: INDIVIDUAL-only docs skipped (unified path) | Treated like INDIVIDUAL: individual docs required |
| Vehicle docs | Required (unless the city separates driver/vehicle enablement) | Not required: the fleet's vehicle is verified on the fleet side |
| Enabled | Unified: after consent. Legacy: on docs + RC | After the fleet accepts, on driver docs |
| Where | `buildVehicleDocsContext` feeds both the status screen and the flag refresh | One filter there, plus `/onboarding/configs`, plus one line in the legacy branch |

---

## 5. API changes

| # | API | Where | New field / value |
|---|---|---|---|
| 1 | `GET /onboarding/document/configs` (fleet) | query `role` | accepts `RENTAL_FLEET`; returns FVC rows tagged for rental fleets |
| 2 | `GET /ui/driver/profile` | top level | `fleetType`, `vehicleOwnership: OWN \| RENT`, `companyOwnership: DRIVER_OWNED \| FLEET_OWNED` |
| 3 | `GET /ui/driver/profile` | `activeFleet` / `fleetRequest` (`FleetInfo`) | `initiatedBy: DRIVER_INITIATED \| FLEET_INITIATED`, `consentStatus` |
| 3b | Driver onboarding status | `recentFleetInfo` (`FleetInfo`) | `initiatedBy`, `consentStatus` |
| 4 | Dashboard `GET /driver/info` | top level | `fleetType`, `vehicleOwnership`, `companyOwnership` |
| 5 | Dashboard `GET /driver/info` | `recentFleetInfo` | `initiatedBy`, `consentStatus`, `responseReason` |
| 6 | Dashboard `GET /driver/list` | each row | `vehicleOwnership`, `companyOwnership` |
| 7 | Dashboard `GET /driver/list` | `recentFleetInfo` in each row | `initiatedBy`, `consentStatus`, `responseReason` |
| 8 | `GET /fleetOwner/list` (driver app) | query + each item | query `vehicleOwnership=OWN\|RENT`; item `vehicleOwnership` |
| 9 | Fleet `GET /fleet/driverAssociation` | each item | `consentStatus`, `consentBy: BY_DRIVER \| BY_FLEET` |

Enum values:

- `consentStatus`: `DRIVER_ACCEPTED | DRIVER_REJECTED | FLEET_ACCEPTED | FLEET_REJECTED`. `null` + `isActive=false` means **pending**.
- `consentBy`: `BY_FLEET` means the driver requested, so the fleet sees Accept/Reject. `BY_DRIVER` means the fleet invited, so the fleet sees Resend.

Filters (no new params):

- **Consent pending:** `GET /fleet/driverAssociation?isActive=false`. The list only returns unexpired links, and reject/decline expire the link.
- **Pending, fleet must act:** add `&hasRequestReason=true`.

All new fields are optional. Existing JSON is unchanged.

## 6. DB changes (all nullable, additive)

| Table | Column |
|---|---|
| `driver_information` | `fleet_type`, `vehicle_ownership`, `company_ownership` |
| `fleet_driver_association` | `initiated_by`, `consent_status` |
| `fleet_owner_document_verification_config` | `fleet_types text[]` |
| document type enum | `BusinessAgreement` |

Ownership resolution (from the doc):

| Fleet type | Vehicle ownership | Company ownership |
|---|---|---|
| `NORMAL_FLEET` / `BUSINESS_FLEET` | `OWN` | `FLEET_OWNED` |
| `RENTAL_FLEET` | `RENT` | `DRIVER_OWNED` |

`onboardingAs` changes and fleet-link changes keep these three columns in sync (item 10).

## 7. Open decisions (logic)

1. **Rental driver documents**: individual doc set without vehicle docs, applied in the status handler and `/onboarding/configs`. Do rental drivers pick a **subscription plan**? In NY prod that plan depends on the RC.
2. **Rental fleet enablement**: verify the fleet on rental-only docs (FINOMAD). Skip the PAN/Aadhaar hard check at registration.
3. **Add driver**: allow a rental fleet to add a self-employed driver. Bangalore blocks this today by config/guard.
4. **Rejected status page**: expose a rejected link in the onboarding status API only. Not in profile, because the app would treat it as a pending invite.
5. **Self-employed drivers**: ownership values (`OWN` / `DRIVER_OWNED`?). Not specified yet.
6. **Directly linked drivers** (joining OTP / admin): should `consentStatus` be `ACCEPTED`?
7. **Fleet dashboard for rental**: City Operations only, via `RENTAL_FLEET` role capabilities.
8. **Existing data**: backfill ownership for current fleet drivers. Decide on **Mahila Shakti**, the existing `RENTAL_FLEET` in NY prod.
9. **Ops**: onboard Rentacab and attach its drivers via bulk add. Seed the FINOMAD FVC row per city.
