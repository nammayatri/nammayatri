# Multiple rental fleets + own vehicle: API flows

Status (2026-12-08): design, nothing built. Plan and build list: `multi-rental-vehicle-switch-plan.md` (B1–B12 referenced below).
Base: `main` at `7b0091c25c`. Earlier rental flows (single fleet): `rental-fleet-api-flow.md`.

Paths are driver app UI paths (`/ui/...` from the webview) unless marked as fleet dashboard.

---

## 1. Link states (one `fleet_driver_association` row per driver and fleet)

```mermaid
stateDiagram-v2
    [*] --> Pending: driver POST /driver/linkToFleet<br/>or fleet addDrivers (invite)
    Pending --> Active: accepted, driver has no usable mode yet<br/>(first-time rental, as today)
    Pending --> Standing: accepted while the driver already drives (NEW, B6)
    Pending --> Ended: fleet rejects / driver declines / driver revokes
    Active --> Standing: driver activates a vehicle of another mode (NEW, B5)
    Standing --> Active: driver activates a vehicle of this fleet (NEW, B5)
    Standing --> Ended: driver revokes (linkToFleet isRevoke) / fleet unlinks
    Active --> Ended: fleet unlinks / driver leaves
    Ended --> [*]
```

| State | isActive | consentGiven | associatedTill | Who sees it |
|---|---|---|---|---|
| Pending | false | NULL | > now | fleet: join requests / invites; driver: `fleetRequest` |
| Active | true | Just True (NULL for old and direct links) | > now | everything that reads "the driver's fleet" (rides, finance, LTS, analytics) |
| **Standing** (NEW) | false | **Just True** | > now | driver: `consentedFleets`; fleet: "linked, driving elsewhere" |
| Ended | false | any | <= now | history, `lastEndedFleetInfo` |

Rules:
- At most **one** Active row per driver. Only `DriverOwned` (rental) fleets can be Standing.
- A normal or business fleet link is exclusive: it can't be added while any Active or Standing link exists, and the reverse (B3).
- `onboardingAs` follows the active vehicle: own RC → `INDIVIDUAL`, fleet RC → `FLEET_DRIVER`.

---

## 2. Driver opens "My vehicles"

```mermaid
sequenceDiagram
    autonumber
    participant D as Driver app / webview
    participant B as Backend (driver app)

    D->>B: GET /driver/profile
    B-->>D: activeFleet, fleetRequest (pending), consentedFleets[] (NEW, B9)<br/>each: fleetOwnerId, fleetName, fleetType, isActive, consentGiven, ready, missingDocuments[]
    D->>B: GET /rc/all  (existing getAllLinkedRCs)
    B-->>D: [LinkedRC {rcActive, isFleetRC, rcDetails.fleetOwnerId, rcDetails.vehicleOwnership}]
    opt Vehicles of a consented fleet not yet linked to the driver (option, see §8)
        D->>B: GET /driver/fleet/rcs?fleetOwnerId=X (existing endpoint, NEW optional param)
        B-->>D: fleet X RCs (only if X is Active or Standing for this driver)
    end
    Note over D: Vehicle list = own RCs (fleetOwnerId null) + fleet RCs grouped by fleet<br/>"Add yours" button = §5<br/>Consented fleets list = consentedFleets[] + "Rent a cab" = §4
```

---

## 3. Switch vehicle (core flow, B4 + B5)

```mermaid
sequenceDiagram
    autonumber
    participant D as Driver app
    participant B as Backend (driver app)
    participant L as LTS / driver pool

    D->>B: POST /rc/setStatus {rcNo, isActivate: true} (existing linkRCStatus)
    Note over B: target mode from rc.fleetOwnerId<br/>Nothing -> own vehicle (INDIVIDUAL)<br/>fleet X -> X must be Active or Standing for this driver (rcLinkCheck, B5)
    alt live ride
        B-->>D: 400 (existing noLiveRide rule)
    else target mode not ready (B4)
        B-->>D: 400 MODE_NOT_READY {missingDocuments[]} (NEW error, translated)
    else ready
        Note over B: under RCActivation lock:<br/>1. current Active link -> Standing (isActive=false, consentGiven=Just True)<br/>2. target Standing link -> Active (same row, flipped in place)<br/>3. onboardingAs = INDIVIDUAL / FLEET_DRIVER<br/>4. existing activateRC (old RC off, new vehicle, offline if category changes)<br/>5. onboarding flags recomputed (today's logic)
        B->>L: fleet link sync (existing helpers): fleetOwnerId, companyOwnership, enableCashRide
        B-->>D: Success
        D->>B: GET /driver/profile + GET /driver/register/status
        B-->>D: activeFleet = target fleet (or none), docs for the new mode
    end
```

Same vehicle already active → no-op (existing `RCAlreadyActive`).
Rides after the switch are booked to the new active link: `ride.fleetOwnerId` comes from the active link (`Ride.hs:424`). Finance owner is the driver in both rental and individual modes.

---

## 4. Join one more rental fleet ("Rent a cab")

### 4a. Driver-requested

```mermaid
sequenceDiagram
    autonumber
    participant D as Driver app
    participant B as Backend (driver app)
    participant F as Rental fleet dashboard

    D->>B: GET /fleetOwner/list?fleetType="RENTAL_FLEET" (existing)
    D->>B: POST /driver/linkToFleet {fleetOwnerId, onboardingVehicleCategory} (existing, unchanged)
    Note over B: Pending row, requestedBy = Driver<br/>several pending requests to different fleets are allowed (main already)<br/>a fleet already Pending/Standing for this driver -> 400 (existing)
    F->>B: GET /driver/list?consentPending=true  or  /fleet/driverAssociation?isActive=false
    Note over B: B1: these lists skip Standing rows (consentGiven IS NULL)
    F->>B: POST /fleet/approveDriver {driverId, approve: true} (existing)
    alt driver already drives (has an Active link or a usable own vehicle) and fleet is DriverOwned (B6)
        Note over B: row -> Standing (consentGiven = Just True, isActive stays false)<br/>current Active link NOT ended, onboardingAs unchanged, own RCs kept
    else driver has nothing usable yet (first-time rental)
        Note over B: today's behaviour: row -> Active, onboardingAs = FLEET_DRIVER
    end
    B-->>D: push "request accepted"
    D->>B: GET /driver/profile
    B-->>D: consentedFleets[] now includes the fleet
```

### 4b. Fleet-invited

```mermaid
sequenceDiagram
    autonumber
    participant F as Rental fleet dashboard
    participant B as Backend (driver app)
    participant D as Driver app

    F->>B: POST /fleet/addDrivers (existing) -> Pending row, requestedBy = Fleet
    D->>B: POST /fleet/consent (existing, WMB)
    Note over B: same branch as 4a (B6):<br/>driver already drives + DriverOwned fleet -> Standing<br/>else today's behaviour (Active, other links ended)
    D->>B: POST /fleet/consent/decline -> Ended (unchanged)
```

Old apps (no `x-client-features: MULTI_RENTAL`) keep today's accept behaviour (B11).

---

## 5. Rental driver adds their own vehicle ("Add yours")

```mermaid
sequenceDiagram
    autonumber
    participant D as Driver app
    participant B as Backend (driver app)

    D->>B: POST /driver/register/rc {vehicleRegistrationCertNumber, imageId, ...} (existing)
    Note over B: own RC (no fleetOwnerId on the driver app path)<br/>B7: blockDriverOwnRCForFleetDrivers does not apply when the Active link is DriverOwned<br/>rcLimit applies (to discuss during development)
    D->>B: GET /driver/register/status?rcNo=<own RC>
    B-->>D: own vehicle mode: missing documents = individual set minus verified driver docs<br/>(e.g. Bangalore CAR: RC, Fitness, Insurance, PUC, Permit, Permissions)
    D->>B: upload missing docs (existing endpoints)
    Note over D,B: still driving the rental vehicle meanwhile
    D->>B: POST /rc/setStatus {rcNo: own, isActivate: true} -> §3
```

The reverse (individual → rental) is §4: no vehicle documents are needed. Rental-type documents, if the city has `FleetOnboarding (Fleet RENTAL_FLEET)` DVC rows, show as `missingDocuments` on that fleet's `consentedFleets` item.

---

## 6. Leaving a fleet / link ends (B8)

```mermaid
flowchart TD
    A{Which link ends?} -->|Standing| S["POST /driver/linkToFleet {fleetOwnerId, isRevoke: true} (existing, allowed for non-active links)<br/>or fleet unlinks"]
    S --> S1[Row Ended. Active link and mode unchanged]
    A -->|Active| X[Fleet unlinks / driver leaves / fleet ends association]
    X --> Y{Driver has another ready mode?}
    Y -->|own vehicle ready| Y1[activate own RC, onboardingAs = INDIVIDUAL]
    Y -->|newest ready Standing link| Y2[that link -> Active + its assigned RC]
    Y -->|none| Y3[today's behaviour: resetOnboardingAsIfNoFleet,<br/>flags recomputed with today's logic]
```

`resetOnboardingAsIfNoFleet` must count Standing links as "still has a fleet" (B8).

---

## 7. API changes

| API | Type | Change | Build # |
|---|---|---|---|
| `GET /driver/profile` | existing | + `consentedFleets: [FleetInfo]` (Standing + Active rental), each with `ready`, `missingDocuments` | B9 |
| `POST /rc/setStatus` (linkRCStatus) | existing | activating an RC switches mode and link; new error `MODE_NOT_READY {missingDocuments}`; fleet RC allowed for a Standing fleet | B4, B5 |
| `GET /rc/all` | existing | none (already returns `rcActive`, `isFleetRC`, `rcDetails.fleetOwnerId`, `vehicleOwnership`) | — |
| `GET /driver/fleet/rcs` | existing | **option**: `fleetOwnerId` query to list a consented fleet's RCs (today only the Active fleet's, when `allowDriverToUseFleetRcs`) | §8 |
| `POST /driver/register/rc` | existing | own RC allowed while the Active link is rental | B7 |
| `GET /driver/register/status` | existing | docs follow the current mode (unchanged logic); readiness for other modes comes via `consentedFleets` / own vehicle readiness | B4 |
| `POST /driver/linkToFleet` | existing | none (several pending allowed; revoke works for Standing) | — |
| `POST /fleet/approveDriver` (fleet dashboard) | existing | accept → Standing when the driver already drives (DriverOwned fleet, app declares `MULTI_RENTAL`) | B6, B11 |
| `POST /fleet/consent` | existing | same as approve | B6, B11 |
| `GET /driver/list?consentPending=true`, `GET /fleet/driverAssociation?isActive=false` (fleet dashboard) | existing | skip Standing rows | B1 |
| Fleet driver list (fleet dashboard) | existing | Standing drivers shown as "linked, driving elsewhere" | B10 |

No DDL. FDA rows reuse `isActive`, `consentGiven`, `associatedTill`.

## 8. To discuss during development

1. **Showing a consented fleet's vehicles.** Two ways:
   - Only RCs the fleet assigned to the driver (`/rc/all`, nothing new).
   - Also that fleet's other RCs (`/driver/fleet/rcs?fleetOwnerId=X`, gated to Active/Standing links). This one also needs the RC takeover rules (`requireRcTakeoverPhoto`) when another driver holds the vehicle.
2. `rcLimit`: count fleet-assigned RCs or only own ones.
3. What a Standing fleet may do to the driver (assign a vehicle = link the RC only; never switch the driver's mode).
4. Fleet dashboard counts: a Standing driver isn't in `ACTIVE_DRIVER_COUNT` (consistent with today's pending rows).
