# International Onboarding Flow

Control Center (CC) international onboarding for **BRIDGE_CABS_PARTNER / Amsterdam**, driven through the same dashboard APIs the CC onboarding module calls. Run with `./run-tests.sh intl-onboarding`.

## Ground rules

- Mobile numbers (`6` + 8 digits), the vehicle registration (`NL` + 2 letters + 3 digits), fleet name and emails are random per run; merchant, city, country code and vehicle make/model live only in `Local/Local_BC_Amsterdam.postman_environment.json`.
- Every dashboard call uses the static admin token on `/direct-dashboard/BRIDGE_CABS_PARTNER/Amsterdam/...`. Tokens are identity-only, so no `switchMerchantAndCity` is needed, and a switch would rotate (delete) the static admin token.
- Fleet-side driver and vehicle actions go through the CC admin door (`fleetOwnerId=` query, admin token). The fleet owner's own token is refused until the owner is verified; once enabled it is used for what only the fleet does: `approveDriver`, `addDrivers` in 05, and the fleet's Stripe bank account.
- Fleet seekers (`FLEET_DRIVER` with no active fleet, `driver/list?fleetSeeker=true`) are an admin view only: a fleet login gets `403 ACCESS_DENIED`.
- Going online needs the finance owner's Stripe account with charges enabled: the fleet owner for a business fleet driver (`fleet/register/bankAccount/link`, `status`), the driver for rental (`DriverOwned`) and individual drivers (`/ui/driver/register/bankAccount/link`, `status`). Before that, `setActivity` is refused with `DRIVER_BANK_ACCOUNT_NOT_FOUND`.
- The seed sets `has_fleet_member_hierarchy = false` for Bridge Cabs; with it true, admin calls on fleet endpoints fail with `PERSON_NOT_FOUND`.
- Writes reach Postgres through the KV drainer, so reads backed by the DB (`driver/info`, `driver/list`, `vehicle/list`) poll every 2 s, up to 60 times, until the expected state appears.
- Documents are registered with `autoApprove=true` (status `MANUAL_VERIFICATION_REQUIRED`) and approved one by one with `driver/documents/update` (`DL` / `RC` by image id, everything else as `CommonDocument` by document id). Upload/register/approve requests loop over a queue built from the document configs.
- A fleet driver never gets vehicle documents: dashboard configs (`driverId`), app configs, dashboard status and app status are all asserted to carry none.

## 01-RentalFleetOnboarding.json / 02-BusinessFleetOnboarding.json

Same steps, parametrised by `fleetType` (`RENTAL_FLEET` / `BUSINESS_FLEET`).

| # | Step | Checks |
|---|---|---|
| 00 | `onboarding/document/flows` | Individual, `AnyFleet` and `Fleet_RENTAL_FLEET` flows offered, each with category, title and order |
| 00a | `onboarding/fleetTypes` | `RENTAL_FLEET` and `BUSINESS_FLEET` offered, each with title and description; vehicle type, vehicle and company ownership match the fleet type matrix |
| 01–03 | Fleet v2 login OTP with `fleetType`, verify, `fleetOperatorInfo` by mobile | login creates the fleet with that `fleetType`, not verified/enabled |
| 04–05 | Identity step (`fleet/driver/{id}/update`) | names, email, fleet name, dob, Stripe address saved |
| 06 | Fleet document configs `role=<fleetType>`, filtered like CC | rental: `BusinessAgreement`; business: the `AnyFleet` set; no vehicle documents |
| 07–12 | Register every fleet document, approve each | `NO_DOC_AVAILABLE` → `MANUAL_VERIFICATION_REQUIRED` → `VALID`; the last approval enables the fleet; no vehicle documents |
| 13 | `account/verifyAccount` | 400 `ONBOARDING_ACTION_NOT_ALLOWED`: already enabled by documents |
| 14–15 | `driver/fleet/addDrivers` CSV, `driver/list` | driver is `FLEET_DRIVER`, recent fleet is this fleet with `requestedBy = Fleet`, no vehicle, not enabled |
| 16–20 | Driver app login, profile, `POST /ui/fleet/consent`, profile, `driver/info` | pending request → active fleet with consent; `onboardingType = Fleet_<fleetType>`; `companyOwnership` `DriverOwned` (rental) / `FleetOwned` (business) |
| 21–25 | Configs (`driverId`), app configs, dashboard and app status, driver status summary | driver documents only, none for vehicles; fleet driver `total` is 1 |
| 26–30 | Upload, register and approve the driver's mandatory documents | all `VALID`; enabled, verified, approved with no vehicle documents |
| 31–40 | `driver/fleet/addVehicles` CSV, vehicle configs (`driverId=fleet`), upload and approve vehicle documents, `vehicle/list`, `driver/vehicle/info`, vehicle status summary | CSV RC is `VALID`; vehicle verified and approved, owned by the fleet, no driver |
| 41–47 | `linkRCWithDriver`, `vehicleDriverRCstatus isActivate=true` | driver list `hasActiveRc`, `linkedVehicleInfo` `FleetOwned` / `Commercial`; driver info RC active; vehicle info / list show the driver; app profile `linkedVehicle` |
| 47a–47h | `setActivity` before Stripe, Stripe link and status (fleet owner for business, driver for rental), `setActivity ONLINE`, profile, `driver/info`, offline | refused with `DRIVER_BANK_ACCOUNT_NOT_FOUND`, then online: `active`, `mode = ONLINE`, `driverMode = ONLINE` |
| 48–54 | `vehicleDriverRCstatus isActivate=false`, `fleet/unlink` | no vehicle on driver list, info, vehicle info, vehicle list or profile; the driver stays in the fleet and the vehicle stays with the fleet |

## 03-IndividualDriverOnboarding.json

| # | Step | Checks |
|---|---|---|
| 00 | `onboarding/document/flows` | as above |
| 01–03 | Dashboard `driver/auth`, `driver/{authId}/verify` (`isOnboardingFlow`), `driver/info` by mobile | driver created, not enabled, no fleet |
| 04–07 | Names, then `onboardingAs = INDIVIDUAL`; `driver/info`, `driver/list` | identity saved; individual with no fleet, no company ownership; `onboardingType = Individual_Commercial_DriverOwned_NoCompany`, same as the app profile |
| 08–12 | Configs (`driverId`), status, app login, profile, app configs | `Individual_Commercial_DriverOwned_NoCompany` configs including vehicle documents |
| 13–16 | Upload and register driver documents, the RC (`RCData` with vehicle details) and vehicle documents; approve all | enabled, verified, approved; vehicle verified and approved |
| 17–20 | Driver list, driver info, vehicle info, profile | own RC active, `DriverOwned` / `Commercial`, no fleet owner |
| 20a–20h | Driver Stripe link and status, `setActivity ONLINE`, profile, `driver/info`, offline | as above, with the driver's own account |
| 21–25 | `setRCStatus` activate (refused: already active), deactivate, reactivate | `hasActiveRc` follows |
| 26–30 | Deactivate, `deleteRC` | no vehicle on list, info or profile; still individual |

## 04-RentalFleetJoinRequests.json

| # | Step | Checks |
|---|---|---|
| RJ-00–00a | Onboarding flows, fleet types | as 01 |
| RJ-01–13 | Rental fleet login, identity, documents | as 01 |
| JA-01–13 / JB-01–13 | Two drivers: app login, `onboardingAs = INDIVIDUAL`, `fleetOwner/list?fleetType=RENTAL_FLEET` by name, `linkToFleet`, profile, app configs, fleet `driver/list?consentPending=true`, `driver/info`, fleet `approveDriver` (fleet login), profile, info, fleet list, pending list | pending request `requestedBy = Driver` leaves the driver `INDIVIDUAL` with self-employed documents (vehicle included); after approval `FLEET_DRIVER`, active fleet with consent, `Fleet_RENTAL_FLEET`, `companyOwnership = DriverOwned`, gone from the pending list |
| JC-01–17 | Driver C (not a seeker): `INDIVIDUAL`, `linkToFleet`, cancel (`isRevoke`), request again, fleet rejects (`approveDriver approve=false`), fleet invites (`addDrivers`, fleet login), `fleet/consent/decline` | stays `INDIVIDUAL` through the requests, cancel, rejection, invitation and decline (the type changes only on accept); not a fleet seeker |
| JC-18–23 | Driver C requests again, then the fleet adds him with `addDrivers` (fleet login) while the request is pending | the add accepts his request instead of failing: active in the fleet, `requestedBy = Driver`, consent given, `FLEET_DRIVER` / `Fleet_RENTAL_FLEET`, off the consent-pending list |
| JD-01–07 | Driver D: `INDIVIDUAL`, fleet invites (`addDrivers`, fleet login), consent-pending list, profile, `fleet/consent`, profile, fleet list | the invitation keeps him `INDIVIDUAL`; accepting makes him `FLEET_DRIVER` / `Fleet_RENTAL_FLEET`, active, `requestedBy = Fleet`, consent given |
| RJ-21–47 | Driver A: configs, status, summary, documents, fleet vehicle, link, activate | as 01 |
| RJ-48a–h | Driver A's own Stripe account, go online | online |

## 05-FleetSeekerDriver.json

| # | Step | Checks |
|---|---|---|
| SK-00–00a | Onboarding flows, fleet types | as 01 |
| SA-* / SB-* | Two business fleets onboard | as 02 |
| SK-01–06 | App login, `onboardingAs = FLEET_DRIVER`, profile, admin seeker list, both fleet logins on the seeker list, both fleet lists, `driver/info` | `AnyFleet`, no fleet or request; listed as a seeker; fleets get `403`; in neither fleet |
| SK-07A–14 | Fleet A `addDrivers` (fleet login), profile, A's pending list, `fleet/consent/decline`, profile, info, seeker list, A's pending list | invitation `requestedBy = Fleet`; after declining back to `AnyFleet`, recent fleet is A with `consentGiven = false`; a seeker again |
| SK-14a–e | Seeker `linkToFleet` to fleet A, profile, cancel (`isRevoke`), profile, seeker list | request pending as `FLEET_DRIVER`; after cancelling still `FLEET_DRIVER` / `AnyFleet` and on the seeker list |
| SK-14f–g | Seeker with no fleet calls `setActivity` online, profile | still `FLEET_DRIVER` / `AnyFleet` (going online resets only a non-seeker) |
| SK-07B–22 | Fleet B `addDrivers`, profile, B's pending list, `fleet/consent`, profile, info, seeker list, both fleet lists | active fleet B, `FleetOwned`; no longer a seeker; no active link to A |
| SK-21–48h | Configs, documents, fleet B vehicle, link, activate, fleet B Stripe, go online | as 02 |

## 06-FleetActions.json

Every fleet action Control Center offers, each with its happy path and edge cases. Two business fleets (A, B) onboard first.

| # | Action | Happy path | Edge cases |
|---|---|---|---|
| FX-00–00a | Onboarding flows, fleet types | as 01 | |
| DR-01–09 | `addDrivers` CSV (fleet login), resend, `driverAssociation`, `getAllDriver`, consent | three drivers pending then active in fleet A, `Fleet_BUSINESS_FLEET`; resend does not duplicate | fleet B login adding to fleet A `403`; `getAllDriver` without member id `400` |
| DR-10–12 | `fleet/driver/{id}/update` | email saved | fleet B login `403` |
| DR-13–16 | `updateName` (admin) | new name on the list | empty first name `400`; fleet login `403` |
| DR-17–20 | `updatePhoneNumber` (admin) | listed under the new number only | another driver's number `400`; too short `400` |
| DR-21–22 | `autoAssign` | (see VH-12–17) | no vehicle `404 VEHICLE_NOT_FOUND`; fleet B `400 DRIVER_NOT_ACTIVE_IN_FLEET` |
| DR-23–29 | `cashRideUpdate`, `config` / `config/update` (admin) | per-driver cash off and on; only sent config fields change; fleet B untouched | |
| DR-30–33 | driver `changeFleetOwner` (admin) | moved to fleet B, active, gone from A | fleet login `403` (admin only) |
| DR-34–37 | `remove/driver` | fleet B removes, no active fleet left | fleet A no longer has him `400`; again `400` |
| DR-38–41 | `permanentlyDelete` driver (admin) | deleted, info no longer served | fleet login `403`; driver still in a fleet `400 ONBOARDING_ACTION_NOT_ALLOWED` |
| D1-21–30, V1-31–47 | driver one documents, fleet vehicle, link, activate | as 02 | |
| VH-01–09 | `addVehicles` CSV, `vehicleAssociation`, `vehicle/edit` | two more vehicles; colour and year edited | same vehicle again / in fleet B: `RC already exists`; edit without `rcId` `400`, unknown `rcId` `400 RC_NOT_FOUND`, fleet B `403` |
| VH-10–11 | `linkRCWithDriver` | | unapproved vehicle `400`; unapproved driver `403 DRIVER_ACCOUNT_DISABLED` |
| VH-12–17 | `autoAssign` with a vehicle | on for the eligible tiers, then off | fleet B `400` |
| VH-18 | `remove/vehicle` | | linked and active vehicle `400` |
| VH-20–27 | vehicle `changeFleetOwner` (admin), `remove/vehicle` | moved to fleet B; fleet B removes it | fleet login `403`; fleet A no longer owns it `400 FLEET_OWNER_AND_VEHICLE_MISMATCH`; again `400` |
| VH-28 | vehicle status summary (fleet login) | counts consistent | |
| V1-48–54, RL-01–06 | deactivate, unlink; link again, `remove/driver` with the vehicle active | unlinked everywhere; removal ends the vehicle link, the vehicle stays with fleet A | |
| FO-01–07 | `updateFleetOwnerInfo`, Stripe link and status, driver status summary | name and email updated; charges enabled; one driver left | fleet B `403`; fleet B status before linking `400 DRIVER_BANK_ACCOUNT_NOT_FOUND` |
| FO-08–14 | `verifyAccount` Rejected / Approved (admin) | disabled `AdminDisabled`, enabled again, new login works | fleet login `403`; disabled fleet's session `401 INVALID_TOKEN` |
| FO-15–22 | `blockWithReason`, `unblock` (admin) | blocked, unblocked, new login works | blocked fleet's session `401 INVALID_TOKEN`; fleet login unblock `403` |
| FO-23–26 | `permanentlyDelete` fleet owner (admin) | empty fleet B deleted | fleet A with drivers and vehicles `400`; fleet login `403` |

Invalid CSV rows (bad phone, bad registration) are left out on purpose. Cash rides and driver controls are exercised with the admin token only.
