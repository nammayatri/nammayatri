# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.
Detailed topic docs live in `docs/backend/` — read the relevant one(s) for your current task.

## Critical Rules (Always Apply)

1. **NEVER edit files in `src-read-only/`** — these are generated from YAML specs via NammaDSL
2. **Always run `cabal build all`** after code generation to verify correctness
3. **Project uses `-Werror`** — all GHC warnings are compile errors (unused imports, dodgy imports, etc.)
4. **ID generation**: `newId <- generateGUID` (from `Kernel.Utils.Common`)
5. **Error handling**: `entity <- QEntity.findById id >>= fromMaybeM (EntityNotFound id.getId)`
6. **DB inserts**: Call `create` from `Storage.Queries` directly; never wrap single creates in `runInTransaction`
7. **YAML imports**: Use full module paths (e.g., `Domain.Types.IntegratedBPPConfig`), not short names
8. **Beckn tags**: Must be defined in `Backend/lib/beckn-spec/src/BecknV2/OnDemand/Tags.hs` before use
9. **Orphan instances**: Go in `Domain/Types/Extra/*.hs` files
10. **Logging**: Use `logInfo`, `logDebug`, `logError` from `Kernel.Utils.Logging`
11. **YAML Storage constraints — `!SecondaryKey` must be quoted**: Write `fieldName: "!SecondaryKey"`, never unquoted `fieldName: !SecondaryKey`. Unquoted `!Tag` values are parsed as YAML tags and silently dropped by the NammaDSL parser, producing an empty `enableKVPG` secondary-key list in the generated Beam file → intermittent-empty KV reads at runtime. Use `!SecondaryKey` (forced) when the query is in a hand-written Extra file; plain `SecondaryKey` only when the field appears in a YAML-declared query. The `yaml-constraint-tags` pre-commit hook enforces the quoting. Deny list: `merchantId`, `merchantOperatingCityId`, `status` cannot be secondary keys regardless of quoting.
12. **User-visible text comes from a translation key**, never a literal in a push, SMS or API response: add a constructor in `Domain/Types/TranslationKeys.hs` (driver or rider) and read it with `Storage.CachedQueries.Translations.findTextByKey`, the reader of a key: the caller takes what it needs from the result with `storedText` (the text, or nothing when the key has no row), `translatedTextWithFallback english` (an API field, keeping the existing English as the fallback) or `optionalTranslatedText` (an optional API field). Pushes and SMS have their own rows (pushes: a `DriverPushKey`/`RiderPushKey` row via `buildMerchantPNContentWithFallback` / `createKeyedNotificationReq`; SMS: a `MessageKey` row via `SharedLogic.MessageBuilder`). Driver push senders take a `PushContent` and both apps' `Tools.SMS.sendSMS` takes a `SendSMSReq` whose body is an `SmsBody`; only a row builds them, and `prebuiltPushContent` / `prebuiltSmsBody` are the escape for text that is final already (typed by ops, sent by another service, never displayed), never for a literal. A push row is looked up by a key's names (`createKeyedNotificationReq`, `findMatchingMerchantPNByKey`); the `DriverPush_Untyped` / `RiderPush_Untyped` constructor is only for a push name that a config row holds or another service sends, never for a literal. Don't show display text a row stores (a history label, a status line): store the key, or derive the text when the row is read; a row that already stores the English (the campaign coin label) is shown through its key's text. Untyped keys, the names a config row holds or builds (cancellation reasons, coin events, pass texts), are read with the same readers as `Untyped_Key name`, never with a literal. Never import `Storage.Queries.Translations*`, `Storage.Beam.Translations` or `Storage.ConfigPilot.Config.Translation` outside that gateway, the dashboard translation editors and config tooling; the `translation-keys-only` pre-commit hook enforces this. In an API spec (`spec/**/API/*.yaml`) a type that a response returns has no plain `Text` field: translatable text is `TranslatedText`, filled only with `translatedTextWithFallback` / `optionalTranslatedText` from a `findTextByKey` read (the English, or the text ops typed, as the fallback argument), or by `textAsReceived` for text typed by ops or a user or sent by another service, never for a literal; data (a name, id, phone, plate, code, number) is marked `!Text` on the field, always double-quoted: `"!Text"`, `"Maybe !Text"`, `"[!Text]"`. A type that only a request takes keeps plain `Text`, and no type that a request takes has `TranslatedText`: when a request and a response would share a type with translatable text, the request gets its own type. NammaDSL stops generation on a new or changed spec that breaks either rule. Choosing a key: reuse a domain already in `TranslationKeys.hs` when the text belongs to it (`Document`, `OnboardingStage`, `ServiceTier`, `Wallet`, `Earnings`, …); otherwise add a constructor `Domain_Field Value`, give it its `Domain.Field.Value` name and its place in `allKeys`, and add the domain to the `domains` list of the dashboard `Translation` module so ops can edit its rows.
13. **Gate a feature an old app can't handle on what the app declares, never on its version**: the app sends the features it supports in the `x-client-features` header (comma-separated names, e.g. `STOP_EDITS`), and the backend saves them on the person (`Person.clientFeatures`, driver app: `SharedLogic.ClientFeatures`). Add the feature as a `ClientFeature` constructor, read the header on the requests that come before the feature is used (alongside the `x-bundle-version` headers, saving with `saveClientFeatures`), and check with `supportsClientFeature`. A person with no saved list supports nothing, so old apps stay off without config. Don't add a `min*AppVersion` / `*ClientSdkVersion` config for a new feature: one version can't cover the Android, iOS and white-label builds, and an over-the-air update changes what the app can do without changing its bundle version.
14. **A new config table that ops manage goes through Config Pilot**, never a hand-written `Storage/CachedQueries` module read directly: ops create rows and stage, verify and conclude changes from the dashboard. Add a `ConfigType` constructor (`Lib/Yudhishthira/Types/ConfigPilot.hs`), its `True` case in `Lib/Yudhishthira/Types.hs` and its `S<Name>` singleton (`Lib/ConfigPilot/Interface/Types.hs`). Write `Storage/ConfigPilot/Config/<Name>.hs` (copy `ReminderConfig` / `RideFeedbackConfig`): a dimensions record (the city id, plus a `Maybe` field per filter; a `Just` value goes into the cache key), the `ConfigTypeInfo` and `ConfigDimensions` instances with `getConfigList` via `LCP.resolveConfigList` (a matcher per dimension, and a fallback matcher if a missing row falls back to a broader one), `configDBFetch`, and a `configFallback` reading the stored rows when the config is read on a hot path. List a city's rows with a `findAllCurrent` that re-reads each row by primary key, because a concluded change lands through KV and a DB-only listing would bring back the change it replaced. Don't exclude `updateByPrimaryKey` in the YAML spec: conclude writes with it. Read it in code with `getConfig (<Name>Dimensions {..}) Nothing`. Add its cases in the app's `Tools/ConfigPilot.hs` (the `getConfigList` read, the `getConfigFromDB` read, and `handleConfigUpdateViaJson findAllCurrent … Q.updateByPrimaryKey` for conclude) and in its `Domain/Action/Dashboard/Management/NammaTag.hs` (driver) or `Domain/Action/Dashboard/NammaTag.hs` (rider): verify, default value and schema (`generateGenericDefault` + `genToSchema`), table read, dimension schema, and create row. Check a row's rules in one pure `<name>Errors :: Config -> [Text]` function with unit tests, called on create (with the row's merchant and city, and no duplicate for its dimensions) and on verify, after applying the staged rules on top of the base patch to every row of the city (see `rideEditChargePatchErrors`), so a bad change can't be saved.
15. **Do not query `search_request` or `estimate` after a booking exists**: those tables are not replicated to Postgres, so a later read can return empty. Use `booking`, `ride`, or another table that keeps the value. Rider pickup/drop special-location ids come from `booking.pickupArea`; driver ids come from `booking.area`.

## Build & Development

```bash
# Environment setup (one-time, from project root)
ln -sf .envrc.backend .envrc && direnv allow

# Backend
cd Backend
cabal build all                  # Build everything
cabal build <package-name>       # Build specific package (e.g., rider-app)

# Code generation (run from Backend/ inside nix shell)
, run-generator                  # Only changed specs
, run-generator --all            # All specs
, run-generator --apply-hint     # With HLint auto-fixes

# Utilities
, run-mobility-stack-dev         # Start external services (Postgres, Redis, Kafka, etc.)
, ghcid lib/<package-name>       # Fast compile feedback loop
, hpack                          # Regenerate .cabal files from package.yaml
, kill-svc-ports                 # Kill lingering service processes
```

Full build details: `docs/backend/02-build-and-dev.md`

## Architecture — Quick Reference

| Service | Port | Path |
|---------|------|------|
| rider-app (BAP) | 8013 | `app/rider-platform/rider-app/` |
| dynamic-offer-driver-app (BPP) | 8016 | `app/provider-platform/dynamic-offer-driver-app/` |
| driver-offer-allocator | 9996 | `app/provider-platform/dynamic-offer-driver-app/Allocator/` |

| Database | Rider Schema | Driver Schema |
|----------|-------------|---------------|
| PostgreSQL | `atlas_app` | `atlas_driver_offer_bpp` |
| Redis | Single 6379 / Cluster 30001 | Same |

BAP (rider-app) initiates BECKN calls → BPP (driver-app) responds with callbacks.
ACL modules translate between BECKN protocol types and internal domain types.

Full architecture: `docs/backend/01-architecture-overview.md`

## Key Directory Patterns

| Purpose | Path Pattern |
|---------|-------------|
| Domain types | `*/src-read-only/Domain/Types/` |
| Business logic | `*/src/Domain/Action/UI/` |
| DB queries | `*/src-read-only/Storage/Queries/` |
| Extra queries | `*/src/Storage/Queries/` |
| Cached queries | `*/src/Storage/CachedQueries/` or `*/src-read-only/Storage/CachedQueries/` |
| YAML API specs | `*/spec/API/*.yaml` |
| YAML Storage specs | `*/spec/Storage/*.yaml` |
| Beckn ACL | `*/src/Beckn/ACL/` |
| SharedLogic | `*/src/SharedLogic/` |
| Migrations | `dev/migrations/<service-name>/` |

## Code Generation (NammaDSL)

- **API specs**: `spec/API/*.yaml` → generates `src-read-only/API/`
- **Storage specs**: `spec/Storage/*.yaml` → generates `src-read-only/Domain/Types/`, `Storage/Beam/`, `Storage/Queries/`
- Generator also creates stub files in `src/Domain/Action/UI/` for business logic
- Use camelCase for endpoint paths, full module paths for imports
- Common auto-imported types: `Text`, `Maybe`, `Int`, `Bool`, `Id`, `UTCTime`, `HighPrecMoney`, `Currency`

Full DSL reference: `docs/backend/07-namma-dsl.md`

## Haskell Conventions

- `cabal build <target>` for checks; `cabal repl` alone doesn't guarantee compilability
- If a `.hs` file is deleted, run `, hpack` to update `.cabal` file
- Use `fromTType`/`toTType` in YAML for domain-to-beam type transformations
- `extraOperations`: `EXTRA_QUERY_FILE`, `EXTRA_DOMAIN_TYPE_FILE`, `EXTRA_CACHED_QUERY_FILE`

Full conventions: `docs/backend/15-conventions.md`

## BECKN Protocol

Flow: `search` → `on_search` → `select` → `on_select` → `init` → `on_init` → `confirm` → `on_confirm`
Protocol details: `docs/backend/05-beckn-protocol-flow.md`
Ride lifecycle: `docs/backend/06-ride-flow.md`

## FRFS (Public Transport)

- BAP-only — BPPs are external operators (CMRL, CRIS, EBIX)
- Two paths: ONDC (async Beckn) and Direct (synchronous API)
- `mkCloudBapUri` in `Beckn/ACL/FRFS/Utils.hs` handles multi-cloud callback routing
- Constraint propagation: add to type aliases in `ExternalBPP/CallAPI/Types.hs` and `SharedLogic/CallFRFSBPP.hs`

Full FRFS details: `docs/backend/10-frfs-public-transport.md`

## Commit / Branch Conventions

```
Commit: <sub-project>/<type>: <issue-number> <summary>
Branch: <sub-project>/<type>/<issue-number><description>
Types: feat, fix, chore, ci, docs, perf, refactor, test
```

## Deep Dive Docs (`docs/backend/`)

| Doc | Read when working on... |
|-----|------------------------|
| `01-architecture-overview.md` | Service map, ports, packages |
| `02-build-and-dev.md` | Build commands, nix, compilation |
| `03-rider-app.md` | Customer-facing features |
| `04-driver-app.md` | Driver-facing features |
| `05-beckn-protocol-flow.md` | BECKN protocol interactions |
| `06-ride-flow.md` | End-to-end ride lifecycle |
| `07-namma-dsl.md` | Creating/modifying YAML specs |
| `08-database-patterns.md` | Queries, caching, migrations |
| `09-dashboards.md` | Dashboard services |
| `10-frfs-public-transport.md` | Metro/bus/public transport |
| `11-libraries.md` | Shared libraries |
| `12-multi-cloud.md` | Multi-cloud, KV connector, Redis |
| `13-external-integrations.md` | Juspay, OSRM, Idfy, SMS, FCM |
| `14-testing-and-debugging.md` | Debugging patterns |
| `15-conventions.md` | Haskell conventions |
| `16-status-definitions.md` | Status enums, state transitions |
| `17-testing-framework.md` | Config sync, integration tests, mock servers, test tools |

---

# This fork: Mova, still called Movin in its code and servers (Mauritania and Algeria on one stack, since 2026-09-13)

Everything above is upstream Namma Yatri and still applies to the Haskell
services. This section is what is different here, and it is mostly about what
**not** to look for.

## The name, and the launch (2026-10-18)

**The product is called Mova** (the boss's word; store pages « Mova Ride »). It
was Movin until 2026-10-18 and Movin DZ until 2026-09-02, and **the code, the
database, the containers and the domain still say Movin on purpose**: the
rename changed what a person reads, not identifiers. Do not "finish" it.
Written « Mova » since: the Chargily checkout line and the wallet page
(`maps-shim/wallet.js`), the WhatsApp reply and the `sms`-mode text
(`auth-guard/`). The sign-in keyword is `MOVA <code>` since 2026-10-21, and
the guard still reads `MOVIN <code>` (every build already on a phone sends it:
never drop it). **Still « Movin », and why:** `SMS_SENDER` (the
sender Moorsyl registered), the merchant ids and names, `movin-*` units and
files. The website's wordmark and the server's texts stay
plain « Mova »; only the app's logo carries the Arabic name (« Mova | موفا »),
by the owner's word of 2026-10-19. The list, with reasons: `local-stack/docs/
gotchas.md`, *The product is called Mova*.

**The launch is a procedure now:** `local-stack/docs/runbooks/launch.md`, from
the day the date is known to the end of the first week. Three tools carry it,
all in `stack/`: `launch-cleanup.sh` (removes the 12 simulated cars and the 2
test passengers through the console's own `anonymise.sql`; dry run by default;
rehearsed 2026-10-18 on a copy of that night's backup, via `restore.sh rehearse`
and its `REHEARSE_HOOK`), `launch-gate.sh` (read-only go / no-go: test mode,
bypasses, the fleet, wallet drift, backup age, keys, certificates, disk), and
`backup.sh` / `restore.sh rehearse` for the proof the backup can be put back.
**Run for real on 2026-12-07** (owner): the clean-up with `--keep-review`, then
the same evening a fourth tool, `launch-reset.sh`, which DELETES everything from
before launch -- rides, searches, ratings, reports, wallet history -- and every
account not on a keep list (`/opt/ny/secrets/launch-keep.numbers`, never in git),
so the console starts at zero (runbook 3f). **The six store-review numbers are
never deleted** (owner, 2026-12-07): they stay in `SMS_BYPASS` for every store
update, the reset keeps them whatever its list says, and the gate shows them as
a WARN. Never run `launch-cleanup.sh` without `--keep-review` again.

## What we actually run

The whole deployment is `Backend/dev/local-stack` — Docker Compose, one VPS,
~20 containers. Read that directory's README first; it is the real
documentation for this fork, and since phase 7 (2026-10-08) a map: one page per
subject in `local-stack/docs/`, the decisions in `docs/adr/`, the release and
rollback runbooks in `docs/runbooks/`, and what is ours vs upstream's in
`docs/ours-and-upstream.md`. `stack/setup.sh` brings it up. **Everything the
server runs is under `local-stack/stack/`** (it mirrors `/opt/ny/local-stack`;
the SQL is in `stack/db/`); probes are in `investigations/`, laptop tools in
`ops/` (layout sorted 2026-10-06).

Three services were replaced so the stack needs no Google account and no bill:

| Upstream | Here |
|---|---|
| Google Directions | **OSRM**, our own, on the country OSM extract |
| Google Maps tiles | **tileserver-gl**, same extract |
| Google Places / geocoding | **`maps-shim`**, answering from a Postgres place index |

The trick that makes those possible is worth knowing before adding a fourth:
**service endpoints are database config, not compiled in.** `Maps_Google` in
`atlas_app.merchant_service_config` carries `"googleMapsUrl"`, and pointing it
at `maps-shim` is the entire integration.

`Sms_MyValueFirst` is the same shape and was the obvious place to put a real SMS
gateway — but **that is not where it went**, and the reason generalises. The
backend's `useFakeSms = Some 7891` short-circuits the whole SMS path, so
repointing the config changes nothing until that setting goes, and it is in
dhall, in the image. Instead `auth-guard` in front makes the code, sends it
through Moorsyl, checks it, and substitutes 7891 before forwarding. The backend
still believes in its fixed code and was never touched. **When a config knob sits
behind a compiled-in switch, the config knob is not the integration point.**

## The rider app is NOT in this repository

`Frontend/` here is upstream's PureScript app and **we do not build or ship
it.** The Movin DZ rider app is React Native (Expo), in its own private repo,
cloned alongside this one:

    ~/ny-algeria-passenger      github.com/nammayatri-algeria/movin_application_frontend

Anything about screens, the APK, the signing key or the map UI belongs there.

## Binaries, and why patches go around the backend

The services run as **prebuilt images** from a CI job
(`.github/workflows/algeria-backend-build.yml`, free GitHub Actions).
**The workflows are on again since 2026-12-31** in `nammayatri-algeria/nammayatri`
(off from early November). GitHub can disable them again in silence: before a
rebuild, look at the Actions tab for the green button. `local-stack/docs/testing.md`.

**Rebuilding is affordable, and the reason to avoid it is not the clock.**
Measured: **44 minutes cold**, 33 on the company org, 8 warm. The
`timeout-minutes: 350` in that workflow is the *cap*, and reading it as a
duration is how this file previously said "~6-hour budget" — which made every
backend change sound like a day's work and led to at least one wrong answer to
the client.

The real cost is that a rebuild produces **new binaries, and every measurement
in this project was taken against the current ones**. So: batch backend changes
into one run, and re-prove the ride flow afterwards. Prefer config, SQL or a
shim when one will do — most things have turned out not to need Haskell at all
(routing, maps, geocoding, push, the fare policy, the driver's answer window).

So: prefer config, SQL, or a shim in front. The OTP attempt limit lives in
nginx for exactly this reason, not in the Haskell that already had the counter.

**The running binary is older than this tree, and on some paths they disagree
outright.** It is built from upstream ref `03a7531`, an *ancestor* of this
branch, plus our patches. **The rider and driver apps run from the image
`ghcr.io/nammayatri-algeria/ny-backend:latest`** (CI run #11, live since 2026-12-31, tag
`03a7531-11`, digest `5060ade9…`), and so do the gateway and the registry,
**not from `bin/`**: `stack/bin/` holds the 5 August binaries. Upstream has since replaced
whole subsystems. Measured case: the tree says driver positions come from the
location-tracking service, a separate Rust binary we do not run; the deployed
binary still has `POST /ui/driver/location` writing Postgres directly, and that
is what actually serves us.

So when the question is "what does the server do", **ask the server**, not the
source. It publishes its own route list at `/openapi`, and `strings` on the
binaries in `bin/` settles anything else. Reading the tree instead has already
produced one confident, wrong conclusion — that a driver app required deploying
another service first. See `local-stack/docs/driver-api.md`.

## Country-specific data

**Two countries at once since 2026-09-13.** The pilot moved Algeria →
Mauritania on 2026-09-03 by *replacing* one with the other; the client then
chose to run both. Mauritania is live; Algeria is built, priced and routed,
and since 2026-09-27 **open to sign-in by WhatsApp**, and since 2026-09-29
also by an SMS the person **sends** to the office SIM (+213 783 07 91 61,
`SMS_INBOX_NUMBERS`; `auth-guard/sms-inbox.js`). We never text Algeria — no SMS
provider — so the guard refuses a `+213` SMS start (`OPEN_COUNTRIES` /
`SMS_COUNTRIES` in `docker-compose.yml`). From 2026-11-29 nobody was texted
(the boss: WhatsApp only, SMS later); **since 2026-12-06 SMS is back as the
second way in, BELOW WhatsApp** (the boss: « whatsapp is still the primary
way »): `SMS_COUNTRIES: "+222"`, `SMS_INBOX_NUMBERS: "+213=+213783079161"`, and
the app draws WhatsApp first (`PhoneButtons.tsx`). Both SMS routes depend on
outsiders: Moorsyl's account clearance and the office phone's forwarder
(`docs/sign-in.md`, top). Nothing alerts when the office phone goes silent. The whole design — one rider merchant, one driver merchant per
country, and the search-lock race that design exposed — is in
`local-stack/docs/countries.md`, section *Two countries*. Read it before touching merchants, tariffs,
the registry or the map.

- **One driver merchant per country:** `favorit0-…` is Mauritania,
  `algeria0-0000-0000-0000-00000algeria` is Algeria. Both tariff files and every
  per-merchant script are keyed by `merchant_id` — an unkeyed statement reprices
  the other country.
- The map is one combined build, `MAP_COUNTRY=algeria-mauritania`, now written
  in `.env` (it used to be typed inline, and a plain `docker compose up` would
  have reverted it). `COUNTRY=` on `osrm-prepare.sh` / `tiles-prepare.sh` still
  builds one country; `maps-two-countries.sh` builds both. **Never
  `geocoder-prepare.sh load`**: it drops the place index and its reviewed Arabic
  names; add a country with `geocoder/append-country.sql`.
- **There are TWO service areas, not one.** `atlas_app.geometry` +
  `atlas_app.merchant.origin_restriction` for the rider, and
  `atlas_driver_offer_bpp.geometry` + its own two merchants for the provider.
  Switching only the rider's leaves searches reaching the BPP and being dropped
  there, with no error and no estimate. `mauritania-geofences.sql`.
- `serviceable: true` means "inside the country", not "a car will come" — the
  Majabat al-Koubra is serviceable and several hundred km from any driver.
- Phone numbers, and they are each other's inverse: **Mauritania** `+222`,
  eight digits, no trunk prefix, mobiles start 2/3/4 and never `x5`;
  **Algeria** `+213`, nine digits typed and sent as ten WITH the trunk zero,
  mobiles start 5/6/7. The backend accepts either (`Or` patches); the app's
  `src/lib/country.ts` pairs code and length; the guard decides which country
  is open.
- Tariffs: `mauritania-tariff.sql` (MRU, the Algerian table × 0.30, a
  **placeholder**) and `algeria-tariff.sql` (DA, the Mauritanian ÷ 0.30).
  Each is keyed to its own merchant.
- **No test accounts on the live server since 2026-10-01** (owner's
  decision, before launch). `SMS_BYPASS` and the drivers' personal codes are
  empty (old files `/opt/ny/secrets/*.before-*`); every account on an invented
  number — 37 drivers incl. the simulated Nouakchott fleet and the pilot's
  parked Algiers drivers, and 69 passengers — was erased with the console's
  `anonymise.sql`, and `movin-fleet` / `movin-drivers` are uninstalled. The
  scripts that made them (`seed-mauritanian-fleet.sh`, `fleet-service.sh`,
  `drivers-keepalive.sh`, `algerian-test-accounts.sh`) are marked RETIRED:
  dev stacks only. `local-stack/docs/countries.md` → *The test fleet*. **Exception since
  2026-10-03, while the launch is delayed:** a simulated fleet is back —
  twelve cars, six in Nouakchott and six in Algiers (`simulate-driver.py`,
  service `movin-fleet`), plus the ride test's two passengers (`+222 22778899`,
  `+213 0555000199`, `probe-two-country-rides.py`). They answer real
  requests: uninstall and erase all fourteen before the first real passenger.
  **And since 2026-11-16 the virtual passenger** (`maps-shim/virtual-rider.js`,
  the boss's request): those two passengers -- and since 2026-11-18 a second
  one per country, `+222 22778898` and `+213 0555000198`, for two requests at
  once -- book real rides for a real driver
  to test the driver side, only while `VIRTUAL_RIDER=on` in the server's
  `.env`. Switch it off before the clean-up (`docs/runbooks/launch.md`, 3b);
  `launch-gate.sh` says no-go while it is on. Since 2026-11-18 the office runs
  it from the console's Tests page, through maps-shim `/internal/virtual-rider`
  (the engine as a child process, never inside maps-shim itself).
  It never calls the driver API and never takes another real driver's offer;
  `docs/testing.md` → *The virtual passenger*.
- **No top-up, no work (client's rule, 2026-09-14).** The driver wallet holds
  only his own Chargily / Moosyl top-ups — never ride money; Movin takes 0 % on
  rides. Without credit for a day and no day paid for, he may not work, and
  that is enforced at three layers: dispatch (`movinOnlyPaying`, key
  `movin:unpaid`), the auth guard (403 `WALLET_EMPTY`), and the app. Never
  soften any of them into a preference. `docs/wallet.md` → *No top-up, no work*.
- **With more than one merchant in one process, audit every per-message
  lock.** The search handler's `whenWithLockRedis` on the message id silently
  dropped whichever merchant arrived second; patched to merchant + message.

## Backups

`./backup.sh` — nightly, encrypted, off to cloud storage. It deliberately skips
the 155 MB place index (rebuildable) and deliberately includes the **passetto**
database, without which restored phone numbers are unreadable ciphertext, and
(since 2026-10-08) the index's Arabic names by `place_id`. Since the key
rotation (2026-10-13) it dumps the key database the live passetto actually
reads (from its connection string: `ny-passetto-keys-db`) and carries the keys'
master password and the hash salt inside the encrypted bundle (`key-secrets.env`),
or no backup could be opened on another server. See the header of that script
and `local-stack/docs/backups.md`.

**Putting one back is `./restore.sh`** (2026-10-08): `rehearse offsite:latest`
proves a backup in a throwaway copy (rehearsed on the server: 71 s, 106 tables
exact); `live F` restores the live stack, one transaction per part, after a
safety backup. The Drive remote uses our own OAuth client (`drive.file`), so
rclone sees only what it uploaded since then; older backups are in Drive's
`movin-backups-old`, browser download only. `docs/backups.md`,
`docs/runbooks/rollback.md`.

## Traps that have each cost an afternoon

- **Driver locations go stale silently.** The dispatch pool ignores old
  positions, so search returns zero estimates with no error anywhere. On a dev
  stack, run `stack/setup.sh drivers` before any demo. On the live server there is
  no fake fleet any more (2026-10-01): zero estimates there means no real
  driver is online.
- **`docker exec -i` inside `ssh host "bash -s" <<EOF` eats the rest of the
  script** from stdin. Drop the `-i`.
- **`ufw limit` rejects the sixth SSH connection in 30 seconds** — exit 255 and
  no output. Batch remote work into one connection.
- **Replacing a bind-mounted file breaks the mount.** `tar -x` unlinks the
  inode; the container keeps serving the old file while `nginx -t` passes.
  Use `scp`, which truncates in place.
- **Editing a script through the Windows UNC path strips its exec bit.**
- **A heredoc terminator does not survive the Windows→WSL hop.** `<<'PYEOF'` …
  `PYEOF` fails with *"unexpected EOF while looking for matching `'`"* — the
  terminator line arrives with a carriage return and never matches, so the shell
  swallows the whole script. Write the file, then run the file. Same for
  `python3 - <<EOF`: it may run and still no-op, because `str.replace` that
  matches nothing is silent. **Assert `count == 1` on every scripted edit.**
- **Backslash escapes and pipes are rewritten on the same hop**, and both
  failures lie about their cause. `sed -i "s/\r$//"` arrives as `s/r$//` and
  **deletes a trailing letter `r` from every line** — it turned `FROM …ride r`
  into `FROM …ride` and the error read *missing FROM-clause entry for table
  "r"*, which looks like a bad query. That sed was never needed anyway: files
  written from the editor are already LF, and `file x.sh` says so. `grep -E
  "a|b"` splits at the pipe and tries to run `b` as a command. Same fix as
  above: put it in a file and run the file. `<` is worse — it is reserved in
  PowerShell and never reaches bash at all, so `ssh ny "bash -s" < script.sh`
  silently does nothing. Wrap that in a script too.
- **A lone connection timeout from the laptop is not a result** — but two in a
  row, while `ssh` to the same box still works, means the guard in front is
  rate-limiting you. Run the probe *on* the VPS instead of against it.
- **BECKN could not parse a negative coordinate**, and had not been able to
  since 2023. `Beckn/Types/Core/Taxi/Common/Gps.hs` read the gps string with
  Parsec's `P.float`, which is unsigned, so every longitude west of Greenwich
  failed. Algeria is at +3 and this was invisible for the whole pilot;
  Nouakchott is at −15.9 and no search reached the driver pool. **The provider
  logged nothing** — it answered the gateway 400, which from its side is
  correct behaviour. The reason existed only in the response body the *gateway*
  received. Patched now, but the shape of the lesson generalises: when a
  component reports no error, read what its caller got back.
- **Whatever you are grepping the logs for, parse them as JSON instead.** The
  container log is one JSON object per line and the useful message is inside a
  `"log"` field with escaped quotes. Three separate greps truncated the answer
  above at the first `\"` before it was found.
- **The engine logs its warnings and errors only, since 2026-12-30** (`level` in
  `stack/engine-config/common.dhall`), and no log holds a token, a whole number, a
  search or a position. A new log line keeps to that: `auth-guard/mask.js` for a
  number. How to get the detail back on a dev stack: `local-stack/docs/logs.md`.
- **`npx prettier` is not part of the app project.** `package.json` has only
  `expo lint` and there is no prettier config, so prettier runs with its own
  defaults — double quotes, 80 columns — against a codebase written with single
  quotes at 100. Running `--write` on two files rewrote 839 lines for a
  two-line change. A tool absent from `package.json` is not this project's
  standard.
- **`merchant` and `transporter_config` are cached in Redis, so an `UPDATE` and
  a restart change nothing.** `app-backend:CachedQueries:Merchant:Id-…` and
  `driver-offer:CachedQueries:TransporterConfig:MerchantId-…` survive a
  container restart and keep serving the old row until they expire. Found while
  pointing `fcm_url` at the push relay (2026-09-16): two stale entries still
  named Google. Drop the keys after writing either table.
- **The backend clears a driver's cache BEFORE writing the row, so a read in
  between re-caches the old state for a day.** `CQDriverInformation.update*`
  (enable, block, unblock, activity…): delete the Redis key, then commit. The
  driver's phone polls its profile every few seconds; on 2026-10-02 one poll
  landed in that window during the boss's acceptance and
  `driver-offer:CachedQueries:DriverInformation:DriverId-…` kept
  `blocked: true` while the row said false — « compte bloqué », no way online.
  The console now says every state change twice (`settle()` in the website's
  `apps/api/src/shared/driver-app.ts`). Anything else that changes a driver's
  state must do the same, or drop that key after its write.
- **The auth guard's code folder is mounted read-only (`./auth-guard:/app:ro`).**
  Anything it must write goes on the `auth-guard-state` volume at `/state` —
  today only `trusted-phones.json` (2026-10-03: a phone that already proved its
  number signs back in with no code). A write to `/app` fails with EROFS.
- **A passenger's own data is found by her phone number's hash, not her id.**
  Her photograph (`maps-shim/avatars.js`, `h_<hash>`) and her rating (the
  provider's `rider_details`, one row per number) both are. Since people can
  change their number themselves (2026-10-03), anything keyed that way must
  be moved in `maps-shim/number-change.js` — the first real change blanked
  the owner's photograph, the second reset his rating to « Nouveau ». A
  driver's data is keyed by his id and never needs it.
- **iPhone push does not go through Firebase.** `fcm_url` points at
  `maps-shim/push-relay.js`, which forwards FCM tokens to Google and sends iOS
  tokens to APNs with the app's own words. The notification text for iOS is a
  copy of the app's `notifications.ts` — change both. `local-stack/docs/push.md`
  → *iPhones — the push relay*.
- **The auth guard does more than sign-in now, and three of its jobs are
  invisible.** Since 2026-09-27 it reports every accepted driver → passenger
  rating to admin-api (`noteDriverRating`) — the backend keeps no row, so
  dropping that call silently empties the console's Notes — and it answers
  Meta's WhatsApp webhook (`auth-guard/whatsapp.js`). Since 2026-11-15 it
  also **fills in the ride's start code** (`fillStartCode`, asking maps-shim
  `/internal/ride-start-code`): the apps no longer ask for it, and the
  deployed driver server still refuses a start without the right one, so
  dropping that rule makes every ride from a current app unstartable.
  `local-stack/docs/` `riders.md` → *Ratings*, `sign-in.md` → *WhatsApp*,
  `driver-api.md` → *The trap: `/start` needs a code*.
- **Release the stack with `ops/deploy.sh`, never by copying files.** Since
  2026-10-06 git and the server are identical (phase 1: 94/94 files), the
  website's `admin-api` is its own overlay (`ops/deploy/compose.admin.yml` in
  the website repo, named in the stack's `.env` `COMPOSE_FILE`), and a release
  writes only what git ships, in place, restarts only what changed, and records
  itself in `/opt/ny/local-stack/.shipped`. Before that, the deployed
  `docker-compose.yml` was a superset of git's, and copying the repo's over it
  would have taken the console and the drivers' papers down. `ops/deploy.sh
  status` says whether anyone has edited the server by hand since; a hand edit
  makes the next release stop. `ops/deploy.sh verify` (also run after every
  release) hashes the server against the commit it claims, expected side from
  git. Since phase 4 the nightly backup's units are in `stack/systemd/` and the
  unit runs the shipped `/opt/ny/local-stack/backup.sh`, not `/root`'s copy.
  A release keeps each image it replaces as `<container>:previous`.
  `local-stack/docs/releasing.md`, and step by step `docs/runbooks/release.md`
  and `rollback.md` (rollback does NOT undo SQL).
- **`COMPOSE_FILE` in the server's `.env` is shared, and losing a file from it
  breaks nothing until the next `compose up`.** It names the stack, the
  website's `compose.admin.yml` and, since the key rotation (2026-10-13),
  `key-rotation/compose.keys.yml` -- the only thing that keeps passetto, rider
  and driver on the new keys and salt. The website's `install.sh` rewrote the
  line without it on 2026-10-14; the containers ran on, and a dry run caught it
  the next morning. Both sides now refuse to drop it (the website keeps every
  file listed; a backend release stops). Before touching that line, or after
  any website rollback: `docker compose --dry-run up -d --no-deps passetto
  rider-app driver-app` must say *Running* for all three.
- **The shims are split by subject and guarded by golden files (phase 5).**
  `tests/maps-shim-routes.test.js` and `tests/auth-guard-routes.test.js` replay
  recorded requests and compare every answer, query and outgoing call. A change
  that is MEANT to alter behaviour must re-record (`--record`) in the same
  commit, and say so; a refactor must pass them untouched. The money path's
  SQL is tested for real in PGlite (`tests/wallet.test.js` etc.); run
  everything with `(cd tests && npm ci) && bash tests/run-all.sh`.
- **CI runs again since 2026-12-31, and can stop in silence.** GitHub disabled
  the workflows on this fork from early November: pushes started nothing while
  the docs promised « every push ». So look for the run after a push, and keep
  `bash tests/run-all.sh` on the laptop as the gate. The ride regression stops at
  the price: a whole ride is only proved on the server (release runbook, 4.3). `local-stack/docs/testing.md`, `docs/gotchas.md`.
- **The CI ride regression was red for its first 19 runs for reasons unrelated
  to any commit** (no routing: the image's mock-google has no
  `/directions/json`; a pipefail-killed poll; two columns of ours the live DB
  got by hand). Green since 2026-10-06. When it goes red, read the rider's and
  driver's logs in the uploaded artifact, never just the job's FAILED line.
  Since 2026-10-08 it runs the live two-merchant layout (`setup.sh
  two-countries` / `price-both`: a ride priced in each country, each by its own
  merchant), weekly as well, because `algeria/osrm-routing` is now the DEFAULT
  branch of both repositories. **It tests `ghcr.io/nammayatri-algeria/
  ny-backend` — the image the server runs.** Until then it pulled
  `ghcr.io/<repo owner>/...`, which on MohaGNPro is a six-week-old build; for
  the same reason, run the backend BUILD workflow in the company repository.
- **Nothing goes to an outside company that the owner has not approved** (his
  rule, absolute). The approved addresses are in `tests/outside-addresses.test.js`,
  and a new one anywhere in `stack/` or `ops/` fails it: ask him first, never
  add it yourself. The engine's own way out is a list of two
  (`maps-shim/outgoing.js`); upstream's defaults count as configured. An engine
  built since 2026-12-31 also refuses by itself (`closed_engine.py`), and
  `stack/engine-check.sh` reads the programs to prove it.
  `local-stack/docs/outgoing.md`.
- **A new `stack/db/*.sql` is applied to the LIVE database by the next release.**
  Anything that is not a migration (a read, a list of accounts) goes beside the
  script that uses it, never in `db/`: `launch-cleanup-targets.sql` was moved out
  before the release that would have run it (2026-10-18).
- **Production steps are the owner's to run.** A release, an erase, a restore:
  hand him the exact command with `| tee ~/<name>.log`, wait for the log, then
  read it and run the read-only `ops/deploy.sh verify`. An assistant's
  production deploy and reads of the live person tables are refused by the
  harness, whatever was said earlier. The dry run (`ops/deploy.sh --dry-run`) is
  not refused.
- **A script that talks to its database through `docker exec` can be tested
  without Docker:** `tests/lib/fake-docker.js` answers `docker exec ... psql`
  from PGlite, and `tests/launch-cleanup.test.js` runs the real shell script
  against it. Use it for the next script of this kind, and mutate the script once
  to prove the test can fail.
