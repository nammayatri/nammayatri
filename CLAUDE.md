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
