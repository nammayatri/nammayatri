# CLAUDE.md

Guidance for Claude Code in this repository. These rules apply to every task: follow them and load the matching skills without being asked.

## Workflow (every task that changes the repo)

1. Load `start-task`: read the code, plan, and wait for approval.
2. Load every skill in the table that matches, BEFORE editing.
3. Make the smallest change that does the job, copying how nearby code does it.
4. Load `finish-check` and report.

Questions that change no files can be answered directly.

## Skills (mandatory)

Skills live in `.claude/skills/<name>/SKILL.md`. If a row matches, load it. Several can match.

| When you | Load |
|---|---|
| Start any change | `start-task` |
| Edit anything under `spec/` | `yaml-codegen` |
| Change a table, stored type, migration, or a type cached in Redis | `backward-compatibility` |
| Add or change a `findAll*` query | `kv-findall` |
| Add or change S3, Redis, DB or external API calls, or hot-path logging | `cost-check` |
| Add or change an endpoint | `api-endpoint` |
| Edit `Beckn/` or `lib/beckn-spec` | `beckn-change` |
| Write text a rider or driver can see | `user-facing-text` |
| Add behaviour older apps cannot handle | `client-feature-gate` |
| Add a config that ops manage | `config-pilot-table` |
| Investigate a bug | `debug-issue` |
| Finish a change | `finish-check` |

## Never

- Edit files in `src-read-only/`. They are generated from YAML.
- Commit or push unless asked. Never use `--no-verify` or force flags, and never weaken a hook to get past it.
- Change production data, config or infrastructure.
- Put secrets, keys or personal data in code, logs or commits.
- Delete or overwrite something you have not looked at.
- Say something was built or tested when it was not.

## Code rules (always apply)

1. After any YAML spec change run `, run-generator --apply-hint --skip-update` from `Backend/`, without exception.
2. Always run `cabal build all` after code generation or Haskell changes. The project uses `-Werror`: every GHC warning fails the build.
3. **ID generation**: `newId <- generateGUID` (from `Kernel.Utils.Common`).
4. **Error handling**: `entity <- QEntity.findById id >>= fromMaybeM (EntityNotFound id.getId)`.
5. **DB inserts**: call `create` from `Storage.Queries` directly; never wrap a single create in `runInTransaction`.
6. **Reads go through KV**: never add `findAllWithDb` or `findAllWithOptionsDb`.
7. **YAML imports**: full module paths, such as `Domain.Types.IntegratedBPPConfig`.
8. **YAML Storage constraints — `!SecondaryKey` must be quoted**: Write `fieldName: "!SecondaryKey"`, never unquoted `fieldName: !SecondaryKey`. Unquoted `!Tag` values are parsed as YAML tags and silently dropped by the NammaDSL parser, producing an empty `enableKVPG` secondary-key list in the generated Beam file → intermittent-empty KV reads at runtime. Use `!SecondaryKey` (forced) when the query is in a hand-written Extra file; plain `SecondaryKey` only when the field appears in a YAML-declared query. The `yaml-constraint-tags` pre-commit hook enforces the quoting. Deny list: `merchantId`, `merchantOperatingCityId`, `status` cannot be secondary keys regardless of quoting.
9. **Beckn tags** must be defined in `Backend/lib/beckn-spec/src/BecknV2/OnDemand/Tags.hs` before use.
10. **Do not query `search_request` or `estimate` after a booking exists**: those tables are not replicated to Postgres, so a later read can return empty. Use `booking`, `ride`, or another table that keeps the value. Rider pickup/drop special-location ids come from `booking.pickupArea`; driver ids come from `booking.area`.
11. **Orphan instances** go in `Domain/Types/Extra/*.hs`.
12. **Logging**: `logInfo`, `logDebug`, `logError` from `Kernel.Utils.Logging`.
13. **User-visible text** comes from a translation key, never a literal (`user-facing-text`).
14. **Old apps**: gate on the features the app declares, never on its version (`client-feature-gate`).
15. **Ops-managed config** goes through Config Pilot (`config-pilot-table`).

## Build & Development

```bash
# Environment setup (one-time, from project root)
ln -sf .envrc.backend .envrc && direnv allow

# Backend
cd Backend
cabal build all                  # Build everything
cabal build <package-name>       # Build specific package (e.g., rider-app)

# Code generation (run from Backend/ inside nix shell)
, run-generator --apply-hint --skip-update          # Changed specs (always use these flags)
, run-generator --all --apply-hint --skip-update    # All specs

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
