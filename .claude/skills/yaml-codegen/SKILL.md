---
name: yaml-codegen
description: Create or change NammaDSL YAML specs and regenerate code. Mandatory for any edit under spec/.
---

# YAML spec and code generation

Read `docs/backend/07-namma-dsl.md` first and copy a nearby spec.

1. Edit only `spec/API/*.yaml` or `spec/Storage/*.yaml`. Never edit `src-read-only/`.
2. Use full module paths in `imports`.
3. Keys: quote forced secondary keys, `"!SecondaryKey"`. `merchantId`, `merchantOperatingCityId` and `status` cannot be secondary keys.
4. API specs: camelCase paths. A response type has no plain `Text`; load `user-facing-text`.
5. Hand-written code goes in `src/`, through `EXTRA_QUERY_FILE`, `EXTRA_DOMAIN_TYPE_FILE` or `EXTRA_CACHED_QUERY_FILE`.
6. From `Backend/`, inside the nix shell, run:
   ```bash
   , run-generator --apply-hint --skip-update
   ```
7. Read the generated diff. Confirm only the expected files changed.
8. If a storage spec changed, load `backward-compatibility`.

If the generator cannot run, stop and say so. The change is not finished.
