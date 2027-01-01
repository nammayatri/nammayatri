---
name: api-endpoint
description: Add or change an HTTP endpoint in rider, driver or dashboard APIs.
---

# API endpoint

1. Check that no existing endpoint already does this.
2. Define it in `spec/API/*.yaml` and load `yaml-codegen`.
3. Choose auth deliberately: `TokenAuth`, `AdminTokenAuth`, `DashboardAuth`, `ApiAuth` or `NoAuth`. Ask before using `NoAuth`.
4. Write the logic in `src/Domain/Action/`.
5. Check that the caller may access the specific record, not only that they are logged in.
6. Validate inputs before any paid or external call.
7. Missing records use `fromMaybeM` with a specific error.
8. Changing an existing request or response: old apps and the other service must still work. New request fields are `Maybe`; do not remove or rename response fields.
9. Load `user-facing-text`, `cost-check` or `kv-findall` if they apply.
