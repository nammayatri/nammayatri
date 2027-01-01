---
name: client-feature-gate
description: Ship a feature that older mobile apps cannot handle. Mandatory when new behaviour depends on app support.
---

# Gate on declared app features

- **Gate a feature an old app can't handle on what the app declares, never on its version**: the app sends the features it supports in the `x-client-features` header (comma-separated names, e.g. `STOP_EDITS`), and the backend saves them on the person (`Person.clientFeatures`, driver app: `SharedLogic.ClientFeatures`).
- Add the feature as a `ClientFeature` constructor, read the header on the requests that come before the feature is used (alongside the `x-bundle-version` headers, saving with `saveClientFeatures`), and check with `supportsClientFeature`.
- A person with no saved list supports nothing, so old apps stay off without config.
- Don't add a `min*AppVersion` / `*ClientSdkVersion` config for a new feature: one version can't cover the Android, iOS and white-label builds, and an over-the-air update changes what the app can do without changing its bundle version.
