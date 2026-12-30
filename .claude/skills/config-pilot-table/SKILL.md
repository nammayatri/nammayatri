---
name: config-pilot-table
description: Add a config table that ops manage from the dashboard. Mandatory for any new ops-managed config.
---

# Config table through Config Pilot

- **A new config table that ops manage goes through Config Pilot**, never a hand-written `Storage/CachedQueries` module read directly: ops create rows and stage, verify and conclude changes from the dashboard.
- Add a `ConfigType` constructor (`Lib/Yudhishthira/Types/ConfigPilot.hs`), its `True` case in `Lib/Yudhishthira/Types.hs` and its `S<Name>` singleton (`Lib/ConfigPilot/Interface/Types.hs`).
- Write `Storage/ConfigPilot/Config/<Name>.hs` (copy `ReminderConfig` / `RideFeedbackConfig`): a dimensions record (the city id, plus a `Maybe` field per filter; a `Just` value goes into the cache key), the `ConfigTypeInfo` and `ConfigDimensions` instances with `getConfigList` via `LCP.resolveConfigList` (a matcher per dimension, and a fallback matcher if a missing row falls back to a broader one), `configDBFetch`, and a `configFallback` reading the stored rows when the config is read on a hot path.
- List a city's rows with a `findAllCurrent` that re-reads each row by primary key, because a concluded change lands through KV and a DB-only listing would bring back the change it replaced.
- Don't exclude `updateByPrimaryKey` in the YAML spec: conclude writes with it.
- Read it in code with `getConfig (<Name>Dimensions {..}) Nothing`.
- Add its cases in the app's `Tools/ConfigPilot.hs` (the `getConfigList` read, the `getConfigFromDB` read, and `handleConfigUpdateViaJson findAllCurrent … Q.updateByPrimaryKey` for conclude) and in its `Domain/Action/Dashboard/Management/NammaTag.hs` (driver) or `Domain/Action/Dashboard/NammaTag.hs` (rider): verify, default value and schema (`generateGenericDefault` + `genToSchema`), table read, dimension schema, and create row.
- Check a row's rules in one pure `<name>Errors :: Config -> [Text]` function with unit tests, called on create (with the row's merchant and city, and no duplicate for its dimensions) and on verify, after applying the staged rules on top of the base patch to every row of the city (see `rideEditChargePatchErrors`), so a bad change can't be saved.
