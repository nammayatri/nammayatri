# Multi-Cloud Architecture

## Overview

Namma Yatri operates across AWS, GCP and NAMMA clouds. Understanding data flow between clouds is critical for debugging.

## Cloud Model

| Component | AWS | GCP |
|-----------|-----|-----|
| BAP DB | `atlas_app_v2` | `atlas_app_v1` |
| BPP DB | `atlas_driver_offer_bpp_v2` | `atlas_driver_offer_bpp_v1` |
| Redis | Independent instance | Independent instance |

## Key Architectural Rules

1. **Drivers poll the cloud they're registered in** — AWS driver always hits AWS BPP
2. **BAP makes cross-cloud calls to BPP** using BPP URLs (rider in AWS can book driver in GCP)
3. **Updates only happen in the Redis where data is found** — no cross-Redis sync on writes
4. **Other clouds' Redis are consulted only on a MISS (when fallback is enabled)** — stale cache hits in the local Redis bypass the other clouds! This is a common source of bugs
5. **DB replicates AWS→GCP via logical replication** — Redis does NOT replicate

## Data Replication

| Data Store | Replication | Direction |
|-----------|-------------|-----------|
| PostgreSQL | Logical replication | AWS → GCP |
| Redis | None | Independent per cloud |
| ClickHouse | — | Per cloud |

## KV Connector

The KV connector layer abstracts DB and Redis operations. It's implemented in the `euler-hs` package.

### Read Logic
1. Check the Redis of the cloud named by the id's cloud tag (the local cloud when there is no tag)
2. On MISS → if `kvCloudFallbackClouds` lists the local cloud, check every other cloud's Redis in parallel
3. On MISS → query PostgreSQL
4. Cache result in the Redis where it was found (the local cloud's Redis if new)

### Write Logic
1. Write to PostgreSQL
2. Write to the Redis where data was found (the local cloud's Redis if new)
3. **Never writes to more than one cloud's KV Redis**

### Key Functions

Core KV functions are in:
- `shared-kernel`: `lib/mobility-core/src/Kernel/Beam/Functions.hs`
- `euler-hs`: `src/EulerHS/KVConnector/Flow.hs`

| Function | Purpose |
|----------|---------|
| `findOneWithKV` | Find single record (Redis → DB fallback) |
| `findAllWithKV` | Find multiple records |
| `findAllWithOptionsKV` | Find with sort/pagination |
| `updateWithKV` | Update record (DB + Redis) |
| `deleteWithKV` | Delete record |
| `createWithKV` | Create record (DB + Redis) |

## N-Cloud Redis (AWS / GCP / NAMMA)

There is no primary or secondary Redis. Each cloud has one entry in a list, and the local cloud is the entry matching `CLOUD_TYPE`.

| Piece | Where |
|-------|-------|
| `CloudType` (`AWS`, `GCP`, `NAMMA`, `UNAVAILABLE`) and codes 0/1/2 | `Kernel.Types.Version` (`cloudTypeCode`) |
| Cloud tag on ids | `Kernel.Types.CloudTag` (`tagLocalGuid`), `EulerHS.KVConnector.CloudTag` |
| KV / Hedis config | `hedisClusterCfgs :: [HedisCloudCfg]` in the app config |
| LTS Redis config | `ltsRedisCfgs :: [HedisCloudCfg]` in the app config |
| Location Tracking Service | `ltsCfg.clouds :: [{ cloud, url }]` |
| Envs | `hedisClusterEnv` (local) and `peerHedisClusterEnvs :: [(CloudType, HedisEnv)]`; `ltsHedisEnv` and `peerLTSHedisEnvs` |
| KV probing | `EulerHS.KVConnector.Flow` / `Utils` (`meshPeerConns`, `findOneFromRedisAcrossClouds`) |

### Cloud-tagged ids
`generateGUID` (FlowR) replaces the last character of the UUID with the decimal digit of the generating pod's cloud (`AWS` 0, `GCP` 1, `NAMMA` 2, from `CLOUD_TYPE`). Ids that are not UUIDs, or have no digit tag, simply have no hint. The table is fixed because stored ids depend on it.

### Read and write behaviour
1. `findOne`: the cloud named by the tag on the id is probed first. Only when `kvCloudFallbackClouds` lists the local cloud are the other clouds probed (in parallel) on a miss. Without a tag the local cloud goes first.
2. `findAll` / `findAllWithOptions` / update-all / delete-all: when `kvMultiCloudReadClouds` lists the local cloud all clouds are read in parallel (plus DB where applicable) and merged by primary key; the local row wins.
3. Updates and deletes are applied in the cloud where the row was found. Creates go to the local cloud.
4. The tag is only a hint. A wrong or missing tag falls back as the flag allows, so correctness never depends on it.
5. The raw Redis wrappers (`runInMultiCloudRedis*`) read the local cloud first and, on a miss, read every peer in parallel. Writes go to the local cloud and every peer in parallel. The LTS list readers behave the same way.
6. Driver pool data is read from the local LTS replica and every peer LTS (`runOnAllPeerLTSRedis`), and written to the LTS of the driver's own cloud (`withPeerLTSRedis`).
7. `nearBy` and the other Location Tracking Service calls go to every cloud in `ltsCfg.clouds` in parallel. The local call must succeed; peer calls are best-effort.

### Environment variables
| Variable | Meaning |
|----------|---------|
| `CLOUD_TYPE` | The pod's cloud (`AWS`, `GCP`, `NAMMA`). Selects the local entry in every cloud list and the cloud tag on new ids |
| `MASTER_CLOUD_TYPE` | Master cloud for `runInMasterCloudRedisCell` and `runInMasterLTSRedisCell` (no default) |
| `RUN_IN_MASTER_REDIS_CELL` / `RUN_IN_MASTER_LTS_REDIS_CELL` | Route those helpers to the master cloud |

### System config `kv_cloud_configs`
One `system_configs` row per app schema, for example `{"kvCloudFallbackClouds": ["AWS", "GCP"], "kvMultiCloudReadClouds": []}`. A setting is on for a cloud only when its list names that cloud. The KV layer in shared-kernel reads it from the queried table's schema and keeps it in memory for 30 seconds, so apps load nothing. Clearing the `kv_cloud_configs` key applies a change sooner. A missing row, a row that does not decode and a failed read all turn both off. Where `inMemConfig.enableInMem` is off nothing is cached, and every KV operation reads the row from the database, so keep it on wherever KV is used.

| Field | Meaning |
|-------|---------|
| `kvMultiCloudReadClouds` | Clouds on which cross-cloud KV reads are on for all tables, `findAll` included |
| `kvCloudFallbackClouds` | Clouds on which `findOne` falls back to the other clouds on a miss |

### Config
- Every entry is `{ hedisCloud, hedisCloudCfg }`. See `dhall-configs/generic/common.dhall` (`HedisCloudCfg`, `CloudType`).
- The local entry connects as `KVRedis`; the others connect as `KVRedis<Cloud>`. If `CLOUD_TYPE` is set but missing from a list with more than one entry, startup fails.
- Peer KV connections must succeed at startup. Peer Hedis and LTS Redis connections that fail are logged and skipped.
- The `Tables` flags `enableSecondaryCloudRead`, `tablesForSecondaryCloudRead`, `enableAllTablesForSecondaryCloudRead` and `enableFindAllForMultiCloud` are ignored; `kv_cloud_configs` decides.

## Multi-Cloud Callback Routing

For FRFS (public transport), `mkCloudBapUri` in `Beckn/ACL/FRFS/Utils.hs` replaces the host of `subscriberUrl` with runtime `nwAddress` for correct multi-cloud callback routing.

## Cross-Cloud Proxy (UI requests)

`Backend/lib/utils/src/Utils/Common/CrossCloudProxy.hs` forwards a UI request (`/ui` driver, `/v2` rider) that lands on the wrong cloud straight to the cloud owning it (one hop, any number of clouds), marks it `x-ny-forwarded-from` (never forwarded twice), and relays the response. Owner = `merchant_operating_city.cloud_type` + `cloud_base_url`, else the merchant's (both must be set; Cloud Switch writes them).

| Request | Routed by |
|---|---|
| Has a `token` header | The token's city |
| `POST …/auth` (only while the `route_auth_by_city` system config is on, for the cities it allows) | The city the handler puts on the token, from the same `resolveAuthMerchantAndCity` the handler calls. Driver: `merchantId` + `merchantOperatingCity` in the body. Rider: the existing person's city, else the merchant's default city. |
| `POST …/auth/signature` (same switch) | Driver: the body's city (`resolveSignatureAuthMerchantAndCity`, no legacy remap). Rider: the person found by the phone number (decrypted with the merchant key) or, for a conductor, the GIMS badge token, else the default city; GIMS is only called by the serving cloud. |
| `POST …/auth/attestation/ios/key` (same switch) | The city in the body (rider: else the merchant's default city), as `registerAppAttestKey` resolves it, so the device's App Attest key is saved on the cloud its logins mostly go to. A login on another cloud finds the key once `app_attest_key` replicates (or through the KV cloud fallback). |
| Rider `POST …/auth/password` (same switch) | The person's city, by the handler's own lookup (`passwordAuthLookup`); no person = served locally. |
| `POST …/auth/email/v2`, `…/social/login`, `…/social/login/v2` (same switch) | The account the email, or the Google/Apple token, belongs to, else the merchant's default city (rider) or the body's city (driver), found by the lookups the handlers use (`resolveEmailAuthMerchantAndCity`, `resolveSocialLoginMerchantAndCity`, `resolveSocialLoginV2MerchantAndCity`). The token is read without verifying it (`readUnverifiedIdToken`), only to pick the cloud; that cloud verifies it. Driver v1 uses the body's city, as its handler does. |
| Rider `POST …/social/login/v2` with `oauthProvider` `Truecaller` (same switch) | The rider who owns the number Truecaller verified, else the merchant's default city. The number is known only after Truecaller's one-time code is used, so the receiving cloud uses it and keeps the encrypted result in its Redis for 2 minutes; the serving cloud takes it from there, once (`takeLoginRecord`). |
| `POST …/auth/{authId}/verify`, `…/auth/otp/{authId}/resend`, `…/auth/email/{authId}/verify/v2` (while the config is on, every city) | Cloud tag on `authId` (the cloud that ran `auth`); that cloud's URL is derived from the Cloud Switch rows (`cloudBaseUrlsFrom`) |
| `POST …/auth/get-token` (while the config is on, every city) | Cloud tag on the body's `appSecretCode` (the cloud whose Redis holds it). A legacy numeric code has no tag and is served locally. |

A lookup error serves the request locally; a failed forward returns 502 `CROSS_CLOUD_FORWARD_FAILURE`.

A social link token (from `/social/login/v2` or email `verify/v2` answering "link required") is stored in the Redis of the cloud that issued it, and the OTP `verify` that links it can run on another cloud. `linkPendingIdentity` therefore reads, claims and deletes it in the issuing cloud's Redis (`inIssuingCloud`, by the cloud tag on the token, as attestation challenges do); the linking itself is written on the cloud serving `verify`.

**Turning the whole forwarder off.** `cross_cloud_forwarder` is a row in each app's `system_configs`. `{"enabled": false}` stops all forwarding, token calls and logins, within 30s. A missing row, a failed read or invalid JSON leaves the forwarder on. It is seeded on by `dev/feature-migrations/0104-cross-cloud-forwarder-switch.sql`; change it by hand on each cloud, in both schemas.

**Turning login routing on and off.** `route_auth_by_city` is a row in each app's `system_configs` (rider and driver schemas), for example `{"enabled": true, "merchantOperatingCityIds": ["<moc-id>"]}`. An empty or missing city list means every city. A missing row, invalid JSON or `"enabled": false` means off. Each pod caches the value for 30s, so a change applies within 30s with no restart; `clearAllCrossCloudProxyCache` (run on a Cloud Switch) applies it at once. Login routing also needs `CROSS_CLOUD_FORWARD_SECRET` on the cloud that forwards (see below).

The row is seeded off by `dev/feature-migrations/0096-route-auth-by-city-switch.sql`. Turning it on or off is done by hand, on each cloud, in both schemas, never in a migration: rollout goes one city at a time, and a rollback has to take effect within 30s, not wait for a deploy.

```sql
UPDATE atlas_app.system_configs SET config_value = '{"enabled": true, "merchantOperatingCityIds": ["<rider-moc-id>"]}' WHERE id = 'route_auth_by_city';
UPDATE atlas_driver_offer_bpp.system_configs SET config_value = '{"enabled": true, "merchantOperatingCityIds": ["<driver-moc-id>"]}' WHERE id = 'route_auth_by_city';
```

To turn it off, set `"enabled": false` on every cloud, in both schemas: each cloud reads its own `system_configs`, so a cloud still switched on keeps forwarding logins. The switch stops login routing only. While `CROSS_CLOUD_FORWARD_SECRET` is set, forwarded token calls still carry the signed client IP and a login forwarded with a bad signature is still refused; to be fully back to the behaviour before login routing, also remove the secret and restart.

**Client IP after a forward.** The forwarding cloud sends the client IP it saw (`x-ny-client-ip`), when it forwarded (`x-ny-forwarded-at`) and an HMAC-SHA256 over both and its own cloud (`x-ny-forward-signature`), keyed by the `CROSS_CLOUD_FORWARD_SECRET` env var. On the receiving cloud, `forwardedClientIpMiddleware` runs before the rate limiter: when the signature checks out and is under 60 seconds old, it rewrites `X-Forwarded-For` so that IP sits where the rate limiter and `extractClientIP` already read the client. The signing headers never reach the app. A login whose signature fails (secret missing or different on the receiving cloud, clocks more than 60s apart) is refused with 502 `CROSS_CLOUD_FORWARD_UNVERIFIED`: served, it would carry the forwarding cloud's NAT IP, and the IP block and fraud counters would soon block every forwarded login. Any other request with a failed signature goes on with its `X-Forwarded-For` untouched. Failures are logged at most once a minute (clients can send these headers too). **Set the same secret on every cloud, for both apps, and keep clocks in sync, before `route_auth_by_city` is enabled on any cloud.** `CROSS_CLOUD_FORWARD_SECRET_PREVIOUS` is also accepted and is only used to check, never to sign. Roll out a secret in two steps, the first time as for a rotation: set it as `CROSS_CLOUD_FORWARD_SECRET_PREVIOUS` on every cloud, then as `CROSS_CLOUD_FORWARD_SECRET`. A cloud that signs before the others can check gets its forwarded token calls to login paths refused. A cloud without the secret doesn't route logins, and a login whose client IP can't be read from `X-Forwarded-For` is served locally: unsigned, it would carry that cloud's NAT IP.

**Other prerequisites for routing:** Redis access between clouds (social link tokens and attestation challenges are read from the issuing cloud's Redis), and replication of `person`, `registration_token`, `person_social_identity` and, once App Attest ships, `app_attest_key` in both directions. Until that is confirmed, `kvCloudFallbackClouds` must list every cloud: after a routed login the registration token lives on the owning cloud, and the other clouds find it by its value (not a tagged id), which only the fallback reads across clouds.

## Shared Redis Keys

`lib/utils/src/Tools/SharedRedisKeys.hs` — utilities for managing Redis keys that need to be consistent across services.

## Common Multi-Cloud Issues

| Issue | Cause | Fix |
|-------|-------|-----|
| Stale data after update | Cache hit in wrong Redis (rule #4) | Check which Redis the data is cached in |
| Driver not seeing update | Driver polling wrong cloud | Verify driver's registration cloud |
| Cross-cloud booking fails | BPP URL incorrect | Check BAP→BPP URL configuration |
| Data missing after failover | Redis doesn't replicate | Data only in one Redis; DB has it via replication |

## Related Docs

- Database patterns: `08-database-patterns.md`
- Architecture overview: `01-architecture-overview.md`
- FRFS multi-cloud: `10-frfs-public-transport.md`
