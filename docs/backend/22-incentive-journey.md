# Incentive Journey / Milestone — Design Doc

**Audience:** Engineers onboarding to Incentive Journey (driver primary; rider progress tracking)  
**Package:** `Backend/lib/incentive-journey`  
**Schemas:** Driver `atlas_driver_offer_bpp`; Rider `atlas_app` (dual-schema Beam)  
**Actors:** `DriverActor` (`driver-offer`), `RiderActor` (`rider-app`) — cached-query and eval-idempotency Redis keys are actor-prefixed (cash payout lock is a shared exception; see §13)

Related: `04-driver-app.md`, `06-ride-flow.md`, `09-dashboards.md`, `11-libraries.md`

---

## 1. Purpose

Configurable **multi-milestone campaigns**:

1. Ops defines a **Journey** (`Daily` / `Weekly` / `Monthly`) and ordered **Milestones** (condition + filters + reward).
2. Ops binds journey to a **Cohort** via **CohortJourneyMapping** (city campaign window + optional streak-end reward).
3. Users are **assigned** (manual UCM, bulk CSV/S3 on provider, or auto-apply by city/vehicle on provider).
4. On **ride complete**, the engine evaluates progress, awards rewards, and may pay a **streak-end** bonus.

**Driver maturity:** full eval + Coins/Cash/SWO + overlays + auto-apply + bulk S3.  
**Rider maturity:** eval + progress + dashboard; rewards mostly stubbed (`NoReward` real; others skipped).

When a **driver** has active journey assignments on a **DynamicOffer** valid ride, **legacy Incentive# / EndRide coin events are skipped** (journey takes precedence).

---

## 2. Package layout

| Area | Path |
|------|------|
| Library root | `lib/incentive-journey/` |
| Storage YAML | `spec/Storage/*.yaml` |
| Provider dashboard API | `spec/IncentiveJourney/ProviderPlatform/API/IncentiveJourney.yaml` |
| Rider dashboard API | `spec/IncentiveJourney/RiderPlatform/API/IncentiveJourney.yaml` |
| Re-export | `src/Lib/IncentiveJourney.hs` |
| Engine | `Eval`, `Condition`, `Window`, `Period`, `Streak`, `StreakEnd`, `Idempotency`, `Reward`, `Assignment`, `Display`, `Convert` |
| Orchestration | `Domain/Action/Evaluate.hs` |
| Dashboard | `Domain/Action/Dashboard/{Core,Provider,Rider,ServiceHandle}.hs` |
| UI | `API/UI/IncentiveJourney.hs`, `Domain/Action/UI/IncentiveJourney.hs`, `Common/UI/IncentiveJourney.hs` |
| Cached queries | `Storage/CachedQueries/*` |
| Driver adapter | `dynamic-offer-driver-app/.../SharedLogic/IncentiveJourney.hs`; driver list handler `Domain/Action/UI/IncentiveJourney.hs` adds city `uiConfig` |
| Rider adapter | `rider-app/.../SharedLogic/IncentiveJourney.hs` |
| Ride-end (driver) | `SharedLogic/RideEvents/DriverCoinsAndJourney.hs` ← Kafka `RIDE_EVENTS` |
| Bulk job | `SharedLogic/Allocator/Jobs/IncentiveJourney/BulkUserCohortMappingUpload.hs` |
| Beam orphans | both apps `Storage/Beam/IncentiveJourney.hs` |

---

## 3. Conceptual model

```text
CohortDetails (audience)
        │
        ▼
CohortJourneyMapping ────────── IncentiveJourney (Daily|Weekly|Monthly)
  (city + window +                  │
   streakEnd reward)                ▼
        │                    IncentiveJourneyMilestone[] (ordered)
        ├── UserCohortMapping (explicit: person ↔ CJM)
        └── AutoApplyCohortMapping (city/vehicle; provider)

Progress: IncentiveJourneyStats
  unique (personId, cohortJourneyMappingId, milestoneId, periodKey)

Bulk audit (provider): BulkUserCohortMappingRun
```

- **Journey** — template (name + period type). No merchant columns.
- **Milestone** — one ordered step (condition + filters + reward).
- **CohortJourneyMapping (CJM)** — live city campaign (start, streak length, streak-end payout).
- **UserCohortMapping (UCM)** — this person is on that CJM until `validTill`. Membership `validTill` follows the CJM exclusive end (`computeStreakEndDate`). Daily/Weekly OptIn activity is separate: `optedInAt` + `optInPeriod`.
- **Stats** — progress for one milestone in one period bucket under one CJM.

---

## 4. Storage schemas

### 4.1 `incentive_journey`

| Field | Type | Notes |
|-------|------|--------|
| id | PK | |
| name, description | Text / Maybe Text | |
| journeyType | `Daily \| Weekly \| Monthly` | default Daily |
| createdAt, updatedAt | UTCTime | |

### 4.2 `incentive_journey_milestone`

| Field | Type | Notes |
|-------|------|--------|
| id | PK | |
| journeyId | FK + SecondaryKey | |
| name, description | Maybe Text | |
| order | Int | sequential eval order |
| conditionType | see enums | simple column gate **or** `JSONLogic` |
| conditionOperator | default `GTE` | used with simple `conditionType` |
| conditionValue | Int | target for simple columns |
| evaluation | Maybe JSON | `{ "logic": <JsonLogic> }` — **award/progress** gate for bag-eval / `JSONLogic` milestones. There is **no** `conditionLogic` / `disqualifyLogic` column |
| areaType | Maybe | special-location filter |
| specialLocationIds | Maybe [Text] | |
| vehicleCategory, serviceTierType | Maybe | ride must match if set |
| rewardType | `MilestoneRewardType` | |
| rewardValue, rewardExpirationAt | Maybe Int | Coins/Cash/MG fallback; SWO: % and daysValidFor |
| rewardMetadata | Maybe JSON | SWO `{serviceName, waiveOffMode}`; NetOff slabs (`mgAmountSlabs`, optional `mgAmountSlabsFromValueUnit` `Minutes`\|`Hours`, `percentSlabs`, …). Non-empty `mgAmountSlabs` preferred over static `rewardValue`. Calc always in online **minutes** (`Hours` → `fromValue*60` at resolve). **Dashboard `PUT /milestone/update`**: omit/null keeps stored metadata; send a full JSON object to replace (avoids silent NetOff slab wipe → 100% settle). Condition/rewardType unchanged; already-settled stats are not recomputed. |
| timeBounds | Maybe TimeBound | ride peak filter **or** online-minutes / in-out metric slice. Provider create requires hour-aligned peaks (LTS online hours are per local hour). |

**Enums**

- `MilestoneConditionType`: `RideCompleted | Earnings | Distance | RideDuration | BookingTicket | CancellationRate | AcceptanceRate | OnlineMinutes | JSONLogic`
- `MilestoneConditionOperator`: `GTE | GT | EQ | LTE | LT`
- `MilestoneAreaType`: `Default | Pickup | Drop | PickupDrop`
- `MilestoneRewardType`: `Coins | Cash | Coupons | WalletMoney | SubscriptionWaiveOff | PoolingPriority | NoReward | NetOffEarnings`

### 4.3 `cohort_details`

`id`, `name`, `category`, `description`, `cohortRule` (JSON), optional `cohortType`. Unique `(category, name)`. **`cohortType` is not the runtime opt-in gate** — assignment / eval / UI use `cohort_journey_mapping.campaignUserLinkType` (below).

### 4.4 `cohort_journey_mapping`

| Field | Notes |
|-------|--------|
| merchantId, merchantOperatingCityId | city scope |
| cohortId, journeyId, startDate | unique with city (rolling campaigns reuse cohort+journey with a new start) |
| parentId | Maybe — previous CJM id when this row is a roll; null for the first run |
| startDate, streakRange | window `[start, start + streakRange periods)` |
| enabled | |
| maxWaiveOffCount | default 1 |
| campaignUserLinkType | Maybe `Assigned` \| `OptIn`; **NULL → Assigned**. This is the opt-in gate for UCM / tags / dashboard |
| controlFeatures | Maybe JSON — cancel / AutoAssign / pooling (empty → behaviour-only) |
| streakEndReward* | optional campaign completion bonus. **Dashboard create/update rejects** any real streak-end reward (`Coins` / `Cash` / `NetOffEarnings` / …) when the journey already has a **`NetOffEarnings` milestone** — daily MG settle and streak reward are mutually exclusive configs (`NoReward` / omit streak is fine) |

**Start-date rules:** any calendar day is allowed. Weekly/monthly period keys are always **anchored** to `startDate` (`Week:YYYY-MM-DD` / `Month:YYYY-MM-DD`). See §10.

**endDate in APIs:** dashboard + app UI return the **inclusive** last day via `displayStreakEndDate` (exclusive backend end minus 1 calendar day). Eval still uses exclusive `computeStreakEndDate`.

**Updates:** `PUT /cohortJourney/update` is allowed only while the campaign window is still open (`localTime < computeStreakEndDate`). After exclusive end, any update is rejected; roll a new mapping instead. A live window may still change `startDate` / `streakRange`. Assignment reads then sync each active UCM `validTill` to the new exclusive end (see §4.5).

**Rolling campaigns:** do not mutate `startDate` on a finished window. `POST /cohortJourney/roll` inserts a new CJM (same cohort/journey/streak/rewards, new `startDate`, `parentId` = previous id). Requires `previousId` to be the **latest** city/cohort/journey mapping (by `startDate`) so auto-apply clone does not copy disabled ancestor rows; also `newStartDate >= previous exclusive endDate`, and the new half-open window must not overlap any existing city/cohort/journey mapping (blocks a second roll onto a later start that still overlaps a prior successor). Create rejects a second insert for the same city/cohort/journey (use roll). Auto-apply rows are cloned onto the new mapping and the old auto-apply rows are disabled. Drivers get new `user_cohort_mapping` rows for the new mapping id (bulk/CSV). Stats stay keyed by `cohortJourneyMappingId` + `periodKey`, so prior `Completed` / `WaivedOff` rows are not reused.

### 4.5 `user_cohort_mapping`

`userId`, `cohortMappingId` (→ CJM), `enabled`, `validTill`, plus opt-in fields (`optInPeriod`, `optedInAt`, `optedInBy`, `termsAcceptedAt` — null for Assigned). Unique `(userId, cohortMappingId)`.

**Membership `validTill`:** dashboard assign stores `min(requested, exclusive campaign end)` for both Assigned and OptIn. Control Center sends that exclusive end. Bulk CSV still inserts the CSV `validTill` as given; the next assignment read rewrites it if it is not the live exclusive end. Opt-in clamps the request to exclusive end, then stores `max(existing invite validTill, clamped request)` so a Daily/Weekly period-end request does not shrink membership. Period activity is **not** stored in `validTill`.

**Lazy sync:** assignment / membership reads still load only active UCMs (`enabled && validTill >= now`). For those rows, if `validTill` is not the live CJM exclusive end, the row is updated to that end and the person assignment cache is rewritten. Expired UCMs are not loaded. This is how a still-open campaign’s date change reaches existing members without rewriting every UCM on `PUT /cohortJourney/update`.

**Active for eval / settle / tags:** `enabled && validTill >= now && (Assigned || OptIn period-active)`. **Cadence lives on CJM** (`optInPeriod` Daily/Weekly; OptIn + null → Daily; Assigned → null). List exposes that field; POST `/optIn` uses `resolveCampaignOptInPeriod` (CJM wins, else request, else Daily) and snapshots it onto UCM. OptIn period-active = `optedInAt` set and still in that bucket (`Daily` = same calendar day; `Weekly` = same **startDate-anchored** 7-day week as journey `Week:` keys). Invited-but-not-opted and **period-stale** OptIn rows stay out of `findAssignments*`. **Dashboard assignments + driver GET `/incentive/journey/list`** use `findMemberships*` (no period filter) so Pending invites stay visible; list **lazy-clears** stale OptIn via `clearOptInUserCohortMappingIfOptedInAt` (only if stored `optedInAt` still matches the stale stamp; tag clear only when that wins) then returns `optInStatus`, `optInPeriod`, `optedInAt`, `validTill`. IJCampaign **tag** expiry is clamped to `min(campaign end, period end, stored UCM.validTill)`. FE popup: `optInStatus === Pending` only; Join can echo list `optInPeriod` (backend still prefers CJM). Auto-apply never applies to OptIn cohorts.

---

## 4A. Behavior metrics, OptIn & JsonLogic (unified bag)

**Principle:** Ride counters and behaviour rates share one `MetricContext` bag. HTTP app stays light (BT Redis bump + stream publish). Ride-end journey eval runs on `RIDE_EVENTS_CONSUMER`. Behaviour ticks sync stats on the behaviour consumer; **closed-period settle** runs from the **list-API fork** (and ride-end where applicable) — not on every tick.

**Library ownership vs process offload (do not confuse):**

| Layer | What | Where it runs |
|-------|------|----------------|
| `ij:bm` Redis SoT + bump **policy**/wire names | `Lib.BehaviorTracker` (`CampaignCounters`, `CampaignQuote` / `Cancel` / `Online` / `CampaignNames`) | **Same process** as driver-app — BT is a **library**, not a microservice |
| Membership / window gating + fork | `SharedLogic.IncentiveJourney` (`CampaignBehaviorBump`, `bumpCampaignBehaviorMetric*`) | driver-app |
| Stats row sync / settle from ticks | `kafka-ij-behavior-tick-consumer-exe` (Redis or Kafka via `IJ_BEHAVIOR_TICK_CONSUMER_USE_KAFKA`; topic `ij-behavior-tick`) | **Separate process** — does **not** re-INCR `ij:bm` |

Domain must call SharedLogic entrypoints that use BT policy (no raw `"rrAccepted"` strings). That satisfies “bumps from the library itself, not in domain separately.” Moving more bump **code** into the BT package does **not** reduce driver-app load: Redis INCR still executes in-process. A new producer/consumer for bumps is **only** needed if the hot path must stop talking to Redis (true offload) — **not** planned; keep in-process gated INCR + existing tick consumer for Postgres only.

**Online minutes (LTS, never decrease):** LTS stores each driver's online seconds per merchant-local day in `lts:driver_online_time:{merchantId}:{driverId}:{YYYY-MM-DD}` (`online_secs`, a 24-slot `hours` array, `last_updated_at`). Saarthi **`POST /driver/onlineHours`** reads today's hash and writes campaign `onlineMinutes`. The ONLINE/OFFLINE toggle never writes campaign `onlineMinutes`. ClickHouse online-time APIs (`/driver/onlineTime/refresh` and the dashboard reads) still exist, but they do **not** write campaign bags: LTS hour buckets start at the top of the hour, ClickHouse ping gaps keep real timestamps, and merging those two shapes would count the same minutes twice. Every campaign write is raise-only (`ij:bm` takes `max(stored, new)`; `setMetricCountSplitInCurrentMetrics` keeps the max of Inside and of the all-day total, with Outside = total − Inside so no minute counts twice), so the value a driver has seen never goes down. A repeat `/onlineHours` call unions the same (or longer) hour buckets into `driver-offer:LtsCampaignOnlineIntervalSet:{id}:{periodKey}` and recomputes minutes from that set; it does not add the day total again. Weekly / Monthly periods keep earlier days in that set (35-day TTL). On the list settle fork, each closed day in the last 7 days is folded into the week/month row once (`driver-offer:LtsFoldedDay:…`): the day's LTS hour buckets are unioned and minutes recomputed raise-only. A missing LTS key leaves the row unchanged and does not mark the day folded, but it also does not hold Weekly / Monthly settle. Days are not added as a raw minute delta.

**Hour-aligned time bounds:** each LTS hour bucket is placed at the start of its local hour. Milestone `timeBounds` used with MG online-hour slabs must start and end on an hour boundary (dashboard create rejects other peaks). A peak such as 08:30–09:30 would classify an 08:00 bucket as outside.

| Path | What happens |
|------|----------------|
| Saarthi **`POST /driver/onlineHours`** | Reads today's LTS hash, builds one local interval per non-empty hour, syncs tracking campaigns (optional `cjmId`), raise-only into `ij:bm` and per-milestone stats Inside/Outside. If `online_secs` > 0 but `hours` is missing or unreadable, the call fails instead of returning a total the campaigns did not receive. Campaign sync errors are logged and the handler still returns today's LTS totals, so HTTP 200 does not by itself prove campaigns received the minutes. Daily settle re-reads that LTS day; an open Weekly / Monthly day needs a later successful `/onlineHours` or fold. Rate-limited 5/min. |
| Saarthi **`POST /driver/onlineTime/refresh`** | ClickHouse totals only. No campaign `onlineMinutes` write. After the totals cache, the ping watermark advances so the next refresh reads only new pings. |
| Toggle ONLINE / OFFLINE | No campaign `onlineMinutes` write |
| List settle fork | Folds closed LTS days into Weekly / Monthly rows, then closed-period settle. A day is marked folded only after that assignment's write succeeds. Unreadable hour buckets or a failed write leave that period incomplete, so Weekly / Monthly settle waits and `settleDoneKey` cannot skip a later recovery. A missing LTS key is not treated as incomplete: the row stays unchanged and settle may still advance; if the key appears after that period is settled, the fold skips it. Never banks the open day's toggle time. |

**Closed-period settle:** **Daily** reads that closed day's LTS key, builds the same hour-bucket intervals as `/driver/onlineHours`, and splits each deferred milestone by **that milestone’s** `timeBounds`. The write is raise-only, so a driver who never called `/driver/onlineHours` still settles on the full LTS day, and settling twice does not add the minutes again. If the LTS key is missing, or `online_secs` is set but `hours` cannot be read, settle keeps the banked bag instead of writing zero. **Weekly / Monthly** settle does not re-read every LTS day (a month outlives the 7-day key TTL). It uses the row built by `/driver/onlineHours` plus the once-per-day fold of closed LTS days. Fold writes from the assignment, not the live campaign tag, and settle skips a closed week or month while that period's fold is incomplete. ClickHouse is not used for this cap.

| Milestone | Trigger | Eval / payout |
|-----------|---------|----------------|
| No `evaluation` + non-behaviour `conditionType` (legacy ride) | Ride-end → `RIDE_EVENTS_CONSUMER` | Mid-ride simple columns + deltas |
| Has `evaluation.logic` and/or behaviour / `JSONLogic` / `NetOffEarnings` | Ride-end and/or behaviour tick | Load bag → JsonLogic / columns. **False → stay `InProgress` (no disqualify).** Deferred milestones: metrics only mid-period; **reward on closed-period settle** |
| Simple `CancellationRate` / `AcceptanceRate` / `OnlineMinutes` | Behaviour tick → stats sync | Upsert `currentMetrics`; settle if deferred |

**Deferred** = `NetOffEarnings` **or** condition references behaviour (`acceptanceRate`, `onlineMinutes`, cancels, rr, …). Immediate award only when **not** deferred and condition is true on ride-end.

**Full bag:** period ride counters Redis `ij:metricBag:ride:…` + campaign `ij:bm:…`. Progressive merge with `stats.currentMetrics` keeps counts already synced to stats when Redis is wiped. Tick sync (under stats-row lock): for in-window counts, set `*InsideTimebound = max(existing, ij:bm)` (idempotent; no consumer debounce). Outside-window / Redis miss still applies the Kafka delta. (`rrReceived` may batch Kafka publishes; Accept/cancel flush pending.)

**App HTTP (cancel / accept / receive / online):** `bumpCampaignBehaviorMetric` only (Redis INCR + detailed tick with `metricName`). Do not also publish a bare action-only tick. Attribution policy lives in behaviour-tracker (`CampaignCancel` / `CampaignQuote` / `CampaignOnline`); wire names are typed in `CampaignNames` (`campaignMetricText` / `campaignTickActionText`) — call sites must not hardcode metric/action string literals. Campaign cancel bumps are **independent** (both may fire on one event): **`dxCancel`** = cancelled by driver **and** `atFault = DriverAtFault`; **`dafCancel`** = `atFault = DriverAtFault` **and** fault JsonLogic `bailableCancel` is not true (canceller may be driver, rider, or other). Example: driver cancel + DAF + bailableCancel=false → both counters. City cancel-rate / score paths (`wouldBump` / matrix) are unchanged. Quote Accept → `SharedLogic.IncentiveJourney.recordQuoteResponseAndCampaignMetrics` (city `bt:` + campaign `rrAccepted`; lives in IJ not DriverPool to avoid an import cycle). SRD / silent assign receive → `quoteReceiveBump`. Online session publish → `onlineMinutesBump`. Membership lists are **nubbed by cjmId**. **No `ij:bm:once` keys** — `rrReceived` counts **each SRD batch send** (same `searchTry` in a later batch → +1); accept/cancel single-count via domain gates (`AlreadyAccepted` / cancellable / `setInactiveBySTId` after silent assign). **`ij:bm` INCRBY is primary-only** — dual `INCRBY` via `runInMultiCloudRedisWrite` doubles counts when local secondary is another node of the same cluster (`30001`/`30002`). Accept/cancel also publish an `rrReceived` floor-sync tick so stats catch up to Redis. Derived rates capped at 100%.

**Stats UI fields:**
- `currentValue` — legacy single int from `conditionType` (progress bar fallback).
- `currentMetrics` — JSON bag snapshot (ride counters, behaviour in/out keys, derived rates, NetOff earnings / `slabPercent`). Prefer this over inventing a separate `metricSnapshot` field (none exists).

**UI:** stats read-only.

**Opt-in:** `POST .../optIn` (dashboard + UI). OptIn cohorts need `optedInAt`.

**False condition:** always remains **`InProgress`**. There is **no** `disqualifyLogic`, **no** `disqualifyIfConditionNotMet`, and bag-eval does **not** write `Disqualified` or disable UCM on a failed gate. (`Disqualified` remains a status enum for sequencing/terminal checks; not produced by current JsonLogic false paths.)

### MG / controlFeatures campaign perks (driver)

**Per CJM** (not journey template): `controlFeatures` JSON (cancel allow, auto-assign, pooling priority). NetOff MG amounts live on milestone / streak **`rewardMetadata`** slabs + optional `rewardValue`, not a separate `cjm.mgAmount` column.

**NetOff milestone:** `rewardType = NetOffEarnings` → always deferred. Mid-period: accumulate earnings into `currentMetrics` (`earningInsideTimebound` / `earningOutsideTimebound`) + behaviour sync. After period closes: settle computes `max(0, (MG − earnings) * slabPercent / 100)` and dispatches Cash. MG amount from `mgAmountSlabs` uses period `onlineMinutes`. Live value comes from `/driver/onlineHours`; closed-period settle re-reads the LTS day keys and raise-only updates the stored split. Default `includeMetricsAllDay` counts the whole day; `includeMetricsAllDay: false` with hour-aligned milestone `timeBounds` counts only inside-timebound minutes. Settle does not recompute online minutes from ClickHouse.

**NetOff earnings base (campaign-level):** ride-end nets from final fare with **toll always kept**. Parking is subtracted unless CJM `streakEndRewardMetadata.includeExtraCharges` is **`true`** (default **`false`**). This flag is **CJM metadata**, not milestone `rewardMetadata` — one setting applies to all NetOff accumulation under that campaign (milestone + streak).

**`slabPercent` (multi-slab):** for each `percentSlabs[]` entry, look up `metric` in `currentMetrics` (e.g. `acceptanceRate`, `cancellationRate`, `ridesCompleted`), pick that rule’s % from its ladder (`highest fromValue ≤ metric`). Do the same for `violationPercentSlabs` on the sum of `violationMetrics` (default `dxCancel`+`dafCancel`). **Final % = minimum of those rule %s** (most restrictive wins). No percent/violation slabs configured → 100%. `ridesCompleted` needs no extra backend field — same generic `percentSlabs` path; omit it in local `03` so closed-day seed (`ridesCompleted: 0`) does not zero payout.

**IJCampaign person tag** on list-ensure (Assigned) / opt-in / unassign (`cjmId;linkType;tbKeys` + expiry). **CJM.controlFeatures** via in-mem cache. Each feature’s **`enableIn`** (`AllDay` | `TimeBound`, default `TimeBound` when omitted) gates that perk against first-milestone `timeBounds`; `ij:bm` counters still use milestone peaks. Assigned tag expiry = `min(UCM.validTill, streak end)`. Membership `validTill` is kept on the live exclusive end by assignment-read sync. At most one **live** controlFeatures campaign per driver — slot conflict only for in-window CJMs (`startDate <= now < exclusive end`); not-started and ended are ignored even if a stale `UCM.validTill` is still open.

Hot path (cancel forbid, pooling priority, auto-assign):
- No **IJCampaign** tag → fleet path
- Tag present (unexpired) → occupies perk slot (suppresses fleet AA / cancel / pooling)
  - With **controlFeatures** → CJM controls; each perk ON when membership active **and** its `enableIn` window is open (`AllDay` = ignore peaks; `TimeBound` = inside milestone `timeBounds`)
  - **Behaviour-only** (no controlFeatures) → driver defaults only (no campaign perks, no fleet perks). Unassign to restore fleet.
- Behaviour metrics: Redis owned in **`Lib.BehaviorTracker`** — city `bt:` (`Accumulator`) vs campaign `ij:bm:` (`CampaignCounters`); IJ typed façade `BehaviorMetricRedis` + gated bump. Shared `bt:` action-type strings (`QUOTE_RESPONSE` / `QUOTE_RESPONSE_ACCEPT` / `RIDE_CANCELLATION`) are BF-owned in `ActionTypes` and reused by `campaignTickActionText` — do not reverse that dependency (campaign rename would remount every driver’s BF keys). `ij:bm` only in-window; accept/cancel/rr ticks still publish for tagged `trackBehaviorMetrics` members outside peak so StatsSync can fill `*OutsideTimebound`; never write campaign counts into `bt:`
- Auto-assign via `resolveMgPerkSource` / `mgAutoAssignConfig`; reconcile on sync / clear rebuilds from **all** current memberships (a behaviour-only sync must not wipe AA still supplied by a coexisting controls membership)

**DDL:** generator `migrations-read-only` for milestone `evaluation`, stats `current_metrics`, CJM `control_features`, etc.

### 4.6 `auto_apply_cohort_mapping` (provider-focused)

Auto-enroll by merchant/city/(optional) `vehicleCategory` (`null` = all categories).  
`allowIfNoMapping`: only when user has **no** active UCM. Both `row.enabled` and `cjm.enabled` required.

### 4.7 `incentive_journey_stats`

| Field | Notes |
|-------|--------|
| personId, merchant*, cohortId, journeyId, milestoneId | |
| campaignUserLinkType | Maybe snapshot (`Assigned` / `OptIn`); NULL → Assigned |
| cohortJourneyMappingId | Maybe (campaign instance) |
| periodKey | `Day:…` / `Week:…` / `Month:…` (startDate-anchored for week/month) |
| condition* snapshot, currentValue | legacy single progress int |
| currentMetrics | Maybe JSON period bag (ride + behaviour + NetOff earnings / rates) |
| status | see §5 |
| rewardType, rewardValue | rewardType + configured/legacy awarded snapshot |
| rewardedAmount | Amount actually given (Coins/Cash/NetOff payout, incl. pending NetOff). Null for SWO / unset. Streak-end not stored here yet. |

Unique: `(personId, cohortJourneyMappingId, milestoneId, periodKey)`.

### 4.8 `bulk_user_cohort_mapping_run`

Status: `Scheduled | Running | Succeeded | Failed | Cancelled`.  
Tracks `s3FilePath`, offset, batchSize, inserted/skipped, `errorMessage`, scheduler job id.

---

## 5. Table inventory (complete)

These are **all** Incentive Journey–owned tables (YAML under `lib/incentive-journey/spec/Storage/`):

| # | Table | YAML | Role |
|---|-------|------|------|
| 1 | `incentive_journey` | `IncentiveJourney.yaml` | Journey template |
| 2 | `incentive_journey_milestone` | `IncentiveJourneyMilestone.yaml` | Ordered steps |
| 3 | `incentive_journey_stats` | `IncentiveJourneyStats.yaml` | Per-person progress |
| 4 | `cohort_details` | `CohortDetails.yaml` | Audience definition |
| 5 | `cohort_journey_mapping` | `CohortJourneyMapping.yaml` | City campaign + streak-end |
| 6 | `user_cohort_mapping` | `UserCohortMapping.yaml` | Explicit assignment |
| 7 | `auto_apply_cohort_mapping` | `AutoApplyCohortMapping.yaml` | City/vehicle auto enroll |
| 8 | `bulk_user_cohort_mapping_run` | `BulkUserCohortMappingRun.yaml` | Bulk CSV job audit |

No other Beam tables are defined in this library. Side effects touch **external** systems (§5.1).

### 5.1 External systems / tables touched at runtime (not owned by this lib)

| Concern | Where | Notes |
|---------|--------|--------|
| Overlay / PN templates | Overlay config by key | Keys below; city + language lookup |
| Driver coins | `Lib.DriverCoins` / coin ledger | `Coins.awardJourneyMilestoneCoins` |
| Cash payout | Payment / payout orders | Entity `INCENTIVE_JOURNEY_CASHBACK`; needs verified VPA |
| Subscription waive | Plan / subscription waive APIs | From SWO metadata |
| Special locations | Special-location master | UI name resolve; ride pickup/drop ids from booking area |
| S3 | `AWS.S3` | Bulk CSV store + job download |
| Allocator scheduler | `BulkUserCohortMappingUpload` job | Chunked UCM assign / unassign |
| Kafka ride events | `kafka-consumers` RideEnded | Driver eval trigger |
| Person / vehicle | Driver Person + Vehicle | Assignment resolution (city, category) |
| TransporterConfig / RiderConfig | City config | `timeDiffFromUtc`. Driver list also returns `transporter_config.incentive_ui_config` as `uiConfig` |

**Overlay keys** (`Display.hs`):

- `INCENTIVE_JOURNEY_MILESTONE_COMPLETED` — after successful milestone award (`onCompleted`)
- `INCENTIVE_JOURNEY_MILESTONE_WAIVED_OFF` — after dashboard waive

Templates support placeholders via `applyMilestoneOverlayTemplates`: `{#rewardAmount#}` and `{#rewardType#}` only (what the driver earned).

---

## 6. Milestone status machine

```text
(no row) / NotStarted          ← UI may synthesize NotStarted when no stats row
       │  ride applies delta
       ▼
  InProgress ──condition met + Awarded──► Completed   (eval write path today)
       │                                    Rewarded   (enum kept; treated terminal /
       │                                               streak-satisfied; not written by
       │                                               current evaluate upsert)
       └──condition met + AwardSkipped──► RewardPending ──retry award──► Completed
                                              │
Dashboard waiveOff ──────────────────────────► WaivedOff
```

- **Terminal for sequencing:** `Completed | Rewarded | WaivedOff | RewardPending | Disqualified`
- **Streak-end satisfied:** same set
- **Eval persist mapping:** progress → `InProgress`; awaiting payout → `RewardPending`; success → `Completed` (+ `rewardValue` / `rewardedAmount` for Coins/Cash/NetOff; SWO leaves `rewardedAmount` null); waive → `WaivedOff`
- `RewardPending`: no more delta on that milestone; later rides retry award; after retry, ride **can** count on the next milestone

---

## 7. Ops setup flow (Control Center)

1. `POST /create` — Journey  
2. `POST /milestone/create` — ordered milestones  
3. `POST /cohort/create` — CohortDetails  
4. `POST /cohortJourney/create` — CJM (`startDate`, `streakRange`, optional streak-end)  
5. Assign:
   - `POST /assign` — single UCM  
   - `POST /assign/bulkFromS3` — CSV assign (provider)
   - `POST /unassign/bulkFromS3` — CSV unassign (provider)  
   - `POST /autoApplyCohort/create` — city/vehicle (provider)  
6. Ops: list / assignments / stats history / `POST /stats/waiveOff` / `PUT /cohortJourney/update` (rejected after exclusive end; roll instead)

**Capability:** `system-config.coins.read` / `.write` (ApiAuthV2).

---

## 8. Assignment resolution

```haskell
data JourneyAssignment = JourneyAssignment
  { userCohortMapping :: Maybe UserCohortMapping  -- Nothing for pure auto-apply
  , cohortJourneyMapping :: CohortJourneyMapping
  , assignedAt :: UTCTime
  }
```

### Driver

App wrapper `SharedLogic.IncentiveJourney.findAssignmentsByUserId`:

- If **person exists** → `CQAssignment.findAssignmentsForDriver` (UCM **+** auto-apply).
- If **person missing** (`QPerson.findById` = `Nothing`) → UCM-only fallback (`findAssignmentsByUserId` in the lib). Auto-apply is **not** consulted.

`hasAssignedJourneys` = non-empty result of that wrapper. **When the person row exists**, auto-apply alone is enough to suppress legacy DynamicOffer coins and enter journey eval. If the person lookup fails, only UCM can make it true.

**Important (intentional gate, not window-aware):** suppression uses assignment existence only. `evaluateDriverJourney` then filters by `cjm.enabled` + active streak window. So an assignment **outside** the streak window (or only disabled CJMs after load) still **skips legacy Incentive# coins** and evaluates to a no-op. Journey membership takes precedence over Incentive# for the whole assignment lifetime (`validTill` / auto-apply), not only inside the streak. Do not tighten this to window-aware without an explicit product decision — that would re-enable legacy coins for out-of-window drivers and change current prod behavior.

`findAssignmentsForDriver` rules:

1. **UCM path:** load active UCMs (`enabled && validTill >= now`), sync each row’s `validTill` to the live CJM exclusive end when they differ, then join CJM by id. **No** merchant / city / vehicle re-filter on these rows — whatever CJM the UCM points at is returned (eval later still requires `cjm.enabled` + active window).  
2. **Auto-apply path only:** load enabled auto-apply for merchant/city/vehicle (`null` vehicle = all categories); require `row.enabled`, `cjm.enabled`, and CJM merchant/city match; `allowIfNoMapping` only if driver has **no** active UCM.  
3. Concatenate UCM + auto assignments; dedupe by `cohortJourneyMapping.id` (UCM wins uniqueness with auto for the same CJM).

### Rider

`CQAssignment.findAssignmentsByUserId` only (UCM). No auto-apply in rider SharedLogic today.

Lib eval (`Evaluate.hs`) always calls `findAssignmentsForDriver` (with ride vehicle category when present) — same UCM-vs-auto filter distinction as above.

---

## 9. Runtime evaluation

### 9.1 Triggers

**Driver (primary)**

```text
Kafka RIDE_EVENTS (RideEnded)
  → Processor.RideEvents.Handlers
  → processRideEndedCoinsAndJourney
       → fraud / daily coin block? → skip awards
       → category counters (DynamicOffer / OTP) unchanged
       → any valid ride:
            if hasAssignedJourneys:          -- UCM and/or auto-apply; trip-category agnostic
              withJourneyEvalIdempotency(DriverActor, rideId)
                → evaluateDriverJourney
            else legacy DC.driverCoinsEvent only for DynamicOffer / OTP
```

- Not on EndRide HTTP (latency isolation).  
- **No `tripCategory` column** on IJ tables; journey eval runs for every valid ride when assigned.  
- Legacy Incentive# coins remain DynamicOffer/OTP-specific for drivers **without** journeys.  
- `timeBoundReferenceUtc` = `tripStartTime` (fallback `ride.createdAt`).  
- Pickup/drop special-location ids from `booking.area`.

**Rider**

```text
Domain.Action.Beckn.Common (ride completed)
  → fork "Evaluate rider incentive journey"
  → hasAssignedJourneys → withJourneyEvalIdempotency(RiderActor)
  → evaluateRiderJourney
```

Pickup/drop special-location ids come from `booking.pickupArea` (the `Area` string copied at confirm). Do not read `search_request` or `estimate` on ride end; those rows are not kept in Postgres after booking.

Idempotency: Redis SETNX `{actor}:ride:processed:incentiveJourney:{rideId}` TTL **86400s**.

### 9.2 Pipeline (`evaluateIncentiveJourneys`)

1. `findAssignmentsForDriver` (± ride vehicle category).  
2. Local time = `timeBoundReferenceUtc + timeDiffFromUtc`.  
3. Load journeys by assignment ids; keep pairs where `cjm.enabled` and streak window active:  
   `startDate <= localTime < computeStreakEndDate(start, streakRange, journeyType)`.  
4. Per `(journey, cjm)`:  
   - `periodKey = mkJourneyPeriodKeyFor localTime journey`  
   - load milestones (ordered by `order`)  
   - build `MilestoneStore` (load/upsert stats via CQStats)  
   - `Eval.evaluateMilestonesInOrderWith`  
   - if streak-end configured → `tryAwardStreakEnd`

### 9.3 Ride deltas (`Condition.deltaForCondition`)

| ConditionType | Delta |
|---------------|--------|
| RideCompleted | `ridesDelta` (usually 1) |
| Earnings | fare (rounded) |
| Distance | chargeable meters |
| RideDuration | trip end − start (seconds) |
| BookingTicket | **always 0 on this path** (stub) |

### 9.4 Milestone filters (all must pass to apply delta)

Evaluated **before** adding delta; failure **stops the entire remaining chain** for this ride.

| Filter | Pass when |
|--------|-----------|
| `timeBounds` | `Nothing` / `Unbounded`, or local time inside an active peak (`Window.isWithinTimeBound`) |
| `vehicleCategory` | milestone unset, or equals ride category (shown Text) |
| `serviceTierType` | milestone unset, or equals ride service tier |
| `areaType` + `specialLocationIds` | see below |

**Location (`rideMatchesLocationFilter`):**

| areaType | Rule |
|----------|------|
| `Nothing` / `Default` | always pass |
| `Pickup` | ride pickup id ∈ `specialLocationIds` (missing list → **fail**) |
| `Drop` | ride drop id ∈ list (missing list → fail) |
| `PickupDrop` | **both** pickup and drop must match list |

Journey-level date window ≠ milestone peak: journey uses streak dates only; peaks are per-milestone.

### 9.5 Sequential eval rules (`Eval.hs`)

| State / filters | Behavior |
|-----------------|----------|
| Terminal status | Skip → **continue** next milestone |
| `RewardPending` or InProgress already meeting target | Retry award (**no delta**); then **continue** |
| Outside time/vehicle/location | **Stop chain** |
| Pass filters, condition not met | Persist `InProgress`; **stop** |
| Pass filters, condition met | Award → `Completed` or `RewardPending`; **stop** (no spill to next) |

Completing a milestone on a ride does **not** also count that ride on the next milestone.  
Retrying `RewardPending` **does** allow the ride to proceed to the next milestone after the retry.

### 9.6 App handle (rewards outside lib)

```haskell
data IncentiveJourneyHandle m = IncentiveJourneyHandle
  { actor :: JourneyActor
  , loadJourneysByIds :: ...
  , loadMilestones :: ...
  , dispatchReward :: Journey -> RewardDispatchCtx -> RewardSpec -> m AwardResult
  , dispatchStreakEndReward :: Journey -> campaignKey -> RewardSpec -> m AwardResult
  , mbOnMilestoneCompleted :: Maybe (Journey -> Milestone -> [Milestone] -> Int -> m ())
  }
```

Driver `mbOnMilestoneCompleted` → completed overlay. Waive path sends waived overlay from app dashboard wiring.

### 9.7 Reward dispatch matrix (driver)

| Kind | Behavior | On skip |
|------|----------|---------|
| `Coins` | `Coins.awardJourneyMilestoneCoins` | — |
| `Cash` / NetOff | **Prefer wallet** when `driverWalletConfig.enableDriverWallet` **and** `finance_account_config.transfer_in_enabled` (DRIVER Liability): `createWalletEntryDelta` with ref `IncentiveBonus` (Cash) or `MinimumGuaranteeBonus` (NetOff). Else **fallback** bank/UPI payout order (`INCENTIVE_JOURNEY_CASHBACK`). Lock `IncentiveJourneyCashLock:{referenceId}`. Local NY Bangalore: `local-testing-data/dynamic-offer-driver-app.sql` §14 (S3 sync often wallet-off / missing finance class). | Wallet path: no VPA needed. Payout fallback: no verified VPA → `AwardSkipped` → `RewardPending` |
| `SubscriptionWaiveOff` | Plan waive from `%` / `daysValidFor` / `{serviceName, waiveOffMode}` | Invalid metadata → skip/log |
| `NoReward` | `Awarded 0` | — |
| `Coupons` / `WalletMoney` / `PoolingPriority` | Logged deferred | `AwardSkipped` |

**Lifetime ₹ (Benefits):** on successful award, bump `driver_stats.total_incentive_journey_earnings` (not `total_payout_earnings` — that is referral). Coins → `coins * coinConversionRate`; Cash/NetOff → ₹ on **first** wallet credit **or** payout-order create; SWO → estimated `planFeePerDay × daysValidFor × percentage/100`. Exposed on `GET /driver/performance` as `totalIncentiveJourneyEarnings`. No daily_stats mirror.

**Campaign tag expiry:** UCM/`validTill` and CJM window bounds are city-local wall-clock stored as `UTCTime`. IJCampaign **tag** expiry is converted to real UTC on write (`localWallClockToUtc`) so `filterExpiredTags'` (true UTC now) drops perks on time — not 5.5h late for IST.

**Unassign:** disables UCM **and** clears `optedInAt` / opt-in fields → re-invite is Pending (fresh opt-in). Tag is cleared on unassign; re-invite does not revive old OptedIn.

**Cash retry:** after VPA verify (`Domain.Action.UI.Payout` / dashboard payout request) → `retryVerifiedVpaJourneyCashPayouts` backfills recent `RewardPending` cash rows (tries wallet first when enabled, else payout order).

**Streak-end:** same reward kinds via `dispatchStreakEndReward`; campaign key `campaign:{startDay}:{endDay}:{cjmId}` for idempotency/logging.

**Rider:** only `NoReward` awards; Coins/Cash refused; others stub-skipped.

### 9.8 Waive-off (`waiveMilestoneForPeriod`)

1. Validate milestone ∈ journey; CJM matches journey + city.  
2. `periodKey` must be in `listPeriodKeysInStreak` for that CJM (avoids writing `WaivedOff` against the wrong roll).  
3. Person must be assigned (current assignment for that CJM whose streak keys contain `periodKey`, **or** UCM row for CJM).  
4. Skip if stats already terminal.  
5. Enforce `maxWaiveOffCount` (count of `WaivedOff` rows for person+CJM+period).  
6. Upsert stats `WaivedOff` (currentValue at least conditionValue).  
7. Optionally `tryAwardStreakEnd`.

---

## 10. Period keys & streak

Period keys via `mkJourneyPeriodKeyWithStart(localTime, journeyType, cjm.startDate)`:

| JourneyType | periodKey format | Bucket |
|-------------|------------------|--------|
| Daily | `Day:YYYY-MM-DD` | calendar day |
| Weekly | `Week:YYYY-MM-DD` | 7-day windows from startDate (incl. Monday starts) |
| Monthly | `Month:YYYY-MM-DD` | month steps from startDate (incl. 1st starts) |

| JourneyType | streakRange=2 | Backend exclusive end | UI/dashboard `endDate` shown |
|-------------|---------------|----------------------|------------------------------|
| Daily | start + 2 days | start+2 | start+1 (inclusive last day) |
| Weekly | start + 14 days | e.g. Wed 22 Oct → Wed 5 Nov | **Tue 4 Nov** |
| Monthly | start + 2 months | e.g. 15 Jan → 15 Mar | **14 Mar** |

Peak windows are **not** in the period key. Eval: `startDate <= t < exclusiveEnd`. Drivers should only see the inclusive last day.

**Streak-end** (`StreakEnd.hs`), when `cjm.streakEndRewardType` set:

1. Cheap gate `shouldAttemptStreakEnd`: current period is **last** in streak **and** highest-`order` milestone satisfied for current period.  
2. Full `isStreakEndEligible`: **every** milestone satisfied for **every** period key in `listPeriodKeysInStreak`.  
3. Dispatch streak-end reward with campaign key above.

**NetOff streak-end** converts to **Cash** before dispatch (classic full-streak or `periodDays` slices share the same math). For each period in scope: `delta = MG − earnings`; if `delta > 0` apply that row’s `slabPercent` (`delta * pct / 100`); if `delta ≤ 0` then **`considerExtraEarning`** in `streakEndRewardMetadata` (default **`true`**): keep the raw negative (reduces the sum); when **`false`**, contribute **0** so over-earning days do not cut payout. **Ops can toggle** it on create/update via `streakEndRewardMetadata.considerExtraEarning` (send the full metadata JSON on update — omit leaves existing metadata unchanged). **`includeExtraCharges`** (same JSON, default **`false`**) controls whether parking stays in the period earnings bag (toll always in); not a streak-only math toggle — it applies at ride-end accumulation for the whole CJM. Cash = `max(0, sum of row contributions)`. Days with **no stats row are skipped**; **`InProgress` NetOff rows still count** (same idea as daily NetOff settle). Non-NetOff streak rewards still require every milestone terminal for every day in scope. Raw `NetOffEarnings` is never sent to the driver dispatcher. Periodized slices pay only after exclusive slice end (award path + inspect). Ops `streakEnd/inspect` with `trigger=true`: periodized slices wait for exclusive slice end (`SliceNotClosed` while open); classic **NetOff** waits for exclusive `computeStreakEndDate` (same verdict); classic fixed Cash/Coins stay `ReadyToAward` on the last period day once milestones qualify. List settle watermark (`ij:settle:done`) does not advance past a streak `AwardSkipped` with positive expected payout (same idea as deferred `RewardPending`). **NoReward** milestones: bag-eval marks **`Completed` (0)** when the condition is met (fulfillment signal for UI / non-NetOff streak gates).

Waive of mid-streak milestones still counts toward satisfaction once all periods are done.

---

## 11. Dashboard APIs

### Provider (Driver) — full surface

| Method | Path |
|--------|------|
| GET | `/list` |
| POST | `/create` |
| GET | `/milestone/{journeyId}/list` |
| POST | `/milestone/create` |
| GET | `/stats/history/{driverId}` |
| POST | `/stats/waiveOff` |
| GET | `/driver/{driverId}/assignments` |
| POST | `/cohort/create` |
| GET | `/cohort/list` |
| POST | `/cohortJourney/create` |
| PUT | `/cohortJourney/update` — rejected after exclusive campaign end |
| POST | `/cohortJourney/roll` |
| GET | `/cohortJourney/list` |
| POST | `/assign` |
| POST | `/unassign` |
| POST | `/autoApplyCohort/create` |
| PUT | `/autoApplyCohort/update` |
| GET | `/autoApplyCohort/list` |
| POST | `/assign/bulkFromS3` |
| GET | `/assign/bulkFromS3/list` |
| POST | `/unassign/bulkFromS3` |
| GET | `/unassign/bulkFromS3/list` |

Auth: ApiAuthV2. Capability: `system-config.coins.read` / `.write`.

### Rider dashboard — full surface

| Method | Path |
|--------|------|
| GET/POST | `/list`, `/create` |
| GET/POST | `/milestone/{journeyId}/list`, `/milestone/create` |
| GET | `/stats/history/{personId}` |
| POST | `/stats/waiveOff` |
| GET | `/person/{personId}/assignments` |
| POST | `/cohort/create` |
| POST/PUT/GET | `/cohortJourney/create`, `/update`, `/roll`, `/list` — `/update` rejected after exclusive campaign end |
| POST | `/assign`, `/unassign` |

**Not on rider:** `/cohort/list`, auto-apply*, bulkFromS3*.

### App UI

```
GET .../incentive/journey/list?limit&offset
GET .../incentive/journey/history?date&limit&offset
```

- **List:** **active-window** enabled CJMs for the person’s memberships (includes **Pending OptIn** invites); per milestone `currentValue`/`status` for current `periodKey` (missing stats → `NotStarted`). Additive fields: `campaignUserLinkType`, `optInStatus`, `optInPeriod` (from CJM), `optedInAt`, `validTill` (for POST `/optIn`). List lazy-clears period-stale Daily/Weekly OptIn → `Pending` again. Eval/settle require **period-active** OptIn. Active before inactive ordering helpers in `Display.hs`.
- **Driver list `uiConfig`:** driver `GET /incentive/journey/list` returns `{ journeys, uiConfig }`. `uiConfig` is the city JSON `transporter_config.incentive_ui_config`, parsed into `IncentiveUiConfig`. Absent JSON or absent fields use the parser defaults (same as the provider app’s bundled remote `incentiveConfig`: coins display, banners off, refresh interval 30, MG video URL, progress-banner footer keys). A missing city transporter config uses those defaults too. Dashboard `GET .../incentiveJourney/list` stays `{ journeys }`. `GET /coins/incentiveConfig` is the separate coin-milestone config.
  - Ops edit `incentiveUiConfig` through Config Pilot on `TransporterConfig`, the same path as `driverWalletConfig`. There is no separate driver GET for this JSON.
  - `incentiveRewardDisplay` / `journeyRewardDisplay` are `coins` or `cash`. `incentivesHeadlineKey`, `incentivesFooterStaticKey`, and the three `progressBanner*FooterKey` fields are translation key names. The other fields are video URLs, `onlineTimeRefreshInterval` (minutes), and the flags `showIncentiveMilestoneBanner`, `showIncentiveOnBenefits`, `showOnlineHoursRefreshButton`, `upiPayout`.
  - After deploy, seed each city’s `incentive_ui_config` from that city’s current remote `incentiveConfig`. Keep publishing remote `incentiveConfig` until old app builds that still read it are unused.  
- **History:** stats / synthesized rows for the requested date’s period keys. Uses **memberships** (Assigned + Pending OptIn), not period-active-only assignments — missed days with no stats synthesize **`NotStarted`** for OptIn the same as Assigned. Includes **`periodEndExclusive`** (city-local exclusive end). Monthly ends use **campaign `startDate` clip steps** (same as settlement). Dashboard **`/stats/history/{driverId|personId}`** exposes the same field for Control Center.  
- Special-location ids resolved to names when `findSpecialLocationNameById` is wired.
- **Target for UI (no stats column):** both list and history return milestone `evaluation` (`Maybe Value`, same JSON style as `currentMetrics`).
  - Simple milestones: `evaluation = null`, use `conditionValue` as today.
  - JSONLogic: `evaluation = { "logic": … }`; progress vars in `currentMetrics`. App compares bag vars to the logic tree (or shows `name`/`description` as human copy).
  - **Typed NetOff meta:** `rewardMetadata` (`Maybe MilestoneRewardMeta`) — `mgAmountSlabs`, `mgAmountSlabsFromValueUnit`, `percentSlabs`, `violationPercentSlabs`, `violationMetrics`, `includeEarningsAllDay`. Omitted when empty / SWO-only JSON (keeps Coins rows light). SWO still uses `subscriptionWaiveOff`.
  - **Streak-end config (CJM, zero extra I/O):** **List** returns `streakEndRewardType` / `streakEndRewardValue` / typed `streakEndRewardMetadata` / `streakEndSubscriptionWaiveOff` on the **journey** item. **History** does **not** repeat those on every milestone/date row — instead `IncentiveJourneyHistoryRes.campaigns[]` has one entry per CJM on the page (join via `cohortJourneyMappingId`). History rows stay date-scoped milestone progress. Null/empty when streak-end is not configured.

Example list/history milestone fragment (JSONLogic):

```json
{
  "conditionType": "JSONLogic",
  "conditionValue": 0,
  "evaluation": {
    "logic": {
      "and": [
        { ">=": [{ "var": "ridesCompleted" }, 5] },
        { ">=": [{ "var": "acceptanceRate" }, 80] }
      ]
    }
  },
  "currentValue": 0,
  "currentMetrics": {
    "ridesCompleted": 3,
    "acceptanceRate": 90
  }
}
```

Dashboard + UI share `ServiceHandle` (cache clears, journey/milestone loaders, waive hooks, bulk schedule, timeDiff).

---

## 12. Bulk assign / unassign from S3 (provider)

**Multipart** `BulkAssignUserCohortFromS3Req` (shared): `file` (CSV tmp), `s3FilePath` (object key only), `scheduledAt` (required UTC ≥ now), optional `batchSize` (default 500, max 2000), `rescheduleDelaySeconds` (default 2).

| API | CSV headers | Per-row action |
|-----|-------------|----------------|
| `POST /assign/bulkFromS3` | `userId,cohortMappingId,validTill,enabled` | `insertUserCohortMappingIgnoringConflict` (stores CSV `validTill`; next assignment read syncs it to the live CJM exclusive end) |
| `POST /unassign/bulkFromS3` | `userId,cohortMappingId` | `disableUserCohortMapping` + clear IJCampaign tag / AA (same as single unassign) |

(`cohortMappingId` = `cohort_journey_mapping.id`)

**Flow** (same job type `BulkUserCohortMappingUpload`; `operationType` on run row + job data = `Assign` \| `Unassign`)

1. `putBulkAssignCsv` → S3; insert `bulk_user_cohort_mapping_run` (`Scheduled`, `operationType`); `scheduleBulkUpload` → Allocator job at `scheduledAt` with `attemptCount=1`.  
2. Job: `S3.get` full CSV; parse by op; process `[offset, offset+batchSize)`; clear assignment cache once per distinct `userId` in the chunk; progress update.  
   - Assign: no person lookup; insert ignoring conflict.  
   - Unassign: no person/merchant validation per row (same as assign); disable UCM + `clearMgOptedInOnDriverInfo` (+ AA reconcile when tag matched).  
3. More rows → `createJobIn` next chunk (`attemptCount` reset to 1); else `Succeeded`.  
4. Failures: app-level try/catch, max 5 attempts; CSV parse / S3 NoSuchKey non-retryable → `Failed` + `errorMessage`. Keep job **off** RedisBased `jobRetryOnExceptionMap`.  
5. List APIs filter by `operationType` (`Assign` list includes legacy NULL rows).

S3 get uses AWS CLI (`aws s3api get-object`); stderr must be captured for diagnosis.

---

## 13. Caching & Redis

TTL generally `cacheConfig.configsExpTime` (idempotency 24h). Cross-app Redis.

**Actor-prefixed** (`driver-offer` | `rider-app`) — cached queries + eval idempotency:

| Purpose | Key pattern |
|---------|-------------|
| Eval idempotency | `{actor}:ride:processed:incentiveJourney:{rideId}` |
| UCM by person | `{actor}:CachedQueries:UserCohortMapping:...` |
| CJM by id | `{actor}:CachedQueries:CohortJourneyMapping:Id-...` |
| Journey by id | `{actor}:CachedQueries:IncentiveJourney:Id-...` |
| Milestones by journey | `{actor}:CachedQueries:IncentiveJourneyMilestone:JourneyId-...` |
| Stats by person+cjm(+milestone)+period | `{actor}:CachedQueries:IncentiveJourneyStats:...` |
| Auto-apply by city+vehicle | `{actor}:CachedQueries:AutoApplyCohortMapping:...` |

**Not actor-prefixed (shared literal):** cash payout lock `IncentiveJourneyCashLock:{referenceId}` in driver SharedLogic. Same key shape for all actors/cities; `referenceId` must stay globally unique for the payout.

Clear assignment (and related) caches on assign / unassign / bulk insert / CJM or auto-apply updates via `ServiceHandle` clears. Person UCM cache is also rewritten when assignment read syncs `validTill` to a changed CJM exclusive end. CJM update clears the CJM cache; it does not walk every member UCM.

---

## 14. End-to-end (driver happy path)

```text
Ops: Journey + Milestones + Cohort + CJM (+ optional AutoApply / Bulk UCM)
Driver completes DynamicOffer valid ride
Kafka RideEnded → processRideEndedCoinsAndJourney
  hasAssignedJourneys? (UCM and/or auto-apply)
    → SETNX rideId → evaluateIncentiveJourneys
         load assignments → filter active streak window
         for each journey: periodKey + sequential milestones
           filters → deltas → upsert stats → dispatch reward → overlay
         maybe streak-end award
    else legacy Incentive# coins
Driver app: GET list / history
Ops: stats history / waiveOff / bulk run list
```

---

## 15. Invariants & gotchas

1. Journey assignment (UCM **or** auto-apply) **replaces** legacy EndRide coins on DynamicOffer for the whole assignment — including when outside the streak window (eval no-ops; legacy stays suppressed).  
2. Filter failure (time/vehicle/location) **stops** the milestone chain for that ride.  
3. Completing a milestone does not double-count the ride on the next; `RewardPending` retry does allow continuation.  
4. Progress is per **(person, CJM, milestone, periodKey)** — same journey template can run under multiple campaigns.  
5. Journey eval is trip-category agnostic (any valid ride); OTP and other categories count when assigned.  
6. `BookingTicket` delta is 0 on the ride evaluation path until wired.  
7. Weekly/Monthly may start any day; all use anchored `Week:/Month:YYYY-MM-DD` keys. UI `endDate` is inclusive (exclusive−1 day).  
8. Eval writes `Completed` (not `Rewarded`); `Rewarded` remains a terminal/satisfied enum for reads/legacy.  
9. Location filters with `Pickup`/`Drop`/`PickupDrop` require a non-empty `specialLocationIds` list or the filter fails.  
10. Rider payouts are largely deferred; do not assume Coins/Cash work on rider-app.  
11. Cash without VPA stays `RewardPending` until `retryVerifiedVpaJourneyCashPayouts`.  
12. Bulk job must not use scheduler `jobRetryOnExceptionMap` on RedisBased allocators.  
13. UCM `validTill` is membership end and follows the live CJM exclusive end. Daily/Weekly OptIn uses `optedInAt` + `optInPeriod`.  
14. `PUT /cohortJourney/update` is rejected after exclusive campaign end; roll a new mapping.

---

## 16. File cheat sheet

```
lib/incentive-journey/
  Types.hs, Types/Actor.hs, Display.hs, Reward.hs, Convert.hs, Common.hs
  Eval.hs, Condition.hs, Window.hs, Period.hs
  Streak.hs, StreakEnd.hs, Idempotency.hs, Assignment.hs
  JsonLogic.hs, BehaviorMetric.hs, Produce.hs, MetricBagRedis.hs
  Domain/Action/Evaluate.hs              # evaluateIncentiveJourneys + evaluateBehaviorJourneys
  Domain/Action/Dashboard/{Core,Provider,Rider,ServiceHandle}.hs
  Domain/Action/UI/IncentiveJourney.hs
  Domain/Types/{Common,BulkAssignUserCohortFromS3}.hs
  Storage/CachedQueries/*.hs
  Storage/Queries/*Extra.hs
  spec/Storage/*.yaml                    # exactly 8 tables
  spec/IncentiveJourney/{ProviderPlatform,RiderPlatform}/API/IncentiveJourney.yaml

dynamic-offer-driver-app/.../
  SharedLogic/IncentiveJourney.hs        # rewards, overlays, VPA retry, assignment wrapper
  SharedLogic/RideEvents/DriverCoinsAndJourney.hs
  SharedLogic/Allocator/Jobs/IncentiveJourney/BulkUserCohortMappingUpload.hs
  SharedLogic/IncentiveJourney/MetricBag.hs   # Kafka full bag (ride Redis + BT rates)
  Domain/Action/{UI,Dashboard}/IncentiveJourney/...   # UI list returns journeys + city uiConfig
  spec/Storage/Merchant.yaml                         # incentiveUiConfig on transporter_config
  Storage/Queries/Transformers/TransporterConfig.hs  # parseIncentiveUiConfig defaults
  Domain/Action/UI/Payout.hs             # calls retryVerifiedVpaJourneyCashPayouts
  Allocator App.hs

rider-app/.../
  SharedLogic/IncentiveJourney.hs
  Domain/Action/Beckn/Common.hs
  Domain/Action/Dashboard/IncentiveJourney/...

kafka-consumers/.../Processor/RideEvents/Handlers.hs
kafka-consumers/.../Processor/IncentiveJourney/BehaviorTick.hs  # tick → evaluateDriverBehaviorTick
```
