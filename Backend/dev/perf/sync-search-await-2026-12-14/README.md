# awaitSyncSearch — where the wait goes, and the first thing to cut (2026-12-14)

Scope: the inline (sync) ride search. `rideSearch:awaitSyncSearch` in rider-app =
`trySyncSearch` = `bppSyncSearch` (POST driver-app `/internal/sync_search`) → `processOnSearchInline` →
`getQuotesFromInMemory`, under a 5 s `L.await` (`syncSearchTimeoutMicros`).

## 1. Production baseline

**Deployed:** rider-app `beckn-app-backend-production-pilot` `8ffd29v1`, driver-app `beckn-driver-offer-bpp-production`
`8ffd29v2`, both commit `8ffd295b26` (2026-12-11). Fully rolled out ~15:00 IST 14 Dec; before that `85053e` for 3 days.
`git diff 85053e 8ffd29` touches nothing on the sync path except `SpecialLocationList.hs` and special-location
queries, and during the side-by-side rollout `8ffd29v2`'s BPP handler was *faster* (205 vs 285 ms), so the
`85053e` days are used for peak/tail shape.

**Flags:** every `/v2/rideSearch` on the pilot goes sync (BAP 63.3k/h vs BPP `/internal/sync_search` 62.6k/h).
Better-route shadow sync searches run on ~6% of searches (`betterRoutePointBppSyncSearch` 1,016 vs 16,214 samples).
Ride-hailing offers on. Latency histograms are sampled ~1 in 10 (`latency_metrics_sample_rate`); counts below are
from `http_request_duration_seconds` (unsampled) and ratios of sampled spans (sampled per observation, so ratios
are unbiased). Buckets are Prometheus defaults (5 ms … 10 s), so p50/p95 are bucket-interpolated; means are exact.

**Window A — evening, 16:00–19:00 IST 14 Dec, `8ffd29`** (≈172k searches)

| | value |
|---|---|
| `awaitSyncSearch` mean / p50 / p95 | 839 ms / ~575 ms (44.7% ≤ 500 ms, 80.2% ≤ 1 s) / ~2.9 s |
| `rideSearch:total` mean / p50 / p95 | 980 / ~790 / ~3.07 s |
| timeout (await > 5 s) | **1.6%** |
| BPP rejected the sync call (500) | **2.0%** (3,492) — `Search already processed by beckn`; 400: 0.16% |
| inline result produced | ≤ 96.5% (`getQuotesFromInMemory` completions / awaits) |

**Window B — Monday morning peak, 10:30–12:00 IST 14 Dec (`85053e`, same sync path)**

| | mean | p50 | p95 |
|---|---|---|---|
| `awaitSyncSearch` | 854 | 650 | 2,461 |

Inline success / timeout come from metrics, not logs: prod logs `rideSearch` below INFO, so the
`sync_search succeeded` / timeout lines are not shipped; BPP-call failures are ERROR
(`withTryCatch [syncSearchDispatch] died with error: E500 INTERNAL_SYNC_SEARCH_FAILED`).

## 2. Waterfalls (means — additive; percentiles not stacked)

Common path, window A (mean ms; BPP spans from the BPP's own histograms, same window):

```
awaitSyncSearch                                839
├─ bppSyncSearch (BAP waits on BPP)            518      BPP http 593 (p50 294, p95 2,267)
│   └─ BPP handler                             574
│       ├─ getAllFarePolicies                  239  (p50 149, p95 880)
│       │    └─ buildDynamicPricingInputs        92
│       ├─ createEstimates                     113  (p50 41, p95 469)
│       ├─ buildEstimatesAndQuotes              69
│       ├─ createSearchRequest                  60
│       ├─ getAppDynamicLogic                   24
│       ├─ getRiderDetails/validate/toll/…     ~45
│       └─ unmeasured inside handler           ~30
│     BPP outside handler (decode/encode/auth) ~19   (http 593 − handler 574)
│     network + BAP client                   not separable (BAP span is a different sample)
├─ processOnSearchInline                       134  (p50 85, p95 474)  — no sub-spans in prod
└─ getQuotesFromInMemory                       197  (p50 97, p95 783)
    ├─ quotesActiveBooking                      37  (p50 20, p95 153)
    ├─ quotesLoadContext                         7
    └─ quotesAndEstimates                      149  (p50 70, p95 679)
         offer setup / domain / eligibility    28 / 19 / 9 per offer call
         unattributed                         ~90
```

Peak (window B): `bppSyncSearch` 328 · `processOnSearchInline` 182 · `getQuotesFromInMemory` **402** (p95 1,734)
· `quotesActiveBooking` 101 (p95 445) · offer setup 96 · domain 79 · eligibility 49. **At peak the BAP's own
work after the BPP answers (≈584 ms) is 1.8× the whole BPP round trip**, and BAP reads, not the BPP, set p95.

Tail (window A): five 10-minute windows (14:20, 15:10, 15:20, 15:50, 16:30 IST) with BPP handler means of
1.1–3.0 s. Each coincides with a BPP HPA scale-out (pods 26→29, 29→36, 33→39), a CPU jump (36→64 cores), and BPP
Redis `get/setExp/hGetAll` means going from ~2 ms to 8–18 ms; CFS throttling ≈ 0. **Timeouts are almost all
there:** 31/150/68/61/168 sampled timeouts in those windows (up to ~20% of searches) vs 0–3 in every other window.
Hypothesis (timing evidence only, not key-level): new pods warming in-memory caches from Redis.

## 3. What has to finish before the rider gets fares — and what doesn't

Local wire capture (every SQL statement / Redis command, `harness/wireproxy.py`), deployed-equivalent rider
(`cc731137dc`; its sync path matches `8ffd29` except translation lookups moved behind the translation-keys gateway
and a reschedule filter on the active booking). Sequential round trips per stage = slope of the stage's p50
between 0 ms and +2 ms injected per round trip (the BPP is not behind the proxy, so `bppSyncSearch` slope ≈ 0 is
the control).

| stage | sequential RTs | what they are | depends on the BPP's prices? |
|---|---|---|---|
| `processOnSearchInline` | ~55 | 3 Redis locks + handled key; replica re-read of the search request (KV hit, cheap); then, under the estimate-build lock, per estimate: `MULTI SETEX SADD SADD EXPIRE EXPIRE EXEC` + `XADD` for the estimate, the same for its `fareBreakupInfo` row (`forM_ … createFareBreakupInfoRow`), sequential | the rows yes; the write pattern no |
| `getQuotesFromInMemory` | ~44 | active-booking lookup for a rider who has none (SMEMBERS + SQL on `booking`, then SMEMBERS + SQL on `booking_party_link`); offer context (person, 3× `offerStats` — absent rows, SMEMBERS + SQL each, `personStats`, daily stats, rider config, phone decrypt + static id); fraud and cumulative offer rules (below) | **no** (only eligibility uses prices; it is in-memory, ~1 RT) |

Candidates, by how often they run × calls per search × awaited wall time:

1. **Quote-step reads that don't depend on prices** — every search with offers on (all of prod), ~44 sequential
   RTs, prod `getQuotesFromInMemory` 197 ms mean (402 at peak, p95 1.7 s). Includes repeated fallback reads:
   `personStats` misses KV 94% of the time in prod (341k KV-miss→DB-hit vs 22k hits per hour), `offerStats` 95%;
   expected-absent rows (no active booking, no offer stats) pay an empty DB query every time.
   → **PR #18254** (+ the worktree's fix: a failed prefetch is redone inline instead of silently showing no
   offers): start these reads alongside the BPP call. **Tested below.**
2. **Rollout cache that never caches "none"** — `Lib/Yudhishthira/Storage/CachedQueries/AppDynamicLogicRollout.hs`
   `findByMerchantOpCityAndDomain`: `Just a -> if null a then fetchAndCase`. For a city with no rollout for
   `OFFERS-FRAUD-CHECKS` / `CUMULATIVE-OFFER-POLICY`, each search does GET → SQL → SET [] (24 h TTL, never honoured)
   for the city and again for `default`: **4 SQL + 12 Redis, sequential, per search**. Same code in `8ffd29`.
   Whether prod cities have rollout rows for these domains is **open** (no read access to prod DB from here); prod
   `quotesAndEstimates` has ~90 ms mean not covered by its offer spans, consistent with but not proof of it.
   Candidate 1 moves it off the awaited path; honouring `[]` (with the dashboard clearing the key on rollout
   create) removes the DB load too.
3. **Sequential per-estimate persistence** in `processOnSearchInline` — every search, ~55 RTs, prod 134 ms mean
   (p50 85, peak 182). The rows must exist before the response (an immediate poll/select reads them), but they
   need not be written one round trip at a time: one pipelined batch for estimates + fare breakups. Untested.
4. **Gateway copy races the sync call** — 2.0% of sync searches: the forked `search cabs` gateway dispatch reaches
   the BPP first, the BPP's dedupe rejects the sync call (`E500 … Search already processed by beckn`, 209 of ~220
   BPP sync_search errors in a 10-min sample) and the rider falls back to polling. Fix on either side (BPP serves
   or waits for the in-flight result; or BAP dispatches its own BPP's copy only via the sync call). Untested.
5. **BPP scale-out windows** — ~95% of the 1.6% timeouts and the evening p95. Needs key-level evidence of what
   a new pod reads while warming before a fix is chosen.
6. **BPP `getAllFarePolicies`** (239 mean, p50 149) — PRs #18183/#18238 (bundled in #18266). Not measured here.

Not a prod cost: `processOnSearchPayload` logs `"OnSearch received:-" <> show reqV2` at INFO. Locally (INFO) that
is ~35 ms of CPU before the stage's first wire op; prod runs `rideSearch` below INFO and `logOutputIO` only
builds the message when the level passes, so prod does not render it. Both A/B arms pay it locally.

## 4. Matched local experiment: candidate 1 (prefetch the price-independent quote reads)

**Change:** in `trySyncSearch`, fork `prefetchSearchQuotes` (active-booking read + `SearchOffers`: offer context,
fraud rules, cumulative rules — read once) before `bppSyncSearch`, await it after `processOnSearchInline`; a failed
prefetch is redone inline. It removes from the awaited path: `QBooking.findLatestSelfAndPartyBookingByRiderId` (+
`booking_party_link` fallback), `QPerson.findById`, `QOfferStats.findAllByEntityIdAndEntityType` ×3,
`QPersonStats.findByPersonId`, `QPersonDailyOfferStats.findByPersonIdAndDate`, rider config, phone decrypt + static
id, `getAppDynamicLogic` for `OFFERS_FRAUD_CHECKS` and `CUMULATIVE_OFFER_POLICY` (incl. the 4 empty-result rollout
queries). This is PR #18254 plus the `nammayatri-wt/ridesearch-prefetch` fix.

**Setup:** before = `cc731137dc` rider (`dist-newstyle`, 15:01), after = `cc731137dc` + that diff (`dist-cand`, 16:20).
Each arm a fresh process on :8213 behind `harness/wireproxy.py` (stack rider :8013 and driver app untouched, shared
BPP), warmed with 8 searches, 20 riders round-robin, NAMMA_YATRI Bangalore Koramangala → Indiranagar, 10 estimates /
0 quotes per search (prod sync searches are also estimate-only: BPP `createQuotes` 8.8 ms, `addNearestDriverInfoQuotes`
≈ 0). Better-route suggestion switched off for the run (it fired on 100% of local searches vs 6% in prod) and
restored after. Order B,A then A,B; 40 sequential searches per arm × delay × round → **160 per arm**.

| 160 searches/arm | before 0 ms | after 0 ms | before +2 ms/RT | after +2 ms/RT |
|---|---|---|---|---|
| `awaitSyncSearch` p50 | 175 | **157** (−18) | 371 | **274.5** (−96.5, −26%) |
| `awaitSyncSearch` p95 | 215 | 236 (+21) | 408 | **322** (−86, −21%) |
| `awaitSyncSearch` mean | 181 | 168 | 386 | 303 |
| time to first usable fare p50 / p95 (= POST, all inline) | 213 / 258 | 187 / 283 | 469 / 518 | **355 / 421** |
| inline success | 80/80 ×2 | 80/80 ×2 | 80/80 ×2 | 80/80 ×2 |
| `getQuotesFromInMemory` p50 | 20 | 10 | 107 | **19.5** |
| sequential RTs in quote step | 43.5 | **4.8** | | |
| wire ops inside quote step (p50) | 47 | **3** | 47 | 3 |
| SQL / Redis commands per POST (p50) | 11 / 337 | 8 / 307 | 12 / 338 | 8 / 308 |
| `quotesPrefetch` p50 (off path) | – | 8 | – | 26.5 |
| `awaitQuotesPrefetch` p95 (wait on it) | – | **0** | – | **0** |
| `bppSyncSearch` p50 / p95 (control) | 88 / 118 | 82 / 147 | 88 / 123 | 86.5 / 115 |
| `processOnSearchInline` p50 (unchanged) | 66 | 63 | 174.5 | 167 |

- **Correctness:** immediate `/rideSearch/{id}/results` poll equalled the inline result in **320/320** searches;
  select2 returned 200 in all 4 arms. Fares: round 2 before and after returned the identical estimate set (80/80
  each). Round 1 differed on one tier (TAXI 266 vs 351) because the BPP's price for TAXI changed after round 1's
  before-arm *select* — the rider change cannot alter BPP prices, and round 2 (after first, then before) matched.
- **At 0 ms the p95 got worse by 21 ms**, all of it in `bppSyncSearch` p95 (147 vs 118): the prefetch runs on the
  same laptop CPU as the BPP it overlaps. With +2 ms/RT (closer to prod's RTTs) p95 improves by 86 ms.
- Not tested: concurrency (all searches sequential), DB pool pressure from the prefetch overlapping
  `processOnSearchInline`'s writes, prod replica lag (local `runInReplica` hits the primary).

## 5. Recommendation

**What prod waits for today** (evening, mean 839 ms): the BPP round trip (518; BPP's own fare-policy and estimate
writes inside), then ~330 ms of rider-app work after the BPP has answered — `processOnSearchInline` 134 (≈55
sequential round trips of per-row writes) and `getQuotesFromInMemory` 197 (≈44 sequential round trips of reads
that never needed the prices). At the Monday-morning peak the post-answer rider-app work (584) is 1.8× the BPP.
Tail: ~95% of timeouts (1.6%) are BPP scale-out windows; another 2.0% lose inline to the gateway-copy race.

**Change first:** candidate 1 (PR #18254 with the worktree's failed-prefetch fix). Locally it removed 39 of 44
sequential round trips from the quote step and 96.5 ms from `awaitSyncSearch` p50 at 2 ms per round trip (86 ms at
p95), with no wait on the prefetch, unchanged fares, and polls/selects working.

**Projected prod impact (not measured):** the change removes ~80% of the quote step locally. Applied to prod's quote
step that is ≈ −150 ms mean in the evening (197 → ~40) and up to ≈ −300 ms mean at the morning peak (402), bounded
by the BPP round trip the reads hide behind (prod BPP p50 ~300). p50: ≈ −75 ms (quote step p50 97 → ~20), i.e.
`awaitSyncSearch` ~575 → ~500. p95: helps where the rider app sets the tail (morning peak, quote step p95 1.7 s);
does nothing for the evening scale-out tail.

**Verify in prod** (compare by `version` label, same hour-of-day windows as §1, because histograms are sampled and
coarse — use means and bucket fractions, not interpolated percentiles):
- `rideSearch:getQuotesFromInMemory` mean (197 evening / 402 peak) and fraction ≤ 100 ms (52% today);
  `rideSearch:awaitSyncSearch` mean (839 / 854) and fraction ≤ 500 ms (44.7%).
- `rideSearch:awaitQuotesPrefetch` ≈ 0 (if not, the reads outlast the BPP); `rideSearch:quotesPrefetch` mean.
- Inline success unchanged: `getQuotesFromInMemory` / `awaitSyncSearch` counts (96.5%); BPP sync_search 500 rate
  (2.0%) unchanged; offers still shown (offer-applied counts), and no `sync_search quotes prefetch failed` /
  `loadSearchOffers failed` ERROR lines.

**Next:** batch the per-estimate writes in `processOnSearchInline` (~52 RTs left on the awaited path after this
change); honour cached `[]` in the rollout cache; close the gateway-copy race; get key-level evidence for the BPP
scale-out windows.

## Harness
`harness/wireproxy.py` (Postgres + Redis proxy: logs every statement/command, adds N ms per round trip),
`harness/ab.py` (runner: `AB_SHELL_ENV_JSON=<nix develop .#backend env as JSON> python3 -I ab.py OUT BEFORE_EXE AFTER_EXE 40 0,2`;
it reads the stack's process-compose yaml for the rider env, so check `STACK_YAML`), `harness/analyze.py OUT`,
`harness/probe.py` (one sync search). `ab-summary.json` is the summary of the run above; the raw per-search
results (spans and wire ops) and rider logs are not committed (~300 MB).
