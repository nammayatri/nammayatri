"""Summarise ab.py results. Usage: python3 -I analyze.py OUT_DIR"""
import collections, json, statistics, sys

OUT = sys.argv[1]
R = json.load(open(f"{OUT}/results.json"))


def q(xs, p):
    xs = sorted(x for x in xs if x is not None)
    if not xs: return None
    k = (len(xs) - 1) * p
    lo, hi = int(k), min(int(k) + 1, len(xs) - 1)
    return round(xs[lo] + (xs[hi] - xs[lo]) * (k - lo), 1)


def span(r, name):
    for s in r.get("spans", []):
        if s[0] == "rideSearch:" + name: return s
    return None


STAGES = ["total", "awaitSyncSearch", "bppSyncSearch", "processOnSearchInline", "getQuotesFromInMemory", "quotesActiveBooking",
          "quotesLoadContext", "quotesAndEstimates", "quotesPrefetch", "awaitQuotesPrefetch", "domainSearch"]
cells = collections.defaultdict(list)
for r in R: cells[(r["arm"], r["delay_ms"])].append(r)

summary = {}
print(f"{'arm':7} {'+ms':>4} {'n':>3} {'inline':>7} {'post p50/p95':>14} {'1st fare p50/p95':>17} {'poll=inline':>11}")
for (arm, d), rs in sorted(cells.items()):
    ok = [r for r in rs if r.get("inline_n")]
    s = {"n": len(rs), "inline_ok": len(ok), "post": (q([r["post_ms"] for r in rs], .5), q([r["post_ms"] for r in rs], .95)),
         "first_fare": (q([r.get("first_fare_ms") for r in rs], .5), q([r.get("first_fare_ms") for r in rs], .95)),
         "poll_match": sum(1 for r in rs if r.get("poll_matches_inline")),
         "stages": {}}
    for st in STAGES:
        v = [span(r, st)[1] for r in rs if span(r, st)]
        if v: s["stages"][st] = (len(v), q(v, .5), q(v, .95), round(statistics.mean(v), 1))
    # wire ops inside the quote step (getQuotesFromInMemory) and over the whole POST, per search
    gq_ops, all_sql, all_redis = [], [], []
    for r in rs:
        all_sql.append(sum(1 for w in r.get("wire", []) if w["kind"] == "sql"))
        all_redis.append(sum(1 for w in r.get("wire", []) if w["kind"] == "redis"))
        sp = span(r, "getQuotesFromInMemory")
        if sp:
            st, en = sp[2] - sp[1] / 1000, sp[2]
            gq_ops.append(sum(1 for w in r.get("wire", []) if st <= w["t"] <= en))
    s["wire"] = {"quoteStep_ops_p50": q(gq_ops, .5), "post_sql_p50": q(all_sql, .5), "post_redis_p50": q(all_redis, .5)}
    summary[f"{arm}@{d}"] = s
    print(f"{arm:7} {d:>4} {len(rs):>3} {len(ok):>3}/{len(rs):<3} {str(s['post']):>14} {str(s['first_fare']):>17} {s['poll_match']:>5}/{len(rs)}")

print("\nstage p50 / p95 / mean (ms)")
for st in STAGES:
    row = [f"{st:22}"]
    for key in sorted(summary):
        v = summary[key]["stages"].get(st)
        row.append(f"{key}: {v[1]}/{v[2]}/{v[3]}" if v else f"{key}: -")
    print("  ".join(row))

print("\nwire per search (p50)")
for key in sorted(summary): print(" ", key, summary[key]["wire"])

print("\nsequential round trips per stage ~ (p50 at 2ms - p50 at 0ms) / 2")
delays = sorted({d for _, d in cells})
if len(delays) >= 2:
    lo, hi = delays[0], delays[-1]
    for arm in ("before", "after"):
        for st in STAGES:
            a, b = summary.get(f"{arm}@{lo}", {}).get("stages", {}).get(st), summary.get(f"{arm}@{hi}", {}).get("stages", {}).get(st)
            if a and b: print(f"  {arm:6} {st:22} {round((b[1] - a[1]) / (hi - lo), 1)}")

# fare equivalence: same route, so the set of (tier, fares, offer) tuples should match across arms
print("\nfare equivalence (distinct inline estimate sets per arm)")
for d in delays:
    sets = {arm: collections.Counter(json.dumps(r["inline"]) for r in cells[(arm, d)] if r.get("inline")) for arm in ("before", "after")}
    print(f"  +{d}ms before {dict((k[:0] + str(i), v) for i, (k, v) in enumerate(sets['before'].items()))} after {dict((str(i), v) for i, (k, v) in enumerate(sets['after'].items()))} identical_sets={set(sets['before']) == set(sets['after'])}")
allsets = collections.Counter(json.dumps(r["inline"]) for r in R if r.get("inline"))
print("  distinct estimate sets overall:", len(allsets))
json.dump(summary, open(f"{OUT}/summary.json", "w"), indent=1)
