"""Matched before/after for the sync ride search, local stack only.

Usage: python3 -I ab.py OUT BEFORE_EXE AFTER_EXE [N_PER_CELL] [DELAYS]
Each arm is a fresh rider-app on :8213 (the stack's own rider on :8013 and the driver app are not touched), talking to
Postgres and Redis through wireproxy.py, which logs every SQL statement / Redis command and adds DELAY ms per round trip.
Order B,A then A,B. Searches are sequential, so the rider's span log lines and the wire log between a search's start and
end belong to that search. Per search: inline result, an immediate /results poll, spans, wire ops. One select per arm.
"""
import importlib.util, json, os, re, resource, subprocess, sys, time, urllib.request, urllib.error

HERE = os.path.dirname(os.path.abspath(__file__))
OUT, B_EXE, A_EXE = sys.argv[1:4]
N = int(sys.argv[4]) if len(sys.argv) > 4 else 30
DELAYS = [float(d) for d in (sys.argv[5] if len(sys.argv) > 5 else "0,2").split(",")]
BACKEND = "/Users/admin/code/nammayatri/Backend"
STACK_YAML = "/nix/store/n6rh453gvmsc31idgq78wpbi97nhxk4a-run-mobility-stack-dev.yaml"
# JSON dump of the `nix develop .#backend` environment (e.g. python3 -c 'import json,os;print(json.dumps(dict(os.environ)))' inside it)
SHELL_ENV = os.environ["AB_SHELL_ENV_JSON"]
PORT = 8213
BASE = f"http://localhost:{PORT}/v2"
os.makedirs(OUT, exist_ok=True)
WIRE, DELAY_FILE = f"{OUT}/wire.jsonl", f"{OUT}/delay_ms"

spec = importlib.util.spec_from_file_location("load", f"{BACKEND}/dev/perf/prod-sim/load.py")
L = importlib.util.module_from_spec(spec); spec.loader.exec_module(L)
L.RIDER = BASE


def stack_env(process):
    t = open(STACK_YAML).read()
    block = re.search(r"^  %s:\n(.*?)(?=^  [A-Za-z0-9_-]+:\n)" % re.escape(process), t, re.S | re.M).group(1)
    env_block = re.search(r"^    environment:\n((?:      - .*\n)+)", block, re.M).group(1)
    return dict(l.strip()[2:].split("=", 1) for l in env_block.splitlines())


ENV = {**json.load(open(SHELL_ENV)), "TZ": "UTC", "LANG": "C.UTF-8", **stack_env("rider-app-exe"),
       "SERVICE_PORT": str(PORT), "RIDER_APP_PORT": str(PORT), "METRICS_PORT": "9213",
       "DB_PRIMARY_PORT": "25434", "REDIS_PORT": "26379", "REDIS_CLUSTER_PORT": "34001", "REDIS_SECONDARY_CLUSTER_PORT": "34002"}
for k in ("IO_PROFILE_DIR", "IO_MEMPROFILE_DIR"):
    ENV.pop(k, None)


def set_delay(ms):
    open(DELAY_FILE, "w").write(str(ms)); time.sleep(1.2)


def start(exe, log_path):
    def lift():
        _, hard = resource.getrlimit(resource.RLIMIT_STACK)
        try: resource.setrlimit(resource.RLIMIT_STACK, (hard, hard))
        except (ValueError, OSError): pass
    p = subprocess.Popen([exe], cwd=BACKEND, env=ENV, stdout=open(log_path, "w"), stderr=subprocess.STDOUT, preexec_fn=lift)
    for _ in range(150):
        if p.poll() is not None: raise SystemExit(f"{exe} exited early, see {log_path}")
        try: urllib.request.urlopen(BASE, timeout=2); break
        except urllib.error.HTTPError: break
        except Exception: time.sleep(2)
    else: raise SystemExit(f"rider did not answer on {BASE}")
    time.sleep(5)
    return p


def stop(p):
    p.terminate()
    try: p.wait(60)
    except subprocess.TimeoutExpired: p.kill(); p.wait(10)


class Tail:
    def __init__(self, path): self.path, self.off = path, 0
    def skip(self):
        self.off = os.path.getsize(self.path) if os.path.exists(self.path) else 0
    def read(self):
        if not os.path.exists(self.path): return []
        with open(self.path, "rb") as f:
            f.seek(self.off); data = f.read(); self.off += len(data)
        return data.decode("utf8", "replace").splitlines()


SPAN = re.compile(r'^\{"log":"(\d{4}-\d\d-\d\d \d\d:\d\d:\d\d(?:\.\d+)?) UTC INFO>\s+\[([^,\]]*),[^\]]*, ((?:rideSearch|rideSearchResults):[A-Za-z\']+)\] \|> (\d+)')


def attach_spans(results, log_path):
    """Span lines come through an async logger, so attach them after the arm: group by request id, match each
    request to the search whose POST ended nearest its rideSearch:total line. Each span: (name, ms, end epoch s)."""
    import datetime
    by_req = {}
    for l in open(log_path, encoding="utf8", errors="replace"):
        m = SPAN.search(l)
        if not m: continue
        ts = datetime.datetime.strptime(m.group(1), "%Y-%m-%d %H:%M:%S.%f" if "." in m.group(1) else "%Y-%m-%d %H:%M:%S").replace(tzinfo=datetime.timezone.utc).timestamp()
        by_req.setdefault(m.group(2), []).append((m.group(3), int(m.group(4)), ts))
    totals = [(next(s[2] for s in v if s[0] == "rideSearch:total"), v) for v in by_req.values() if any(s[0] == "rideSearch:total" for s in v)]
    for r in results:
        if "t1" not in r: continue
        cand = [(abs(t - r["t1"]), v) for t, v in totals]
        if cand:
            d, v = min(cand, key=lambda x: x[0])
            if d < 0.5: r["spans"] = v


def fares(res):
    if not res: return None
    return sorted((e.get("serviceTierType"), e.get("estimatedTotalFare"), e.get("estimatedFare"), e.get("discount"),
                   json.dumps(e.get("offer"), sort_keys=True), json.dumps(e.get("totalFareRange"), sort_keys=True),
                   e.get("serviceTierName")) for e in res.get("estimates", [])) + \
        sorted((q.get("vehicleVariant"), json.dumps(q.get("estimatedTotalFare"))) for q in res.get("quotes", []))


BODY = {"fareProductType": "ONE_WAY", "contents": {"origin": L.address(*L.ORIGIN, "Test Origin"), "destination": L.address(*L.DEST, "Test Destination")}}


def one_search(tok, log, wire):
    log.skip(); wire.skip()
    t0 = time.time()
    s, res, ms = L.call("POST", BASE + "/rideSearch?enableSyncSearch=true", BODY, {"token": tok})
    t1 = time.time()
    r = {"t0": t0, "t1": t1, "status": s, "post_ms": round(ms, 1)}
    if s != 200:
        r["error"] = str(res)[:200]; return r
    time.sleep(0.05)
    r["wire"] = [w for w in (json.loads(x) for x in wire.read() if x.strip()) if t0 <= w["t"] <= t1 + 0.05]
    inline = res.get("results")
    r["inline_n"] = None if inline is None else len(inline.get("estimates", [])) + len(inline.get("quotes", []))
    r["inline"] = fares(inline)
    r["search_id"] = res["searchId"]
    tp = time.time()
    ps, pres, pms = L.call("GET", f"{BASE}/rideSearch/{res['searchId']}/results", headers={"token": tok})
    r["poll_status"], r["poll_ms"] = ps, round(pms, 1)
    r["poll"] = fares(pres) if ps == 200 else str(pres)[:200]
    r["poll_matches_inline"] = inline is not None and ps == 200 and r["poll"] == r["inline"]
    # time to first usable fare: inline -> the POST; otherwise keep polling up to 10 s
    if r["inline_n"]:
        r["first_fare_ms"] = round(ms, 1)
    else:
        for _ in range(40):
            if ps == 200 and pres.get("estimates"): r["first_fare_ms"] = round((time.time() - t0) * 1000, 1); break
            time.sleep(0.25)
            ps, pres, _ = L.call("GET", f"{BASE}/rideSearch/{res['searchId']}/results", headers={"token": tok})
        else: r["first_fare_ms"] = None
    r["first_estimate_id"] = (inline or {}).get("estimates", [{}])[0].get("id") if inline and inline.get("estimates") else None
    return r


def select(tok, estimate_id):
    s, res, ms = L.call("POST", f"{BASE}/estimate/{estimate_id}/select2", {"autoAssignEnabled": True, "autoAssignEnabledV2": True}, {"token": tok})
    return {"status": s, "ms": round(ms, 1), "body": str(res)[:200]}


def main():
    set_delay(0)
    proxy = subprocess.Popen(["python3", "-I", f"{HERE}/wireproxy.py", WIRE, DELAY_FILE, "25434:5434:pg", "26379:6379:redis"] +
                             [f"{34000 + i}:{30000 + i}:cluster" for i in range(1, 7)], stdout=open(f"{OUT}/proxy.log", "w"), stderr=subprocess.STDOUT)
    time.sleep(2)
    wire = Tail(WIRE)
    results, rider, num = [], None, [7000920000]
    try:
        orders = [("before",)] if os.environ.get("DRY") else [("before", "after"), ("after", "before")]
        for rnd, order in enumerate(orders, 1):
            for arm in order:
                log_path = f"{OUT}/r{rnd}-{arm}-rider.log"
                rider = start(B_EXE if arm == "before" else A_EXE, log_path)
                log = Tail(log_path)
                riders = []
                for _ in range(20):
                    num[0] += 1; riders.append(L.rider_login(str(num[0])))
                for i in range(8):
                    one_search(riders[i % len(riders)], log, wire); time.sleep(0.5)
                k = 0
                for delay in DELAYS:
                    set_delay(delay)
                    for _ in range(N):
                        r = one_search(riders[k % len(riders)], log, wire); k += 1
                        r.update(round=rnd, arm=arm, delay_ms=delay)
                        results.append(r)
                        time.sleep(1.0)
                    cell = [x for x in results if x["round"] == rnd and x["arm"] == arm and x["delay_ms"] == delay]
                    ok = [x for x in cell if x.get("inline_n")]
                    print(f"r{rnd} {arm} +{delay}ms inline {len(ok)}/{len(cell)} post_ms med {sorted(x['post_ms'] for x in cell)[len(cell)//2]}", flush=True)
                    json.dump(results, open(f"{OUT}/results.json", "w"))
                set_delay(0)
                last = next((x for x in reversed(results) if x["arm"] == arm and x.get("first_estimate_id")), None)
                if last:
                    sel = select(riders[(k - 1) % len(riders)], last["first_estimate_id"])
                    sel.update(round=rnd, arm=arm, search_id=last["search_id"])
                    json.dump(sel, open(f"{OUT}/select-r{rnd}-{arm}.json", "w"))
                    print("select", arm, sel["status"], sel["body"][:120], flush=True)
                stop(rider); rider = None
                attach_spans([x for x in results if x["round"] == rnd and x["arm"] == arm], log_path)
                json.dump(results, open(f"{OUT}/results.json", "w"))
                time.sleep(3)
    finally:
        if rider: stop(rider)
        proxy.terminate()
        json.dump(results, open(f"{OUT}/results.json", "w"))


main()
