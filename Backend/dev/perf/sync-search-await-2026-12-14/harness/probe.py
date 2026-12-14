"""One sync search against a local rider app. Usage: python3 -I probe.py RIDER_BASE NUMBER"""
import importlib.util, json, sys, time
spec = importlib.util.spec_from_file_location("load", "/Users/admin/code/nammayatri/Backend/dev/perf/prod-sim/load.py")
L = importlib.util.module_from_spec(spec); spec.loader.exec_module(L)
base, number = sys.argv[1], sys.argv[2]
L.RIDER = base
tok = L.rider_login(number)
body = {"fareProductType": "ONE_WAY", "contents": {"origin": L.address(*L.ORIGIN, "Test Origin"), "destination": L.address(*L.DEST, "Test Destination")}}
s, res, ms = L.call("POST", base + "/rideSearch?enableSyncSearch=true", body, {"token": tok})
print("status", s, "ms", round(ms))
if s == 200:
    r = res.get("results") or res.get("inlineResults")
    print("keys", sorted(res.keys()))
    print("inline estimates", None if r is None else len(r.get("estimates", [])), "quotes", None if r is None else len(r.get("quotes", [])))
else:
    print(str(res)[:400])
