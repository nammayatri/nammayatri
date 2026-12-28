#!/bin/bash
# The local GIMS the corporate shuttle suites publish their routes to (sourced by run-tests.sh).
#
# GIMS serves a feed out of its editor database (docs of gtfs-inmemory-server-rust, gtfs-editor.md sections 1 and 18): the
# `gtfs_feed` CLI seeds a GTFS zip into the tables and a `gtfs_feed` row switched to `data_source = 'db'` is served within
# the poll interval. No editor sign-in is needed for that path. Knobs (env):
#   GIMS_URL        the GIMS the rider app's MultiModalStaticData_OTPTransit config points at   (default http://localhost:8090)
#   GIMS_EDITOR_DB  its editor database                              (default postgres://atlas_superuser:atlas@localhost:5434/gims_editor)
#   GIMS_FEED_CLI   the gtfs_feed binary of the GIMS checkout        (default ../../../../gtfs-inmemory-server-rust/target/release/gtfs_feed, the sibling checkout)
GIMS_URL="${GIMS_URL:-http://localhost:8090}"
GIMS_EDITOR_DB="${GIMS_EDITOR_DB:-postgres://atlas_superuser:atlas@localhost:5434/gims_editor}"
GIMS_FEED_CLI="${GIMS_FEED_CLI:-$(cd "$(dirname "${BASH_SOURCE[0]}")/../../../.." 2>/dev/null && pwd)/gtfs-inmemory-server-rust/target/release/gtfs_feed}"

gims_available() {
    curl -sS --max-time 3 -o /dev/null -w '%{http_code}' "$GIMS_URL/ready" 2>/dev/null | grep -q '^200$' && [ -x "$GIMS_FEED_CLI" ]
}

# Every row of the feed goes (FK checks off: the editor's tables reference each other), so the zip can be seeded again.
gims_wipe_feed() {
    local gtfs_id="$1"
    psql "$GIMS_EDITOR_DB" -q -v ON_ERROR_STOP=1 <<SQL
SET session_replication_role = replica;
DO \$\$
DECLARE t record;
BEGIN
  FOR t IN SELECT c.table_name FROM information_schema.columns c JOIN information_schema.tables tb ON tb.table_schema = c.table_schema AND tb.table_name = c.table_name AND tb.table_type = 'BASE TABLE' WHERE c.table_schema = 'public' AND c.column_name = 'gtfs_id' AND c.table_name <> 'gtfs_feed' LOOP
    EXECUTE format('DELETE FROM %I WHERE gtfs_id = %L', t.table_name, '$gtfs_id');
  END LOOP;
END \$\$;
DELETE FROM gtfs_feed WHERE gtfs_id = '$gtfs_id';
SQL
}

# Seed a GTFS zip as the feed and serve it from the tables; waits until GIMS answers for it.
gims_seed_feed() {
    local zip="$1" gtfs_id="$2"
    gims_wipe_feed "$gtfs_id" || return 1
    "$GIMS_FEED_CLI" import --db "$GIMS_EDITOR_DB" --zip "$zip" --gtfs-id "$gtfs_id" --seed >/dev/null \
        || { echo "ERROR: gtfs_feed import failed for $gtfs_id" >&2; return 1; }
    # GIMS reloads a feed when its gtfs_feed.version differs from the one it loaded. The wipe above deleted the row and
    # the import made it anew at its first version, which is the version GIMS loaded last time this ran: the version is
    # set past any earlier one (the clock), never counted up from the fresh row.
    psql "$GIMS_EDITOR_DB" -q -c "UPDATE gtfs_feed SET data_source = 'db', trips_source = 'db', version = GREATEST(version + 1, (extract(epoch from now()))::bigint) WHERE gtfs_id = '$gtfs_id'" || return 1
    # GIMS reloads the feed on its next version poll. The route list alone does not prove it (a feed loaded earlier
    # answers it too), nor does one trip (feeds share most trips): every trip of this zip must be served at its stops,
    # in its order, and no route beyond this zip's. The rider platform reads the base trip by trip.
    local feed_routes
    feed_routes=$(unzip -p "$zip" '*routes.txt' 2>/dev/null | awk -F, 'NR==1 {for (i=1;i<=NF;i++) if ($i=="route_id") c=i} NR>1 && $c!="" {print $c}' | sort | paste -sd, -)
    local i verdict
    for i in $(seq 1 45); do
        verdict=$(python3 - "$zip" "$GIMS_URL" "$gtfs_id" "$feed_routes" <<'PYCHECK'
import csv, io, json, sys, urllib.request, zipfile
zip_path, url, gtfs_id, feed_routes = sys.argv[1:5]
z = zipfile.ZipFile(zip_path)
def rows(name):
    member = next((n for n in z.namelist() if n.endswith(name)), None)
    return list(csv.DictReader(io.TextIOWrapper(z.open(member), encoding="utf-8-sig"))) if member else []
want = {}
for r in rows("stop_times.txt"):
    want.setdefault(r["trip_id"], []).append((int(r["stop_sequence"]), r["stop_id"]))
def get(path):
    try:
        with urllib.request.urlopen(url + path, timeout=5) as resp:
            return json.loads(resp.read())
    except Exception:
        return None
served_routes = get("/routes/" + gtfs_id)
have_routes = ",".join(sorted(r.get("id") or r.get("route_id") or "" for r in (served_routes or [])))
if have_routes != feed_routes:
    print("routes served: %s, feed: %s" % (have_routes or "none", feed_routes)); sys.exit(0)
for trip_id, calls in want.items():
    trip = get("/trip/%s?gtfs_id=%s" % (trip_id, gtfs_id))
    stops = [str(s.get("stop_code") or s.get("stopCode") or s.get("stop_id") or s.get("stopId") or "") for s in ((trip or {}).get("stops") or (trip or {}).get("stop_times") or [])]
    expect = [s for _, s in sorted(calls)]
    if stops != expect:
        print("trip %s served at %s, feed: %s" % (trip_id, ",".join(stops) or "nothing", ",".join(expect))); sys.exit(0)
print("OK %d routes, %d trips" % (len(served_routes), len(want)))
PYCHECK
)
        case "$verdict" in
            OK*) echo "GIMS serves $gtfs_id (${verdict#OK })"; return 0 ;;
        esac
        sleep 2
    done
    echo "ERROR: GIMS does not serve the seeded feed $gtfs_id after 90 s ($verdict). Its gtfs_feed version poll may have died: check its log and restart it (docs/backend/17-testing-framework.md)." >&2
    return 1
}

# A suite that published a feed leaves it in its exported environment as _shuttle_gtfs_zip_b64 (and the feed key as
# _shuttle_feed_key); this seeds it into GIMS.
gims_seed_from_env() {
    local env_file="$1"
    local b64 feed
    b64=$(python3 -c 'import json,sys
e=json.load(open(sys.argv[1]))
print(next((v.get("value","") for v in e.get("values",[]) if v.get("key")=="_shuttle_gtfs_zip_b64"),""))' "$env_file")
    feed=$(python3 -c 'import json,sys
e=json.load(open(sys.argv[1]))
print(next((v.get("value","") for v in e.get("values",[]) if v.get("key")=="_shuttle_feed_key"),""))' "$env_file")
    [ -n "$b64" ] && [ -n "$feed" ] || return 0
    local zip="$REPORTS_DIR/$feed.gtfs.zip"
    printf '%s' "$b64" | base64 -d > "$zip" || { echo "ERROR: the published feed is not valid base64" >&2; return 1; }
    echo "Seeding the published feed $feed into GIMS ($GIMS_URL)"
    gims_seed_feed "$zip" "$feed" || return 1
    # seeded once: the suites after this one inherit the environment without the zip
    python3 - "$env_file" <<'PYENV'
import json, sys
p = sys.argv[1]
e = json.load(open(p))
e["values"] = [v for v in e.get("values", []) if v.get("key") != "_shuttle_gtfs_zip_b64"]
json.dump(e, open(p, "w"), indent=1)
PYENV
}

# After the sessions suite: the run the rider platform sent is a live, upcoming booking on the driver platform (a run
# made on an earlier run of the suite the same day is reused while it is live; a dead run would pass the rider
# platform's own check while no driver ever sees it). The driver platform keeps bookings in KV: the row reaches the
# database through the drainer, within seconds.
check_shuttle_runs() {
    local n
    n=$(psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" -tAc \
        "SELECT count(*) FROM atlas_driver_offer_bpp.booking WHERE trip_category LIKE 'SharedRoute%' AND route_code LIKE 'CORP-%' AND start_time > now() AND status NOT IN ('CANCELLED', 'COMPLETED', 'REALLOCATED')")
    if [ "${n:-0}" -ge 1 ]; then
        echo "Driver platform holds $n live upcoming shared run(s)"
    else
        echo "ERROR: no live shared run on the driver platform (see docs/backend/design/recurring-trips.md, a dropped run keeps its key)" >&2
        return 1
    fi
}
