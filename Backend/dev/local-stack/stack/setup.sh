#!/usr/bin/env bash
# Bring up a working self-hosted Namma Yatri rider backend from scratch.
#
#   ./setup.sh          full setup (fetch tree, build, start, seed, verify)
#   ./setup.sh verify   just re-run the API checks against a running stack
#   ./setup.sh price    sign in and ask for a priced ride (the CI's question)
#   ./setup.sh algeria  re-apply the Algeria service areas, then verify
#   ./setup.sh down     stop everything (keeps the database volume)
#   ./setup.sh clean    stop everything and delete the database volume
#
# SKIP_OSRM=1 brings the stack up without the routing graph or the tiles. It
# CANNOT price a ride: the mock-google in our image has no /directions/json, so
# every search fails with no searchId -- the price check is skipped, loudly.
# (Until 2026-10-06 the ride regression ran this way and was red on every run
# for that reason; it now builds a small Algiers graph instead.)
set -euo pipefail

cd "$(dirname "$0")"

# Pinned upstream commit. This is the last baseline that is *self-contained*:
# it seeds a real merchant (YATRI), so the stack works without Namma Yatri's
# internal config-sync data. Newer commits come up with an empty database.
UPSTREAM_REPO="https://github.com/nammayatri/nammayatri.git"
UPSTREAM_SHA="03a753113af1fdcddf3378d9dc2fc31170e385e4"
TREE_DIR="2023"

# Which service areas the backend serves.
#   nationwide  the whole of Algeria, one national border   (default)
#   cities      Algiers, Oran and Annaba only
# Both sets of boundaries are always loaded; this only picks which apply, so
# switching costs one UPDATE:  COVERAGE=cities ./setup.sh algeria
COVERAGE="${COVERAGE:-nationwide}"

PG="docker exec ny-postgres psql -U postgres -d atlas_dev"

log() { printf '\n\033[1;36m==> %s\033[0m\n' "$*"; }
ok()  { printf '\033[1;32m    %s\033[0m\n' "$*"; }
die() { printf '\n\033[1;31mFAILED: %s\033[0m\n' "$*" >&2; exit 1; }

preflight() {
  command -v docker >/dev/null 2>&1 || die \
"docker CLI not found.

If you are inside WSL: enable Docker Desktop -> Settings -> Resources ->
WSL integration for this distro, then re-run."

  docker info >/dev/null 2>&1 || die "Docker daemon is not running. Start Docker Desktop and re-run."

  # Docker Desktop cannot bind-mount \\\\wsl.localhost paths from the Windows
  # side, and this compose file uses bind mounts. Fail early with a fix rather
  # than dying halfway through with a confusing volume error.
  case "$PWD" in
    //wsl.localhost/*|/\\\\wsl.localhost/*)
      die \
"Running from a \\\\wsl.localhost path with the Windows docker CLI.
Docker Desktop cannot bind-mount those, so the stack would fail.

Pick one:
  1. (recommended) Enable Docker Desktop -> Settings -> Resources ->
     WSL integration for your distro, then run this script from inside WSL.
  2. Copy this directory to a Windows path (e.g. C:/ny-local-stack) and run it there."
      ;;
  esac

  # The image is built from these; COPY would otherwise fail with "no source
  # files were specified", which reads like a Dockerfile bug rather than a
  # missing download.
  #
  # Not needed when the image already exists. That is the normal case on the
  # VPS and the only case in CI, where the image is PULLED and tagged rather
  # than built -- the binaries are already inside it, and insisting on the
  # loose files as well would mean downloading a 320 MB artifact to build an
  # image that is standing right there.
  if docker image inspect ny-rider:patched >/dev/null 2>&1; then
    ok "backend image ny-rider:patched present (binaries not needed)"
    return
  fi

  local missing=""
  local exe
  for exe in rider-app-exe dynamic-offer-driver-app-exe \
             beckn-gateway-exe mock-registry-exe; do
    [ -f "bin/$exe" ] || missing="$missing $exe"
  done
  [ -z "$missing" ] || die \
"missing backend binaries in ./bin:$missing

These are built by the GitHub Actions workflow in this repo -- the published
image does not contain them. rider-app-exe and dynamic-offer-driver-app-exe
there still reject +213, and beckn-gateway-exe and mock-registry-exe are not
in it at all.

  1. Actions -> 'algeria: build backend' -> newest successful run
     (or push to the branch algeria/build-backend to start one)
  2. Download the artifact 'ny-backend-binaries-<run>'
  3. Unzip the four *-exe files into $PWD/bin/ and chmod +x them

See .github/scripts/algeria/README.md."
}

fetch_tree() {
  # Probe for a file we actually need, not just .git — a failed fetch leaves a
  # .git behind and we'd otherwise carry on against an empty tree.
  local marker="$TREE_DIR/Backend/dhall-configs/dev/rider-app.dhall"
  if [ -f "$marker" ]; then
    ok "upstream tree already present ($TREE_DIR)"
    return
  fi
  log "Fetching pinned upstream tree ${UPSTREAM_SHA:0:7}"
  # Retried: GitHub connectivity is intermittent on some networks.
  local attempt
  for attempt in 1 2 3 4 5; do
    rm -rf "$TREE_DIR"; mkdir -p "$TREE_DIR"
    if ( cd "$TREE_DIR"
         git init -q .
         git remote add origin "$UPSTREAM_REPO"
         git fetch --depth 1 -q origin "$UPSTREAM_SHA"
         git checkout -q FETCH_HEAD ); then
      break
    fi
    [ "$attempt" = "5" ] && die "could not fetch $UPSTREAM_REPO after 5 attempts (network?)"
    echo "    fetch attempt $attempt failed; retrying in 10s..."
    sleep 10
  done
  [ -f "$marker" ] || die "upstream fetch did not produce $marker"
  # Only top-secret.dhall is gitignored upstream; create it from the template.
  cp -n "$TREE_DIR/Backend/dhall-configs/dev/secrets/top-secret-template.dhall" \
        "$TREE_DIR/Backend/dhall-configs/dev/secrets/top-secret.dhall" 2>/dev/null || true
  ok "checked out $(cd "$TREE_DIR" && git rev-parse --short HEAD)"
}

wait_for_pg() {
  log "Waiting for Postgres"
  for _ in $(seq 1 60); do
    if docker exec ny-postgres pg_isready -h 127.0.0.1 -U postgres -d atlas_dev >/dev/null 2>&1; then
      ok "ready"; return
    fi
    sleep 2
  done
  die "Postgres did not become ready"
}

seed_db() {
  log "Seeding base schema"
  # Only the base schema + extensions here. rider-app applies dev/migrations
  # itself at startup, so applying them here too would collide.
  docker cp "$TREE_DIR/Backend/dev/sql-seed/pre-init.sql"            ny-postgres:/tmp/pre-init.sql
  docker cp "$TREE_DIR/Backend/dev/sql-seed/rider-app-seed.sql"      ny-postgres:/tmp/rider-app-seed.sql

  $PG -q -f /tmp/pre-init.sql       >/dev/null 2>&1 || true
  $PG -q -f /tmp/rider-app-seed.sql >/dev/null 2>&1 || true
  ok "base schema applied"
}

seed_registry() {
  log "Seeding the registry (schema + subscribers)"
  # mock-registry does not create its own schema: mock-registry.dhall points at
  # schema atlas_registry as user atlas_registry_user, and autoMigrate only runs
  # dev/migrations/mock-registry, which is empty upstream. So the schema, the
  # role and the subscriber table all come from sql-seed, and the subscriber
  # rows from local-testing-data.
  #
  # The fixture rows already match this deployment, which is why none of this is
  # hand-written: BAP JUSPAY.MOBILITY.APP.UAT.1 at :8013/cab/v1, BG JUSPAY.BG.1
  # at :8015/v1, and BPP JUSPAY.MOBILITY.PROVIDER.UAT.3 at
  # :8016/beckn/favorit0-0000-0000-0000-00000favorit -- which is exactly
  # atlas_driver_offer_bpp.merchant.subscriber_id for NAMMA_YATRI_PARTNER.
  docker cp "$TREE_DIR/Backend/dev/sql-seed/mock-registry-seed.sql" \
            ny-postgres:/tmp/registry-seed.sql
  docker cp "$TREE_DIR/Backend/dev/local-testing-data/mock-registry.sql" \
            ny-postgres:/tmp/registry-data.sql

  # Both are idempotent-by-tolerance rather than by design: re-running finds the
  # role and schema already there and says so. Failing on that would make the
  # script un-rerunnable, which is worse.
  $PG -q -f /tmp/registry-seed.sql >/dev/null 2>&1 || true
  $PG -q -f /tmp/registry-data.sql >/dev/null 2>&1 || true

  local n
  n=$($PG -At -c "SELECT count(*) FROM atlas_registry.subscriber;" 2>/dev/null) \
    || die "registry schema was not created -- check sql-seed/mock-registry-seed.sql"
  [ "${n:-0}" -gt 0 ] || die "registry has no subscribers; the gateway will find no BPP"

  # Informational only, so it must not be able to abort the run.
  #
  # This used to select the BPP row via
  #     subscriber_id = (SELECT subscriber_id FROM atlas_driver_offer_bpp.merchant ...)
  # which does not exist on a first deployment: the driver seed creates
  # `organization`, and migration 0050 (rename-org-to-merchant) only renames it
  # when driver-app first starts -- which happens *after* this function. psql
  # exited 3, stderr was suppressed, grep then matched nothing and exited 1, and
  # `set -o pipefail` killed the script with no FAILED line at all. It passed on
  # a laptop only because an earlier run had already migrated that database.
  #
  # Listing every subscriber needs no cross-schema lookup and shows more anyway.
  $PG -t -c "SELECT '  ' || type || '  ' || subscriber_id || '  -> ' || subscriber_url
               FROM atlas_registry.subscriber
              ORDER BY type, subscriber_id;" 2>/dev/null \
    | grep -v '^ *$' | sed 's/^ *//' || true
  ok "$n subscribers"
}

seed_driver_db() {
  log "Seeding the driver side (schema + drivers + fare policy)"
  # Ordering here is not interchangeable, and getting it wrong fails silently
  # in a way that is hard to read later:
  #
  #   1. sql-seed        creates atlas_driver_offer_bpp and 13 base tables,
  #                      including `organization`. It contains no data at all.
  #   2. local-testing-data  inserts the organizations, drivers, vehicles and
  #                      fare policies -- into `organization`.
  #   3. migrations      run when driver-app starts, and migration 0050
  #                      (rename-org-to-merchant) renames organization ->
  #                      merchant, carrying those rows across.
  #
  # So the data must be loaded BEFORE driver-app starts. Load it afterwards and
  # every insert fails, because `organization` no longer exists.
  #
  # This is also why the rider side does NOT load its equivalent test data:
  # rider-app-seed.sql already carries its merchant, and
  # local-testing-data/rider-app.sql targets the pre-migration rider schema.
  docker cp "$TREE_DIR/Backend/dev/sql-seed/dynamic-offer-driver-app-seed.sql" \
            ny-postgres:/tmp/driver-seed.sql
  docker cp "$TREE_DIR/Backend/dev/local-testing-data/dynamic-offer-driver-app.sql" \
            ny-postgres:/tmp/driver-data.sql

  $PG -q -f /tmp/driver-seed.sql >/dev/null 2>&1 || true
  $PG -q -f /tmp/driver-data.sql >/dev/null 2>&1 || true

  # Which table those organisations now live in depends on whether driver-app has
  # already run its migrations: sql-seed creates `organization`, and migration
  # 0050 (rename-org-to-merchant) renames it to `merchant` the first time
  # driver-app starts. So a *re-run* of this script sees `merchant`, and
  # hardcoding `organization` made every run after the first die with
  # "driver seed did not load" against a completely healthy database.
  local orgtbl n_drivers
  orgtbl=$($PG -At -c "SELECT coalesce(to_regclass('atlas_driver_offer_bpp.organization')::text,
                                       to_regclass('atlas_driver_offer_bpp.merchant')::text);" \
           2>/dev/null | tr -d ' \r')
  [ -n "$orgtbl" ] \
    || die "driver seed did not load: neither organization nor merchant exists"

  # The assertion that matters, and it holds in both states.
  n_drivers=$($PG -At -c "SELECT count(*) FROM atlas_driver_offer_bpp.person WHERE role='DRIVER';" \
              2>/dev/null | tr -d ' \r')
  [ "${n_drivers:-0}" -gt 0 ] \
    || die "driver seed did not load: no drivers in atlas_driver_offer_bpp.person"

  $PG -t -c "SELECT '  $orgtbl=' || (SELECT count(*) FROM $orgtbl)
                 || '  drivers='       || (SELECT count(*) FROM atlas_driver_offer_bpp.person WHERE role='DRIVER')
                 || '  vehicles='      || (SELECT count(*) FROM atlas_driver_offer_bpp.vehicle)
                 || '  fare policies=' || (SELECT count(*) FROM atlas_driver_offer_bpp.fare_policy);" \
    2>/dev/null | tr -s ' ' | grep -v '^ *$' | sed 's/^ */  /' || true
}

# The two columns OUR binary needs and upstream's migrations do not create.
# The image is built from 03a7531 plus our patches, and two of those patches
# read a column of ours: the offer's car (atlas_app.driver_offer.vehicle_desc)
# and the passenger's shortlist (atlas_driver_offer_bpp.search_request.
# chosen_drivers). The live server got them by hand, with apply-migration.sh;
# a stack built from this repository never did -- and without the first,
# GET /v2/rideSearch/{id}/results fails with "column driver_offer.vehicle_desc
# does not exist" although the offers arrived. Found by the CI on 2026-10-06,
# the first run that got that far. Both files only ADD COLUMN IF NOT EXISTS.
seed_movin_columns() {
  log "Adding the columns our patched binary reads"
  local f
  for f in driver-offer-vehicle.sql search-request-chosen-drivers.sql; do
    docker cp "db/$f" "ny-postgres:/tmp/$f"
    $PG -q -v ON_ERROR_STOP=1 -f "/tmp/$f" >/dev/null || die "could not apply $f"
    ok "$f"
  done
}

seed_algeria() {
  # Must run *after* rider-app has migrated: atlas_app.geometry only exists
  # once its migrations have been applied.
  log "Applying Algeria service areas (coverage: $COVERAGE)"
  docker cp db/algeria-geofences.sql ny-postgres:/tmp/algeria-geofences.sql
  $PG -q -v ON_ERROR_STOP=1 -f /tmp/algeria-geofences.sql >/dev/null \
    || die "could not apply algeria-geofences.sql"

  # The geometry rows are always loaded; coverage is only which of them the
  # merchant is allowed to serve. That keeps switching to a single UPDATE.
  case "$COVERAGE" in
    nationwide) regions="ARRAY['Algeria']" ;;
    cities)     regions="ARRAY['Algiers', 'Oran', 'Annaba']" ;;
    *) die "COVERAGE must be 'nationwide' or 'cities', got '$COVERAGE'" ;;
  esac
  $PG -q -v ON_ERROR_STOP=1 -c "
    UPDATE atlas_app.merchant
       SET origin_restriction = $regions, destination_restriction = $regions;" >/dev/null \
    || die "could not set coverage"

  # The driver side has its OWN geofences, and getting this wrong does not look
  # like a geofence problem from the passenger side -- it looks like "search
  # returns a route but no price".
  #
  # atlas_driver_offer_bpp ships {Karnataka}, so the BPP answered every Algerian
  # /search the gateway forwarded with
  #     400 RIDE_NOT_SERVICEABLE  "not serviceable due to georestrictions"
  # which the BAP has nowhere to show. The passenger just sees no offers.
  #
  # Same rows, same coverage setting, copied across rather than re-imported so
  # the two sides cannot drift. Karnataka is left in place: it restricts
  # nothing once the merchant no longer references it.
  $PG -q -v ON_ERROR_STOP=1 -c "
    INSERT INTO atlas_driver_offer_bpp.geometry (id, region, geom)
    SELECT id, region, geom FROM atlas_app.geometry
     WHERE region IN ('Algeria', 'Algiers', 'Oran', 'Annaba')
    ON CONFLICT (id) DO NOTHING;
    UPDATE atlas_driver_offer_bpp.merchant
       SET origin_restriction = $regions, destination_restriction = $regions;" >/dev/null \
    || die "could not apply coverage to the driver side"

  # The merchant row (which carries the restriction) is cached in Redis, so the
  # API would otherwise keep serving the previous service areas. Both apps cache
  # it, so both have to be told.
  docker exec ny-redis redis-cli FLUSHALL >/dev/null
  docker restart ny-driver >/dev/null 2>&1 || true

  place_drivers_in_algiers

  # Display only -- `|| true` because an empty result makes grep exit 1, and
  # under `set -o pipefail` that would abort the deployment over a status line.
  $PG -t -c "SELECT '  serving: ' || array_to_string(origin_restriction, ', ')
               FROM atlas_app.merchant;" | sed 's/^ */  /' | grep -v '^ *$' || true
  $PG -t -c "SELECT region || ' (' || ST_NPoints(geom) || ' pts)'
               FROM atlas_app.geometry
              WHERE region IN ('Algeria','Algiers','Oran','Annaba') ORDER BY region;" \
    | sed 's/^ */    /' | grep -v '^ *$' || true

  export_geojson
}

# Maps. Ride search cannot work without these, and on a fresh machine none of
# them were being started: the stack was only ever complete because a laptop had
# already run `docker compose up -d osrm` etc. by hand. That made verify_connector
# below fail on a clean deployment with "ride search returned no searchId", which
# reads like a BECKN problem and is not one.
#
# Split of responsibilities (see osrm-config.sql for the long version):
#   get_distances / snap_to_road   OSRM directly
#   get_routes                     "Google" -> maps-shim -> OSRM
#   place names / autocomplete     "Google" -> maps-shim -> mock-google
start_maps() {
  log "Starting the maps services"

  # ── SKIP_OSRM=1: the routing graph is not there, and that is on purpose ────
  # Preparing it downloads a 285 MB extract and preprocesses it: minutes and
  # gigabytes, reasonable on a laptop once, absurd on a CI runner that throws
  # the machine away afterwards.
  #
  # What is lost is REAL distances, not the flow. With `seed_maps` skipped too,
  # Maps_Google stays pointed at mock-google exactly as upstream seeds it, and
  # a search still goes rider -> gateway -> registry -> driver-app and comes
  # back with a price. That chain is what a regression test is for; the fixture
  # distance behind it is the one thing OSRM would make real.
  #
  # WRONG, measured 2026-10-06: the paragraph above is the theory the CI job
  # ran on for 19 red runs. The mock-google in the image (upstream 03a7531)
  # has no /directions/json -- it answers 404 and the rider fails the search
  # with E500 GOOGLE_MAPS_API_ERROR. Without OSRM nothing can be priced, so
  # verify_connector is skipped under SKIP_OSRM=1 rather than failing.
  if [ "${SKIP_OSRM:-0}" = "1" ]; then
    docker compose up -d mock-google maps-shim
    ok "mock-google, maps-shim (SKIP_OSRM=1: no routing graph, no tiles, NO PRICES)"
    return
  fi

  # osrm-routed exits immediately if the graph is not there, and the container
  # then restart-loops. Say so here rather than let it surface 60s later as a
  # ride search with no searchId.
  docker volume inspect ny-osrm-data >/dev/null 2>&1 \
    || die "the ny-osrm-data volume does not exist -- run ./osrm-prepare.sh first"
  docker run --rm -v ny-osrm-data:/data alpine:latest \
    test -f /data/algeria-latest.osrm.mldgr >/dev/null 2>&1 \
    || die "the OSRM routing graph is not built -- run ./osrm-prepare.sh first"

  docker compose up -d mock-google osrm osrm-proxy maps-shim
  ok "mock-google, osrm, osrm-proxy, maps-shim"

  # Tiles are for the mobile app, not the API, so a missing tileset is a warning
  # rather than a failure -- ride search works fine without them.
  if docker volume inspect ny-tiles-data >/dev/null 2>&1 &&
     docker run --rm -v ny-tiles-data:/data alpine:latest \
       test -f /data/algeria.mbtiles >/dev/null 2>&1; then
    docker compose up -d tiles
    ok "tiles"
  else
    ok "tiles skipped (run ./tiles-prepare.sh to build them)"
  fi

  # OSRM loads the graph lazily; give it a moment before anything routes through it.
  local i
  for i in $(seq 1 30); do
    curl -sf --max-time 3 "http://localhost:5001/route/v1/driving/3.0588,36.7538;3.1836,36.7169?overview=false" \
      >/dev/null 2>&1 && { ok "OSRM answering on :5001"; return; }
    sleep 2
  done
  echo "--- osrm logs ---"; docker logs --tail 15 ny-osrm 2>&1
  die "OSRM did not answer a route request"
}

seed_maps() {
  # Must run before osrm-config.sql: that file does
  # `UPDATE merchant_service_config ... WHERE service_name = 'Maps_Google'`,
  # which silently rewrites two rows instead of one while the duplicates exist.
  # It is also what makes booking possible at all -- see the file's own notes.
  log "Removing duplicate seed rows (and constraining them out)"
  docker cp db/dedupe-seed.sql ny-postgres:/tmp/dedupe-seed.sql
  $PG -q -v ON_ERROR_STOP=1 -f /tmp/dedupe-seed.sql >/dev/null \
    || die "could not apply dedupe-seed.sql"
  $PG -t -c "SELECT '  fare policies: ' || count(*) || ' (expected 8: 2 merchants x 4 variants)'
               FROM atlas_driver_offer_bpp.fare_policy;" \
    | grep -v '^ *$' | sed 's/^ *//' || true

  log "Pointing the backend at OSRM"
  # Must run after both apps have migrated: merchant_service_usage_config and
  # merchant_service_config are created by their migrations.
  docker cp db/osrm-config.sql ny-postgres:/tmp/osrm-config.sql
  $PG -q -v ON_ERROR_STOP=1 -f /tmp/osrm-config.sql >/dev/null \
    || die "could not apply osrm-config.sql"

  # Upstream's migrations name a WhatsApp provider that Mova does not use.
  # Before two_countries, which copies this row for the second merchant.
  docker cp db/whatsapp-provider.sql ny-postgres:/tmp/whatsapp-provider.sql
  $PG -q -v ON_ERROR_STOP=1 -f /tmp/whatsapp-provider.sql >/dev/null \
    || die "could not apply whatsapp-provider.sql"

  # Nor the other outside services upstream configures. docs/outgoing.md.
  docker cp db/unused-services.sql ny-postgres:/tmp/unused-services.sql
  $PG -q -v ON_ERROR_STOP=1 -f /tmp/unused-services.sql >/dev/null \
    || die "could not apply unused-services.sql"

  # Both apps cache merchant config in Redis, so without this they keep calling
  # whatever the previous configuration said -- mock-google, which has no
  # /directions/json and therefore no routes.
  docker exec ny-redis redis-cli FLUSHALL >/dev/null
  docker restart ny-rider ny-driver >/dev/null 2>&1 || true

  $PG -t -c "SELECT '  rider  get_distances=' || get_distances
                 || '  get_routes=' || get_routes
                 || '  snap_to_road=' || snap_to_road
               FROM atlas_app.merchant_service_usage_config;" \
    | grep -v '^ *$' | sed 's/^ *//' || true
  $PG -t -c "SELECT '  googleMapsUrl=' || (config_json ->> 'googleMapsUrl')
               FROM atlas_app.merchant_service_config
              WHERE service_name = 'Maps_Google';" \
    | grep -v '^ *$' | sed 's/^ *//' || true
}

# The seeded test drivers sit in Kochi, India. A search from Algiers therefore
# finds nobody, and "nobody nearby" is indistinguishable from "the connector is
# broken" at the API: both give you a route and no price.
#
# THIS WEARS OFF. Nothing keeps these positions current -- a real driver app
# would be sending them continuously, and there isn't one. Once the timestamps
# fall outside the freshness window the pool is empty again and ride search goes
# back to returning zero estimates, with no error anywhere to say why. It took
# two days on the deployed stack and looked exactly like a regression.
#
# So run `./setup.sh drivers` before any demo or test session. It is idempotent
# and takes a second.
place_drivers_in_algiers() {
  log "Placing the test drivers in Algiers"

  # THE COLUMN THAT MATTERS IS `point`, NOT lat/lon.
  #
  # driver_location carries lat, lon AND a PostGIS `point`. The driver-pool
  # query does its distance test on `point`; lat/lon are carried along for
  # display. Updating only lat/lon looks completely correct in psql and changes
  # nothing at all -- the pool stays empty and the search still returns no
  # price. Cost an hour.
  #
  # coordinates_calculated_at matters too: a driver whose position is older than
  # the freshness window is skipped.
  #
  # Spread is +/-0.005 degrees, roughly +/-550 m. transporter_config here is
  # min_radius 700 / max_radius 1500, so anything wider simply falls outside the
  # search and the pool is empty again.
  $PG -q -v ON_ERROR_STOP=1 -c "
    UPDATE atlas_driver_offer_bpp.driver_location dl
       SET lat = 36.7538 + (random() - 0.5) * 0.01,
           lon = 3.0588  + (random() - 0.5) * 0.01,
           coordinates_calculated_at = now(),
           updated_at = now()
      FROM atlas_driver_offer_bpp.person p
     WHERE p.id = dl.driver_id
       AND p.merchant_id = 'favorit0-0000-0000-0000-00000favorit';

    UPDATE atlas_driver_offer_bpp.driver_location
       SET point = ST_SetSRID(ST_Point(lon, lat), 4326)
     WHERE lat BETWEEN 36.7 AND 36.8;

    UPDATE atlas_driver_offer_bpp.driver_information di
       SET active = true, on_ride = false
      FROM atlas_driver_offer_bpp.person p
     WHERE p.id = di.driver_id
       AND p.merchant_id = 'favorit0-0000-0000-0000-00000favorit';" >/dev/null \
    || die "could not place the drivers"

  $PG -t -c "
    SELECT '  ' || v.variant || '  ' || round(ST_Distance(
             dl.point::geography,
             ST_SetSRID(ST_Point(3.0588, 36.7538), 4326)::geography)::numeric)
             || ' m from Algiers centre'
      FROM atlas_driver_offer_bpp.driver_location dl
      JOIN atlas_driver_offer_bpp.vehicle v ON v.driver_id = dl.driver_id
      JOIN atlas_driver_offer_bpp.driver_information di ON di.driver_id = dl.driver_id
     WHERE di.active AND dl.lat BETWEEN 36.7 AND 36.8
     ORDER BY 1;" | grep -v '^ *$' | sed 's/^ *//' || true
}

# The end-to-end check that actually matters: an Algerian number asks for a
# ride and gets a price back. That single assertion covers the whole chain --
# the +213 patch, OSRM routing, the gateway, the registry, the driver-side
# geofences and the driver pool. Every one of those failed at some point while
# this was being built, and all but the first are invisible from the passenger
# side: you get a route and no price, whichever link is broken.
verify_connector() {
  if [ "${SKIP_OSRM:-0}" = "1" ]; then
    printf '\n\033[1;33m    ride search NOT checked: SKIP_OSRM=1 means no routes, so no price\033[0m\n'
    return
  fi
  log "Verifying the BAP <-> BPP chain (search must come back with a price)"
  local base="http://localhost:8014" auth authid token sid res n

  auth=$(curl -s --max-time 20 -X POST "$base/v2/auth" \
    -H 'content-type: application/json' \
    -d '{"mobileCountryCode":"+213","mobileNumber":"0550123456","merchantId":"YATRI"}')
  authid=$(printf '%s' "$auth" | sed -nE 's/.*"authId":"([^"]+)".*/\1/p')
  [ -n "$authid" ] || die "+213 login rejected -- is this the patched rider-app-exe? $auth"
  ok "POST /v2/auth                  200  (+213 accepted)"

  token=$(curl -s --max-time 20 -X POST "$base/v2/auth/$authid/verify" \
    -H 'content-type: application/json' -d '{"otp":"7891","deviceToken":"setup-check"}' \
    | sed -nE 's/.*"token":"([^"]+)".*/\1/p')
  [ -n "$token" ] || die "OTP verification failed"

  sid=$(curl -s --max-time 40 -X POST "$base/v2/rideSearch" \
    -H 'content-type: application/json' -H "token: $token" \
    -d '{"fareProductType":"ONE_WAY","contents":{"origin":{"address":{"area":"pickup","city":"Algiers","country":"Algeria","state":"Alger","building":"1","areaCode":"16000","street":"-","door":"1"},"gps":{"lat":36.7538,"lon":3.0588}},"destination":{"address":{"area":"destination","city":"Algiers","country":"Algeria","state":"Alger","building":"1","areaCode":"16000","street":"-","door":"1"},"gps":{"lat":36.7169,"lon":3.1836}}}}' \
    | sed -nE 's/.*"searchId":"([^"]+)".*/\1/p')
  [ -n "$sid" ] || die "ride search returned no searchId"
  ok "POST /v2/rideSearch            200  searchId=$sid"

  # The offer arrives asynchronously: rider -> gateway -> driver-app -> on_search
  # -> gateway -> rider. A few seconds is normal.
  local i
  for i in $(seq 1 12); do
    sleep 5
    res=$(curl -s --max-time 20 "$base/v2/rideSearch/$sid/results" -H "token: $token")
    # The estimate id is "id" inside "estimates" -- there is no "estimateId"
    # field. Grepping for one silently reports success as failure.
    # `|| true`: under pipefail a grep that finds nothing YET fails the
    # assignment, and set -e then ends the script without a word -- which is
    # what the CI saw on 2026-10-06, the first run that got this far.
    n=$(printf '%s' "$res" | grep -o '"estimatedFare"' | wc -l || true)
    if [ "$n" -gt 0 ]; then
      ok "GET  /v2/rideSearch/{}/results 200  $n estimate(s) after $((i * 5))s"
      printf '%s' "$res" \
        | grep -o '"vehicleVariant":"[A-Z_]*"\|"estimatedTotalFare":[0-9]*' \
        | paste - - 2>/dev/null | sed 's/^/    /' | head -6 || true
      return
    fi
  done

  echo "--- gateway ---";    docker logs --tail 15 ny-beckn-gateway 2>&1 | tail -5
  echo "--- driver-app ---"; docker logs --tail 40 ny-driver 2>&1 | grep -o 'driver pool \[\]' | tail -1 || true
  echo "    (it writes its warnings and errors only; for the rest: docs/logs.md)"
  die "search returned a route but no price after 60s.

The usual causes, in the order they bit us:
  * driver-app says RIDE_NOT_SERVICEABLE -> atlas_driver_offer_bpp geofences
  * 'driver pool []'                     -> driver_location.point (not lat/lon!)
                                            or drivers outside max_radius (1500 m)
  * gateway cannot reach the BPP         -> atlas_registry.subscriber URL"
}

# ── The live layout, on a stack built from this repository (2026-10-08) ─────
# Until today CI priced one ride in Algiers with upstream's single seed
# merchant -- not how the server is laid out since 2026-09-13. This applies the
# SAME files the server was given (db/mauritania-geofences.sql,
# db/two-countries-merchants.sql, both tariffs through apply-tariff.sh), so a
# mistake in any of them goes red here before a release, not in a passenger's
# hand. Only two things are CI's own, both because a dev stack lacks what the
# live one had: the driver side's copy of the Mauritanian service area (the
# live box got it during the 3 September switch), and drivers for the Algerian
# merchant (the file moves the live pilot's +213 drivers; CI's are upstream's
# seed drivers, so every other one is moved instead).
DZ_MERCHANT=algeria0-0000-0000-0000-00000algeria
MR_MERCHANT=favorit0-0000-0000-0000-00000favorit
two_countries() {
  log "The live layout: two driver merchants, two tariffs, two service areas"
  docker cp db/mauritania-geofences.sql ny-postgres:/tmp/mauritania-geofences.sql
  $PG -q -v ON_ERROR_STOP=1 -f /tmp/mauritania-geofences.sql >/dev/null \
    || die "could not apply mauritania-geofences.sql"
  $PG -q -v ON_ERROR_STOP=1 -c "
    INSERT INTO atlas_driver_offer_bpp.geometry (id, region, geom)
    SELECT id, region, geom FROM atlas_app.geometry WHERE region IN ('Mauritania', 'Algeria')
    ON CONFLICT (id) DO NOTHING;" >/dev/null || die "could not copy the service areas to the driver side"
  ok "service areas: Mauritania and Algeria, on both sides"

  docker cp db/two-countries-merchants.sql ny-postgres:/tmp/two-countries.sql
  $PG -q -v ON_ERROR_STOP=1 -f /tmp/two-countries.sql >/dev/null \
    || die "two-countries-merchants.sql failed"
  ok "two-countries-merchants.sql"

  # CI's stand-in for the live pilot's +213 drivers: every other seed driver
  # with a car, moved the way the file moves them (person and vehicle).
  $PG -q -v ON_ERROR_STOP=1 -c "
    WITH half AS (
      SELECT p.id FROM (SELECT p.id, row_number() OVER (ORDER BY p.id) AS n
                          FROM atlas_driver_offer_bpp.person p
                          JOIN atlas_driver_offer_bpp.vehicle v ON v.driver_id = p.id
                         WHERE p.role = 'DRIVER' AND p.merchant_id = '$MR_MERCHANT') p
       WHERE n % 2 = 0)
    , v AS (UPDATE atlas_driver_offer_bpp.vehicle SET merchant_id = '$DZ_MERCHANT'
             WHERE driver_id IN (SELECT id FROM half) RETURNING 1)
    UPDATE atlas_driver_offer_bpp.person SET merchant_id = '$DZ_MERCHANT'
     WHERE id IN (SELECT id FROM half);" >/dev/null || die "could not give the Algerian merchant drivers"

  bash ./apply-tariff.sh ./db/algeria-tariff.sql    >/dev/null || die "algeria-tariff.sql failed"
  bash ./apply-tariff.sh ./db/mauritania-tariff.sql >/dev/null || die "mauritania-tariff.sql failed"
  ok "both tariffs"

  $PG -t -c "SELECT '  ' || m.short_id || ': ' || array_to_string(m.origin_restriction, ',')
                 || ', drivers ' || (SELECT count(*) FROM atlas_driver_offer_bpp.person p
                                      WHERE p.merchant_id = m.id AND p.role = 'DRIVER')
                 || ', fare rows ' || (SELECT count(*) FROM atlas_driver_offer_bpp.fare_policy f
                                        WHERE f.merchant_id = m.id)
               FROM atlas_driver_offer_bpp.merchant m
              WHERE m.id IN ('$DZ_MERCHANT', '$MR_MERCHANT') ORDER BY 1;" | grep -v '^ *$' || true

  # The merchant rows, their config and the registry are all cached.
  docker exec ny-redis redis-cli FLUSHALL >/dev/null
  docker restart ny-rider ny-driver ny-beckn-gateway >/dev/null
  wait_for_api
  wait_for_driver_api
  place_drivers_two_countries
}

# Each merchant's drivers beside its own test pickup (+/-550 m: the seed's
# max_radius is 1500 m), fresh, active, free.
place_drivers_two_countries() {
  log "Placing each country's drivers at its own pickup"
  local m lat lon
  for m in "$DZ_MERCHANT 36.7538 3.0588" "$MR_MERCHANT 18.0858 -15.9582"; do
    set -- $m
    $PG -q -v ON_ERROR_STOP=1 -c "
      UPDATE atlas_driver_offer_bpp.driver_location dl
         SET lat = $2 + (random() - 0.5) * 0.01, lon = $3 + (random() - 0.5) * 0.01,
             coordinates_calculated_at = now(), updated_at = now()
        FROM atlas_driver_offer_bpp.person p
       WHERE p.id = dl.driver_id AND p.merchant_id = '$1';
      UPDATE atlas_driver_offer_bpp.driver_location dl
         SET point = ST_SetSRID(ST_Point(dl.lon, dl.lat), 4326)
        FROM atlas_driver_offer_bpp.person p
       WHERE p.id = dl.driver_id AND p.merchant_id = '$1';
      UPDATE atlas_driver_offer_bpp.driver_information di
         SET active = true, on_ride = false
        FROM atlas_driver_offer_bpp.person p
       WHERE p.id = di.driver_id AND p.merchant_id = '$1';" >/dev/null \
      || die "could not place the drivers of $1"
    ok "$1 drivers at $2, $3"
  done
}

# A priced ride in one country, answered by THAT country's merchant. The
# estimate row records the BPP it came from (provider_url ends in the merchant
# id), so "a price came back" cannot be satisfied by the wrong country.
#   price_in <+213|+222> <number> <lat lon from> <lat lon to> <merchant> <label>
price_in() {
  local cc="$1" num="$2" flat="$3" flon="$4" tlat="$5" tlon="$6" merchant="$7" label="$8"
  local base="http://localhost:8014" authid token sid i n row
  log "A ride in $label must be priced by $merchant"
  authid=$(curl -s --max-time 20 -X POST "$base/v2/auth" -H 'content-type: application/json' \
    -d "{\"mobileCountryCode\":\"$cc\",\"mobileNumber\":\"$num\",\"merchantId\":\"YATRI\"}" \
    | sed -nE 's/.*"authId":"([^"]+)".*/\1/p')
  [ -n "$authid" ] || die "$label: $cc $num was not accepted for sign-in"
  token=$(curl -s --max-time 20 -X POST "$base/v2/auth/$authid/verify" -H 'content-type: application/json' \
    -d '{"otp":"7891","deviceToken":"setup-check"}' | sed -nE 's/.*"token":"([^"]+)".*/\1/p')
  [ -n "$token" ] || die "$label: OTP verification failed"
  ok "$cc signed in"
  local addr="\"area\":\"x\",\"city\":\"x\",\"country\":\"x\",\"state\":\"x\",\"building\":\"1\",\"areaCode\":\"0\",\"street\":\"-\",\"door\":\"1\""
  sid=$(curl -s --max-time 40 -X POST "$base/v2/rideSearch" -H 'content-type: application/json' -H "token: $token" \
    -d "{\"fareProductType\":\"ONE_WAY\",\"contents\":{\"origin\":{\"address\":{$addr},\"gps\":{\"lat\":$flat,\"lon\":$flon}},\"destination\":{\"address\":{$addr},\"gps\":{\"lat\":$tlat,\"lon\":$tlon}}}}" \
    | sed -nE 's/.*"searchId":"([^"]+)".*/\1/p')
  [ -n "$sid" ] || die "$label: ride search returned no searchId"
  for i in $(seq 1 12); do
    sleep 5
    n=$($PG -At -c "SELECT count(*) FROM atlas_app.estimate WHERE request_id = '$sid'" 2>/dev/null || echo 0)
    [ "${n:-0}" -gt 0 ] && break
  done
  [ "${n:-0}" -gt 0 ] || die "$label: a route but no price after 60 s"
  row=$($PG -At -F ' ' -c "
    SELECT count(*) FILTER (WHERE provider_url LIKE '%$merchant'),
           count(*) FILTER (WHERE provider_url NOT LIKE '%$merchant'),
           string_agg(DISTINCT provider_name, ', '),
           string_agg(vehicle_variant || ' ' || round(estimated_total_fare), ', ' ORDER BY vehicle_variant)
      FROM atlas_app.estimate WHERE request_id = '$sid'")
  set -- $row
  [ "$1" -gt 0 ] && [ "$2" = 0 ] \
    || die "$label: estimates from the wrong merchant ($row) -- expected only $merchant"
  shift 2
  ok "$label: $n estimate(s), every one from $merchant: $*"
}

# Export the service areas the *database* actually holds, so the map can never
# drift from what the API enforces. Regenerated on every run; not committed.
export_geojson() {
  # Export exactly the regions the merchant is allowed to serve, read back from
  # the merchant row itself. The map then cannot show a different coverage from
  # the one the API enforces.
  $PG -At -c "
    SELECT json_build_object(
             'type','FeatureCollection',
             'features', json_agg(json_build_object(
               'type','Feature',
               'properties', json_build_object('region', region),
               'geometry', ST_AsGeoJSON(geom)::json)))
      FROM atlas_app.geometry
     WHERE region = ANY (SELECT unnest(origin_restriction) FROM atlas_app.merchant);" \
    | tr -d '\r' > demo-map/site/areas.geojson
  [ -s demo-map/site/areas.geojson ] || die "failed to export demo-map/site/areas.geojson"
  ok "map data exported ($(wc -c < demo-map/site/areas.geojson) bytes)"
}

show_db_state() {
  # The merchant (YATRI) comes from rider-app-seed.sql: it seeds an
  # `organization` row, which migration 1014 (transform-org-to-whitelisted-provider)
  # converts into `merchant`. No separate merchant seed is needed.
  #
  # local-testing-data/rider-app.sql is deliberately NOT applied: it targets the
  # pre-migration schema (INSERT INTO atlas_app.organization, person.full_name)
  # and errors out against the migrated tables. It isn't needed either — the
  # OTP login flow creates the rider row on first sign-in.
  log "Database state"
  $PG -t -c "SELECT 'rider  tables=' || (SELECT count(*) FROM information_schema.tables
                                         WHERE table_schema='atlas_app')
                 || '  merchant='    || (SELECT count(*) FROM atlas_app.merchant)
                 || '  person='      || (SELECT count(*) FROM atlas_app.person);" \
    | tr -d ' \r' | grep -v '^$' | sed 's/^/    /' || true
  $PG -t -c "SELECT 'driver tables=' || (SELECT count(*) FROM information_schema.tables
                                         WHERE table_schema='atlas_driver_offer_bpp')
                 || '  merchant='    || (SELECT count(*) FROM atlas_driver_offer_bpp.merchant)
                 || '  drivers='     || (SELECT count(*) FROM atlas_driver_offer_bpp.person WHERE role='DRIVER');" \
    | tr -d ' \r' | grep -v '^$' | sed 's/^/    /' || true
}

wait_for_api() {
  log "Waiting for rider-app on :8014"
  for _ in $(seq 1 60); do
    code=$(curl -s -o /dev/null -w '%{http_code}' --max-time 5 http://localhost:8014/openapi || true)
    [ "$code" = "200" ] && { ok "API is up"; return; }
    sleep 3
  done
  echo "--- rider-app logs ---"; docker logs ny-rider 2>&1 | tail -25
  die "rider-app did not come up"
}

wait_for_driver_api() {
  log "Waiting for driver-app on :8017"
  for _ in $(seq 1 60); do
    code=$(curl -s -o /dev/null -w '%{http_code}' --max-time 5 http://localhost:8017/openapi || true)
    [ "$code" = "200" ] && { ok "driver API is up"; return; }
    sleep 3
  done
  echo "--- driver-app logs ---"; docker logs ny-driver 2>&1 | tail -25
  die "driver-app did not come up"
}

verify() {
  log "Verifying the API end to end"
  local base="http://localhost:8014"

  # Status checks by http_code, not curl's exit status: /swagger is served with
  # Transfer-Encoding: chunked and Warp closes without a terminating chunk, so
  # curl reports exit 18 (partial transfer) even on a perfectly good 200.
  # `|| true` keeps set -e happy; the captured body is still the status code.
  local code
  code=$(curl -s -o /dev/null -w '%{http_code}' --max-time 15 "$base/swagger" 2>/dev/null) || true
  [ "$code" = "200" ] || die "/swagger not serving (HTTP ${code:-000})"
  ok "GET  /swagger                  200"
  code=$(curl -s -o /dev/null -w '%{http_code}' --max-time 15 "$base/openapi" 2>/dev/null) || true
  [ "$code" = "200" ] || die "/openapi not serving (HTTP ${code:-000})"
  ok "GET  /openapi                  200"

  # +213, not the +91 seeded test rider. rider-app-exe is patched to accept only
  # Algerian numbers, so +91 is now rejected at validation and this check failed
  # against a perfectly healthy stack. The seeded rider is unreachable by design
  # -- and unnecessary, because the OTP flow creates the person row on first
  # sign-in, which is exactly what this exercises.
  local auth authid token svc
  auth=$(curl -s --max-time 20 -X POST "$base/v2/auth" \
      -H 'content-type: application/json' \
      -H 'x-bundle-version: 1.0.1' -H 'x-client-version: 1.0.0' \
      -d '{"mobileCountryCode":"+213","mobileNumber":"0550123456","merchantId":"YATRI"}')
  authid=$(printf '%s' "$auth" | sed -nE 's/.*"authId":"([^"]+)".*/\1/p')
  [ -n "$authid" ] || die "login failed: $auth"
  ok "POST /v2/auth                  200  authId=$authid"

  token=$(curl -s --max-time 20 -X POST "$base/v2/auth/$authid/verify" \
      -H 'content-type: application/json' \
      -d '{"otp":"7891","deviceToken":"setup-check"}' \
      | sed -nE 's/.*"token":"([^"]+)".*/\1/p')
  [ -n "$token" ] || die "OTP verification failed"
  ok "POST /v2/auth/{id}/verify      200  token=$token"

  # Positive: Algiers city centre must be inside the service area under either
  # coverage setting.
  svc=$(curl -s --max-time 20 -X POST "$base/v2/serviceability/origin" \
      -H 'content-type: application/json' -H "token: $token" \
      -d '{"location":{"lat":36.7538,"lon":3.0588}}')
  printf '%s' "$svc" | grep -q '"serviceable":true' || die "Algiers should be serviceable: $svc"
  ok "POST /v2/serviceability/origin 200  Algiers      serviceable=true"

  # Coverage-dependent: Constantine is in Algeria but is not one of the three
  # cities, so it distinguishes the two settings rather than just passing.
  svc=$(curl -s --max-time 20 -X POST "$base/v2/serviceability/origin" \
      -H 'content-type: application/json' -H "token: $token" \
      -d '{"location":{"lat":36.3650,"lon":6.6147}}')
  if [ "$COVERAGE" = "nationwide" ]; then
    printf '%s' "$svc" | grep -q '"serviceable":true' \
      || die "nationwide: Constantine should be serviceable: $svc"
    ok "POST /v2/serviceability/origin 200  Constantine  serviceable=true"
  else
    printf '%s' "$svc" | grep -q '"serviceable":false' \
      || die "cities: Constantine should NOT be serviceable: $svc"
    ok "POST /v2/serviceability/origin 200  Constantine  serviceable=false"
  fi

  # Negative: a neighbouring country must be refused even nationwide. This is
  # what makes 'nationwide' meaningfully different from 'no geofence at all'.
  svc=$(curl -s --max-time 20 -X POST "$base/v2/serviceability/origin" \
      -H 'content-type: application/json' -H "token: $token" \
      -d '{"location":{"lat":36.8065,"lon":10.1815}}')
  printf '%s' "$svc" | grep -q '"serviceable":false' || die "Tunis should NOT be serviceable: $svc"
  ok "POST /v2/serviceability/origin 200  Tunis (TN)   serviceable=false"

  # Negative: proves the Algeria swap actually replaced the Indian service
  # areas rather than just adding to them. Without this, an always-true
  # serviceability endpoint would pass the check above.
  svc=$(curl -s --max-time 20 -X POST "$base/v2/serviceability/origin" \
      -H 'content-type: application/json' -H "token: $token" \
      -d '{"location":{"lat":12.9715987,"lon":77.5945627}}')
  printf '%s' "$svc" | grep -q '"serviceable":false' || die "Bangalore should NOT be serviceable: $svc"
  ok "POST /v2/serviceability/origin 200  Bangalore    serviceable=false"

  verify_driver

  printf '\n\033[1;32m*** Backend is fully operational ***\033[0m\n'
  printf '\033[1;36m    Service-area map: http://localhost:8025\033[0m\n\n'
}

verify_driver() {
  log "Verifying the driver side"
  local base="http://localhost:8017" code mid r authid token

  code=$(curl -s -o /dev/null -w '%{http_code}' --max-time 15 "$base/openapi" 2>/dev/null) || true
  [ "$code" = "200" ] || die "driver /openapi not serving (HTTP ${code:-000})"
  ok "GET  /openapi                  200"

  # Driver auth takes the merchant UUID, not the shortId the rider side uses.
  mid=$($PG -At -c "SELECT id FROM atlas_driver_offer_bpp.merchant WHERE short_id='NAMMA_YATRI_PARTNER';" \
        | tr -d ' \r')
  [ -n "$mid" ] || die "NAMMA_YATRI_PARTNER merchant missing — driver seed did not migrate"
  ok "merchant NAMMA_YATRI_PARTNER    $mid"

  # An unknown number is fine: auth calls createDriverWithDetails, so this
  # exercises registration and login in one go.
  # +213 here too: dynamic-offer-driver-app-exe carries the same patch.
  r=$(curl -s --max-time 20 -X POST "$base/ui/auth" -H 'content-type: application/json' \
        -d "{\"mobileNumber\":\"0551234567\",\"mobileCountryCode\":\"+213\",\"merchantId\":\"$mid\"}")
  authid=$(printf '%s' "$r" | sed -nE 's/.*"authId":"([^"]+)".*/\1/p')
  [ -n "$authid" ] || die "driver login failed: $r"
  ok "POST /ui/auth                  200  authId=$authid"

  token=$(curl -s --max-time 20 -X POST "$base/ui/auth/$authid/verify" \
        -H 'content-type: application/json' \
        -d '{"otp":"7891","deviceToken":"setup-check"}' \
        | sed -nE 's/.*"token":"([^"]+)".*/\1/p')
  [ -n "$token" ] || die "driver OTP verification failed"
  ok "POST /ui/auth/{id}/verify      200  token=$token"
}

# The engine reaches this machine and nothing else (docs/outgoing.md). On a
# server it is part of the installation: without it, setup stops here. A laptop
# or a CI runner has no root or no systemd, and says so.
close_engine() {
  log "The engine's firewall"
  if [ "$(id -u)" != 0 ] || [ ! -d "${SYSTEMD_DIR:-/run/systemd/system}" ]; then
    printf '\033[1;33m    NOT INSTALLED: this is not root on a systemd machine. On a server, run setup with sudo.\033[0m\n'
    return
  fi
  ./engine-outgoing.sh install || die "the engine's firewall is not proved on: read the BAD lines above, then ./engine-outgoing.sh install"
}

case "${1:-up}" in
  down)   docker compose down; exit 0 ;;
  clean)  docker compose down -v; rm -rf "$TREE_DIR"; exit 0 ;;
  verify) verify; exit 0 ;;
  price)  verify_connector; exit 0 ;;
  algeria) seed_algeria; verify; exit 0 ;;
  # Refresh the test drivers' positions. Needed before any demo: their locations
  # go stale on their own and the pool then finds nobody, which shows up as a
  # ride search with no estimates and no error. See place_drivers_in_algiers.
  drivers) place_drivers_in_algiers; exit 0 ;;
  # The live layout and a priced ride in each country, each from its own
  # merchant (2026-10-08). What the CI ride regression runs after `setup.sh`.
  two-countries) two_countries; exit 0 ;;
  # Fresh positions for both countries' drivers, each at its own pickup: the
  # dispatch ignores old ones (`drivers` places Algiers only).
  drivers-both) place_drivers_two_countries; exit 0 ;;
  price-both)
    price_in +213 0550123456 36.7538 3.0588 36.7169 3.1836 "$DZ_MERCHANT" Algiers
    price_in +222 22000001 18.0858 -15.9582 18.1030 -15.9500 "$MR_MERCHANT" Nouakchott
    exit 0 ;;
  # Clean up duplicate seed rows and add the constraints that keep them out.
  # Safe to re-run; needed on any stack seeded before this was added, where
  # booking fails at select with "Multiple results of Entity FarePolicyT".
  dedupe) docker cp db/dedupe-seed.sql ny-postgres:/tmp/dedupe-seed.sql
          $PG -v ON_ERROR_STOP=1 -f /tmp/dedupe-seed.sql
          docker exec ny-redis redis-cli FLUSHALL >/dev/null
          docker restart ny-driver >/dev/null
          exit 0 ;;
esac

preflight
fetch_tree

# Building compiles librdkafka from source and needs Docker Hub, so reuse the
# image once it exists. REBUILD=1 ./setup.sh forces a fresh build.
if [ "${REBUILD:-0}" = "1" ] || ! docker image inspect ny-rider:patched >/dev/null 2>&1; then
  log "Building patched rider-app image (compiles librdkafka, first run is slow)"
  docker compose build rider-app
else
  ok "patched rider-app image already built (REBUILD=1 to force)"
fi
log "Starting infrastructure"
docker compose up -d postgres redis kafka passetto-db passetto
# Early, so a missing routing graph fails here rather than 10 minutes later as a
# ride search that returns no price.
start_maps
wait_for_pg
seed_db
# Both services must be seeded before either starts: each applies its own
# migrations on startup, and the driver test data has to be in place first.
seed_driver_db
# Before the gateway starts: it resolves every BPP through the registry, and an
# empty registry means a search that reaches nobody.
seed_registry
log "Starting rider-app and driver-app (each applies its own migrations)"
docker compose up -d rider-app proxy map driver-app driver-proxy
log "Starting the BAP <-> BPP connector"
docker compose up -d mock-registry beckn-gateway
wait_for_api
wait_for_driver_api
# After both apps' migrations (the tables must exist), before anything searches.
seed_movin_columns
# Repoints both apps at OSRM and restarts them, so wait for them again.
if [ "${SKIP_OSRM:-0}" != "1" ]; then
  # Pointing the backend at a routing service that is not running turns every
  # search into a 500, which is worse than fixtures.
  seed_maps
  wait_for_api
  wait_for_driver_api
fi
seed_algeria
# seed_algeria restarts driver-app to drop its cached merchant row; without this
# verify_connector can fire its search before the BPP is listening again and
# blame the gateway for it.
wait_for_driver_api
# Before the checks, so that the search below is made with it on.
close_engine
verify
verify_connector
show_db_state
