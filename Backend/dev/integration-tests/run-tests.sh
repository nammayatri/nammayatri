#!/bin/bash
# Run NammaYatri integration tests against local dev environment
#
# Usage:
#   ./run-tests.sh                                    # Run all ride booking suites for all cities
#   ./run-tests.sh rides                              # Run all ride booking suites for all cities
#   ./run-tests.sh rides NY_Bangalore                 # Run ride suites for Bangalore only
#   ./run-tests.sh auto NY_Bangalore 01-AutoRideFlow     # Run specific suite
#   ./run-tests.sh auth NY_Bangalore                  # Run login / OTP suites for Bangalore
#   ./run-tests.sh shuttle NY_Bangalore               # Corporate shuttle: recurring trip lifecycle (rider + control centre)
#   ./run-tests.sh shuttle NY_Bangalore 02            # Routes, planned run, its full ride, every cancellation (02a-02d)
#   ./run-tests.sh shuttle NY_Bangalore 03            # Make a run with its driver and leave it live, to test by hand
#   ./run-tests.sh bus                               # Run all bus ticket booking suites for all cities
#   ./run-tests.sh bus FRFS_Chennai                   # Run bus suites for Chennai only
#   ./run-tests.sh metro                              # Run all metro ticket booking suites
#   ./run-tests.sh metro FRFS_Bangalore               # Run metro suites for Bangalore only
#   ./run-tests.sh subway                             # Run all subway ticket booking suites
#   ./run-tests.sh ophub                              # Run all operation hub suites
#   ./run-tests.sh ophub NY_Bangalore                 # Run operation hub suites for Bangalore
#   ./run-tests.sh --list                             # List available suites
#   ./run-tests.sh --check                            # Check for stuck entities

set -euo pipefail

# Parse flags (can appear anywhere in args)
VERBOSE=false
VERBOSE_PRETTY=false
DEBUG_MODE=false
DEBUG_ERRORS_ONLY=false
WAIT_READY=true
args=()
for arg in "$@"; do
    case "$arg" in
        --verbose|-v) VERBOSE=true ;;
        --verbose-pretty|-vp) VERBOSE=true; VERBOSE_PRETTY=true ;;
        -de) DEBUG_MODE=true; DEBUG_ERRORS_ONLY=true ;;
        -d) DEBUG_MODE=true ;;
        --no-wait-ready) WAIT_READY=false ;;
        *) args+=("$arg") ;;
    esac
done
set -- "${args[@]+"${args[@]}"}"

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
RIDE_DIR="$SCRIPT_DIR/collections/RideBookingFlow"
# Auto (01-03) and Taxi/Cab (04-06) suites were split out of RideBookingFlow into their own collections.
AUTO_RIDE_DIR="$SCRIPT_DIR/collections/AutoRideFlow"
TAXI_RIDE_DIR="$SCRIPT_DIR/collections/TaxiRideFlow"
ONLINE_DIR="$SCRIPT_DIR/collections/OnlineRideBookingFlow"
INTERNATIONAL_DIR="$SCRIPT_DIR/collections/InternationalRideBookingFlow"
ONLINE_OFFERS_DIR="$SCRIPT_DIR/collections/OnlineRideBookingOffers"
OFFLINE_OFFERS_DIR="$SCRIPT_DIR/collections/OfflineRideBookingOffers"
BUS_DIR="$SCRIPT_DIR/collections/BusTicketBookingFlow"
METRO_DIR="$SCRIPT_DIR/collections/MetroTicketBookingFlow"
SUBWAY_DIR="$SCRIPT_DIR/collections/SubwayTicketBookingFlow"
SCHEDULER_DIR="$SCRIPT_DIR/collections/SchedulerFlow"
# EasyBookingRideFlow had no command, so CI couldn't run it; added `easy`.
EASY_BOOKING_DIR="$SCRIPT_DIR/collections/EasyBookingRideFlow"
NUDGE_DIR="$SCRIPT_DIR/collections/NudgeRideFlow"
STCL_DIR="$SCRIPT_DIR/collections/StclMembershipFlow"
INTERCITY_DIR="$SCRIPT_DIR/collections/IntercityRideFlow"
RENTAL_DIR="$SCRIPT_DIR/collections/RentalRideFlow"
SCHEDULED_DIR="$SCRIPT_DIR/collections/ScheduledBookingFlow"
FLEET_DIR="$SCRIPT_DIR/collections/FleetManagementFlow"
INTL_ONBOARDING_DIR="$SCRIPT_DIR/collections/InternationalOnboardingFlow"
# Rider wallet: dues after a declined capture (Helsinki) and the booking deposit on a scheduled rental (Bangalore).
RIDER_PAYMENT_DIR="$SCRIPT_DIR/collections/RiderPaymentFlow"
REFUND_REQUEST_DIR="$SCRIPT_DIR/collections/RefundRequestFlow"
BOOKING_DEPOSIT_DIR="$SCRIPT_DIR/collections/BookingDepositFlow"
PREF_LOCK_DIR="$SCRIPT_DIR/collections/DriverPreferenceLockFlow"
SMS_DIR="$SCRIPT_DIR/collections/KaleyraSmsFlow"
OPHUB_DIR="$SCRIPT_DIR/collections/OperationHubFlow"
# Login / OTP rules (e.g. SMS OTP country restriction).
AUTH_DIR="$SCRIPT_DIR/collections/AuthFlow"
# Corporate shuttle: a rider's recurring trip from request to approval, changes and pauses, and the company's plans.
SHUTTLE_DIR="$SCRIPT_DIR/collections/CorporateShuttleFlow"
AIRPORT_DIR="$SCRIPT_DIR/collections/AirportTaxiFlow"
TOLL_CONFIG_DIR="$SCRIPT_DIR/collections/TollConfigFlow"
TOLL_RIDE_DIR="$SCRIPT_DIR/collections/TollRideFlow"
DRIVER_IMAGE_DIR="$SCRIPT_DIR/collections/DriverImageFlow"
PAN_HARD_CHECK_DIR="$SCRIPT_DIR/collections/PanHardCheckFlow"
REWARDS_DIR="$SCRIPT_DIR/collections/RewardsFlow"
INCENTIVE_DIR="$SCRIPT_DIR/collections/IncentiveJourneyFlow"
PANGST_DIR="$SCRIPT_DIR/collections/PanGstCrossCheckFlow"
FACEMATCH_DIR="$SCRIPT_DIR/collections/FaceMatchOnboardingFlow"
GOHOME_DIR="$SCRIPT_DIR/collections/GoHomeSpecialLocationFlow"
PHONE_CONSENT_DIR="$SCRIPT_DIR/collections/PhoneShareConsentFlow"
EVENT_TRACKING_DIR="$SCRIPT_DIR/collections/EventTrackingFlow"
REPORTS_DIR="$SCRIPT_DIR/reports"
TEST_LOGS_DIR="$SCRIPT_DIR/data/test-logs"
DEBUG_RUNNER="$SCRIPT_DIR/debug-runner.py"

DB_HOST="localhost"
DB_PORT="5434"
DB_NAME="atlas_dev"
DB_USER_SUPER="atlas_superuser"

# City environments for ride booking
RIDE_ENVS=("NY_Bangalore" "YS_Kolkata" "NY_Chennai" "BT_Delhi")

# Cities that support Cab (TAXI/SEDAN) fare products
# Bangalore cab flows (TaxiRideFlow 04-06) verified working, so it is no longer skipped
CAB_CITIES=("NY_Bangalore" "YS_Kolkata" "NY_Chennai" "BT_Delhi")

# ── Utilities ──

# Local FCM: the synced service accounts can't mint a Google token, so pushes never left the apps and
# never reached the mock FCM (mock-server /fcm). The FCM client reads a cached token from Redis before it
# touches the service account, so cache a long-lived mock token under every configured fcmTokenKeyPrefix.
# Pushes then go to fcmUrl, i.e. the mock. Every place an app reads its FCM config is covered:
#   driver: transporter_config (most pushes), merchant_service_config Notification_FCM (overlays and
#           ride requests, via runWithServiceConfigForProviders) and merchant_client_config (per app package);
#   rider:  merchant_service_config Notification_FCM.
# The prefixes are read with python3 + psycopg2, which the nix backend shell provides (it has no psql).
# Never fails the run, but says what went wrong: tests that read the mock FCM fail without these keys.
seed_mock_fcm_tokens() {
    local token='{"access_token":"mock-google-oauth-token","expires_in":4102444800,"token_type":"Bearer"}'
    local rows
    # One "<redis key prefix> <fcmTokenKeyPrefix>" line per configured prefix.
    if ! rows=$(DB_HOST="$DB_HOST" DB_PORT="$DB_PORT" DB_USER="$DB_USER_SUPER" DB_NAME="$DB_NAME" python3 -I - 2>&1 <<'PY'
import os, psycopg2
sources = {
    "dynamic-offer-driver-app": [
        "select fcm_token_key_prefix from atlas_driver_offer_bpp.transporter_config",
        "select config_json::jsonb->>'fcmTokenKeyPrefix' from atlas_driver_offer_bpp.merchant_service_config where service_name = 'Notification_FCM'",
        "select config_json::jsonb->>'fcmTokenKeyPrefix' from atlas_driver_offer_bpp.merchant_client_config where service_name = 'ClientFCMService'",
    ],
    "app-backend": [
        "select config_json::jsonb->>'fcmTokenKeyPrefix' from atlas_app.merchant_service_config where service_name = 'Notification_FCM'",
    ],
}
conn = psycopg2.connect(host=os.environ["DB_HOST"], port=os.environ["DB_PORT"],
                        user=os.environ["DB_USER"], dbname=os.environ["DB_NAME"])
with conn, conn.cursor() as cur:
    for app, queries in sources.items():
        prefixes = set()
        for q in queries:
            cur.execute(q)
            prefixes.update(p for (p,) in cur.fetchall() if p)
        for p in sorted(prefixes):
            print(app, p)
PY
    ); then
        echo "WARNING: mock FCM tokens not seeded: reading fcmTokenKeyPrefix failed: $(echo "$rows" | tail -1)"
        return 0
    fi
    local seeded=0 app pre out
    while read -r app pre; do
        [ -n "$pre" ] || continue
        if out=$(redis-cli -c -p 30001 SET "${app}:${pre}:mobility:fcm_token" "$token" 2>&1) && [ "$out" = "OK" ]; then
            seeded=$((seeded + 1))
        else
            echo "WARNING: mock FCM token not seeded for ${app} prefix ${pre}: redis-cli said: $out"
        fi
    done <<< "$rows"
    if [ "$seeded" -gt 0 ]; then
        echo "Seeded $seeded mock FCM token(s)"
    else
        echo "WARNING: no mock FCM token seeded (no fcmTokenKeyPrefix in the FCM configs?)"
    fi
}

flush_redis() {
    redis-cli -p 6379 FLUSHALL > /dev/null 2>&1 || true
    for port in 30001 30002 30003 30004 30005 30006; do
        redis-cli -p $port FLUSHALL > /dev/null 2>&1 || true
    done
    # Recreate Redis stream consumer groups destroyed by FLUSHALL
    # Keys include the hedis prefix used by each app's withNonCriticalCrossAppRedis
    redis-cli -p 30001 -c XGROUP CREATE Available_Jobs myGroup 0 MKSTREAM > /dev/null 2>&1 || true
    redis-cli -p 30001 -c XGROUP CREATE Available_Jobs_Rider myGroup_Rider 0 MKSTREAM > /dev/null 2>&1 || true
    redis-cli -p 30001 -c XGROUP CREATE Available_Chakras myGroup_Chakras 0 MKSTREAM > /dev/null 2>&1 || true
    redis-cli -p 30001 -c XGROUP CREATE "ab:n_c:Available_Jobs_Rider" myGroup_Rider 0 MKSTREAM > /dev/null 2>&1 || true
    seed_mock_fcm_tokens
}

# Each collection starts with fresh dashboard API rate-limit counters
# (dashboard:apiRateLimit:<personId>, dashboardApiRateLimitOptions = 300 per 60 s).
# Without this, the calls of earlier collections by the same operator add up,
# and a later collection gets 429 HITS_LIMIT_EXCEED.
reset_dashboard_rate_limits() {
    for port in 6379 30001 30002 30003 30004 30005 30006; do
        redis-cli -p $port --scan --pattern '*dashboard:apiRateLimit:*' 2>/dev/null \
            | while read -r key; do redis-cli -c -p $port DEL "$key" > /dev/null 2>&1 || true; done
    done
}

check_stuck_entities() {
    echo "Checking for stuck entities..."
    local stuck
    stuck=$(psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" -tAc \
        "SELECT COUNT(*) FROM atlas_driver_offer_bpp.booking WHERE status NOT IN ('COMPLETED', 'CANCELLED');" 2>/dev/null || echo "0")
    if [ "$stuck" != "0" ] && [ -n "$stuck" ]; then
        echo "  WARNING: $stuck stuck bookings"
    else
        echo "  OK — no stuck entities"
    fi
}

enable_all_drivers() {
    psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" -tAc \
        "UPDATE atlas_driver_offer_bpp.driver_information SET enabled = true, verified = true WHERE enabled = false OR verified = false;" 2>/dev/null || true
}

OPHUB_SETUP_SQL="$SCRIPT_DIR/collections/OperationHubFlow/setup-local-operation-hub.sql"
OPHUB_CHALLAN_SETUP_SQL="$SCRIPT_DIR/collections/OperationHubFlow/setup-challan-search-test.sql"
TOLL_SETUP_SQL="$SCRIPT_DIR/../local-testing-data/toll-dashboard-access.sql"
PROVIDER_DASHBOARD_SEED_SQL="$SCRIPT_DIR/../local-testing-data/dashboard.sql"
# Generated by NammaDSL — capability_endpoint + local role_capability for IncentiveJourney peer APIs.
INCENTIVE_CAPABILITY_SQL="$SCRIPT_DIR/../migrations-read-only/dashboard/API_IncentiveJourney_IncentiveJourney.sql"
INCENTIVE_LOCAL_ACCESS_SQL="$SCRIPT_DIR/../migrations-read-only/dashboard/Local_API_IncentiveJourney_IncentiveJourney.sql"
FACEMATCH_SETUP_SQL="$SCRIPT_DIR/../local-testing-data/facematch-config.sql"

seed_ophub() {
    echo "Seeding operation hub + challan search config..."
    for sql in "$OPHUB_SETUP_SQL" "$OPHUB_CHALLAN_SETUP_SQL"; do
        if [ ! -f "$sql" ]; then
            echo "WARNING: Setup SQL not found: $sql"
            continue
        fi
        if ! psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" \
            -v ON_ERROR_STOP=1 -f "$sql" > /dev/null 2>&1; then
            echo "WARNING: Seed failed: $sql (postgres on $DB_HOST:$DB_PORT?)"
            echo "  Manual: psql -h $DB_HOST -p $DB_PORT -U $DB_USER_SUPER -d $DB_NAME -f $sql"
        fi
    done
}
REWARDS_SETUP_SQL="$SCRIPT_DIR/../local-testing-data/rewards-dashboard-setup.sql"
# Rider-side dashboard users/tokens now live in the unified dashboard seed
# (rider-dashboard.sql was deleted with the standalone rider-dashboard service).
RIDER_DASHBOARD_SEED_SQL="$SCRIPT_DIR/../local-testing-data/dashboard.sql"

# Toll dashboard: access_matrix + optional local-testing-data (person, token, merchant_access).
seed_toll_dashboard_access() {
    if [ "${NY_TEST_SKIP_TOLL_SEED:-}" = "1" ]; then
        echo "Skipping toll dashboard seed (NY_TEST_SKIP_TOLL_SEED=1)"
        return 0
    fi
    if [ ! -f "$TOLL_SETUP_SQL" ]; then
        echo "WARNING: Toll setup SQL not found: $TOLL_SETUP_SQL"
        return 0
    fi
    echo "Seeding toll dashboard access (access_matrix)..."
    if ! psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" \
        -v ON_ERROR_STOP=1 -f "$TOLL_SETUP_SQL" > /dev/null 2>&1; then
        echo "WARNING: Toll access_matrix seed failed (postgres on $DB_HOST:$DB_PORT?)"
        echo "  Manual: psql -h $DB_HOST -p $DB_PORT -U $DB_USER_SUPER -d $DB_NAME -f $TOLL_SETUP_SQL"
        return 0
    fi
    if [ -f "$PROVIDER_DASHBOARD_SEED_SQL" ]; then
        echo "Seeding dashboard local-testing-data (token, merchant_access)..."
        psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" \
            -f "$PROVIDER_DASHBOARD_SEED_SQL" > /dev/null 2>&1 || \
            echo "WARNING: dashboard.sql seed failed — run manually if toll tests get 403"
    fi
}

seed_rewards_dashboard_access() {
    if [ "${NY_TEST_SKIP_REWARDS_SEED:-}" = "1" ]; then
        echo "Skipping rewards dashboard seed (NY_TEST_SKIP_REWARDS_SEED=1)"
        return 0
    fi
    if [ ! -f "$REWARDS_SETUP_SQL" ]; then
        echo "WARNING: Rewards setup SQL not found: $REWARDS_SETUP_SQL"
        return 0
    fi
    echo "Seeding rewards dashboard access + enable_rewards_management..."
    if ! psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" \
        -v ON_ERROR_STOP=1 -f "$REWARDS_SETUP_SQL" > /dev/null 2>&1; then
        echo "WARNING: rewards-dashboard-setup.sql failed (postgres on $DB_HOST:$DB_PORT?)"
        echo "  Manual: psql -h $DB_HOST -p $DB_PORT -U $DB_USER_SUPER -d $DB_NAME -f $REWARDS_SETUP_SQL"
        return 0
    fi
    if [ -f "$RIDER_DASHBOARD_SEED_SQL" ]; then
        echo "Seeding dashboard local-testing-data for rider side (token, merchant_access)..."
        psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" \
            -f "$RIDER_DASHBOARD_SEED_SQL" > /dev/null 2>&1 || \
            echo "WARNING: dashboard.sql seed failed — run manually if rewards tests get 403"
    fi
}

# Incentive journey (provider): token + merchant_access, then IJ capability_endpoint + local role grants.
# Coins capabilities themselves come from seed-migrations; these two SQL files map IJ endpoints and
# grant system-config.coins.read/write to the local admin role (ON CONFLICT DO NOTHING — safe to re-run).
seed_incentive_dashboard_access() {
    if [ "${NY_TEST_SKIP_INCENTIVE_SEED:-}" = "1" ]; then
        echo "Skipping incentive-journey dashboard seed (NY_TEST_SKIP_INCENTIVE_SEED=1)"
        return 0
    fi
    if [ ! -f "$PROVIDER_DASHBOARD_SEED_SQL" ]; then
        echo "WARNING: dashboard.sql not found: $PROVIDER_DASHBOARD_SEED_SQL"
        return 0
    fi
    echo "Seeding dashboard local-testing-data (token, merchant_access) for incentive-journey..."
    if ! psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" \
        -f "$PROVIDER_DASHBOARD_SEED_SQL" > /dev/null 2>&1; then
        echo "WARNING: dashboard.sql seed failed (postgres on $DB_HOST:$DB_PORT?)"
        echo "  Manual: psql -h $DB_HOST -p $DB_PORT -U $DB_USER_SUPER -d $DB_NAME -f $PROVIDER_DASHBOARD_SEED_SQL"
        return 0
    fi
    for sql in "$INCENTIVE_CAPABILITY_SQL" "$INCENTIVE_LOCAL_ACCESS_SQL"; do
        if [ ! -f "$sql" ]; then
            echo "WARNING: IncentiveJourney capability SQL not found: $sql"
            echo "  Run , run-generator then re-seed, or apply manually once DB is up."
            continue
        fi
        echo "Applying $(basename "$sql")..."
        if ! psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" \
            -f "$sql" > /dev/null 2>&1; then
            echo "WARNING: failed to apply $sql (postgres on $DB_HOST:$DB_PORT?)"
            echo "  Manual: psql -h $DB_HOST -p $DB_PORT -U $DB_USER_SUPER -d $DB_NAME -f $sql"
        fi
    done
}

setup() {
    echo "=== Integration test setup ==="
    seed_toll_dashboard_access
    seed_rewards_dashboard_access
    seed_incentive_dashboard_access
    echo "Done. Run: ./run-tests.sh toll-config NY_Bangalore"
    echo "       or: ./run-tests.sh rewards NY_Bangalore"
    echo "       or: ./run-tests.sh incentive-journey NY_Bangalore"
}

sync_config() {
    local from="${1:-prod_international}"
    local sync_dir="$SCRIPT_DIR/../config-sync"
    local fetch=""
    [ -d "$sync_dir/assets/data/${from}_to_local" ] || fetch="--fetch"
    echo "=== Config sync: $from -> local ==="
    (cd "$sync_dir" && python3 config_transfer.py import --from "$from" --to local $fetch --skip-feature-migrations) || return 1
    local f
    for f in "$SCRIPT_DIR"/../local-testing-data/*.sql; do
        psql -h localhost -p 5434 -U atlas_superuser -d atlas_dev -q -v ON_ERROR_STOP=1 --single-transaction -f "$f" >/dev/null 2>&1 \
            && echo "  seeded $(basename "$f")" || echo "  seed FAILED $(basename "$f")"
    done
    (cd "$sync_dir" && python3 config_transfer.py import --from "$from" --to local --only-feature-migrations) || return 1
    flush_redis
    local exe pid backend_dir
    backend_dir="$(cd "$SCRIPT_DIR/../.." && pwd)"
    for exe in rider-app-exe dynamic-offer-driver-app-exe; do
        pid=$(pgrep -f "$backend_dir/dist-newstyle/.*$exe" | head -1)
        [ -n "$pid" ] && kill "$pid" && echo "  restarted $exe (process-compose brings it back)"
    done
}

# ── List ──

list_suites() {
    for ride_label_dir in "Auto Ride Flow:$AUTO_RIDE_DIR" "Taxi Ride Flow:$TAXI_RIDE_DIR" "Ride Booking Flow:$RIDE_DIR" "Corporate Shuttle Flow (shuttle):$SHUTTLE_DIR"; do
        local ride_label="${ride_label_dir%%:*}"
        local ride_dir="${ride_label_dir#*:}"
        echo "=== $ride_label ==="
        for env_name in "${RIDE_ENVS[@]}"; do
            local env_file="$ride_dir/Local/Local_${env_name}.postman_environment.json"
            if [ -f "$env_file" ]; then
                echo "  $env_name:"
                for f in "$ride_dir"/*.json; do
                    [[ "$f" == *"postman_environment"* ]] && continue
                    echo "    $(basename "$f" .json)"
                done
            fi
        done
    done
    for label_dir in "Toll Config:$TOLL_CONFIG_DIR" "Toll Ride:$TOLL_RIDE_DIR" "Rewards:$REWARDS_DIR" "Incentive Journey:$INCENTIVE_DIR" "Online Ride:$ONLINE_DIR" "Bus:$BUS_DIR" "Metro:$METRO_DIR" "Subway:$SUBWAY_DIR" "Scheduler:$SCHEDULER_DIR" "Fleet Management:$FLEET_DIR" "Phone Share Consent:$PHONE_CONSENT_DIR" "Event Tracking:$EVENT_TRACKING_DIR"; do
        local label="${label_dir%%:*}"
        local dir="${label_dir#*:}"
        echo ""
        echo "=== $label Ticket Booking Flow ==="
        [ -d "$dir" ] || continue
        for env_file in "$dir"/Local/Local_*.postman_environment.json; do
            [ -f "$env_file" ] || continue
            local env_name
            env_name=$(basename "$env_file" .postman_environment.json | sed 's/^Local_//')
            echo "  $env_name:"
            for f in "$dir"/*.json; do
                [[ "$f" == *"postman_environment"* ]] && continue
                echo "    $(basename "$f" .json)"
            done
        done
    done
}

# ── Pretty print JSON report (request/response) ──

_pretty_print_json_report() {
    local json_file="$1"
    [ -f "$json_file" ] || return 0
    python3 -c "
import json, sys

with open('$json_file') as f:
    report = json.load(f)

for item in report.get('run', {}).get('executions', []):
    name = item.get('item', {}).get('name', '?')
    req = item.get('request', {})
    resp = item.get('response', {})

    method = req.get('method', '?')
    url = req.get('url', {})
    url_str = url if isinstance(url, str) else url.get('raw', str(url))

    print(f'\n\033[1m→ {name}\033[0m')
    print(f'  {method} {url_str}')

    # Request body
    body = req.get('body', {})
    if body and body.get('raw'):
        print(f'  \033[36m↑ Request:\033[0m')
        try:
            print(json.dumps(json.loads(body['raw']), indent=2, ensure_ascii=False))
        except (json.JSONDecodeError, TypeError):
            print(f'  {body[\"raw\"]}')

    # Response
    status = resp.get('code', '?')
    resp_body = resp.get('body', '') or resp.get('stream', {})
    print(f'  \033[33m↓ Response ({status}):\033[0m')
    if isinstance(resp_body, str) and resp_body:
        try:
            print(json.dumps(json.loads(resp_body), indent=2, ensure_ascii=False))
        except (json.JSONDecodeError, TypeError):
            print(f'  {resp_body[:500]}')
    elif isinstance(resp_body, dict) and resp_body.get('data'):
        try:
            text = bytes(resp_body['data']).decode('utf-8')
            print(json.dumps(json.loads(text), indent=2, ensure_ascii=False))
        except Exception:
            print(f'  (binary data, {len(resp_body.get(\"data\", []))} bytes)')
" 2>/dev/null || true
}

# Env files use ${VAR:default} port placeholders (resolved by the dashboard, not by newman); fill them in before newman runs.
resolve_env_file() {
    local src="$1" out
    mkdir -p "$REPORTS_DIR"
    out="$REPORTS_DIR/.resolved-$(basename "$src")"
    perl -pe 's/\$\{([A-Z_][A-Z0-9_]*)(?::([^}]*))?\}/defined $ENV{$1} && $ENV{$1} ne "" ? $ENV{$1} : (defined $2 ? $2 : "")/ge' "$src" > "$out"
    echo "$out"
}

# ── Run a single collection with a given environment ──

run_single() {
    reset_dashboard_rate_limits
    local collection="$1"
    local env_file="$2"
    local suite_name
    suite_name=$(basename "$collection" .json)
    local env_name
    env_name=$(basename "$env_file" .json)
    env_file=$(resolve_env_file "$env_file")

    enable_all_drivers

    mkdir -p "$REPORTS_DIR"
    echo "Running: $suite_name ($env_name)"

    # Debug mode: delegate to Python debug runner for per-API log capture
    if [ "$DEBUG_MODE" = true ]; then
        local debug_flags=()
        if [ "$DEBUG_ERRORS_ONLY" = true ]; then
            debug_flags+=(--errors-only)
        fi
        if [ "$VERBOSE" = true ]; then
            debug_flags+=(--verbose)
        fi
        python3 "$DEBUG_RUNNER" "$collection" "$env_file" "$TEST_LOGS_DIR" \
            --bail --timeout-request 60000 --timeout-script 300000 \
            "${debug_flags[@]+"${debug_flags[@]}"}" \
            || { echo "FAILED: $suite_name ($env_name)"; return 1; }
        echo "PASSED: $suite_name ($env_name)"
        return 0
    fi

    local verbose_flags=()
    if [ "$VERBOSE" = true ]; then
        verbose_flags+=(--verbose)
    fi

    if [ "$VERBOSE_PRETTY" = true ]; then
        # Run with JSON reporter, then pretty-print request/response
        local json_out="$REPORTS_DIR/${suite_name}_${env_name}.json"
        newman run "$collection" \
            -e "$env_file" \
            --bail \
            --timeout-request 60000 \
            --timeout-script 300000 \
            --reporters cli,json \
            --reporter-json-export "$json_out" \
            "${verbose_flags[@]+"${verbose_flags[@]}"}" \
            || { _pretty_print_json_report "$json_out"; echo "FAILED: $suite_name ($env_name)"; return 1; }
        _pretty_print_json_report "$json_out"
    else
        newman run "$collection" \
            -e "$env_file" \
            --bail \
            --timeout-request 60000 \
            --timeout-script 300000 \
            --reporters cli \
            "${verbose_flags[@]+"${verbose_flags[@]}"}" \
            || { echo "FAILED: $suite_name ($env_name)"; return 1; }
    fi

    echo "PASSED: $suite_name ($env_name)"
}

# ── Parked collections ──
# Failing / direct-DB suites live outside collections/ (DbDependent/ and thrash-collections/).
# A command whose collection is parked skips cleanly instead of failing.
skip_if_parked() {
    local dir="$1"
    [ -d "$dir" ] && return 1
    local name
    name="$(basename "$dir")"
    for parked in "$SCRIPT_DIR/thrash-collections/$name" "$SCRIPT_DIR/DbDependent/$name"; do
        if [ -d "$parked" ]; then
            echo "SKIP: $name is parked in ${parked#"$SCRIPT_DIR"/} (not in collections/)"
            return 0
        fi
    done
    return 1
}

# ── Ride Booking ──

run_rides() {
    local filter_env="${1:-}"
    local filter_suite="${2:-}"
    # Optional 3rd arg: collection dir (AutoRideFlow / TaxiRideFlow reuse this runner).
    local ride_dir="${3:-$RIDE_DIR}"

    skip_if_parked "$ride_dir" && return 0
    if [ ! -d "$ride_dir" ]; then
        echo "No ride collections found at $ride_dir"
        exit 1
    fi
    seed_mock_fcm_tokens

    check_stuck_entities

    local passed=0
    local failed=0
    local failed_suites=""

    for env_name in "${RIDE_ENVS[@]}"; do
        # Filter by env if specified
        if [ -n "$filter_env" ] && [ "$filter_env" != "$env_name" ]; then
            continue
        fi

        local env_file="$ride_dir/Local/Local_${env_name}.postman_environment.json"
        if [ ! -f "$env_file" ]; then
            echo "WARNING: Environment not found: $env_file, skipping $env_name"
            continue
        fi

        echo ""
        echo "════════════════════════════════════════════════════════════"
        echo "  $env_name"
        echo "════════════════════════════════════════════════════════════"

        for f in "$ride_dir"/*.json; do
            [[ "$f" == *"postman_environment"* ]] && continue
            local suite_name
            suite_name=$(basename "$f" .json)

            # Filter by suite if specified
            if [ -n "$filter_suite" ] && [ "$filter_suite" != "$suite_name" ]; then
                continue
            fi

            # Skip Cab collections for cities without cab fare policies
            if [[ "$suite_name" == *"Cab"* ]]; then
                local is_cab_city=false
                for cc in "${CAB_CITIES[@]}"; do
                    [ "$cc" == "$env_name" ] && is_cab_city=true
                done
                if [ "$is_cab_city" = false ]; then
                    echo "  SKIP: $suite_name (no cab fare policies for $env_name)"
                    continue
                fi
            fi

            echo ""
            echo "------------------------------------------------------------"
            echo "  $env_name / $suite_name"
            echo "------------------------------------------------------------"

            if run_single "$f" "$env_file"; then
                passed=$((passed + 1))
            else
                failed=$((failed + 1))
                failed_suites="$failed_suites $env_name/$suite_name"
            fi
        done
    done

    echo ""
    echo "════════════════════════════════════════════════════════════"
    echo "  RIDE RESULTS: $passed passed, $failed failed"
    if [ -n "$failed_suites" ]; then
        echo "  Failed:$failed_suites"
    fi
    echo "════════════════════════════════════════════════════════════"
    [ "$failed" -eq 0 ]
}

# ── AuthFlow: the suites roll a config out through the dashboard, so the active rollouts are
#    captured before the run and written back after it, whether it passed or failed ──

AUTH_ROLLOUT_SNAPSHOTS=()

auth_env_names() {
    local filter_env="${1:-}"
    for env_name in "${RIDE_ENVS[@]}"; do
        if [ -n "$filter_env" ] && [ "$filter_env" != "$env_name" ]; then
            continue
        fi
        [ -f "$AUTH_DIR/Local/Local_${env_name}.postman_environment.json" ] && echo "$env_name"
    done
    return 0
}

snapshot_auth_rollouts() {
    local filter_env="${1:-}"
    local env_name
    mkdir -p "$REPORTS_DIR"
    for env_name in $(auth_env_names "$filter_env"); do
        local env_file="$AUTH_DIR/Local/Local_${env_name}.postman_environment.json"
        local snapshot_env="$REPORTS_DIR/auth_rollout_snapshot_${env_name}.postman_environment.json"
        rm -f "$snapshot_env"
        echo ""
        echo "Capturing config rollouts ($env_name)"
        newman run "$AUTH_DIR/cleanup/SnapshotSmsOtpRollouts.json" -e "$(resolve_env_file "$env_file")" \
            --bail --timeout-request 60000 --reporters cli --export-environment "$snapshot_env" \
            || { rm -f "$snapshot_env"; echo "ERROR: could not read the config rollouts for $env_name"; return 1; }
        AUTH_ROLLOUT_SNAPSHOTS+=("$snapshot_env")
    done
}

restore_auth_rollouts() {
    local rc=0
    local snapshot_env
    for snapshot_env in "${AUTH_ROLLOUT_SNAPSHOTS[@]+"${AUTH_ROLLOUT_SNAPSHOTS[@]}"}"; do
        echo ""
        echo "Restoring config rollouts ($(basename "$snapshot_env"))"
        newman run "$AUTH_DIR/cleanup/RestoreSmsOtpRollouts.json" -e "$snapshot_env" --timeout-request 60000 --reporters cli \
            || { echo "WARNING: could not restore config rollouts from $snapshot_env"; rc=1; }
    done
    return "$rc"
}

# ── CorporateShuttleFlow: a verified employee asks for a recurring trip ──
# The work email is verified by an email OTP that only AWS SES delivers, so the runner logs a fresh rider in, sets
# their work email through the profile API and marks it verified in the database; the suite then rolls the city's
# corporateShuttleConfig out through Config Pilot, runs, and restores the rollouts it found (snapshot/restore).

SHUTTLE_ROLLOUT_SNAPSHOTS=()

shuttle_env_names() {
    local filter_env="${1:-}"
    for env_name in "${RIDE_ENVS[@]}"; do
        if [ -n "$filter_env" ] && [ "$filter_env" != "$env_name" ]; then
            continue
        fi
        [ -f "$SHUTTLE_DIR/Local/Local_${env_name}.postman_environment.json" ] && echo "$env_name"
    done
    return 0
}

# One env value out of a postman environment file.
env_value_of() {
    python3 -c 'import json,sys
e=json.load(open(sys.argv[1]))
print(next((v.get("value","") for v in e.get("values",[]) if v.get("key")==sys.argv[2]),""))' "$1" "$2" 2>/dev/null | sed -E 's/\$\{([A-Z_]+):([0-9]+)\}/\2/g'
}

# A rider of the city whose work email is verified: logged in, the email set on their profile and verified with its OTP, all
# over the API. Prints "token personId number".
prepare_shuttle_rider() {
    local env_file="$1"
    local base domain number auth_id token person_id email verified
    base=$(env_value_of "$env_file" baseUrl_app)
    domain=$(env_value_of "$env_file" shuttle_company_domain)
    number="8$(python3 -c 'import random; print(random.randint(100000000, 999999999))')"
    auth_id=$(curl -sS -X POST "$base/auth" -H 'Content-Type: application/json' \
        -d "{\"mobileNumber\":\"$number\",\"mobileCountryCode\":\"+91\",\"merchantId\":\"$(env_value_of "$env_file" bap_short_id)\"}" \
        | python3 -c 'import json,sys; print(json.load(sys.stdin).get("authId",""))')
    [ -n "$auth_id" ] || { echo "ERROR: rider auth failed" >&2; return 1; }
    token=$(curl -sS -X POST "$base/auth/$auth_id/verify" -H 'Content-Type: application/json' \
        -d "{\"otp\":\"$(env_value_of "$env_file" login_otp)\",\"deviceToken\":\"shuttle-test-device\"}" \
        | python3 -c 'import json,sys; print(json.load(sys.stdin).get("token",""))')
    [ -n "$token" ] || { echo "ERROR: rider OTP verify failed" >&2; return 1; }
    email="shuttle.$number@$domain"
    curl -sS -X POST "$base/profile" -H 'Content-Type: application/json' -H "token: $token" \
        -d "{\"firstName\":\"Shuttle\",\"lastName\":\"Tester $number\",\"businessEmail\":\"$email\"}" >/dev/null
    person_id=$(curl -sS "$base/profile" -H "token: $token" | python3 -c 'import json,sys; print(json.load(sys.stdin).get("id",""))')
    [ -n "$person_id" ] || { echo "ERROR: rider profile read failed" >&2; return 1; }
    # through the app, never the database: the app reads the person from KV. The local stack takes the fixed OTP and sends no email
    curl -sS -X POST "$base/auth/business-email/send-verification" -H "token: $token" >/dev/null
    verified=$(curl -sS -X POST "$base/auth/business-email/verify" -H 'Content-Type: application/json' -H "token: $token" \
        -d "{\"otp\":\"$(env_value_of "$env_file" login_otp)\"}")
    [[ "$verified" == *'"verified":true'* ]] || { echo "ERROR: the rider's work email was not verified: $verified" >&2; return 1; }
    echo "$token $person_id $number"
}

# Earlier runs' test riders ("Shuttle Tester …", made by prepare_shuttle_rider, the second rider of the 02 group
# too) keep approved trips at the same home; their trips are ended so the planner of those suites plans one
# vehicle for the run's own riders alone.
retire_shuttle_test_riders() {
    local env_file="$1" n=0 rider riders answer status ops
    ops="$(env_value_of "$env_file" baseURL_BAP_Dashboard)/$(env_value_of "$env_file" bap_short_id)/$(env_value_of "$env_file" dashboard_city)"
    for status in APPROVED REQUESTED; do
        riders=$(curl -sS "$ops/recurringTrip/requests?status=%22$status%22" -H "token: $SHUTTLE_DASHBOARD_TOKEN" | python3 -c '
import json, sys
for rider in sorted({t["riderId"] for t in json.load(sys.stdin)["requests"] if (t.get("riderName") or "").startswith("Shuttle Tester")}):
    print(rider)') || { echo "WARNING: could not list the $status riders, none of them retired" >&2; continue; }
        for rider in $riders; do
            # ops take them off the programme, one by one: a rider with nothing left to end does not stop the others
            answer=$(curl -sS -X POST "$ops/corporateShuttle/requests/decisions" \
                -H 'Content-Type: application/json' -H "token: $SHUTTLE_DASHBOARD_TOKEN" \
                -d "{\"assignments\":[],\"rejections\":[{\"personId\":\"$rider\",\"note\":\"integration test: retired\"}],\"reconsiders\":[],\"preferences\":[],\"leaves\":[]}")
            [[ "$answer" == *Success* ]] && n=$((n + 1)) || echo "  not retired: $rider ($answer)"
        done
    done
    echo "Retired $n earlier test riders"
}

# The control centre's token for this run, by logging in as the local admin: the apps replace a token 30 minutes after it was
# issued, so a fixed one stops working. Sets SHUTTLE_DASHBOARD_TOKEN.
login_shuttle_dashboard() {
    local env_file="$1" answer
    answer=$(curl -sS -X POST "$(env_value_of "$env_file" baseURL_BPP_Dashboard_Internal)/user/login" -H 'Content-Type: application/json' \
        -d "{\"email\":\"$(env_value_of "$env_file" dashboard_email)\",\"password\":\"$(env_value_of "$env_file" dashboard_password)\",\"otp\":\"$(env_value_of "$env_file" dashboard_login_code)\"}")
    SHUTTLE_DASHBOARD_TOKEN=$(python3 -c 'import json,sys; print(json.load(sys.stdin).get("authToken") or "")' <<<"$answer" 2>/dev/null)
    [ -n "$SHUTTLE_DASHBOARD_TOKEN" ] || { echo "ERROR: control centre login failed: $answer" >&2; return 1; }
}

snapshot_shuttle_rollouts() {
    local env_file="$1"
    local env_name
    env_name=$(basename "$env_file" .postman_environment.json)
    local snapshot_env="$REPORTS_DIR/shuttle_rollout_snapshot_${env_name}.postman_environment.json"
    rm -f "$snapshot_env"
    echo "Capturing config rollouts ($env_name)"
    newman run "$SHUTTLE_DIR/cleanup/SnapshotShuttleRollouts.json" -e "$(resolve_env_file "$env_file")" --env-var "dashboard_token=$SHUTTLE_DASHBOARD_TOKEN" \
        --bail --timeout-request 60000 --reporters cli --export-environment "$snapshot_env" \
        || { rm -f "$snapshot_env"; echo "ERROR: could not read the config rollouts for $env_name"; return 1; }
    SHUTTLE_ROLLOUT_SNAPSHOTS+=("$snapshot_env")
}

restore_shuttle_rollouts() {
    local rc=0
    local snapshot_env
    for snapshot_env in "${SHUTTLE_ROLLOUT_SNAPSHOTS[@]+"${SHUTTLE_ROLLOUT_SNAPSHOTS[@]}"}"; do
        echo ""
        echo "Restoring config rollouts ($(basename "$snapshot_env"))"
        newman run "$SHUTTLE_DIR/cleanup/RestoreShuttleRollouts.json" -e "$snapshot_env" --env-var "dashboard_token=$SHUTTLE_DASHBOARD_TOKEN" --timeout-request 60000 --reporters cli \
            || { echo "WARNING: could not restore config rollouts from $snapshot_env"; rc=1; }
    done
    SHUTTLE_ROLLOUT_SNAPSHOTS=()
    return "$rc"
}

run_shuttle() {
    local filter_env="${1:-}"
    local filter_suite="${2:-}"
    skip_if_parked "$SHUTTLE_DIR" && return 0
    seed_mock_fcm_tokens
    mkdir -p "$REPORTS_DIR"
    local passed=0 failed=0 failed_suites=""
    local env_name
    for env_name in $(shuttle_env_names "$filter_env"); do
        local env_file="$SHUTTLE_DIR/Local/Local_${env_name}.postman_environment.json"
        echo ""
        echo "════════════════════════════════════════════════════════════"
        echo "  $env_name (corporate shuttle)"
        echo "════════════════════════════════════════════════════════════"
        login_shuttle_dashboard "$env_file" || { failed=$((failed + 1)); failed_suites="$failed_suites $env_name(login)"; env_file=""; continue; }
        local group="" chain_env="" rider_token="" rider_id="" rider_number=""
        # the 02 group has a second rider at the same home: both seats share one run, and 02b cancels one of them
        local rider2_token="" rider2_id="" rider2_number=""
        local files=("$SHUTTLE_DIR"/*.json)
        local idx
        for idx in "${!files[@]}"; do
            local f="${files[$idx]}"
            local suite_name
            suite_name=$(basename "$f" .json)
            if [ -n "$filter_suite" ] && [ "$filter_suite" != "${suite_name%%[a-z]-*}" ] && [ "$filter_suite" != "${suite_name%%-*}" ] && [ "$filter_suite" != "$suite_name" ]; then
                continue
            fi
            # 03 leaves a live run behind, to test by hand: only when it is asked for
            [ -z "$filter_suite" ] && [[ "$suite_name" == 03-* ]] && continue
            local this_group="${suite_name:0:2}"
            echo ""
            echo "------------------------------------------------------------"
            echo "  $env_name / $suite_name"
            echo "------------------------------------------------------------"
            if [ "$this_group" != "$group" ]; then
                # a new group: restore the last group's rollouts, prepare a fresh rider, snapshot the rollouts
                restore_shuttle_rollouts || true
                group="$this_group"; chain_env=""
                # the 02 group plans one vehicle for one rider: the test riders of earlier runs are retired first
                [ "$this_group" = "02" ] && retire_shuttle_test_riders "$env_file"
                local rider
                if ! rider=$(prepare_shuttle_rider "$env_file"); then
                    failed=$((failed + 1)); failed_suites="$failed_suites $env_name/$suite_name"; continue
                fi
                read -r rider_token rider_id rider_number <<<"$rider"
                echo "Rider prepared: $rider_id"
                rider2_token=""; rider2_id=""; rider2_number=""
                if [ "$this_group" = "02" ]; then
                    local rider2
                    if ! rider2=$(prepare_shuttle_rider "$env_file"); then
                        failed=$((failed + 1)); failed_suites="$failed_suites $env_name/$suite_name"; continue
                    fi
                    read -r rider2_token rider2_id rider2_number <<<"$rider2"
                    echo "Second rider prepared: $rider2_id"
                fi
                if ! snapshot_shuttle_rollouts "$env_file"; then
                    failed=$((failed + 1)); failed_suites="$failed_suites $env_name/$suite_name"; continue
                fi
            fi
            trap 'trap - INT TERM; restore_shuttle_rollouts || true; exit 130' INT TERM
            local verbose_flags=()
            if [ "$VERBOSE" = true ]; then verbose_flags+=(--verbose); fi
            local run_env="${chain_env:-$(resolve_env_file "$env_file")}"
            local out_env="$REPORTS_DIR/shuttle_env_${env_name}_${suite_name}.json"
            if newman run "$f" -e "$run_env" --export-environment "$out_env" \
                --env-var "dashboard_token=$SHUTTLE_DASHBOARD_TOKEN" --env-var "shuttle_rider_token=$rider_token" --env-var "shuttle_rider_id=$rider_id" --env-var "shuttle_rider_number=$rider_number" \
                --env-var "shuttle_rider2_token=$rider2_token" --env-var "shuttle_rider2_id=$rider2_id" --env-var "shuttle_rider2_number=$rider2_number" \
                --bail --timeout-request 60000 --timeout-script 300000 --reporters cli \
                "${verbose_flags[@]+"${verbose_flags[@]}"}"; then
                echo "PASSED: $suite_name ($env_name)"; passed=$((passed + 1))
                chain_env="$out_env"
            else
                echo "FAILED: $suite_name ($env_name)"; failed=$((failed + 1)); failed_suites="$failed_suites $env_name/$suite_name"
                # 02d goes on from 02b, not from 02c
                [[ "$suite_name" == 02c-* ]] || chain_env=""
            fi
            trap - INT TERM
        done
        restore_shuttle_rollouts || true
    done
    echo ""
    echo "════════════════════════════════════════════════════════════"
    # the suites' riders stay out of the city's planning after the run (their programme is the city's)
    [ -z "${env_file:-}" ] || retire_shuttle_test_riders "$env_file"
    echo "  CORPORATE SHUTTLE RESULTS: $passed passed, $failed failed"
    if [ -n "$failed_suites" ]; then
        echo "  Failed:$failed_suites"
    fi
    echo "════════════════════════════════════════════════════════════"
    [ "$failed" -eq 0 ]
}

# ── FRFS Ticket Booking (generic for bus/metro/subway) ──

# The `_suite_env` collection variable of a collection, if it has one (see run_frfs).
suite_env_of() {
    python3 -c 'import json,sys
c=json.load(open(sys.argv[1]))
print(next((v.get("value","") for v in c.get("variable",[]) if v.get("key")=="_suite_env"),""))' "$1" 2>/dev/null
}

run_frfs() {
    local flow_dir="$1"
    local flow_label="$2"
    local filter_env="${3:-}"
    local filter_suite="${4:-}"

    skip_if_parked "$flow_dir" && return 0
    if [ ! -d "$flow_dir" ]; then
        echo "No collections found at $flow_dir"
        exit 1
    fi

    local passed=0
    local failed=0
    local failed_suites=""

    # Iterate over environment files
    for env_file in "$flow_dir"/Local/Local_*.postman_environment.json; do
        [ -f "$env_file" ] || continue
        local env_name
        env_name=$(basename "$env_file" .postman_environment.json | sed 's/^Local_//')

        if [ -n "$filter_env" ] && [ "$filter_env" != "$env_name" ]; then
            continue
        fi

        echo ""
        echo "════════════════════════════════════════════════════════════"
        echo "  $flow_label / $env_name"
        echo "════════════════════════════════════════════════════════════"

        for f in "$flow_dir"/*.json; do
            [[ "$f" == *"postman_environment"* ]] && continue
            local suite_name
            suite_name=$(basename "$f" .json)

            if [ -n "$filter_suite" ] && [ "$filter_suite" != "$suite_name" ]; then
                continue
            fi

            # A collection pinned to one city (a `_suite_env` collection variable, e.g. NY_Bangalore)
            # runs only against that city's environment file.
            local suite_env
            suite_env=$(suite_env_of "$f")
            if [ -n "$suite_env" ] && [ "$suite_env" != "$env_name" ]; then
                echo "  (skip $suite_name: pinned to $suite_env)"
                continue
            fi

            echo ""
            echo "------------------------------------------------------------"
            echo "  $env_name / $suite_name"
            echo "------------------------------------------------------------"

            if run_single "$f" "$env_file"; then
                passed=$((passed + 1))
            else
                failed=$((failed + 1))
                failed_suites="$failed_suites $env_name/$suite_name"
            fi
        done
    done

    echo ""
    echo "════════════════════════════════════════════════════════════"
    echo "  $flow_label RESULTS: $passed passed, $failed failed"
    if [ -n "$failed_suites" ]; then
        echo "  Failed:$failed_suites"
    fi
    echo "════════════════════════════════════════════════════════════"
    [ "$failed" -eq 0 ]
}

run_bus() { run_frfs "$BUS_DIR" "BUS" "${1:-}" "${2:-}"; }
run_metro() { run_frfs "$METRO_DIR" "METRO" "${1:-}" "${2:-}"; }
run_subway() { run_frfs "$SUBWAY_DIR" "SUBWAY" "${1:-}" "${2:-}"; }
run_online() { run_frfs "$ONLINE_DIR" "ONLINE RIDE" "${1:-}" "${2:-}"; }
run_international() { run_frfs "$INTERNATIONAL_DIR" "INTERNATIONAL RIDE" "${1:-}" "${2:-}"; }
run_online_offers() { run_frfs "$ONLINE_OFFERS_DIR" "ONLINE RIDE OFFERS" "${1:-}" "${2:-}"; }
run_offline_offers() { run_frfs "$OFFLINE_OFFERS_DIR" "OFFLINE RIDE OFFERS" "${1:-}" "${2:-}"; }
run_scheduler() {
    local filter_env="${1:-}"
    local filter_suite="${2:-}"
    local passed=0 failed=0 failed_suites=""

    for env_file in "$SCHEDULER_DIR"/Local/Local_*.postman_environment.json; do
        [ -f "$env_file" ] || continue
        local env_name
        env_name=$(basename "$env_file" .postman_environment.json | sed 's/^Local_//')
        [ -n "$filter_env" ] && [ "$filter_env" != "$env_name" ] && continue

        echo ""
        echo "════════════════════════════════════════════════════════════"
        echo "  SCHEDULER / $env_name"
        echo "════════════════════════════════════════════════════════════"

        for f in "$SCHEDULER_DIR"/*.json; do
            [[ "$f" == *"postman_environment"* ]] && continue
            local suite_name
            suite_name=$(basename "$f" .json)
            [ -n "$filter_suite" ] && [ "$filter_suite" != "$suite_name" ] && continue

            echo ""
            echo "------------------------------------------------------------"
            echo "  $env_name / $suite_name"
            echo "------------------------------------------------------------"
            echo "Running: $suite_name ($env_name)"

            if newman run "$f" -e "$(resolve_env_file "$env_file")" --bail --timeout-request 60000 --reporters cli; then
                echo "PASSED: $suite_name ($env_name)"
                passed=$((passed + 1))
            else
                echo "FAILED: $suite_name ($env_name)"
                failed=$((failed + 1))
                failed_suites="$failed_suites $env_name/$suite_name"
            fi
        done
    done

    echo ""
    echo "════════════════════════════════════════════════════════════"
    echo "  SCHEDULER RESULTS: $passed passed, $failed failed"
    if [ -n "$failed_suites" ]; then echo "  Failed:$failed_suites"; fi
    echo "════════════════════════════════════════════════════════════"
    [ "$failed" -eq 0 ]
}

run_easy_booking() { run_frfs "$EASY_BOOKING_DIR" "EASY BOOKING RIDE" "${1:-}" "${2:-}"; }
run_nudge() { run_frfs "$NUDGE_DIR" "NUDGE RIDE" "${1:-}" "${2:-}"; }
run_stcl() { run_frfs "$STCL_DIR" "STCL MEMBERSHIP" "${1:-}" "${2:-}"; }
run_driver_image() { run_frfs "$DRIVER_IMAGE_DIR" "DRIVER IMAGE" "${1:-}" "${2:-}"; }
# Delegates to the collection's own run.sh — it sets transporter_config.pan_hard_check,
# resolves seed driver/fleet-owner ids, runs newman, and resets the flag on exit.
run_pan_hard_check() {
    [ -x "$PAN_HARD_CHECK_DIR/run.sh" ] || { echo "No PanHardCheck runner at $PAN_HARD_CHECK_DIR/run.sh"; exit 1; }
    "$PAN_HARD_CHECK_DIR/run.sh" "${1:-NY_Bangalore}"
}
run_intercity() { run_frfs "$INTERCITY_DIR" "INTERCITY" "${1:-}" "${2:-}"; }
run_rental() { run_frfs "$RENTAL_DIR" "RENTAL" "${1:-}" "${2:-}"; }
run_scheduled() { run_frfs "$SCHEDULED_DIR" "SCHEDULED BOOKING" "${1:-}" "${2:-}"; }
run_fleet() { run_frfs "$FLEET_DIR" "FLEET MANAGEMENT" "${1:-}" "${2:-}"; }
run_intl_onboarding() { run_frfs "$INTL_ONBOARDING_DIR" "INTERNATIONAL ONBOARDING" "${1:-}" "${2:-}"; }
run_rider_payment() { run_frfs "$RIDER_PAYMENT_DIR" "RIDER PAYMENT" "${1:-}" "${2:-}"; }
run_refund_request() { run_frfs "$REFUND_REQUEST_DIR" "REFUND REQUEST" "${1:-}" "${2:-}"; }
run_booking_deposit() { run_frfs "$BOOKING_DEPOSIT_DIR" "BOOKING DEPOSIT" "${1:-}" "${2:-}"; }
run_pref_locks() { run_frfs "$PREF_LOCK_DIR" "DRIVER PREFERENCE LOCKS" "${1:-}" "${2:-}"; }
run_sms() {
    echo ""
    echo "  NOTE: OTP tests run with useFakeSms (no real SMS sent)."
    echo "  Resend OTP tests (steps 06-10) are SKIPPED by default as they"
    echo "  require real SMS provider credentials."
    echo ""
    local sms_exit=0
    run_frfs "$SMS_DIR" "KALEYRA SMS" "${1:-}" "${2:-}" || sms_exit=$?
    echo ""
    echo "  ┌──────────────────────────────────────────────────────────────────┐"
    echo "  │  To run resend OTP tests with real SMS provider credentials:    │"
    echo "  │    1. Add real Kaleyra/GupShup credentials to your config       │"
    echo "  │    2. Set enable_real_sms_tests=true in your environment file   │"
    echo "  │       (e.g. Local_NY_Bangalore.postman_environment.json)        │"
    echo "  │    3. Re-run: ./run-tests.sh sms                               │"
    echo "  └──────────────────────────────────────────────────────────────────┘"
    echo ""
    return $sms_exit
}
run_ophub() {
    seed_ophub
    run_frfs "$OPHUB_DIR" "OPERATION HUB" "${1:-}" "${2:-}"
}
run_airport() { run_frfs "$AIRPORT_DIR" "AIRPORT TAXI" "${1:-}" "${2:-}"; }
run_toll_config() {
    seed_toll_dashboard_access
    run_frfs "$TOLL_CONFIG_DIR" "TOLL CONFIG" "${1:-}" "${2:-}"
}
run_toll_ride() {
    seed_toll_dashboard_access
    run_frfs "$TOLL_RIDE_DIR" "TOLL RIDE" "${1:-}" "${2:-}"
}
run_toll() {
    run_toll_config "${1:-}" "${2:-}" && run_toll_ride "${1:-}" "${2:-}"
}
run_rewards() {
    seed_rewards_dashboard_access
    run_frfs "$REWARDS_DIR" "REWARDS" "${1:-}" "${2:-}"
}
run_incentive() {
    seed_incentive_dashboard_access
    run_frfs "$INCENTIVE_DIR" "INCENTIVE JOURNEY" "${1:-}" "${2:-}"
}

run_pangst() {
    run_frfs "$PANGST_DIR" "PAN-GST CROSS CHECK" "${1:-}" "${2:-}"
}

# Face match onboarding: enable the per-document face-match toggle (base data comes from config sync).
seed_facematch_config() {
    echo "Seeding face-match config (document_verification_config.face_match_source_doc)..."
    psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" -f "$FACEMATCH_SETUP_SQL" >/dev/null 2>&1 \
        || echo "WARNING: face-match seed failed — run manually: psql -h $DB_HOST -p $DB_PORT -U $DB_USER_SUPER -d $DB_NAME -f $FACEMATCH_SETUP_SQL"
}
run_facematch() {
    seed_facematch_config
    run_frfs "$FACEMATCH_DIR" "FACE MATCH ONBOARDING" "${1:-}" "${2:-}"
}

# Go-Home blocked special location: block whichever special location covers the airport test
# point for the Bangalore driver operating city (go_home_config.blocked_home_special_location_ids).
GOHOME_SETUP_SQL="$GOHOME_DIR/setup-gohome-special-location.sql"
seed_gohome_special_location() {
    echo "Seeding Go-Home blocked special location (Bangalore)..."
    psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" -f "$GOHOME_SETUP_SQL" \
        || echo "WARNING: Go-Home seed failed — run manually: psql -h $DB_HOST -p $DB_PORT -U $DB_USER_SUPER -d $DB_NAME -f $GOHOME_SETUP_SQL"
}
run_gohome() {
    # Dashboard admin token (+ merchant_access) — needed for the Switch City / Add
    # Vehicle / Enable Driver steps that put the fresh driver into an enabled state.
    if [ -f "$PROVIDER_DASHBOARD_SEED_SQL" ]; then
        echo "Seeding dashboard local-testing-data (token, merchant_access)..."
        psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" \
            -f "$PROVIDER_DASHBOARD_SEED_SQL" > /dev/null 2>&1 || \
            echo "WARNING: dashboard.sql seed failed — dashboard steps may 401"
    fi
    seed_gohome_special_location
    run_frfs "$GOHOME_DIR" "GO HOME SPECIAL LOCATION" "${1:-}" "${2:-}"
}

# Phone share consent: the gate is merchant-option AND rider-consent, and the consent
# toggle in the rider app is gated by rider_config.enable_share_number_with_driver. Local
# defaults are 'AnonymousCall' (consent can never share the number) and false (the rider
# app hides the consent toggle). Seed both so the suite can
# exercise the gate, then flush Redis — both tables are cached, and stale cached values
# would make the assertions fail spuriously.
seed_phone_consent_config() {
    local sql="$PHONE_CONSENT_DIR/setup-phone-share-consent.sql"
    echo "Seeding phone-share-consent config (transporter_config.driver_calling_option = DirectCall, rider_config.enable_share_number_with_driver = true)..."
    psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" -f "$sql" >/dev/null 2>&1 \
        || echo "WARNING: phone-consent seed failed — run manually: psql -h $DB_HOST -p $DB_PORT -U $DB_USER_SUPER -d $DB_NAME -f $sql"
    flush_redis
    echo "NOTE: ConfigPilot also caches both tables IN-PROCESS for up to 1h"
    echo "      (IM.withInMemCache, config-pilot Getter.hs). If dynamic-offer-driver-app"
    echo "      or rider-app was already running and has served a ride, RESTART them now"
    echo "      — otherwise the assertions can fail on stale in-memory config."
}
run_phone_consent() {
    seed_phone_consent_config
    run_frfs "$PHONE_CONSENT_DIR" "PHONE SHARE CONSENT" "${1:-}" "${2:-}"
}

# Event tracking: seed all three S2S providers (see collections/EventTrackingFlow/Rules.md).
seed_event_tracking_config() {
    local sql="$EVENT_TRACKING_DIR/setup-event-tracking.sql"
    echo "Seeding event-tracking config (Moengage, Clevertap, FirebaseAnalytics for every city)..."
    if ! psql -v ON_ERROR_STOP=1 -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER_SUPER" -d "$DB_NAME" -f "$sql" >/dev/null 2>&1; then
        echo "ERROR: event-tracking seed failed — run manually: psql -h $DB_HOST -p $DB_PORT -U $DB_USER_SUPER -d $DB_NAME -f $sql"
        return 1
    fi
    flush_redis
    restart_rider_app_if_running
}
# ConfigPilot caches config in-process; a running rider-app keeps the pre-seed provider list.
# Under process-compose the exe is restarted automatically once killed.
restart_rider_app_if_running() {
    pgrep -x rider-app-exe >/dev/null || return 0
    echo "Restarting rider-app so it picks up the seeded config..."
    pkill -x rider-app-exe
    for _ in $(seq 1 90); do
        sleep 2
        if curl -sf -o /dev/null "http://localhost:8013/v2"; then
            echo "rider-app is back."
            return 0
        fi
    done
    echo "WARNING: rider-app did not come back within 3 minutes; start it manually before running the suite."
    return 1
}
run_event_tracking() {
    seed_event_tracking_config || { echo "Event-tracking seeding failed; not running the suite."; exit 1; }
    run_frfs "$EVENT_TRACKING_DIR" "EVENT TRACKING" "${1:-}" "${2:-}"
}

# ── Help ──

show_help() {
    echo "Usage: ./run-tests.sh [COMMAND] [CITY] [SUITE]"
    echo ""
    echo "Run integration tests via Newman against the local dev environment."
    echo ""
    echo "Commands:"
    echo "  (none)              Run all ride booking suites for all cities"
    echo "  rides               Run all ride booking suites for all cities"
    echo "  auto                Run Auto ride suites (AutoRideFlow)"
    echo "  taxi                Run Taxi/Cab ride suites (TaxiRideFlow)"
    echo "  bus                 Run all bus ticket booking suites"
    echo "  metro               Run all metro ticket booking suites"
    echo "  subway              Run all subway ticket booking suites"
    echo "  online              Run online (Stripe) ride booking suites"
    echo "  online-offers       Run online ride discount offer suites"
    echo "  international       Run international (Helsinki) ride booking suites"
    echo "  rider-payment       Run rider wallet suites (dues after a declined capture; Helsinki)"
    echo "  refund-request      Run refund request suites (settled fare refunds, cancellation fee; Helsinki)"
    echo "  booking-deposit     Run the booking deposit suite (scheduled rental deposit; Bangalore)"
    echo "  offline-offers      Run offline ride cashback offer suites"
    echo "  scheduler           Run scheduler job integration tests"
    echo "  easy                Run easy booking ride suites"
    echo "  nudge               Run nudge ride E2E (seeds demand hotspot via 100 BAP searches, driver payout)"
    echo "  stcl                Run STCL membership share-purchase suites (partial + full)"
    echo "  intercity           Run intercity ride suites (Bangalore -> Mysore, normal + airport OTP)"
    echo "  rental              Run rental ride suites (Bangalore 4hr/40km, normal + airport OTP)"
    echo "  fleet               Run fleet management suites (driver name, association)"
    echo "  intl-onboarding     Run international onboarding suites (rental fleet, business fleet, self-employed)"
    echo "  pref-locks          Run driver preference lock suites (fleet and campaign locks, saves, driver writes)"
    echo "  sms|kaleyra         Run Kaleyra SMS integration tests (non-OTP needs test_phone_number in env)"
    echo "  ophub               Run operation hub suites (hub requests, driver mobile search)"
    echo "  airport             Run airport taxi booth flow suites (Delhi BHARAT_TAXI)"
    echo "  toll-config         Run toll dashboard API suites (CRUD, CSV, polygon gates)"
    echo "  toll-ride           Run toll + auto ride flow (estimate tollChargesInfo)"
    echo "  toll                Run toll-config then toll-ride"
    echo "  rewards             Run rewards dashboard + rider unlock suites (NY + BT)"
    echo "  incentive|incentive-journey  Run provider incentive-journey E2E (needs kafka-consumers / DriverCoinsAndJourney)"
    echo "  face-match          Run selfie<->document face match onboarding suites (auto-seeds face-match config)"
    echo "  gohome              Run Go-Home blocked special location suite (auto-seeds blocked airport special location)"
    echo "  phone-consent       Run rider phone-share consent gate suite (auto-seeds DirectCall + consent flag, flushes Redis)"
    echo "  event-tracking      Run S2S event tracking suite with Moengage, Clevertap and FirebaseAnalytics live (auto-seeds provider rows, flushes Redis)"
    echo "  ./run-tests.sh toll-config NY_Bangalore       # Toll dashboard APIs (Bangalore)"
    echo "  ./run-tests.sh toll-config BT_Delhi           # Toll dashboard APIs (Delhi)"
    echo "  ./run-tests.sh rewards NY_Bangalore           # Rewards APIs (Namma Yatri)"
    echo "  ./run-tests.sh rewards BT_Delhi               # Rewards APIs (Bharat Taxi)"
    echo "  ./run-tests.sh incentive-journey NY_Bangalore # Incentive journey + AUTO ride (Bangalore)"
    echo "  ./run-tests.sh toll-ride NY_Bangalore           # Toll on estimate + auto ride (Bangalore)"
    echo "  ./run-tests.sh toll-ride BT_Delhi             # Toll on estimate + auto ride (Delhi)"
    echo "  --setup             Seed toll dashboard access_matrix + dashboard.sql"
    echo "  sync-config [ENV]   Import synced config into local (default prod_international)"
    echo "  driver-image        Run driver image fetch API tests"
    echo "  pan-hard-check      Run PAN hard-check tests (business PAN rejected for DRIVER/FLEET_OWNER)"
    echo "  --list              List all available suites and cities"
    echo "  --check             Check for stuck DB entities"
    echo "  -d                  Debug: capture per-API service logs to assets/test-logs/"
    echo "  -de                 Debug errors: capture service logs only for failed APIs"
    echo "  --no-wait-ready     Run even when process-compose reports required processes not up"
    echo "  --verbose, -v       Show API request/response details"
    echo "  --verbose-pretty, -vp  Full request/response JSON pretty-printed"
    echo "  --help, -h          Show this help"
    echo ""
    echo "Examples (top-level to granular):"
    echo "  ./run-tests.sh                                    # All ride suites, all cities"
    echo "  ./run-tests.sh rides                              # All ride suites, all cities"
    echo "  ./run-tests.sh rides NY_Bangalore                 # All ride suites for Bangalore"
    echo "  ./run-tests.sh auto NY_Bangalore 01-AutoRideFlow  # Specific suite + city"
    echo "  ./run-tests.sh bus                                # All bus suites, all cities"
    echo "  ./run-tests.sh bus FRFS_Chennai                   # Bus suites for Chennai"
    echo "  ./run-tests.sh metro FRFS_Bangalore               # Metro suites for Bangalore"
    echo "  ./run-tests.sh subway                             # All subway suites"
    echo "  ./run-tests.sh online                             # Online (Stripe) ride suites"
    echo "  ./run-tests.sh online-offers                      # Online discount offer suites"
    echo "  ./run-tests.sh offline-offers                     # Offline cashback offer suites"
    echo "  ./run-tests.sh stcl                               # All STCL membership suites"
    echo "  ./run-tests.sh stcl NY_Bangalore                  # STCL suites for Bangalore"
    echo "  ./run-tests.sh stcl NY_Bangalore 01-StclMembershipPartialPurchaseFlow  # Specific suite"
    echo "  ./run-tests.sh intercity                          # All intercity suites, all cities"
    echo "  ./run-tests.sh intercity NY_Bangalore             # Intercity suites for Bangalore"
    echo "  ./run-tests.sh intercity NY_Bangalore 01-IntercityRideFlow  # Specific intercity suite"
    echo "  ./run-tests.sh rental                             # All rental suites, all cities"
    echo "  ./run-tests.sh rental NY_Bangalore 01-RentalRideFlow        # Specific rental suite"
    echo "  ./run-tests.sh fleet                              # All fleet management suites"
    echo "  ./run-tests.sh fleet NY_Bangalore                 # Fleet suites for Bangalore"
    echo "  ./run-tests.sh sms                                          # Kaleyra SMS (OTP only by default)"
    echo "  ./run-tests.sh sms NY_Bangalore                             # Kaleyra SMS for Bangalore"
    echo "  ./run-tests.sh airport                            # All airport taxi suites"
    echo "  ./run-tests.sh airport BT_Delhi                   # Airport taxi suites for Delhi"
    echo "  ./run-tests.sh rides NY_Bangalore -v              # Verbose — show request/response"
    echo "  ./run-tests.sh online BF_Helsinki -vp             # Pretty-print full JSON request/response"
    echo "  ./run-tests.sh online BF_Helsinki -d              # Debug: per-API service logs for all APIs"
    echo "  ./run-tests.sh online BF_Helsinki -de             # Debug: per-API service logs for errors only"
}

STACK_OPTIONAL_PROCESSES="test-dashboard control-centre db-manager-frontend db-manager-backend metabase metabase-setup victoria-metrics log-cleaner"

stack_not_ready() {
    local sock="$1"
    curl -s --max-time 10 --unix-socket "$sock" http://localhost/processes \
        | OPTIONAL="$STACK_OPTIONAL_PROCESSES" python3 -c '
import json, os, sys
optional = set(os.environ["OPTIONAL"].split())
try:
    body = json.load(sys.stdin)
except ValueError:
    print("process-compose (no answer on its socket)")
    sys.exit()
for p in sorted(body.get("data", body) if isinstance(body, dict) else body, key=lambda p: p["name"]):
    name, status, ready, code = p["name"], p.get("status"), p.get("is_ready"), p.get("exit_code")
    if name in optional or status == "Disabled":
        continue
    if status == "Running" and ready != "Not Ready":
        continue
    if status == "Completed" and code == 0:
        continue
    detail = f", exit {code}" if status == "Completed" else (", not ready" if ready == "Not Ready" else "")
    print(f"{name} ({status}{detail})")
'
}

ensure_stack_ready() {
    local root sock timeout waited=0 not_ready
    root="$(cd "$SCRIPT_DIR/../../.." && pwd)"
    sock="${PC_SOCKET_PATH:-$root/data/process-compose.sock}"
    if [ ! -S "$sock" ]; then
        echo "Stack readiness: no process-compose socket at $sock, not checked"
        return 0
    fi
    timeout="${READY_TIMEOUT_SECONDS:-300}"
    while :; do
        not_ready=$(stack_not_ready "$sock")
        [ -z "$not_ready" ] && { echo "Stack readiness: all required processes up"; return 0; }
        if echo "$not_ready" | grep -qE "\((Skipped|Error|Completed)" || [ "$waited" -ge "$timeout" ]; then
            echo "Stack not ready, tests not started. Required processes not up:"
            echo "$not_ready" | sed 's/^/  /'
            echo "Reset the stack in place (stops every process, wipes data/, starts them in dependency order, syncs config):"
            echo "  curl -X POST http://localhost:7082/api/stack/reset -H 'Content-Type: application/json' -d '{\"syncFrom\":\"master\",\"version\":\"v23\"}'"
            echo "Restarting a single Pending process can wedge it in Terminating; reset the stack instead."
            echo "Skip this check with --no-wait-ready."
            return 1
        fi
        [ "$waited" -eq 0 ] && echo "Stack readiness: waiting up to ${timeout}s for: $(echo "$not_ready" | tr '\n' ' ')"
        sleep 5
        waited=$((waited + 5))
    done
}

# ── Main ──

case "${1:-}" in
    --help|-h|--setup|sync-config|--list|--check) ;;
    *) [ "$WAIT_READY" = true ] && { ensure_stack_ready || exit 1; } ;;
esac

case "${1:-}" in
    --help|-h)
        show_help
        ;;
    --setup)
        setup
        ;;
    sync-config)
        sync_config "${2:-}"
        ;;
    --list)
        list_suites
        ;;
    --check)
        check_stuck_entities
        ;;
    rides)
        run_rides "${2:-}" "${3:-}"
        ;;
    shuttle)
        run_shuttle "${2:-}" "${3:-}"
        ;;
    auto|auto-rides)
        run_rides "${2:-}" "${3:-}" "$AUTO_RIDE_DIR"
        ;;
    taxi|taxi-rides)
        run_rides "${2:-}" "${3:-}" "$TAXI_RIDE_DIR"
        ;;
    auth)
        # Nothing is run, and nothing is restored, unless the current rollouts could be read.
        auth_rc=0
        # An interrupted run must still put the captured rollouts back.
        trap 'trap - INT TERM; restore_auth_rollouts || true; exit 130' INT TERM
        if snapshot_auth_rollouts "${2:-}"; then
            run_rides "${2:-}" "${3:-}" "$AUTH_DIR" || auth_rc=$?
        else
            auth_rc=1
        fi
        trap - INT TERM
        restore_auth_rollouts || auth_rc=1
        exit "$auth_rc"
        ;;
    bus)
        run_bus "${2:-}" "${3:-}"
        ;;
    metro)
        run_metro "${2:-}" "${3:-}"
        ;;
    subway)
        run_subway "${2:-}" "${3:-}"
        ;;
    online)
        run_online "${2:-}" "${3:-}"
        ;;
    international)
        run_international "${2:-}" "${3:-}"
        ;;
    rider-payment)
        run_rider_payment "${2:-}" "${3:-}"
        ;;
    refund-request|refund)
        run_refund_request "${2:-}" "${3:-}"
        ;;
    booking-deposit)
        run_booking_deposit "${2:-}" "${3:-}"
        ;;
    online-offers)
        run_online_offers "${2:-}" "${3:-}"
        ;;
    offline-offers)
        run_offline_offers "${2:-}" "${3:-}"
        ;;
    scheduler)
        run_scheduler "${2:-}" "${3:-}"
        ;;
    easy|easy-booking)
        run_easy_booking "${2:-}" "${3:-}"
        ;;
    nudge|nudge-ride)
        run_nudge "${2:-}" "${3:-}"
        ;;
    stcl|stcl-membership)
        run_stcl "${2:-}" "${3:-}"
        ;;
    intercity)
        run_intercity "${2:-}" "${3:-}"
        ;;
    rental)
        run_rental "${2:-}" "${3:-}"
        ;;
    scheduled)
        run_scheduled "${2:-}" "${3:-}"
        ;;
    fleet)
        run_fleet "${2:-}" "${3:-}"
        ;;
    intl-onboarding)
        run_intl_onboarding "${2:-}" "${3:-}"
        ;;
    pref-locks)
        run_pref_locks "${2:-}" "${3:-}"
        ;;
    sms|kaleyra)
        run_sms "${2:-}" "${3:-}"
        ;;
    ophub)
        run_ophub "${2:-}" "${3:-}"
        ;;
    airport|airport-taxi)
        run_airport "${2:-}" "${3:-}"
        ;;
    toll-config)
        run_toll_config "${2:-}" "${3:-}"
        ;;
    toll-ride)
        run_toll_ride "${2:-}" "${3:-}"
        ;;
    toll)
        run_toll "${2:-}" "${3:-}"
        ;;
    rewards)
        run_rewards "${2:-}" "${3:-}"
        ;;
    incentive|incentive-journey)
        run_incentive "${2:-}" "${3:-}"
        ;;
    driver-image)
        run_driver_image "${2:-}" "${3:-}"
        ;;
    pan|pan-hard-check)
        run_pan_hard_check "${2:-}"
        ;;
    pan-gst|pangst)
        run_pangst "${2:-}" "${3:-}"
        ;;
    face-match|facematch)
        run_facematch "${2:-}" "${3:-}"
        ;;
    gohome|go-home)
        run_gohome "${2:-}" "${3:-}"
        ;;
    phone-consent|consent)
        run_phone_consent "${2:-}" "${3:-}"
        ;;
    event-tracking|tracking)
        run_event_tracking "${2:-}" "${3:-}"
        ;;
    "")
        run_rides
        ;;
    *)
        # Backward compat: treat as suite name for NY_Bangalore
        run_rides "NY_Bangalore" "$1"
        ;;
esac
