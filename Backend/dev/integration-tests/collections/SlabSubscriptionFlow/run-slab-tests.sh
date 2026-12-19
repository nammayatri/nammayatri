#!/usr/bin/env bash
# Slab subscription integration tests.
#   ./run-slab-tests.sh              all scenarios + plan validation
#   ./run-slab-tests.sh D2 S3        selected scenarios
#   ./run-slab-tests.sh validation   plan validation only
# F* scenarios create a new fleet owner each (local db on 5434), or use FLEET_OWNER_ID + FLEET_TOKEN.
set -uo pipefail
DIR="$(cd "$(dirname "$0")" && pwd)"
REPORTS_DIR="${REPORTS_DIR:-$DIR/../../reports/slab-$(date +%Y%m%d-%H%M%S)}"
mkdir -p "$REPORTS_DIR"

resolve_env_file() {
  local src="$1" out="$REPORTS_DIR/.resolved-$(basename "$1")"
  perl -pe 's/\$\{([A-Z_][A-Z0-9_]*)(?::([^}]*))?\}/defined $ENV{$1} && $ENV{$1} ne "" ? $ENV{$1} : (defined $2 ? $2 : "")/ge' "$src" > "$out"
  echo "$out"
}

run() {
  local name="$1" collection="$2" env="$3"; shift 3
  echo "=== $name ($collection, $(basename "$env"))"
  newman run "$DIR/$collection" -e "$env" "$@" --timeout-request 60000 --reporters cli,json \
    --reporter-json-export "$REPORTS_DIR/$name.json" && echo "PASS $name" || { echo "FAIL $name"; FAILED+=("$name"); }
}

new_fleet_owner() {
  local base="http://localhost:8016/direct-dashboard/BRIDGE_FINLAND_PARTNER/Helsinki" admin="token: local-admin-token-bangalore-namma-yatri"
  local mobile="049$(date +%s | tail -c 8)"
  curl -s -X POST "$base/fleet/v2/login/otp" -H 'Content-Type: application/json' -H "$admin" -d "{\"mobileNumber\":\"$mobile\",\"mobileCountryCode\":\"+358\"}" >/dev/null
  FLEET_TOKEN=$(curl -s -X POST "$base/fleet/v2/verify/otp" -H 'Content-Type: application/json' -H "$admin" -d "{\"mobileNumber\":\"$mobile\",\"mobileCountryCode\":\"+358\",\"otp\":\"7891\"}" | jq -r .authToken)
  FLEET_OWNER_ID=$(psql -h localhost -p 5434 -U atlas_superuser -d atlas_dev -At -c "select id from atlas_driver_offer_bpp.person where role = 'FLEET_OWNER' order by created_at desc limit 1")
  curl -s -X POST "$base/driver/fleet/driver/$FLEET_OWNER_ID/update" -H 'Content-Type: application/json' -H "token: $FLEET_TOKEN" \
    -d "{\"firstName\":\"Slab\",\"lastName\":\"Fleet\",\"email\":\"slab.fleet.$mobile@example.com\",\"fleetType\":\"BUSINESS_FLEET\",\"fleetName\":\"Slab Fleet $mobile\",\"fleetDob\":\"1990-01-01T00:00:00Z\",\"stripeAddress\":{\"line1\":\"1 Mannerheimintie\",\"line2\":null,\"city\":\"Helsinki\",\"state\":\"Uusimaa\",\"postal_code\":\"00100\",\"country\":\"FI\"},\"stripeIdNumber\":\"012345-6789\"}" >/dev/null
  curl -s -X POST "$base/fleet/register/bankAccount/link?fleetOwnerId=$FLEET_OWNER_ID&paymentMode=%22LIVE%22" -H "$admin" >/dev/null
  curl -s "$base/fleet/register/bankAccount/status?fleetOwnerId=$FLEET_OWNER_ID&forceRefresh=true" -H "$admin" >/dev/null
  echo "fleet owner $FLEET_OWNER_ID"
}

FAILED=()
SELECTED=("$@")
want() { [ ${#SELECTED[@]} -eq 0 ] || printf '%s\n' "${SELECTED[@]}" | grep -qx "$1"; }

if want validation; then
  run validation 01-PlanValidation.json "$(resolve_env_file "$DIR/Local/Local_BF_Helsinki.postman_environment.json")"
fi

while read -r row; do
  id=$(jq -r .id <<<"$row")
  want "$id" || continue
  collection=$(jq -r .collection <<<"$row")
  env="$DIR/Local/$(jq -r .env <<<"$row").postman_environment.json"
  if [ "$collection" = "03-FleetSlabScenario.json" ] && [ -z "${KEEP_FLEET:-}" ]; then new_fleet_owner; fi
  plan_b=$(jq -c '.plan_b // empty' <<<"$row")
  run "$id" "$collection" "$(resolve_env_file "$env")" \
    --env-var "plan_a=$(jq -c .plan_a <<<"$row")" \
    --env-var "rides_a=$(jq -r .rides_a <<<"$row")" \
    --env-var "plan_b=$plan_b" \
    --env-var "rides_b=$(jq -r .rides_b <<<"$row")" \
    --env-var "expected_fee=$(jq -r .expected_fee <<<"$row")" \
    ${FLEET_OWNER_ID:+--env-var "fleet_owner_id=$FLEET_OWNER_ID"} ${FLEET_TOKEN:+--env-var "fleet_token=$FLEET_TOKEN"}
done < <(jq -c '.[]' "$DIR/scenarios.json")

echo "Reports: $REPORTS_DIR"
if [ ${#FAILED[@]} -gt 0 ]; then echo "Failed: ${FAILED[*]}"; exit 1; fi
