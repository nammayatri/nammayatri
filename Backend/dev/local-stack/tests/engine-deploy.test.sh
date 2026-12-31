#!/usr/bin/env bash
# engine-check.sh on pretend programs, and deploy-backend.sh with a pretend
# docker and curl: what stops a swap, that going back is always possible, and
# that `check` changes nothing.
set -uo pipefail
HERE="$(cd "$(dirname "$0")/.." && pwd)"
T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
fails=0
want() { if eval "$2"; then printf '  ok    %s\n' "$1"; else printf '  FAIL  %s\n' "$1"; fails=$((fails+1)); fi; }

R=rider-app-exe D=dynamic-offer-driver-app-exe
good() {
  rm -rf "$T/app"; mkdir -p "$T/app"
  local calls='Error occured during client call: | movin: outside address refused'
  echo "$calls +222 +213" > "$T/app/$R"
  echo "$calls +222 +213 movin:unpaid" > "$T/app/$D"
  echo "$calls" > "$T/app/beckn-gateway-exe"
  echo 'a registry' > "$T/app/mock-registry-exe"
}
check() { sh "$HERE/stack/engine-check.sh" "$T/app" > "$T/out" 2>&1; }

echo "engine-check.sh"
good; want "the engine we want passes" check
want "  and the registry may have no call at all" 'grep -q "mock-registry-exe *makes no call" "$T/out"'
while IFS='|' read -r file drop add why; do
  good
  [ -z "$drop" ] || sed -i "s/$drop//" "$T/app/$file"
  [ -z "$add" ] || echo "$add" >> "$T/app/$file"
  want "refused: $why" '! check && grep -q "BAD  *$file" "$T/out"'
done <<X
$R|movin: outside address refused||rider without the refusal
beckn-gateway-exe|movin: outside address refused||gateway without the refusal
mock-registry-exe||Error occured during client call: |registry that starts calling, unguarded
$R|+213||rider without Algeria
$D|+222||driver without Mauritania
$D|movin:unpaid||driver without the wallet rule
$D||whatsapp_opt_api_call|driver that still opts in
$D||verify_with_source|driver that still checks papers outside
$R||Invalid token: |the long form of the session error
X
good; rm "$T/app/beckn-gateway-exe"; want "refused: a program is missing" '! check'

# ---- deploy-backend.sh ----
mkdir -p "$T/bin" "$T/stack"
cp "$HERE/stack/deploy-backend.sh" "$HERE/stack/engine-check.sh" "$T/stack/"
cat > "$T/bin/docker" <<'X'
#!/usr/bin/env bash
# Images are files in $T/img holding an id.
f() { echo "$T/img/$(echo "$1" | tr '/:' '__')"; }
echo "docker $*" >> "$T/calls"
case "$1 ${2:-}" in
  "pull "*) ;;
  "image inspect") cat "$(f "$3")" 2>/dev/null || exit 1 ;;
  "tag "*) cp "$(f "$2")" "$(f "$3")" ;;
  "images "*) ls "$T/img" | sed -n 's/^ny-rider_//p' ;;
  "run "*) sh "$T/stack/engine-check.sh" "$T/app" ;;
  "compose "*) ;;
esac
X
cat > "$T/bin/curl" <<'X'
#!/usr/bin/env bash
a="$*"
case "$a" in
  *openapi*) port=8013; [[ $a = *8016* ]] && port=8016; cat "$T/routes.$port" ;;
  *http_code*) printf 400 ;;
  *+000*) echo '{"errorPayload":[{"fieldName":["mobileNumber"]},{"fieldName":["mobileCountryCode"]}]}' ;;
  *) cat "$T/answer" ;;
esac
X
chmod +x "$T/bin/"*
export T PATH="$T/bin:$PATH"
fresh() {
  good; rm -rf "$T/img"; mkdir "$T/img"; : > "$T/calls"
  echo new > "$T/img/ghcr.io_nammayatri-algeria_ny-backend_latest"
  echo old > "$T/img/ny-rider_patched"
  echo older > "$T/img/ny-rider_rollback-20260914-1402"
  echo '{"/v2/rideSearch":{},"/v2/auth":{}}' > "$T/routes.8013"
  echo '{"/ui/driver/location":{}}' > "$T/routes.8016"
  echo '{"errorPayload":[{"fieldName":["mobileNumber"]}]}' > "$T/answer"
}
deploy() { bash "$T/stack/deploy-backend.sh" "$@" > "$T/out" 2>&1; }
running() { cat "$T/img/ny-rider_patched"; }

echo "deploy-backend.sh"
fresh; want "check passes" 'deploy check'
want "  and changes nothing" '[ "$(running)" = old ] && ! grep -Eq "docker (tag|compose)" "$T/calls"'
want "  and says what would restart" 'grep -q "would restart: rider-app" "$T/out"'
fresh; sed -i 's/+213//' "$T/app/$R"
want "a wrong engine is not swapped in" '! deploy && [ "$(running)" = old ] && ! grep -Eq "docker (tag|compose)" "$T/calls"'
fresh; want "a good one is" 'deploy && [ "$(running)" = new ]'
want "  with the old one kept" '[ "$(cat $T/img/ny-rider_rollback-$(date -u +%Y)*)" ] && grep -lq "^old$" "$T"/img/ny-rider_rollback-*'
want "  and a second run keeps no copy of the new one" 'deploy && ! grep -lq "^new$" "$T"/img/ny-rider_rollback-*'
want "rollback puts the old one back" 'deploy rollback && [ "$(running)" = old ]'
fresh; echo '{"/v2/rideSearch":{},"/v2/whatsapp/opt":{}}' > "$T/routes.8013"
want "a removed route still there is said" '! deploy && grep -q "BAD.*8013 still has: /v2/whatsapp/opt" "$T/out"'
fresh; : > "$T/routes.8016"; want "no list of routes is not a pass" '! deploy && grep -q "BAD.*8016 did not give" "$T/out"'
fresh; echo '{"errorPayload":[{"fieldName":["mobileNumber"]},{"fieldName":["mobileCountryCode"]}]}' > "$T/answer"
want "a refused country is said" '! deploy && grep -q "BAD.*+213 refused" "$T/out"'
want "no phone number is in the script" '! grep -Eq "[0-9]{8,}\"" "$HERE/stack/deploy-backend.sh"'

[ "$fails" = 0 ] || { echo "$fails failed"; exit 1; }
echo "all passed"
