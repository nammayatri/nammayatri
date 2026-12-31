#!/usr/bin/env bash
#
# Put a new engine image in place of the running one, or the previous one back.
#
#   bash deploy-backend.sh check      # pull, look inside, say what would restart
#   bash deploy-backend.sh            # the same, then swap
#   bash deploy-backend.sh rollback   # put the previous image back
#
# ── What this refuses to skip ──────────────────────────────────────────────
# 1. engine-check.sh must find our patches IN the programs, and what we took out
#    gone, before anything is swapped.
# 2. A rollback tag is made BEFORE the swap, so going back is one command. Run a
#    second time on the same image it swaps nothing: tagging then would make the
#    new engine its own rollback.
# 3. The compose file hardcodes `image: ny-rider:patched` on all five services
#    -- the NY_IMAGE variable its header describes is referenced nowhere. So the
#    swap is a re-tag of that name, not a variable.
#
# After the swap it asks the engine itself, with nobody's number: which routes it
# has, and which country codes it accepts.
#
set -uo pipefail
cd "$(dirname "$0")"
IMG=ghcr.io/nammayatri-algeria/ny-backend:latest
SERVICES="rider-app driver-app beckn-gateway mock-registry mock-google"
say() { printf '\n== %s  (%s)\n' "$*" "$(date -u +%T)"; }
ok()  { printf '   ok   %s\n' "$*"; }
bads=0
bad() { printf '   BAD  %s\n' "$*"; bads=$((bads + 1)); }

wait_up() {
  for port in 8013 8016; do
    for i in $(seq 1 60); do
      code=$(curl -s -o /dev/null -w '%{http_code}' "http://127.0.0.1:$port/" || true)
      [ "$code" != "000" ] && break
      sleep 2
    done
    [ "$code" != "000" ] && ok ":$port answering" || bad ":$port not answering after 120 s"
  done
}

if [ "${1:-}" = "rollback" ]; then
  last=$(docker images --format '{{.Tag}}' ny-rider | grep '^rollback-' | sort | tail -n 1)
  [ -n "$last" ] || { bad "no rollback tag"; exit 1; }
  say "rolling back to ny-rider:$last"
  docker tag "ny-rider:$last" ny-rider:patched
  docker compose up -d --no-build $SERVICES 2>&1 | tail -n 6
  wait_up
  [ "$bads" = 0 ]; exit
fi

say "pull $IMG"
docker pull -q "$IMG" >/dev/null || { bad "pull failed"; exit 1; }
ok "$(docker image inspect "$IMG" --format '{{.Id}}' | cut -c1-19)"

say "what is inside the four programs"
docker run --rm -v "$PWD/engine-check.sh:/engine-check.sh:ro" --entrypoint sh "$IMG" \
  /engine-check.sh /opt/app || { bad "not the engine we want — NOT swapping"; exit 1; }

new=$(docker image inspect "$IMG" --format '{{.Id}}')
now=$(docker image inspect ny-rider:patched --format '{{.Id}}' 2>/dev/null || echo none)

if [ "${1:-}" = "check" ]; then
  say "check only: nothing was swapped"
  [ "$new" = "$now" ] && ok "this image is already the running one" \
                      || ok "the swap would restart: $SERVICES"
  exit 0
fi

if [ "$new" = "$now" ]; then
  say "this image is already ny-rider:patched"
else
  say "rollback tag, then swap"
  RB="rollback-$(date -u +%Y%m%d-%H%M)"
  docker tag ny-rider:patched "ny-rider:$RB" || { bad "no rollback tag — NOT swapping"; exit 1; }
  ok "previous image kept as ny-rider:$RB"
  docker tag "$IMG" ny-rider:patched
fi
docker compose up -d --no-build $SERVICES 2>&1 | tail -n 6
wait_up

say "the engine's own list of routes"
# <port> <a route that must be there> <routes that must not>
routes() {
  local port=$1 keep=$2; shift 2
  local list; list=$(curl -s "http://127.0.0.1:$port/openapi" | grep -o '"/[^"]*":' | tr -d '":' | sort -u)
  echo "$list" | grep -qxF "$keep" || { bad ":$port did not give its list"; return; }
  local left; left=$(for r in "$@"; do echo "$list" | grep -xF "$r"; done)
  [ -z "$left" ] && ok ":$port $(echo "$list" | wc -l) routes, none of the removed ones" \
                 || bad ":$port still has: $(echo $left)"
}
routes 8013 /v2/rideSearch /v2/whatsapp/opt /v2/language/translate /v2/update/status \
  /v2/webengage/2/customer /v2/exotel/call/driver/number /v2/exotel/call/statusCallback \
  '/v2/ride/{rideId}/call/driver'
routes 8016 /ui/driver/location /ui/whatsapp/opt /service/idfy/verification \
  /ui/exotel/call/customer/number /ui/exotel/call/statusCallback \
  /ui/driver/register/dl /ui/driver/register/rc /ui/driver/register/validateImage

say "both country codes are accepted (a one-digit number: refused, nobody is created)"
# The answer names every field it refuses. The number always; the code only when
# it is not one of ours, which +000 proves the test can see.
for at in 8013/v2/auth 8016/ui/auth; do
  for cc in +222 +213 +000; do
    answer=$(curl -s -X POST "http://127.0.0.1:$at" -H 'content-type: application/json' \
      -d "{\"mobileCountryCode\":\"$cc\",\"mobileNumber\":\"1\",\"merchantId\":\"YATRI\"}")
    want=accepted; [ "$cc" = +000 ] && want=refused
    case "$answer" in
      *'"mobileCountryCode"'*) got=refused ;;
      *'"mobileNumber"'*)      got=accepted ;;
      *)                       got="no answer" ;;
    esac
    [ "$got" = "$want" ] && ok ":$at $cc $got" || bad ":$at $cc $got, expected $want"
  done
done

[ "$bads" = 0 ] || { say "$bads BAD line(s) above. To go back: bash deploy-backend.sh rollback"; exit 1; }
say "done — now prove a full ride in each country"
