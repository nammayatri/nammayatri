#!/usr/bin/env bash
#
# Point this backend's push notifications at a real Firebase project.
#
#     ./apply-fcm.sh /path/to/service-account.json
#
# ── Why this is only config ─────────────────────────────────────────────────
# Push was never missing. `Kernel.External.FCM.Flow` is compiled into the
# running binaries, nine message types exist, and the rider app has been
# collecting device tokens since the day it shipped. The only thing wrong was
# the key: upstream's placeholder ships with `project_id: jp-beckn-dev` and a
# private key that is literally `xxxxxxx`, which produces
#
#     [FCM] |> error while sending message to person with id … : "Bad RSA key!"
#
# on every single send. So this changes the key on both sides and restarts three
# containers. No rebuild, no new service, nothing added to the compose file --
# the same trick that gave us maps and routing for nothing.
#
# ── The key, and never the address (2026-12-30) ─────────────────────────────
# Since 2026-09-16 `fcm_url` is not Google's address: it is our relay's, one per
# side, and the relay is what makes the iPhones ring (maps-shim/push-relay.js).
# Written before the relay, this script put Google's own address back in both
# tables, and every iPhone would have gone silent with no error anywhere. Now it
# leaves the address alone, and stops if it is not the relay's:
#
#     ./apply-fcm.sh --set-relay KEY.json      a new stack: write it as well
#
# It also stops when the key is of another Firebase project than the one in the
# address: the phones are registered with that project and no other.
#
# ── BOTH sides, deliberately ────────────────────────────────────────────────
# The rider config lives on `atlas_app.merchant`; the driver config lives on
# `atlas_driver_offer_bpp.transporter_config`, under slightly different column
# names, and carries the *same* dead placeholder. One Firebase service account
# is scoped to the whole project rather than to one app, so the single key given
# here serves the passenger app today and the driver app the day it exists.
# Doing only half now would mean rediscovering the other half later.
#
# ── The secret ──────────────────────────────────────────────────────────────
# The JSON is read from the path you pass and is NEVER written into this
# repository. It lands base64-encoded in Postgres, which `backup.sh` already
# covers. Anyone holding it can send push as Movin DZ, so if it leaks the fix is
# Firebase console -> Service accounts -> generate a new key, then re-run this.
#
# ── Traps this is written around ────────────────────────────────────────────
#   * `docker exec` WITHOUT -i does not forward stdin at all. A heredoc piped to
#     psql that way runs with no input, does nothing, and exits 0 -- a
#     verification step written that way reported success having checked
#     nothing. SQL goes in as a FILE, via docker cp, every time.
#   * `base64` wraps at 76 columns by default. A wrapped value stored in a text
#     column decodes to broken JSON; -w 0 is not optional.
#   * A 200 from anything here proves nothing. Every write is read back.
set -euo pipefail

SET_RELAY=0
if [ "${1:-}" = --set-relay ]; then SET_RELAY=1; shift; fi
SA="${1:-}"
REDIS="${REDIS:-ny-redis}"
RELAY="http://localhost:8030/push"
PG="${PG:-ny-postgres}"
DB="${DB:-atlas_dev}"

if [ -z "$SA" ] || [ ! -f "$SA" ]; then
  echo "usage: ./apply-fcm.sh [--set-relay] /path/to/service-account.json" >&2
  echo >&2
  echo "Firebase console -> Project settings -> Service accounts" >&2
  echo "  -> Generate new private key" >&2
  exit 1
fi

# Fail here rather than halfway through, and name the project being installed so
# a wrong file is caught by eye before it reaches the database.
PROJECT=$(python3 - "$SA" <<'PY'
import json, sys
d = json.load(open(sys.argv[1]))
missing = [k for k in ("type", "project_id", "private_key", "client_email") if not d.get(k)]
if missing:
    sys.exit("not a service-account key -- missing: " + ", ".join(missing))
if d["type"] != "service_account":
    sys.exit("type is %r, expected service_account" % d["type"])
if "PRIVATE KEY" not in d["private_key"] or "xxxx" in d["private_key"]:
    sys.exit("private_key is a placeholder, not a real key")
print(d["project_id"])
PY
)

# One address per side: the relay needs to know who is being told.
url_for() { echo "$RELAY/$1/v1/projects/$PROJECT/messages:send"; }
psql_q() { docker exec "$PG" psql -U postgres -d "$DB" -X -At -c "$1"; }

if [ "$SET_RELAY" = 0 ]; then
  for side in rider driver; do
    [ "$side" = rider ] && table=atlas_app.merchant || table=atlas_driver_offer_bpp.transporter_config
    now=$(psql_q "select distinct coalesce(fcm_url, '') from $table") || { echo "could not read $table" >&2; exit 1; }
    if [ "$now" != "$(url_for "$side")" ]; then
      echo "STOP, nothing changed: the $side side does not point at our relay for the project $PROJECT." >&2
      echo "  there now : $now" >&2
      echo "  expected  : $(url_for "$side")" >&2
      echo "Another project in the address: this is the wrong key. Another address: see --set-relay above." >&2
      exit 1
    fi
  done
fi

echo "project : $PROJECT"
[ "$SET_RELAY" = 1 ] && echo "address : our relay's, written on both sides" || echo "address : our relay's, unchanged"
echo

B64=$(base64 -w 0 "$SA")
rider_url=""; driver_url=""
if [ "$SET_RELAY" = 1 ]; then
  rider_url=", fcm_url = '$(url_for rider)'"
  driver_url=", fcm_url = '$(url_for driver)'"
fi

SQL=$(mktemp /tmp/fcm-XXXXXX.sql)
trap 'rm -f "$SQL"' EXIT
cat > "$SQL" <<SQLEOF
\\set ON_ERROR_STOP on
begin;
update atlas_app.merchant set fcm_service_account = '${B64}'${rider_url};
update atlas_driver_offer_bpp.transporter_config set fcm_service_account = '${B64}'${driver_url};
commit;

-- Read back through a decode, so a wrapped or truncated value cannot pass.
select 'rider ' as side,
       fcm_url,
       (convert_from(decode(fcm_service_account,'base64'),'UTF8')::json->>'project_id') as project,
       (convert_from(decode(fcm_service_account,'base64'),'UTF8')::json->>'client_email') as account
  from atlas_app.merchant
union all
select 'driver',
       fcm_url,
       (convert_from(decode(fcm_service_account,'base64'),'UTF8')::json->>'project_id'),
       (convert_from(decode(fcm_service_account,'base64'),'UTF8')::json->>'client_email')
  from atlas_driver_offer_bpp.transporter_config;
SQLEOF

docker cp "$SQL" "$PG:/tmp/fcm.sql" >/dev/null
rc=0
docker exec "$PG" psql -U postgres -d "$DB" -v ON_ERROR_STOP=1 -f /tmp/fcm.sql || rc=$?
docker exec "$PG" rm -f /tmp/fcm.sql
[ "$rc" = 0 ] || { echo "the key was NOT changed" >&2; exit 1; }

# The engine keeps, in Redis, a copy of the row and the access token made with
# the old key; a restart alone would go on using both.
echo
echo "removing the copies in Redis..."
for pattern in '*:mobility:fcm_token' '*CachedQueries:Merchant:*' '*CachedQueries:TransporterConfig:*'; do
  docker exec "$REDIS" redis-cli --scan --pattern "$pattern" | while IFS= read -r key; do
    [ -n "$key" ] && docker exec "$REDIS" redis-cli DEL "$key" >/dev/null
  done || true
done

echo "restarting what keeps them in memory..."
docker restart ny-rider ny-driver ny-maps-shim >/dev/null
echo "done."
echo
echo "Next: send one notification to an Android and one to an iPhone, and read the log."
echo "  docker logs ny-maps-shim --since 5m 2>&1 | grep '\[push\]'"
echo
echo "  fcm 200 / ios ... 200     -> accepted by Google / by Apple"
echo "  'Bad RSA key!' (ny-rider) -> the key did not take"
echo "  INVALID_ARGUMENT / 404 on"
echo "  the TOKEN                 -> config is CORRECT, the device token is fake"
