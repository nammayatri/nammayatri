#!/usr/bin/env bash
# The launch reset (the owner, 2026-12-07): the console starts at zero. Every
# ride, search, rating, report, sanction, message, proposed place and wallet
# movement from before launch is DELETED, and so is every account that is not
# on the keep list, the « supprimé » ones included. What happens from now on is
# real, and nothing else is left to tell it apart from.
#
#   sudo ./launch-reset.sh            the whole reset, then ROLLBACK: who stays, who
#                                     goes, every table before and after. Writes nothing.
#   sudo ./launch-reset.sh --apply    the same, kept: after an off-site backup and a
#                                     dump of the three schemas, and after you type the
#                                     confirmation it asks for
#
#   Rehearsal, on a throwaway copy of last night's backup (nothing live is touched):
#     REHEARSE_HOOK='./launch-reset.sh --rehearsal "$R_PG" --apply' \
#       ./restore.sh rehearse offsite:latest
#
# ── Who stays ───────────────────────────────────────────────────────────────
# The numbers in $KEEP_FILE (default /opt/ny/secrets/launch-keep.numbers, NOT in
# git: this repository is public), one per line, `+213 05XXXXXXXX` or
# `+222 2XXXXXXX`; # starts a comment. A kept number keeps its driver AND its
# passenger account; `passenger` or `driver` after it keeps only that one, and
# the other is deleted (the owner, 2026-12-07: his own number stays a passenger,
# not a driver). The store-review numbers are kept ALWAYS, whatever the file
# says (the owner, 2026-12-07: « don't delete them ever »): +222 22000701 /
# 22000702 and +213 0555000194..197. The two ADMIN rows of the driver side are
# never considered.
#
# A kept account keeps its papers, its approval (driver_information.enabled; the
# console's history of decisions goes like the rest), its sessions, its saved places
# and its wallet BALANCE, which becomes one « opening balance » line (the ledger
# history goes; a welcome gift's own row stays, for take-back.sql). Its rides,
# ratings and the rest of its history go like everyone's.
#
# ── What stays untouched ────────────────────────────────────────────────────
# Prices, fare policies, merchants, the maps and the place index, the welcome-gift
# and wallet settings and their change log, message templates, the console's users
# and sessions, its Tests page list, and admin_audit: the record of who did what,
# including the deletions that people asked for.
#
# ── It refuses, changing nothing, when ─────────────────────────────────────
#   * the keep file is missing, empty, or has a line that is not a number
#     (optionally followed by `passenger` or `driver`);
#   * a number in it matches no account, of that side when one is named (a typo
#     would delete the person meant);
#   * an account it would delete was made after $NEW_SINCE, i.e. after the owner
#     read the list (--include-new to go on anyway, once he has looked);
#   * a ride is not finished, or a deletion request is still open;
#   * more accounts would go than this was written for ($MAX_GONE_*);
#   * afterwards, inside the transaction: a review or kept account is missing, an
#     unlisted account is still there, or a wallet no longer equals its ledger.
#
# ── What it does, live ──────────────────────────────────────────────────────
#   1. checks; 2. the lists; 3. the reset in one transaction, rolled back (the
#   dry run stops here); 4. the confirmation; 5. `systemctl start
#   movin-backup.service` (off-site) and a dump of the three schemas into
#   /root/pre-launch-reset/ (root-only, REAL data: remove it once the launch has
#   settled); 6. the reset, committed; 7. Redis: the route keys of old rides and
#   anything naming a deleted person or session; 8. files: the paper folders of
#   drivers who are gone, and every profile photograph that is not a kept
#   person's; 9. the counts again.
# `--rehearsal CONTAINER` does 1, 2, 3 and 6 against that database and nothing else.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$HERE"

PG="${PG:-ny-postgres}"
DB="${DB:-atlas_dev}"
REDIS="${REDIS:-ny-redis}"
KEEP_FILE="${KEEP_FILE:-/opt/ny/secrets/launch-keep.numbers}"
RESET_SQL="$HERE/launch-reset.sql"
SAFETY_DIR="${SAFETY_DIR:-/root/pre-launch-reset}"
DOCS_VOLUME="${DOCS_VOLUME:-local-stack_movin-driver-docs}"
AVATARS_VOLUME="${AVATARS_VOLUME:-local-stack_avatars}"
# After the owner read the list of live accounts (2026-12-07, evening).
NEW_SINCE="${NEW_SINCE:-2026-12-07 16:00:00+00}"
# Measured 2026-12-07: 65 drivers and 103 passengers in all, the kept ones included.
MAX_GONE_DRIVERS="${MAX_GONE_DRIVERS:-70}"
MAX_GONE_RIDERS="${MAX_GONE_RIDERS:-110}"
# The store-review numbers: kept always (Algerian ones in both stored forms).
REVIEW="+222 22000701
+222 22000702
+213 0555000194
+213 0555000195
+213 0555000196
+213 0555000197"

APPLY=0 REHEARSAL=0 INCLUDE_NEW=0
while [ $# -gt 0 ]; do
  case "$1" in
    --apply) APPLY=1 ;;
    --rehearsal) REHEARSAL=1; PG="${2:?--rehearsal needs the database container}"; shift ;;
    --include-new) INCLUDE_NEW=1 ;;
    -h|--help) sed -n '2,62p' "$0"; exit 0 ;;
    *) echo "usage: ./launch-reset.sh [--apply] [--rehearsal CONTAINER] [--include-new]" >&2; exit 2 ;;
  esac
  shift
done

say() { printf '\n\033[1m== %s\033[0m\n' "$*"; }
ok() { printf '   \033[1;32mok  \033[0m%s\n' "$*"; }
info() { printf '       %s\n' "$*"; }
die() { printf '\n\033[1;31mSTOPPED: \033[0m%s\n' "$*" >&2; exit 1; }

pg() { docker exec "$PG" psql -U postgres -d "$DB" -v ON_ERROR_STOP=1 -X -q "$@"; }
pgf() { docker exec -i "$PG" psql -U postgres -d "$DB" -v ON_ERROR_STOP=1 -X -q "$@"; }
count() { pg -At -c "$1"; }

say "checks"
[ "$REHEARSAL" = 1 ] || [ "$(id -u)" = 0 ] || die "run it with sudo"
docker inspect -f '{{.State.Running}}' "$PG" 2>/dev/null | grep -qx true || die "the database container $PG is not running"
pg -At -c 'select 1' >/dev/null || die "the database does not answer"
ok "the database $PG / $DB answers"
[ -f "$RESET_SQL" ] || die "$RESET_SQL is missing"
[ -f "$KEEP_FILE" ] || die "the keep list $KEEP_FILE is missing: one number per line, e.g. +213 05XXXXXXXX (or +213 05XXXXXXXX passenger)"

# The keep list, checked line by line: a line that is not a number stops it.
KEEP_LINES="$(sed -e 's/#.*//' -e 's/[[:space:]]\+/ /g' -e 's/^ //' -e 's/ $//' "$KEEP_FILE" | grep -v '^$' || true)"
[ -n "$KEEP_LINES" ] || die "the keep list $KEEP_FILE has no number in it: that would delete everyone but the review accounts"
while read -r line; do
  [[ "$line" =~ ^\+222\ [234][0-9]{7}(\ (passenger|driver))?$ || "$line" =~ ^\+213\ 0?[567][0-9]{8}(\ (passenger|driver))?$ ]] \
    || die "not a Mauritanian (+222 8 digits) or Algerian (+213 0 and 9 digits) number, optionally followed by passenger or driver, in the keep list: « $line »"
done <<<"$KEEP_LINES"
ok "the keep list: $(wc -l <<<"$KEEP_LINES") number(s), plus the 6 store-review numbers, always"

# One VALUES row per stored form: Algerian numbers are seen with and without the trunk zero.
# d / r: whether the number keeps its driver / its passenger account (both, unless one is named).
values() {
  local review="$1" cc num role d r
  while read -r cc num role; do
    [ -n "$cc" ] || continue
    d=true r=true
    case "$role" in passenger) d=false ;; driver) r=false ;; esac
    if [ "$cc" = "+213" ]; then
      num="${num#0}"
      printf "('%s','0%s',%s,%s,%s),('%s','%s',%s,%s,%s),\n" "$cc" "$num" "$review" "$d" "$r" "$cc" "$num" "$review" "$d" "$r"
    else
      printf "('%s','%s',%s,%s,%s),\n" "$cc" "$num" "$review" "$d" "$r"
    fi
  done
}
KEEP_VALUES="$( { values true <<<"$REVIEW"; values false <<<"$KEEP_LINES"; } | sed '$ s/,$//')"
HEADER="BEGIN;
SET LOCAL lock_timeout = '10s';
CREATE TEMP TABLE _keep_num (cc text, num text, review boolean, d boolean, r boolean) ON COMMIT DROP;
INSERT INTO _keep_num VALUES
$KEEP_VALUES;"
# The same list, for the reads below (outside the reset's transaction).
KEEP_CTE="WITH k(cc, num, review, d, r) AS (VALUES $(tr -d '\n' <<<"$KEEP_VALUES"))"

missing="$(while read -r cc num role; do
  n="${num#0}"
  dsql="(select count(*) from atlas_driver_offer_bpp.person where role = 'DRIVER' and mobile_country_code = '$cc' and unencrypted_mobile_number in ('$num','$n','0$n'))"
  rsql="(select count(*) from atlas_app.person where role = 'USER' and mobile_country_code = '$cc' and unencrypted_mobile_number in ('$num','$n','0$n'))"
  case "$role" in passenger) dsql=0 ;; driver) rsql=0 ;; esac
  c=$(count "select $dsql + $rsql")
  if [ "$c" = 0 ]; then printf '%s %s %s; ' "$cc" "$num" "$role"; fi
done <<<"$KEEP_LINES")"
[ -z "$missing" ] || die "these numbers of the keep list match no account (a typo would delete the person meant): $missing"
ok "every number of the keep list matches an account"

say "unfinished business"
open_rides=$(count "select (select count(*) from atlas_driver_offer_bpp.ride where status not in ('COMPLETED','CANCELLED')) + (select count(*) from atlas_app.ride where status not in ('COMPLETED','CANCELLED'))")
[ "$open_rides" = 0 ] || die "$open_rides ride(s) are not finished: wait until they are"
ok "no ride in progress"
open_del=$(count "select count(*) from movin.deletion_request where status = 'open'")
[ "$open_del" = 0 ] || die "$open_del deletion request(s) are still open: handle them in the console first"
ok "no deletion request open"

say "who stays"
pg -F' | ' -At -c "$KEEP_CTE
  select 'driver', p.mobile_country_code, p.unencrypted_mobile_number, coalesce(p.first_name,''), to_char(p.created_at,'YYYY-MM-DD'),
         case when bool_or(k.review) then 'STORE REVIEW' else '' end
    from atlas_driver_offer_bpp.person p join k on k.cc = p.mobile_country_code and k.num = p.unencrypted_mobile_number and k.d
   where p.role = 'DRIVER' group by p.id, 2, 3, 4, 5
  union all
  select 'passenger', p.mobile_country_code, p.unencrypted_mobile_number, coalesce(p.first_name,''), to_char(p.created_at,'YYYY-MM-DD'),
         case when bool_or(k.review) then 'STORE REVIEW' else '' end
    from atlas_app.person p join k on k.cc = p.mobile_country_code and k.num = p.unencrypted_mobile_number and k.r
   where p.role = 'USER' group by p.id, 2, 3, 4, 5
  order by 1, 2, 3" | sed 's/^/   /'

say "who goes"
GONE_LIVE="$(pg -F' | ' -At -c "$KEEP_CTE
  select 'driver', p.mobile_country_code, p.unencrypted_mobile_number, coalesce(p.first_name,''), to_char(p.created_at,'YYYY-MM-DD HH24:MI')
    from atlas_driver_offer_bpp.person p left join k on k.cc = p.mobile_country_code and k.num = p.unencrypted_mobile_number and k.d
   where p.role = 'DRIVER' and k.cc is null and p.unencrypted_mobile_number is not null
  union all
  select 'passenger', p.mobile_country_code, p.unencrypted_mobile_number, coalesce(p.first_name,''), to_char(p.created_at,'YYYY-MM-DD HH24:MI')
    from atlas_app.person p left join k on k.cc = p.mobile_country_code and k.num = p.unencrypted_mobile_number and k.r
   where p.role = 'USER' and k.cc is null and p.unencrypted_mobile_number is not null
  order by 1, 2, 5")"
info "accounts with a number (people who could still sign in), deleted:"
if [ -n "$GONE_LIVE" ]; then sed 's/^/          /' <<<"$GONE_LIVE"; else info "   none"; fi
erased=$(count "select (select count(*) from atlas_driver_offer_bpp.person where role = 'DRIVER' and unencrypted_mobile_number is null) || ' driver(s) and ' || (select count(*) from atlas_app.person where role = 'USER' and unencrypted_mobile_number is null) || ' passenger(s)'")
info "accounts already erased (« supprimé », no number), deleted: $erased"

NEW="$(pg -F' | ' -At -c "$KEEP_CTE
  select 'driver', p.mobile_country_code, p.unencrypted_mobile_number, coalesce(p.first_name,''), p.created_at
    from atlas_driver_offer_bpp.person p left join k on k.cc = p.mobile_country_code and k.num = p.unencrypted_mobile_number and k.d
   where p.role = 'DRIVER' and k.cc is null and p.created_at >= '$NEW_SINCE'
  union all
  select 'passenger', p.mobile_country_code, p.unencrypted_mobile_number, coalesce(p.first_name,''), p.created_at
    from atlas_app.person p left join k on k.cc = p.mobile_country_code and k.num = p.unencrypted_mobile_number and k.r
   where p.role = 'USER' and k.cc is null and p.created_at >= '$NEW_SINCE'")"
if [ -n "$NEW" ]; then
  sed 's/^/   NEW SINCE THE LIST: /' <<<"$NEW"
  [ "$INCLUDE_NEW" = 1 ] || die "these accounts were made after $NEW_SINCE, so nobody has decided about them. Add their number to the keep list, or re-run with --include-new to delete them too."
  info "--include-new: deleted with the rest"
fi

say "the reset, in one transaction"
run_reset() {  # $1 = COMMIT or ROLLBACK
  { printf '%s\n' "$HEADER"; cat "$RESET_SQL"; printf '%s;\n' "$1"; } | pgf -At -F'|' -f -
}
OUT="$(run_reset ROLLBACK)" || die "the reset failed (see above): nothing was changed"
kept_line="$(grep '^kept|' <<<"$OUT")"
IFS='|' read -r _ KD KR KREV <<<"$kept_line"
report() {
  printf '   %-46s %8s %8s\n' table before after
  grep '^report|' <<<"$1" | while IFS='|' read -r _ tbl before after; do
    [ "$before" = "$after" ] && [ "$before" = 0 ] && continue
    printf '   %-46s %8s %8s\n' "$tbl" "$before" "$after"
  done
}
report "$OUT"
info "kept: $KD driver(s), $KR passenger(s), of which $KREV store-review account(s)"
gone_d=$(grep '^report|atlas_driver_offer_bpp.person|' <<<"$OUT" | awk -F'|' '{print $3-$4}')
gone_r=$(grep '^report|atlas_app.person|' <<<"$OUT" | awk -F'|' '{print $3-$4}')
[ "$gone_d" -le "$MAX_GONE_DRIVERS" ] || die "$gone_d drivers would go; at most $MAX_GONE_DRIVERS were expected"
[ "$gone_r" -le "$MAX_GONE_RIDERS" ] || die "$gone_r passengers would go; at most $MAX_GONE_RIDERS were expected"
ok "$gone_d driver(s) and $gone_r passenger(s) would be deleted; every check inside the transaction passed"

if [ "$APPLY" != 1 ]; then
  say "dry run: all of that was rolled back, nothing was written"
  info "to do it:  sudo ./launch-reset.sh --apply 2>&1 | tee ~/launch-reset.log"
  exit 0
fi

say "the confirmation"
WANT="delete everything before launch"
if [ "$REHEARSAL" = 1 ] || [ "${CONFIRM:-}" = "$WANT" ]; then answer="$WANT"
else printf '       none of this can be undone except from the backup. Type  %s  to go on: ' "$WANT"; read -r answer < /dev/tty; fi
[ "$answer" = "$WANT" ] || die "not confirmed; nothing changed"

TOKENS="" GONE_IDS="" KEEP_DRIVER_IDS="" KEEP_AVATARS=""
if [ "$REHEARSAL" != 1 ]; then
  say "an off-site backup, and a dump of the three schemas"
  systemctl start movin-backup.service || die "the backup failed: journalctl -u movin-backup.service"
  ok "movin-backup.service: $(systemctl show -p Result --value movin-backup.service)"
  umask 077
  mkdir -p "$SAFETY_DIR"; chmod 700 "$SAFETY_DIR"
  DUMP="$SAFETY_DIR/before-reset-$(date -u +%Y%m%d-%H%M%S).sql"
  docker exec "$PG" pg_dump -U postgres -d "$DB" -n atlas_app -n atlas_driver_offer_bpp -n movin > "$DUMP" || die "the dump failed"
  chmod 600 "$DUMP"
  ok "$DUMP ($(du -h "$DUMP" | cut -f1)), root-only. REAL data: remove it when the launch has settled."

  # Read before the rows that hold them are gone.
  TOKENS="$(count "$KEEP_CTE select t.token from atlas_driver_offer_bpp.registration_token t where t.entity_id::text not in (select p.id::text from atlas_driver_offer_bpp.person p join k on k.cc = p.mobile_country_code and k.num = p.unencrypted_mobile_number and k.d)
                    union all select t.token from atlas_app.registration_token t where t.entity_id::text not in (select p.id::text from atlas_app.person p join k on k.cc = p.mobile_country_code and k.num = p.unencrypted_mobile_number and k.r)")"
  GONE_IDS="$(count "$KEEP_CTE select p.id::text from atlas_driver_offer_bpp.person p left join k on k.cc = p.mobile_country_code and k.num = p.unencrypted_mobile_number and k.d where p.role = 'DRIVER' and k.cc is null
                     union all select p.id::text from atlas_app.person p left join k on k.cc = p.mobile_country_code and k.num = p.unencrypted_mobile_number and k.r where p.role = 'USER' and k.cc is null")"
  KEEP_DRIVER_IDS="$(count "$KEEP_CTE select p.id::text from atlas_driver_offer_bpp.person p join k on k.cc = p.mobile_country_code and k.num = p.unencrypted_mobile_number and k.d where p.role = 'DRIVER'")"
  # maps-shim/avatars.js: d_<driver id>, h_<first 32 hex of the passenger's number hash>.
  KEEP_AVATARS="$( { sed 's/^/d_/' <<<"$KEEP_DRIVER_IDS";
                     count "$KEEP_CTE select 'h_' || left(encode(p.mobile_number_hash, 'hex'), 32) from atlas_app.person p join k on k.cc = p.mobile_country_code and k.num = p.unencrypted_mobile_number and k.r where p.role = 'USER' and p.mobile_number_hash is not null"; } | grep -v '^d_$' || true)"
fi

say "the reset, kept"
OUT="$(run_reset COMMIT)" || die "the reset failed (see above): its transaction was rolled back, nothing changed"
report "$OUT"
ok "committed"

if [ "$REHEARSAL" != 1 ]; then
  say "Redis: old rides' route keys, and anything naming a deleted person or session"
  del=0
  keys="$( { docker exec "$REDIS" redis-cli --scan --pattern '*waypoints:*';
             while read -r id; do [ -n "$id" ] && docker exec "$REDIS" redis-cli --scan --pattern "*${id}*"; done <<<"$GONE_IDS";
             while read -r tok; do [ -n "$tok" ] && docker exec "$REDIS" redis-cli --scan --pattern "*${tok}*"; done <<<"$TOKENS"; } | sort -u)"
  while read -r key; do
    [ -n "$key" ] || continue
    docker exec "$REDIS" redis-cli DEL "$key" >/dev/null && del=$((del + 1))
  done <<<"$keys"
  ok "$del key(s) dropped (the merchants' and prices' caches stay: they are still right)"

  say "files: the papers of drivers who are gone, and photographs that are not a kept person's"
  docs="$(docker volume inspect -f '{{.Mountpoint}}' "$DOCS_VOLUME")"
  # Never a path that is not a Docker volume's own folder: an empty answer would be « / ».
  [[ "$docs" == /var/lib/docker/volumes/?*/_data && -d "$docs" ]] || die "the papers volume is not where expected (« $docs »): files left as they are"
  n=0
  for dir in "$docs"/*/; do
    [ -d "$dir" ] || continue
    name="$(basename "$dir")"
    grep -qxF "$name" <<<"$KEEP_DRIVER_IDS" && continue
    rm -rf -- "$dir" && n=$((n + 1))
  done
  ok "$n paper folder(s) removed; $(ls "$docs" | wc -l) left (the kept drivers')"
  av="$(docker volume inspect -f '{{.Mountpoint}}' "$AVATARS_VOLUME")"
  [[ "$av" == /var/lib/docker/volumes/?*/_data && -d "$av" ]] || die "the photographs volume is not where expected (« $av »): files left as they are"
  n=0
  for f in "$av"/*; do
    [ -f "$f" ] || continue
    key="$(basename "$f")"; key="${key%.*}"
    grep -qxF "$key" <<<"$KEEP_AVATARS" && continue
    rm -f -- "$f" && n=$((n + 1))
  done
  ok "$n photograph(s) removed; $(ls "$av" | wc -l) left"
fi

say "after"
left_d=$(count "select count(*) from atlas_driver_offer_bpp.person where role = 'DRIVER'")
left_r=$(count "select count(*) from atlas_app.person where role = 'USER'")
rides=$(count "select (select count(*) from atlas_app.ride) + (select count(*) from atlas_driver_offer_bpp.ride)")
ok "$left_d driver(s) and $left_r passenger(s) left, all on the keep list; $rides ride(s)"
say "done"
if [ "$REHEARSAL" = 1 ]; then info "(a rehearsal: this was a throwaway copy)"
else
  info "next: sudo ./launch-gate.sh, then the console (every count at zero), then sign in once"
  info "      with a kept account and once with a review account: both must still work."
fi
