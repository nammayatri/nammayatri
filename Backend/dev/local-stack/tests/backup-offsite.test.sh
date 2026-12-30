#!/usr/bin/env bash
# stack/backup.sh, the copies kept off the server: the real script and the real
# rclone, on a local folder in the place of the Drive. 2026-12-30.
#
# It deletes backups, so what matters is what it does NOT delete: a recent copy,
# a file that is not ours, anything at all when the recent copies are too few,
# when tonight's is missing or when the list cannot be read.
set -uo pipefail
cd "$(dirname "$0")"
command -v rclone >/dev/null || { echo "  skipped: rclone is not installed here"; exit 0; }
B="$PWD/../stack/backup.sh"
T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
fails=0
pass() { echo "  ok  $*"; }
fail() { echo "  BAD $*"; fails=$((fails + 1)); }
name() { echo "movin-$(date -u -d "$1" +%Y%m%dT%H%M%SZ).tar.gz.gpg"; }
export RCLONE_CONFIG=/dev/null
fill() {   # $1 recent copies, $2 old ones; every file dated now: only the NAME counts
  rm -rf "$T/drive"; mkdir -p "$T/drive/sub"
  local i
  for ((i = 0; i < $1; i++)); do echo x > "$T/drive/$(name "$i days ago")"; done
  for ((i = 0; i < $2; i++)); do echo x > "$T/drive/$(name "$((31 + i)) days ago")"; done
}
run() { RCLONE_REMOTE="${R-$T/drive}" "$B" prune-offsite "$@" > "$T/log" 2>&1; }
count() { find "$T/drive" -maxdepth 1 -type f | wc -l; }

fill 10 5
PART="$(name '40 days ago').part"; echo x > "$T/drive/$PART"; echo x > "$T/drive/notes.txt"
echo x > "$T/drive/movin-20200101.tar.gz.gpg"; echo x > "$T/drive/sub/$(name '60 days ago')"
run --dry-run; rc=$?
[ $rc = 0 ] && [ "$(count)" = 18 ] && [ "$(grep -c 'would remove' "$T/log")" = 5 ] && pass "dry run: names the 5 old ones, removes nothing" || fail "dry run (rc $rc, $(count) files)"
run; rc=$?
[ $rc = 0 ] && [ "$(count)" = 13 ] && pass "the 5 copies older than 30 days are gone, the 10 recent stay" || fail "removal (rc $rc, $(count) files): $(cat "$T/log")"
[ -f "$T/drive/notes.txt" ] && [ -f "$T/drive/movin-20200101.tar.gz.gpg" ] && [ -f "$T/drive/$PART" ] && [ "$(ls "$T/drive/sub" | wc -l)" = 1 ] \
  && pass "what is not named exactly like a backup of ours is never touched" || fail "a file that is not ours was removed"
run; [ $? = 0 ] && [ "$(count)" = 13 ] && pass "again: nothing left to remove" || fail "second run"

fill 6 5; run; rc=$?
[ $rc = 1 ] && [ "$(count)" = 11 ] && pass "only 6 recent copies: the old ones are kept, and it says so" || fail "too few recent (rc $rc, $(count))"
fill 0 5; run; [ $? = 1 ] && [ "$(count)" = 5 ] && pass "no recent copy at all: nothing removed" || fail "no recent copy"
fill 10 5
KEEP_OFFSITE_DAYS=0 run; [ $? = 0 ] && [ "$(count)" = 15 ] && pass "KEEP_OFFSITE_DAYS=0: everything is kept" || fail "0 days"
for bad in 3 abc -5 30x; do
  KEEP_OFFSITE_DAYS="$bad" run; [ $? = 1 ] && [ "$(count)" = 15 ] || fail "KEEP_OFFSITE_DAYS=$bad was accepted"
done; pass "a number of days that makes no sense: nothing removed"
R="nosuchremote:x" run; [ $? = 1 ] && [ "$(count)" = 15 ] && pass "the list cannot be read: nothing removed" || fail "unreadable list"

# ── a whole night ───────────────────────────────────────────────────────────
# take() with a stand-in `docker` that answers what the script asks: the
# databases are restore.test.sh's business (it needs a real Docker), the way out
# of the server is this one's.
mkdir "$T/bin" "$T/tmp"
cat > "$T/bin/docker" <<'EOF'
#!/usr/bin/env bash
all="$*"
case "$1" in
  inspect) echo "PASSETTO_PG_BACKEND_CONN_STRING=postgres://u:p@keys-db:5432/passetto" ;;
  volume)  exit 0 ;;
  run)     if [[ "$all" == *"wc -l"* ]]; then echo 1; else
             for a in "$@"; do [[ "$a" == *:/out ]] && out="${a%:/out}"; done
             echo paper > "$out/p"; tar -czf "$out/documents.tar.gz" -C "$out" p; fi ;;
  exec)    case "$all" in
             *pg_dump*)      [ -n "${DUMP_FAILS:-}" ] && exit 1; echo "-- dump" ;;
             *pg_namespace*) echo "atlas_app atlas_driver_offer_bpp atlas_registry geo movin public tiger tiger_data topology" ;;
             *to_regclass*)  echo f ;;
             *server_version*) echo 15 ;;
             *)              echo 2 ;;
           esac ;;
  *) exit 127 ;;
esac
EOF
chmod +x "$T/bin/docker"
openssl rand -base64 24 > "$T/pass"; chmod 600 "$T/pass"
night() {   # everything it writes for itself goes to $T/tmp, so what is left behind shows
  env PATH="$T/bin:$PATH" TMPDIR="$T/tmp" PASS_FILE="$T/pass" BACKUP_DIR="$T/here" SECRETS_DIR="$T/none" \
    RCLONE_REMOTE="${R-$T/drive}" "$B" > "$T/log" 2>&1
}
here() { ls "$T/here" 2>/dev/null | wc -l; }

fill 0 5; for i in 1 2 3 4 5 6 7 8; do echo x > "$T/drive/$(name "$i days ago")"; done
night; rc=$?; new=$(ls "$T/here")
[ $rc = 0 ] && [ -f "$T/drive/$new" ] && cmp -s "$T/here/$new" "$T/drive/$new" && [ "$(count)" = 9 ] \
  && pass "a good night: 0, the same file in both places, the 5 old copies gone" || fail "good night (rc $rc, $(count)): $(tail -5 "$T/log")"
gpg --batch --quiet --decrypt --passphrase-file "$T/pass" "$T/here/$new" 2>/dev/null | tar -tz | grep -q atlas.sql \
  && pass "and it opens with the passphrase" || fail "the archive does not open"
fill 10 5; sleep 1
R="nosuchremote:x" night; rc=$?
[ $rc = 4 ] && [ "$(here)" = 2 ] && [ "$(count)" = 15 ] && grep -q "this run is marked failed" "$T/log" \
  && pass "the copy does not leave: 4, the backup is here, no old copy removed" || fail "lost upload (rc $rc, $(here) here)"
fill 2 5; sleep 1; night; rc=$?
[ $rc = 4 ] && [ "$(count)" = 8 ] && pass "the old copies cannot be removed safely: 4 too, so that it is seen" || fail "unsafe removal (rc $rc, $(count))"
sleep 1; R="" night; rc=$?
[ $rc = 0 ] && grep -q "ON THIS SERVER ONLY" "$T/log" && pass "no place elsewhere is configured: said, not a failure" || fail "no remote (rc $rc)"
n=$(here); DUMP_FAILS=1 night; rc=$?
[ $rc = 1 ] && [ "$(here)" = "$n" ] && pass "the dump fails: 1, and no archive" || fail "failed dump (rc $rc)"
[ -z "$(ls -A "$T/tmp")" ] && pass "nothing readable is left behind, after a failure either" || fail "left behind: $(ls "$T/tmp")"

[ $fails = 0 ] && echo "ALL PASSED" || { echo "FAILED ($fails)"; exit 1; }
