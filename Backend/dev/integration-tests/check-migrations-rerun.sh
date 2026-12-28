#!/usr/bin/env bash
# Every after-release migration must be re-runnable: the local runner re-applies a file whose
# checksum changed, config sync restarts replay them, and a deploy can retry a half-applied batch.
# This applies each file twice inside one transaction against the local database and rolls back,
# so nothing is changed and a non-idempotent statement (duplicate insert, ALTER of a column that
# already has the type, DROP of a missing table) surfaces as an error.
#
#   ./check-migrations-rerun.sh            both apps
#   ./check-migrations-rerun.sh rider-app  one app
set -uo pipefail
ROOT="$(git rev-parse --show-toplevel)/Backend"
PSQL=(psql -h "${PGHOST:-localhost}" -p "${PGPORT:-5434}" -U "${PGUSER:-atlas_superuser}" -d "${PGDATABASE:-atlas_dev}" -v ON_ERROR_STOP=1 -q)
export PGPASSWORD="${PGPASSWORD:-atlas}"
rc=0
for app in ${1:-rider-app dynamic-offer-driver-app}; do
  dir="$ROOT/dev/migrations-after-release/$app"
  [ -d "$dir" ] || { echo "no such dir: $dir"; rc=1; continue; }
  for f in "$dir"/*.sql; do
    name=$(basename "$f")
    if grep -qi "CONCURRENTLY" "$f"; then
      echo "untested $app/$name (CREATE INDEX CONCURRENTLY cannot run inside a transaction; check it has IF NOT EXISTS)"
      grep -qiE "CONCURRENTLY\s+IF NOT EXISTS" "$f" || { echo "           missing IF NOT EXISTS"; rc=1; }
      continue
    fi
    if out=$( { echo "BEGIN;"; cat "$f"; echo; cat "$f"; echo; echo "ROLLBACK;"; } | "${PSQL[@]}" 2>&1 ); then
      echo "ok       $app/$name"
    else
      echo "NOT IDEMPOTENT  $app/$name"; echo "$out" | grep -i "error" | head -3 | sed 's/^/           /'; rc=1
    fi
  done
done
exit $rc
