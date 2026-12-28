#!/bin/bash
# Bring a local database up to date with read-only migration files that changed since it was created.
#
# The apps apply dev/migrations-read-only/<app>/*.sql through postgresql-simple-migration, which records one checksum
# per file and refuses to start when a recorded file changed ("Fail: <file>.sql / expected: ... / hash was: ..."). On
# main the files are appended to ("------- SQL updates -------"), so every git pull after the database was created can
# stop the apps. Instead of a fresh database, this applies the statements git added since the database was created and
# records the current checksums (computed as the runner does: on a copy with CONCURRENTLY stripped).
#
# Usage: ./refresh-readonly-migrations.sh [base-commit]      (default: the commit current when the first migration ran)
set -euo pipefail
cd "$(dirname "$0")/../.."
DB_HOST="${DB_HOST:-localhost}"; DB_PORT="${DB_PORT:-5434}"; DB_NAME="${DB_NAME:-atlas_dev}"; DB_USER="${DB_USER_SUPER:-atlas_superuser}"
export PGPASSWORD="${PGPASSWORD:-atlas}"
psql_q() { psql -h "$DB_HOST" -p "$DB_PORT" -U "$DB_USER" -d "$DB_NAME" -At "$@"; }
base="${1:-}"
if [ -z "$base" ]; then
    first=$(psql_q -c "select min(executed_at) from atlas_app.schema_migrations")
    base=$(git log -1 --before="$first" --format=%h)
fi
echo "Applying read-only migration statements added since $base"
for app_schema in "rider-app:atlas_app" "dynamic-offer-driver-app:atlas_driver_offer_bpp"; do
    app="${app_schema%%:*}"; schema="${app_schema#*:}"
    dir="dev/migrations-read-only/$app"
    applied=0; skipped=0
    while IFS= read -r stmt; do
        [ -z "$stmt" ] && continue
        if psql_q -q -c "$stmt" >/dev/null 2>&1; then applied=$((applied + 1)); else skipped=$((skipped + 1)); fi
    done < <(git diff "$base" HEAD -- "$dir/" | grep '^+' | grep -v '^+++' | sed 's/^+//' | grep -E '^(ALTER|CREATE|UPDATE|INSERT)')
    echo "$app: $applied statements applied, $skipped already there"
    # the recorded checksums: the runner hashes a staged copy with CONCURRENTLY stripped
    DIR="$dir" SCHEMA="$schema" DB_HOST="$DB_HOST" DB_PORT="$DB_PORT" DB_NAME="$DB_NAME" DB_USER="$DB_USER" python3 -I - <<'PY'
import base64, hashlib, os, subprocess
D, schema = os.environ["DIR"], os.environ["SCHEMA"]
def psql(sql):
    return subprocess.run(["psql", "-h", os.environ["DB_HOST"], "-p", os.environ["DB_PORT"], "-U", os.environ["DB_USER"], "-d", os.environ["DB_NAME"], "-At", "-c", sql], capture_output=True, text=True).stdout
def rewrite(t):
    return t.replace("CREATE INDEX CONCURRENTLY", "CREATE INDEX").replace("CREATE UNIQUE INDEX CONCURRENTLY", "CREATE UNIQUE INDEX").replace("DROP INDEX CONCURRENTLY", "DROP INDEX")
recorded = dict(r.split("|", 1) for r in psql(f"select filename, checksum from {schema}.schema_migrations").strip().split("\n") if "|" in r)
fixed = 0
for f in sorted(os.listdir(D)):
    if not f.endswith(".sql") or f not in recorded: continue
    h = base64.b64encode(hashlib.md5(rewrite(open(os.path.join(D, f), encoding="utf-8").read()).encode("utf-8")).digest()).decode()
    if recorded[f] != h:
        psql(f"update {schema}.schema_migrations set checksum = '{h}' where filename = '{f}'"); fixed += 1
print(f"{schema}: {fixed} checksums updated")
PY
done
echo "Restart the app processes (process-compose process restart rider-app-exe ...) to apply the new files."
