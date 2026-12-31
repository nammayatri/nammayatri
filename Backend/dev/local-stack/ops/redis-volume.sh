#!/usr/bin/env bash
# Once per server, just before the release that gives Redis its named volume
# (docker-compose.yml, 2026-12-29). Run from the laptop:
#
#     ops/redis-volume.sh            say what it would do
#     ops/redis-volume.sh --apply    do it
#
# The new volume starts empty, and compose attaches it when the release
# recreates Redis. This makes the volume first and puts Redis's own save in it,
# so the drivers' counters and the rides in progress go across. Redis is not
# stopped and nothing is removed: the old volume stays as it is.
# What changes between this and the release is lost, so run the two together,
# and with no ride in progress.
set -euo pipefail
MODE="${1:-}"
case "$MODE" in ''|--apply) ;; *) echo "usage: $0 [--apply]" >&2; exit 2 ;; esac

ssh "${MOVIN_HOST:-ny}" "MODE='$MODE' bash -s" <<'REMOTE'
set -euo pipefail
VOL=local-stack_ny-redis-data
now="$(docker inspect ny-redis --format '{{range .Mounts}}{{if eq .Destination "/data"}}{{.Name}}{{end}}{{end}}')"
if [ "$now" = "$VOL" ]; then echo "ok   Redis already uses $VOL: nothing to do"; exit 0; fi
if docker volume inspect "$VOL" >/dev/null 2>&1; then echo "note $VOL exists already: its save would be replaced"; fi
echo "     keys in Redis now: $(docker exec ny-redis redis-cli dbsize)"
if [ "$MODE" != --apply ]; then echo "     dry run: would save Redis and copy the save into $VOL"; exit 0; fi

[ "$(docker exec ny-redis redis-cli save)" = OK ] || { echo "BAD  Redis could not save: nothing copied" >&2; exit 1; }
# The labels compose would put, so it takes the volume for its own.
docker volume create --label com.docker.compose.project=local-stack \
  --label com.docker.compose.volume=ny-redis-data "$VOL" >/dev/null
docker run --rm --volumes-from ny-redis:ro -v "$VOL":/new --entrypoint sh redis:7-alpine \
  -c 'cp /data/dump.rdb /new/dump.rdb && chown redis:redis /new /new/dump.rdb && cmp /data/dump.rdb /new/dump.rdb'
echo "ok   Redis's save is in $VOL. Release now: ops/deploy.sh"
REMOTE
