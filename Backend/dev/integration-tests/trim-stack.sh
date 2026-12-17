#!/usr/bin/env bash
# Stop the parts of the local stack the API integration suites never touch, so a laptop does not
# swap while they run (the full stack's Haskell executables alone take ~4 GB resident; when the
# machine swaps, Redis stalls for tens of seconds, the KV drainer falls minutes behind Postgres
# and newman scripts hit the sandbox's synchronous-execution limit).
#
#   ./trim-stack.sh          stop analytics, metrics, Kafka consumers, dashboards, config sync
#   ./trim-stack.sh --restore start them again
set -euo pipefail
SOCK="${PROCESS_COMPOSE_SOCKET:-$(git rev-parse --show-toplevel)/data/process-compose.sock}"
PC="${PROCESS_COMPOSE_BIN:-process-compose}"
command -v "$PC" >/dev/null 2>&1 || PC="$(ls -d /nix/store/*-process-compose-*/bin/process-compose 2>/dev/null | head -1)"
procs=(metabase clickhouse-db kafka-consumers-exe kafka-fleet-analytics-consumer-exe kafka-ij-behavior-tick-consumer-exe kafka-ride-events-consumer-exe ride-events-stream-groups victoria-metrics db-manager-backend db-manager-frontend test-dashboard test-context-api test-local-api config-sync-server)
action=stop; [ "${1:-}" = "--restore" ] && action=start
for p in "${procs[@]}"; do "$PC" process "$action" "$p" -u "$SOCK" >/dev/null 2>&1 && echo "$action: $p" || echo "skip: $p"; done
