#!/usr/bin/env bash
# Upstream's programs may talk to this machine and to nothing else: the engine
# (rider, driver, gateway, registry, mock-google), and passetto with its keys.
#
#   sudo ./engine-outgoing.sh install   the rule, now and at every start
#   sudo ./engine-outgoing.sh check     prove it (changes nothing)
#   sudo ./engine-outgoing.sh state     the same in one line, and no company is contacted
#   sudo ./engine-outgoing.sh remove    take it away
#
# The engine runs in its own systemd slice (`cgroup_parent` in
# docker-compose.yml). The rule matches that slice, so it touches no other
# program: not the shims, not the console, not the backups. What the engine
# still needs outside goes through maps-shim/outgoing.js, on loopback, which
# has the list of addresses. docs/outgoing.md.
#
# Passetto and its database are on a Docker network of their own, whose bridge
# has a fixed name (`keys`): what comes from it and is not for it is dropped.
# In the mangle table, which Docker, ufw and ny-docker-firewall never rewrite.
#
# Never `systemctl stop movinengine.slice`: it stops the engine.
set -uo pipefail
SLICE=movinengine.slice
CHAIN=MOVIN_ENGINE
DOOR=http://127.0.0.1:8036
UNITS="${UNITS:-/etc/systemd/system}"
SELF="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/$(basename "${BASH_SOURCE[0]}")"
APPS=(ny-rider ny-driver ny-beckn-gateway ny-mock-registry ny-mock-google)
BRIDGE=movin-keys
KEYS_CHAIN=MOVIN_KEYS
KEYS=(ny-passetto ny-passetto-keys-db ny-passetto-db)   # the last: a stack without the key rotation

ok()   { printf '   ok   %s\n' "$*"; }
bad()  { printf '   BAD  %s\n' "$*"; FAILED=1; }
die()  { printf '   BAD  %s\n' "$*" >&2; exit 1; }
FAILED=0

unhook() { # every jump to our chain, by number: a rule may name a slice that is gone
  local t="$1" table="$2" from="$3" chain="$4" n
  while n=$("$t" -w -t "$table" -L "$from" --line-numbers -n | awk -v c="$chain" '$2 == c {print $1; exit}'); [ -n "$n" ]; do
    "$t" -w -t "$table" -D "$from" "$n" || return 1
  done
}

up() {
  local t reject
  for t in iptables ip6tables; do
    "$t" -w -N "$CHAIN" 2>/dev/null || "$t" -w -F "$CHAIN" || die "$t: no chain"
    [ "$t" = iptables ] && reject=icmp-port-unreachable || reject=icmp6-port-unreachable
    "$t" -w -A "$CHAIN" -o lo -j RETURN || die "$t: loopback rule"
    # Answers to a call that came in (the console, through Docker's network).
    "$t" -w -A "$CHAIN" -m conntrack --ctstate ESTABLISHED,RELATED -j RETURN || die "$t: answers rule"
    "$t" -w -A "$CHAIN" -m limit --limit 6/min -j LOG --log-prefix 'movin-engine-out ' || die "$t: log rule"
    "$t" -w -A "$CHAIN" -j REJECT --reject-with "$reject" || die "$t: refusal rule"
    unhook "$t" filter OUTPUT "$CHAIN" || die "$t: old rule"
    "$t" -w -I OUTPUT 1 -m cgroup --path "$SLICE" -j "$CHAIN" || die "$t: the slice does not exist, or no cgroup match"
    # The keys: only what crosses from their bridge to somewhere else comes here.
    "$t" -w -t mangle -N "$KEYS_CHAIN" 2>/dev/null || "$t" -w -t mangle -F "$KEYS_CHAIN" || die "$t: no chain for the keys"
    "$t" -w -t mangle -A "$KEYS_CHAIN" -m limit --limit 6/min -j LOG --log-prefix 'movin-keys-out ' || die "$t: keys log rule"
    "$t" -w -t mangle -A "$KEYS_CHAIN" -j DROP || die "$t: keys rule"
    unhook "$t" mangle FORWARD "$KEYS_CHAIN" || die "$t: old keys rule"
    "$t" -w -t mangle -I FORWARD 1 -i "$BRIDGE" ! -o "$BRIDGE" -j "$KEYS_CHAIN" || die "$t: keys rule"
  done
}

down() {
  local t
  for t in iptables ip6tables; do
    unhook "$t" filter OUTPUT "$CHAIN"
    "$t" -w -F "$CHAIN" 2>/dev/null && "$t" -w -X "$CHAIN"
    unhook "$t" mangle FORWARD "$KEYS_CHAIN"
    "$t" -w -t mangle -F "$KEYS_CHAIN" 2>/dev/null && "$t" -w -t mangle -X "$KEYS_CHAIN"
  done
}

install_() {
  local c pid
  for c in "${APPS[@]}"; do
    pid=$(docker inspect -f '{{.State.Pid}}' "$c") || die "$c is not running"
    grep -q "/$SLICE/" "/proc/$pid/cgroup" || die "$c is not in $SLICE yet: release docker-compose.yml first"
  done
  cat > "$UNITS/$SLICE" <<UNIT
[Unit]
Description=Mova: the engine's containers (engine-outgoing.sh)
Before=slices.target
UNIT
  cat > "$UNITS/movin-engine-outgoing.service" <<UNIT
[Unit]
Description=Mova: the engine may reach this machine only
Wants=$SLICE
After=$SLICE ufw.service
Before=docker.service

[Service]
Type=oneshot
RemainAfterExit=yes
ExecStart=$SELF up

[Install]
WantedBy=multi-user.target
UNIT
  systemctl daemon-reload && systemctl start "$SLICE" && systemctl enable --quiet movin-engine-outgoing.service \
    && systemctl restart movin-engine-outgoing.service || die "the rule could not be installed: journalctl -u movin-engine-outgoing"
  ok "the rules are on, and come back at every start"
  check
}

# From INSIDE the slice, as the engine would. Google's own address is used on
# purpose: it is on the list, so a direct call that fails fails because of the
# rule, and no other company is contacted to prove it.
inside() { systemd-run --quiet --wait --pipe --collect --slice="$SLICE" curl -s -o /dev/null -m 8 -w '%{http_code}' "$@" 2>/dev/null; }

check() {
  local c pid code t
  for c in "${APPS[@]}"; do
    pid=$(docker inspect -f '{{.State.Pid}}' "$c" 2>/dev/null)
    grep -q "/$SLICE/" "/proc/${pid:-0}/cgroup" 2>/dev/null && ok "$c is in the slice" || bad "$c is not in the slice: the rule does not cover it"
  done
  for t in iptables ip6tables; do
    [ "$("$t" -w -L OUTPUT -n | awk -v c="$CHAIN" '$1 == c' | wc -l)" = 1 ] && ok "$t: the rule is there" || bad "$t: no rule"
  done
  systemctl is-enabled --quiet movin-engine-outgoing.service 2>/dev/null && ok "it comes back at every start" || bad "it does not come back at a restart"
  for c in "${KEYS[@]}"; do
    pid=$(docker inspect -f '{{.State.Pid}}' "$c" 2>/dev/null); [ "${pid:-0}" = 0 ] && continue
    keys_held "$pid" && ok "$c: a call out is dropped" || bad "$c: a call out is not dropped by our rule"
  done
  code=$(inside --noproxy '*' https://www.googleapis.com/); [ "$code" = 000 ] && ok "straight out: refused" || bad "straight out: answered $code"
  code=$(inside -x "$DOOR" https://www.googleapis.com/); [ "${code:-000}" != 000 ] && ok "Google's sign-in, through the door: reached" || bad "Google's sign-in, through the door: no answer (Android notifications would stop)"
  code=$(inside -x "$DOOR" https://not-allowed.invalid/); [ "$code" = 000 ] && ok "another address, through the door: refused" || bad "another address, through the door: answered $code"
  code=$(inside http://127.0.0.1:8030/healthz); [ "$code" = 200 ] && ok "this machine: reached" || bad "this machine: $code"
  [ "$FAILED" = 0 ] && echo "   the engine reaches this machine only" || { echo "   NOT PROVEN: read the BAD lines"; return 1; }
}

# One connection from inside the slice, to an address nobody owns (RFC 5737 and
# 3849, kept for documentation). curl's 7 is « refused », 28 is « no answer ».
nobody() {
  timeout 12 systemd-run --quiet --wait --pipe --collect --slice="$SLICE" \
    curl -s -o /dev/null -m 4 --noproxy '*' "$1" </dev/null 2>/dev/null
}
# The same from inside a container of the keys. A dropped call has no answer, and
# so has a call into the void: it is our rule's own count that proves it.
dropped() { iptables -w -t mangle -L "$KEYS_CHAIN" -n -v -x 2>/dev/null | awk '$3 == "DROP" {print $1; exit}'; }
keys_held() {
  local before after rc
  before=$(dropped)
  timeout 6 nsenter -t "$1" -n curl -s -o /dev/null -m 2 --noproxy '*' https://192.0.2.1/ </dev/null 2>/dev/null; rc=$?
  after=$(dropped)
  [ "$rc" = 28 ] && [ "${after:-0}" -gt "${before:-0}" ]
}
refusals() { iptables -w -L "$CHAIN" -n -v -x 2>/dev/null | awk '$3 == "REJECT" {print $1; exit}'; }

# For what asks often: the daily report, the launch check, a release, a restore.
# 0 and « on », 1 and « off: why », 2 and « unknown: why ». A rule can be listed
# and match nothing (its slice was stopped and made again), so the list is not
# the proof: a refused call, counted by our own rule, is.
state() {
  local c pid t before after rc
  for t in iptables ip6tables; do
    [ "$("$t" -w -L OUTPUT -n 2>/dev/null | awk -v c="$CHAIN" '$1 == c' | wc -l)" = 1 ] || { echo "off: $t has no rule"; return 1; }
    [ "$("$t" -w -t mangle -L FORWARD -n 2>/dev/null | awk -v c="$KEYS_CHAIN" '$1 == c' | wc -l)" = 1 ] || { echo "off: $t has no rule for the keys"; return 1; }
  done
  systemctl is-enabled --quiet movin-engine-outgoing.service 2>/dev/null || { echo "off: it would not come back at a restart"; return 1; }
  for c in "${APPS[@]}"; do
    pid=$(docker inspect -f '{{.State.Pid}}' "$c" 2>/dev/null)
    [ "${pid:-0}" = 0 ] && continue   # stopped: it calls nobody
    grep -q "/$SLICE/" "/proc/$pid/cgroup" 2>/dev/null || { echo "off: $c is outside it"; return 1; }
  done
  before=$(refusals)
  nobody https://192.0.2.1/; rc=$?
  after=$(refusals)
  case "$rc" in
    7) [ "${after:-0}" -gt "${before:-0}" ] || { echo "off: the rule no longer matches the engine"; return 1; } ;;
    0|28) echo "off: a call from the engine was not refused"; return 1 ;;
    *) echo "unknown: the test call could not be made ($rc)"; return 2 ;;
  esac
  nobody 'https://[2001:db8::1]/'; rc=$?
  case "$rc" in
    7) ;;
    0|28) echo "off: a call from the engine was not refused (IPv6)"; return 1 ;;
    *) echo "unknown: the test call could not be made ($rc, IPv6)"; return 2 ;;
  esac
  for c in "${KEYS[@]}"; do
    pid=$(docker inspect -f '{{.State.Pid}}' "$c" 2>/dev/null)
    [ "${pid:-0}" = 0 ] && continue
    keys_held "$pid" || { echo "off: $c is outside it"; return 1; }
  done
  echo on
}

[ "$(id -u)" = 0 ] || [ "${MOVIN_TEST:-}" = 1 ] || die "run it with sudo"
case "${1:-}" in
  install) install_ ;;
  up) up ;;
  check) check ;;
  state) state ;;
  remove)
    systemctl disable --quiet --now movin-engine-outgoing.service 2>/dev/null
    down
    rm -f "$UNITS/movin-engine-outgoing.service"
    systemctl daemon-reload
    ok "the rules are gone: the engine can reach the internet again" ;;
  *) sed -n '2,24p' "$SELF"; exit 2 ;;
esac
