#!/usr/bin/env bash
# The engine (ny-rider, ny-driver) may talk to this machine and to nothing else.
#
#   sudo ./engine-outgoing.sh install   the rule, now and at every start
#   sudo ./engine-outgoing.sh check     prove it (changes nothing)
#   sudo ./engine-outgoing.sh state     the same in one line, and no company is contacted
#   sudo ./engine-outgoing.sh remove    take it away
#
# Both containers run in their own systemd slice (`cgroup_parent` in
# docker-compose.yml). The rule matches that slice, so it touches no other
# program: not the shims, not the console, not the backups. What the engine
# still needs outside goes through maps-shim/outgoing.js, on loopback, which
# has the list of addresses. docs/outgoing.md.
#
# Never `systemctl stop movinengine.slice`: it stops both containers.
set -uo pipefail
SLICE=movinengine.slice
CHAIN=MOVIN_ENGINE
DOOR=http://127.0.0.1:8036
UNITS="${UNITS:-/etc/systemd/system}"
SELF="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/$(basename "${BASH_SOURCE[0]}")"
APPS=(ny-rider ny-driver)

ok()   { printf '   ok   %s\n' "$*"; }
bad()  { printf '   BAD  %s\n' "$*"; FAILED=1; }
die()  { printf '   BAD  %s\n' "$*" >&2; exit 1; }
FAILED=0

unhook() { # every jump to our chain, by number: a rule may name a slice that is gone
  local t="$1" n
  while n=$("$t" -w -L OUTPUT --line-numbers -n | awk -v c="$CHAIN" '$2 == c {print $1; exit}'); [ -n "$n" ]; do
    "$t" -w -D OUTPUT "$n" || return 1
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
    unhook "$t" || die "$t: old rule"
    "$t" -w -I OUTPUT 1 -m cgroup --path "$SLICE" -j "$CHAIN" || die "$t: the slice does not exist, or no cgroup match"
  done
}

down() {
  local t
  for t in iptables ip6tables; do
    unhook "$t"
    "$t" -w -F "$CHAIN" 2>/dev/null && "$t" -w -X "$CHAIN"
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
  ok "the rule is on, and comes back at every start"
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
refusals() { iptables -w -L "$CHAIN" -n -v -x 2>/dev/null | awk '$3 == "REJECT" {print $1; exit}'; }

# For what asks often: the daily report, the launch check, a release, a restore.
# 0 and « on », 1 and « off: why », 2 and « unknown: why ». A rule can be listed
# and match nothing (its slice was stopped and made again), so the list is not
# the proof: a refused call, counted by our own rule, is.
state() {
  local c pid t before after rc
  for t in iptables ip6tables; do
    [ "$("$t" -w -L OUTPUT -n 2>/dev/null | awk -v c="$CHAIN" '$1 == c' | wc -l)" = 1 ] || { echo "off: $t has no rule"; return 1; }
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
    7) echo on ;;
    0|28) echo "off: a call from the engine was not refused (IPv6)"; return 1 ;;
    *) echo "unknown: the test call could not be made ($rc, IPv6)"; return 2 ;;
  esac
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
    ok "the rule is gone: the engine can reach the internet again" ;;
  *) sed -n '2,18p' "$SELF"; exit 2 ;;
esac
