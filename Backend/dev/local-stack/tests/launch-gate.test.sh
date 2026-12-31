#!/usr/bin/env bash
# stack/launch-gate.sh promises to be READ-ONLY, and a script run on the eve of a
# launch, by hand, as root, is exactly where that promise must be mechanical.
# This cannot run the gate (it needs the server); it proves what can be proved
# without one: the file parses and contains no verb that writes, prints no secret,
# and runs the clean-up only as a dry run.
#   bash tests/launch-gate.test.sh
set -uo pipefail
HERE="$(cd "$(dirname "$0")/.." && pwd)"
G="$HERE/stack/launch-gate.sh"
fails=0
pass() { printf '   ok    %s\n' "$*"; }
fail() { printf '   FAIL  %s\n' "$*"; fails=$((fails + 1)); }

bash -n "$G" && pass "launch-gate.sh parses" || fail "launch-gate.sh does not parse"

# Strip comments, then look for anything that changes state.
body="$(sed 's/#.*$//' "$G")"
if grep -Eiq '\b(insert|update|delete|drop|alter|truncate)\b[^|]*\b(into|from|table|set|schema)\b' <<<"$body"; then
  fail "SQL that writes appears in launch-gate.sh"; else pass "no SQL that writes"; fi
if grep -Eq '(^|[;&|( ])(rm|mv|cp|chmod|chown|kill|reboot)( |$)|systemctl +(stop|start|restart|disable|enable)|docker +(stop|start|restart|rm|kill|compose +(up|down|restart))|redis-cli.*(DEL|FLUSH|SET)' <<<"$body"; then
  fail "a command that changes the machine appears"; else pass "no command that changes the machine"; fi
if grep -Eq 'echo .*\$(key|enc|base)\b|printf .*\$(key|enc)\b' <<<"$body"; then
  fail "a secret or an encrypted number is printed"; else pass "no secret is printed"; fi
# It does run launch-cleanup.sh, and only without --apply.
grep -q 'launch-cleanup.sh' <<<"$body" && ! grep -q 'launch-cleanup.sh --apply' <<<"$body" \
  && pass "it runs the clean-up only as a dry run" || fail "it must run launch-cleanup.sh without --apply"

# The virtual passenger's check (2026-11-18), run on its own: its block, with
# a fake maps-shim environment. ON must be a FAIL, anything else a PASS.
vr_block="$(sed -n '/{vr}$/,/{\/vr}$/p' "$G")"
[ -n "$vr_block" ] && pass "the virtual passenger's check is in the gate" || fail "the virtual passenger's check is missing"
vr_run() {
  ( FAILS=0
    envof() { printf 'PATH=/usr/bin\nVIRTUAL_RIDER=%s\nPORT=8030\n' "$1"; }
    pass() { echo "PASS $*"; }
    fail() { echo "FAIL $*"; }
    VR_VALUE="$1"
    eval "$(sed "s/envof ny-maps-shim/envof \"\$VR_VALUE\"/" <<<"$vr_block")" )
}
grep -q '^FAIL the virtual passenger is ON' <<<"$(vr_run on)" && pass "VIRTUAL_RIDER=on: no-go" || fail "VIRTUAL_RIDER=on must be a no-go: $(vr_run on)"
grep -q '^PASS the virtual passenger is off' <<<"$(vr_run off)" && pass "VIRTUAL_RIDER=off: go" || fail "VIRTUAL_RIDER=off must pass: $(vr_run off)"
grep -q '^PASS' <<<"$(vr_run '')" && pass "VIRTUAL_RIDER unset: go" || fail "unset must pass"

# The engine's firewall (2026-12-30): its block, on its own. Only a proved « on »
# is a go, and the gate asks `state`, which changes nothing and calls nobody.
fw_block="$(sed -n '/{fw}$/,/{\/fw}$/p' "$G")"
fw_run() {
  ( pass() { echo "PASS $*"; }; fail() { echo "FAIL $*"; }
    HERE="$(mktemp -d)"; trap 'rm -rf "$HERE"' EXIT
    printf '#!/bin/sh\n[ "$1" = state ] || exit 9\necho "%s"; exit %s\n' "$2" "$1" > "$HERE/engine-outgoing.sh"; chmod +x "$HERE/engine-outgoing.sh"
    [ "$1" = none ] && rm "$HERE/engine-outgoing.sh"
    eval "$fw_block" )
}
grep -q '^PASS' <<<"$(fw_run 0 on)" && pass "the engine's firewall on: go" || fail "firewall on must pass: $(fw_run 0 on)"
grep -q '^FAIL.*off: no rule' <<<"$(fw_run 1 'off: no rule')" && pass "off: no-go, with the reason" || fail "firewall off must be a no-go"
grep -q '^FAIL' <<<"$(fw_run 2 'unknown: x')" && grep -q '^FAIL' <<<"$(fw_run none '')" \
  && pass "not proved, or no script: no-go" || fail "an unproved firewall must be a no-go"
grep -Eo 'engine-outgoing\.sh" +[a-z]+' <<<"$body" | grep -vq state && fail "the gate runs something else than state" || pass "it only ever runs state"

# The sign-in check (2026-11-29, WhatsApp only): its block, run on its own with a
# fake /healthz. SMS off + WhatsApp ready = go; WhatsApp not ready = no-go whatever
# the SMS side says; SMS on and refusing everything = no-go as before.
si_block="$(sed -n '/{signin}$/,/{\/signin}$/p' "$G")"
[ -n "$si_block" ] && pass "the sign-in check is in the gate" || fail "the sign-in check is missing"
si_run() {
  ( pass() { echo "PASS $*"; }; fail() { echo "FAIL $*"; }; warn() { echo "WARN $*"; }
    SI_JSON="$1"
    curl() { printf '%s' "$SI_JSON"; }
    eval "$si_block" )
}
hz() { printf '{"countries":{"open":["+222","+213"],"sms":%s},"whatsapp":{"ready":%s},"gateway":{"sent":%s,"lastError":%s}}' "$1" "$2" "$3" "$4"; }
out="$(si_run "$(hz '[]' true 0 '"403 COMPLIANCE_REQUIRED"')")"
grep -q '^PASS WhatsApp sign-in is ready' <<<"$out" && grep -q '^PASS no country is texted' <<<"$out" && ! grep -q '^FAIL' <<<"$out" \
  && pass "SMS off, WhatsApp ready: go (a dead SMS gateway no longer matters)" || fail "SMS off + WhatsApp ready must be a go: $out"
grep -q '^FAIL WhatsApp sign-in is NOT ready' <<<"$(si_run "$(hz '[]' false 0 'null')")" \
  && pass "WhatsApp not ready with SMS off: no-go" || fail "WhatsApp not ready must be a no-go"
grep -q '^FAIL the SMS gateway has refused every code' <<<"$(si_run "$(hz '["+222"]' true 0 '"403 COMPLIANCE_REQUIRED"')")" \
  && pass "SMS on and the gateway refusing everything: still no-go" || fail "the old gateway rule must still hold when SMS is on"
grep -q '^PASS the SMS gateway has no error on record' <<<"$(si_run "$(hz '["+222"]' true 5 'null')")" \
  && pass "SMS on and healthy: go" || fail "SMS on and healthy must pass"
grep -q '^WARN' <<<"$(si_run 'not json')" && pass "an unreadable /healthz is a warning, not a silent pass" || fail "unreadable /healthz must warn"

[ "$fails" = 0 ] || exit 1
