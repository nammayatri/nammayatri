#!/usr/bin/env bash
# engine-outgoing.sh against a pretend firewall: the rules it writes, their
# order, a second run, taking it away, and what `check` says when something is
# wrong. The real kernel is only on the server: `sudo ./engine-outgoing.sh
# check` is the proof there, and it runs by itself at the end of `install`.
set -uo pipefail
HERE="$(cd "$(dirname "$0")/.." && pwd)"
S="$HERE/stack/engine-outgoing.sh"
T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
mkdir -p "$T/bin" "$T/units"
fails=0
pass() { printf '  ok    %s\n' "$1"; }
fail() { printf '  FAIL  %s\n' "$1"; fails=$((fails+1)); }
want() { if eval "$2"; then pass "$1"; else fail "$1"; fi; }

# One program, two names: the rules live in $T/iptables and $T/ip6tables.
cat > "$T/bin/iptables" <<'PY'
#!/usr/bin/env python3
import json, os, sys
me = os.path.basename(sys.argv[0]); db = os.path.join(os.environ['T'], me)
d = json.load(open(db)) if os.path.exists(db) else {'OUTPUT': ['-j ufw-before-output']}
a = [x for x in sys.argv[1:] if x != '-w']
op, ch, rest = a[0], a[1], a[2:]
save = lambda: json.dump(d, open(db, 'w'))
if op == '-N':
    if ch in d: sys.exit(1)
    d[ch] = []
elif op == '-F':
    if ch not in d: sys.exit(1)
    d[ch] = []
elif op == '-X':
    if any(f'-j {ch}' in r for rs in d.values() for r in rs): sys.exit(1)
    del d[ch]
elif op == '-A': d[ch].append(' '.join(rest))
elif op == '-I':
    if os.environ.get('NO_SLICE'): sys.exit(1)
    d[ch].insert(int(rest[0]) - 1, ' '.join(rest[1:]))
elif op == '-D': del d[ch][int(rest[0]) - 1]
elif op == '-L' and '-v' in rest:
    n = open(os.path.join(os.environ['T'], 'refused')).read().count('x') if os.path.exists(os.path.join(os.environ['T'], 'refused')) else 0
    print(f'Chain {ch} (1 references)\n pkts bytes target prot opt in out source destination')
    for r in d[ch]: k = r.split('-j ')[1].split()[0]; print(f'  {n if k == "REJECT" else 9999} 60 {k} all -- * * anywhere')
elif op == '-L':
    num = '--line-numbers' in rest
    print(f'Chain {ch} (policy ACCEPT)\n' + ('num  ' if num else '') + 'target prot opt source destination')
    for i, r in enumerate(d[ch], 1): print((f'{i} ' if num else '') + r.split('-j ')[1].split()[0] + ' all -- anywhere')
save()
PY
cp "$T/bin/iptables" "$T/bin/ip6tables"
printf '#!/bin/sh\necho "$@" >> "$T/systemctl.log"\n' > "$T/bin/systemctl"
printf '#!/bin/sh\necho ${PID-$$}\n' > "$T/bin/docker"
# What curl would answer from inside the slice, by address and by door.
cat > "$T/bin/systemd-run" <<'SH'
#!/bin/sh
case "$*" in
  *"--slice=movinengine.slice"*) ;; *) exit 9 ;;
esac
case "$*" in
  *"-x http://127.0.0.1:8036 https://www.googleapis.com/"*) printf '%s' "${DOOR_GOOGLE:-404}" ;;
  *"-x http://127.0.0.1:8036"*) printf 000 ;;
  *"--noproxy * https://www.googleapis.com/"*) printf '%s' "${DIRECT:-000}" ;;
  *healthz*) printf 200 ;;
  *192.0.2.1*) [ -n "${STALE:-}" ] || printf x >> "$T/refused"; exit "${V4:-7}" ;;
  *2001:db8::1*) exit "${V6:-7}" ;;
esac
SH
chmod +x "$T/bin/"*
export T PATH="$T/bin:$PATH" MOVIN_TEST=1 UNITS="$T/units"
rules() { python3 -c "import json,sys; print('\n'.join(json.load(open('$T/$1')).get('$2', ['(no chain)'])))"; }

echo "== up"
bash "$S" up || fail "up"
for t in iptables ip6tables; do
  want "$t: the engine's slice is sent to our chain, before ufw" \
    '[ "$(rules '$t' OUTPUT | head -1)" = "-m cgroup --path movinengine.slice -j MOVIN_ENGINE" ] && [ "$(rules '$t' OUTPUT | wc -l)" = 2 ]'
  R="$(rules $t MOVIN_ENGINE)"
  want "$t: loopback first, then answers, then the log, then the refusal" \
    '[ "$(echo "$R" | sed "s/.*-j \([A-Z]*\).*/\1/" | tr "\n" " ")" = "RETURN RETURN LOG REJECT " ] && echo "$R" | head -1 | grep -q -- "-o lo" && echo "$R" | sed -n 2p | grep -q "ESTABLISHED,RELATED"'
done
want "the refusal speaks each family's language" 'rules iptables MOVIN_ENGINE | grep -q "icmp-port" && rules ip6tables MOVIN_ENGINE | grep -q "icmp6-port"'
cp "$T/iptables" "$T/before"; bash "$S" up
want "a second run leaves the same rules" 'cmp -s "$T/iptables" "$T/before"'
NO_SLICE=1 bash "$S" up >/dev/null 2>&1 && fail "a missing slice passed" || pass "a slice that does not exist: it says so and fails"
bash "$S" up

echo "== check"
# The containers' cgroup is this machine's own /proc, which has no such slice.
OUT="$(bash "$S" check 2>&1)"; RC=$?
want "containers outside the slice: not proven" '[ $RC = 1 ] && echo "$OUT" | grep -q "ny-rider is not in the slice"'
want "the rest passes" '[ "$(echo "$OUT" | grep -c BAD)" = 3 ]'      # the two containers, and the last line
want "a direct call that gets an answer is BAD" 'O="$(DIRECT=404 bash "$S" check 2>&1)"; echo "$O" | grep -q "BAD  straight out: answered 404"'
want "a door that does not answer is BAD" 'O="$(DOOR_GOOGLE=000 bash "$S" check 2>&1)"; echo "$O" | grep -q "BAD  Google.s sign-in"'
bash "$S" install >/dev/null 2>&1 && fail "installed though the containers are elsewhere" || pass "install refuses while the containers are not in the slice"
want "and wrote no unit" '[ -z "$(ls "$T/units")" ]'

echo "== state: one line, for what asks often"
one() { OUT="$("$@" bash "$S" state 2>&1)"; RC=$?; }
one env PID=0
want "everything in place: on" '[ $RC = 0 ] && [ "$OUT" = on ]'
want "no company is contacted to say it" '! sed -n "/^nobody()/,/^check()/p; /^state()/,/^}/p" "$S" | grep -q "google\|inside "'
one env PID=$$
want "a container outside the slice: off, and named" '[ $RC = 1 ] && [ "$OUT" = "off: ny-rider is outside it" ]'
one env PID=0 V4=28
want "a call that is not refused: off" '[ $RC = 1 ] && echo "$OUT" | grep -q "^off: a call from the engine was not refused"'
one env PID=0 V6=28
want "the same by IPv6: off" '[ $RC = 1 ] && echo "$OUT" | grep -q "IPv6"'
one env PID=0 STALE=1
want "the rule is listed, the call fails, but not by our rule: off" '[ $RC = 1 ] && echo "$OUT" | grep -q "no longer matches"'
one env PID=0 V4=203
want "a test that could not be made is unknown, not on and not off" '[ $RC = 2 ] && echo "$OUT" | grep -q "^unknown"'
printf '#!/bin/sh\n[ "$1" = is-enabled ] && exit 1\necho "$@" >> "$T/systemctl.log"\n' > "$T/bin/systemctl"
one env PID=0
want "a rule that would not come back at a restart: off" '[ $RC = 1 ] && echo "$OUT" | grep -q "restart"'
printf '#!/bin/sh\necho "$@" >> "$T/systemctl.log"\n' > "$T/bin/systemctl"

echo "== remove"
bash "$S" remove >/dev/null
want "ufw's rule is all that is left" '[ "$(rules iptables OUTPUT)" = "-j ufw-before-output" ] && [ "$(rules ip6tables OUTPUT)" = "-j ufw-before-output" ] && [ "$(rules iptables MOVIN_ENGINE)" = "(no chain)" ]'
want "nothing ever stops the slice (it would stop the engine)" '! grep -E "(stop|now).*movinengine.slice" "$T/systemctl.log"'

one env PID=0
want "and state says off" '[ $RC = 1 ] && [ "$OUT" = "off: iptables has no rule" ]'

echo "== a new server gets it (setup.sh)"
SETUP="$HERE/stack/setup.sh"
CE="$(sed -n '/^close_engine() {/,/^}/p' "$SETUP")"
setup_() { # $1 uid, $2 what install answers, $3 systemd's folder
  mkdir -p "$T/box"; printf '#!/bin/sh\necho "$1" >> "$T/asked"\nexit %s\n' "$2" > "$T/box/engine-outgoing.sh"; chmod +x "$T/box/engine-outgoing.sh"; rm -f "$T/asked"
  OUT="$(cd "$T/box" && SYSTEMD_DIR="$3" bash -c "log() { echo \"\$*\"; }; die() { echo \"FAILED: \$*\"; exit 1; }; id() { echo $1; }; $CE
close_engine; echo went on" 2>&1)"; RC=$?
}
setup_ 0 0 "$T"
want "on a server, setup installs it and goes on" '[ $RC = 0 ] && [ "$(cat "$T/asked")" = install ] && echo "$OUT" | grep -q "went on"'
setup_ 0 1 "$T"
want "if it cannot be proved, setup stops" '[ $RC = 1 ] && ! echo "$OUT" | grep -q "went on"'
setup_ 1000 0 "$T"
want "without root it is not installed, and setup says so" '[ $RC = 0 ] && [ ! -e "$T/asked" ] && echo "$OUT" | grep -q "NOT INSTALLED"'
setup_ 0 0 "$T/none"
want "nor without systemd" '[ ! -e "$T/asked" ] && echo "$OUT" | grep -q "NOT INSTALLED"'
want "it is before the search setup makes, so that one is made with it on" \
  '[ "$(grep -n "^close_engine$" "$SETUP" | cut -d: -f1)" -lt "$(grep -n "^verify_connector$" "$SETUP" | cut -d: -f1)" ]'

echo
[ $fails -eq 0 ] && echo "engine-outgoing: all checks passed" || { echo "engine-outgoing: $fails FAILED"; exit 1; }
