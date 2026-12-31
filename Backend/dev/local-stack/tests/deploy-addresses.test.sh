#!/usr/bin/env bash
# ops/deploy.sh and the addresses the owner approved: a commit that names any
# other one never leaves this machine. 2026-12-30. The real script, in a small
# repository made here, with an ssh and an scp that only write down that they
# were called.
#
#     bash tests/deploy-addresses.test.sh
set -uo pipefail
HERE="$(cd "$(dirname "$0")/.." && pwd)"
T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
fails=0
pass() { printf '   ok    %s\n' "$*"; }
fail() { printf '   FAIL  %s\n' "$*"; fails=$((fails + 1)); }

LS=Backend/dev/local-stack
mkdir -p "$T/repo/$LS/tests" "$T/bin"
(cd "$HERE" && git ls-files -co --exclude-standard -z -- stack ops tests/lib tests/*.test.js | xargs -0 cp --parents -t "$T/repo/$LS/")
for c in ssh scp; do printf '#!/bin/sh\necho %s >> "%s/sent"\ncat >/dev/null 2>&1 </dev/null\n' "$c" "$T" > "$T/bin/$c"; chmod +x "$T/bin/$c"; done
export PATH="$T/bin:$PATH" GIT_CONFIG_GLOBAL=/dev/null GIT_AUTHOR_NAME=t GIT_AUTHOR_EMAIL=t@t GIT_COMMITTER_NAME=t GIT_COMMITTER_EMAIL=t@t
cd "$T/repo" && git init -q . && git config user.name t
commit() { git add -A && git commit -qm "$1" && git update-ref refs/remotes/origin/main HEAD; }
commit one
git tag c6562a1926          # the first release's commit, which this repository does not have
deploy() { rm -f "$T/sent"; OUT="$(bash "$LS/ops/deploy.sh" "$@" 2>&1)"; RC=$?; }

echo "== an approved commit"
deploy --dry-run
grep -q "every outside address in this commit is an approved one" <<<"$OUT" && [ -s "$T/sent" ] && [ $RC = 0 ] \
  && pass "it says so and goes on to the server" || { fail "a good commit was stopped"; tail -5 <<<"$OUT"; }

echo "== a commit that names somebody new"
printf "\n// fetch('https://api.somebody-new.com/v1')\n" >> "$LS/stack/maps-shim/server.js"; commit two
for mode in --dry-run "" --force; do
  # shellcheck disable=SC2086
  deploy $mode
  [ $RC != 0 ] && [ ! -e "$T/sent" ] && grep -q "stopping, nothing was sent" <<<"$OUT" && grep -q "somebody-new" <<<"$OUT" \
    && pass "deploy.sh ${mode:-(a release)}: stopped, the address named, nothing sent" || fail "deploy.sh ${mode:-(a release)} let it through"
done
deploy rollback
[ -s "$T/sent" ] && pass "a rollback is never held back by it" || fail "rollback was stopped"

echo "== a commit that takes the engine's way out apart"
git reset -q --hard HEAD~1
sed -i '0,/https_proxy:/s//was_proxy:/' "$LS/stack/docker-compose.yml"; commit three
deploy
[ $RC != 0 ] && [ ! -e "$T/sent" ] && pass "stopped too" || fail "it went out"

echo
[ $fails -eq 0 ] && echo "deploy-addresses: all checks passed" || { echo "deploy-addresses: $fails FAILED"; exit 1; }
