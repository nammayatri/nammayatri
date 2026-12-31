#!/bin/sh
#
# Is everything we need inside these engine programs, and what we took out gone?
#
#   sh engine-check.sh <folder with the four *-exe>
#
# Asked twice about every new engine: by GitHub before the image is published
# (algeria-backend-build.yml) and by deploy-backend.sh before it replaces the
# running one. It reads the programs, never the source: a patch that did not
# reach the binary looks exactly like one that did.
#
# Plain sh and `grep -a` only: it also runs inside the image, where there is no
# `strings`. A sentence of the program is the proof; each was checked on
# 2026-12-31 against the engine of 2026-09-14, where the "gone" ones are present.
#
DIR=${1:?folder}
fail=0
has() { LC_ALL=C grep -aqF -- "$2" "$DIR/$1" 2>/dev/null; }
ok()  { printf '   ok   %-29s %s\n' "$1" "$2"; }
bad() { printf '   BAD  %-29s %s\n' "$1" "$2"; fail=1; }
need() { if has "$1" "$2"; then ok "$1" "$3"; else bad "$1" "MISSING: $3"; fi; }
gone() { if has "$1" "$2"; then bad "$1" "STILL THERE: $3"; else ok "$1" "gone: $3"; fi; }

RIDER=rider-app-exe
DRIVER=dynamic-offer-driver-app-exe
for exe in $RIDER $DRIVER beckn-gateway-exe mock-registry-exe; do
  [ -s "$DIR/$exe" ] || { bad "$exe" "not there"; continue; }

  # Every HTTP call passes one function, which refuses an address outside this
  # server. A program without that function calls nobody (the registry only
  # answers), so it has nothing to refuse.
  if has "$exe" 'Error occured during client call'; then
    need "$exe" 'movin: outside address refused' 'refuses an outside address'
  else
    ok "$exe" 'makes no call at all'
  fi
  gone "$exe" 'Invalid token: ' 'the long form of the session error'
done

for exe in $RIDER $DRIVER; do
  need "$exe" '+222' 'Mauritania'
  need "$exe" '+213' 'Algeria'
  gone "$exe" 'whatsapp_opt_api_call' 'the messaging opt-in call'
done
# `movinOnlyPaying` reads this key; the old soft rule read `movin:restricted`.
need $DRIVER 'movin:unpaid' 'an unpaid driver is never offered a job'
gone $DRIVER 'verify_with_source' 'the outside document check'

exit $fail
