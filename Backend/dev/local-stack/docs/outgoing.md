# What leaves the server, and to whom

**The rule (the owner's, absolute): nothing about anyone goes to a company Mova
has not approved first.** Not a name, not a number, not a position. A setting
that came with upstream counts as ours: what matters is what the server sends,
not what we meant to switch on.

## The approved list

| To | What it receives | From |
|---|---|---|
| Moorsyl | the phone number, to text it the sign-in code (Mauritania) | `auth-guard/gateway.js` |
| Meta (WhatsApp) | the number that wrote to us, and our answer | `auth-guard/whatsapp.js` |
| Moosyl, Chargily | the amount of a top-up and a random reference | `maps-shim/wallet.js` |
| Google (Android), Apple (iPhone) | the phone's notification token, and what each notification carries: [push.md](push.md) | maps-shim |
| Google Drive | the nightly backup, encrypted before it leaves | `backup.sh` |

Maps, routes and place search are our own and ask nobody. The full list of
addresses, with the reason for each, is in `tests/outside-addresses.test.js`.

## Adding one

1. Ask the owner, with what it would receive.
2. Write it in `tests/outside-addresses.test.js` with its reason. Until then
   `bash tests/run-all.sh` fails, and so does a release: `ops/deploy.sh` runs
   this test first and sends nothing to the server.
3. If the **engine** needs it, `maps-shim/outgoing.js` too. It should not:
   put a shim between.

The test reads our code. It cannot see inside the engine, which is upstream's
compiled program. Five things do, below.

## The engine: five locks

The engine (`ny-rider`, `ny-driver`, and the smaller programs of the same image:
`ny-beckn-gateway`, `ny-mock-registry`, `ny-mock-google`) is upstream's program, written
for services Mova never chose. Each lock below holds alone.

1. **No address and no account.** `stack/engine-config/` holds upstream's
   `common.dhall` and `rider-app.dhall` with every outside address replaced by a
   port where nothing listens; `docker-compose.yml` mounts them over upstream's.
   `db/unused-services.sql` and `db/whatsapp-provider.sql` remove the services'
   rows and choices from the database.
2. **No route.** The edge answers 404 to the engine's routes for those services
   ([edge.md](edge.md)).
3. **One door.** The engine's HTTPS goes to `maps-shim/outgoing.js`
   (`https_proxy`), which opens for Google's sign-in and refuses the rest. A
   refusal is a line in `docker logs ny-maps-shim`: `outgoing: refused <address>`.
4. **A wall.** `engine-outgoing.sh` is a firewall rule: the five containers reach
   this machine and nothing else, whatever they try. `setup.sh` installs it on
   a new server, and stops if it is not proved on.
5. **The program itself**, in an engine built since 2026-12-31. The parts for
   those services are taken out before it is compiled, and the one function every
   HTTP call goes through refuses any address that is not this server
   (`.github/scripts/algeria/closed_engine.py`, which lists what was removed). A
   refusal is `movin: outside address refused <host>` in the engine's log.
   `engine-check.sh` looks for it inside the programs: GitHub runs it before the
   image is published, `deploy-backend.sh` before it swaps.

Two calls do not go through that function: passetto, on this machine, and
Google's sign-in for notifications, on the approved list. The names of some
removed services are still in the programs, as the shape of a setting or in the
library they share; nothing calls them.

A backup from before 2026-12-30 still holds the rows of lock 1. `restore.sh`
removes them in the same transaction as the data, so the engine never starts on
them ([backups.md](backups.md)).

### The keys to the phone numbers

Passetto, which encrypts and opens the phone numbers, and its database are on a
Docker network of their own (`keys`, bridge `movin-keys`). The backends and the
shims reach it on this machine's port 8021, as before; the same script drops
whatever leaves that network for anywhere else, another container of ours
included. The rule goes by the name of the bridge, so it holds when a container
is made again, and it is in the `mangle` table, which Docker, ufw and
`ny-docker-firewall` do not rewrite.

### The wall by hand

Installed on the live server on 2026-12-30. A release that changes the script
sets it again, last. The engine's containers must be running in
`movinengine.slice` (`cgroup_parent` in `docker-compose.yml`), and the door must
work: with the wall up and the door broken, Android notifications stop (rides do
not).

    cd /opt/ny/local-stack
    sudo ./engine-outgoing.sh install     # then it proves itself, line by line
    sudo ./engine-outgoing.sh check       # any time; changes nothing
    sudo ./engine-outgoing.sh state       # on, or off and why, in one line
    sudo ./engine-outgoing.sh remove      # the way back

**Who asks whether it is still on.** The console's « Rapport du jour », every
quarter of an hour (red when it is off); `launch-gate.sh`; every release, in its
checks; a live restore. All of them ask `state`, which does not trust the list
of rules: it makes a call from inside the slice to an address nobody owns
(192.0.2.1 and 2001:db8::1, kept for documentation) and looks that our own rule
refused it. It does the same from inside each container of the keys.

What it refused: `journalctl -k | grep -E 'movin-(engine|keys)-out'`. The lines to those two
addresses are `state` asking. Never stop
`movinengine.slice`: that stops the engine.

### Changing a setting in `engine-config/`

A mistake there stops the engine at its next start. `tests/engine-config.test.js`
compares with upstream's file, but only the real checker reads the language:
take `dhall` (1.42) from github.com/dhall-lang/dhall-haskell, lay the files over
`Backend/dhall-configs` at `03a7531`, copy `secrets/top-secret-template.dhall`
to `secrets/top-secret.dhall`, and run `dhall --file rider-app.dhall` and
`dhall --file dynamic-offer-driver-app.dhall` in `dev/`. Compare the output
with the unchanged tree's: only the lines you meant may differ.

## Watching

The test covers our code and the locks cover the engine. For the rest there is
the server's own traffic: a recording of the names it looks up and the addresses
it connects to, read against the list above. Do it after a release that touches
an outside service, and once a month.
