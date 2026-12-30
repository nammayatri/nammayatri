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
   `bash tests/run-all.sh` fails.
3. If the **engine** needs it, `maps-shim/outgoing.js` too. It should not:
   put a shim between.

The test reads our code. It cannot see inside the engine, which is upstream's
compiled program. Four things do, below.

## The engine: four locks, since 2026-12-30

The engine (`ny-rider`, `ny-driver`) contains the code of services Mova never
chose. That code only goes with a rebuild; until then it has nothing to use and
no way out.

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
4. **A wall.** `engine-outgoing.sh` is a firewall rule: the two containers reach
   this machine and nothing else, whatever they try. It is installed once, by
   hand, **after** the door has been seen to work, because with the wall up and
   the door broken Android notifications stop (rides do not).

### Installing the wall

Both containers must already be running in `movinengine.slice` (they are, from
the release that brought `cgroup_parent`), and a real Android notification must
have arrived since.

    cd /opt/ny/local-stack
    sudo ./engine-outgoing.sh install     # then it proves itself, line by line
    sudo ./engine-outgoing.sh check       # any time; changes nothing
    sudo ./engine-outgoing.sh remove      # the way back

What it refused: `journalctl -k | grep movin-engine-out`. Never stop
`movinengine.slice`: that stops both containers.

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
