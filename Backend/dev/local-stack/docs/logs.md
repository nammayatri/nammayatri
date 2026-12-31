# The logs — what is in them, and what is not

`docker logs <container>`. Docker keeps five files of 50 MB per container, and
throws the old lines away when the container is **created again**; a restart
keeps them.

## The rule, since 2026-12-30

A log says what was done and whether it worked. It never holds a session token, a
whole phone number, the words somebody searched, or where somebody is.

| Log | What it writes | Where that is set |
|---|---|---|
| `ny-rider`, `ny-driver`, `ny-beckn-gateway` | warnings and errors | `level` in `stack/engine-config/common.dhall`; no log file in the container (`logToFile = False`) |
| `ny-auth-guard` | each sign-in, with the number's last three digits | `stack/auth-guard/mask.js`: `mask` for a number, `maskNumbers` for a gateway's own words |
| `ny-maps-shim` | how many letters were searched and how many places found; « a point » for a position | `places.js`, `suggested-places.js` |
| `ny-edge` | the path of each request, without what follows the « ? »; `x` for a number or a plate | `log_format edge` in `stack/edge/nginx.conf`: every server block must name it |
| `ny-osrm` | its start, nothing per journey | `DISABLE_ACCESS_LOGGING` in `docker-compose.yml` |

nginx's own errors (`[error]`) quote the request whole, and no setting changes
that. They are written only when a request is refused by a limit or a service
does not answer.

In an engine built since 2026-12-31 the program keeps the rule by itself, whatever
the `level`: the line of a request is its method, its path and its status.

Tests: `tests/log-lines.test.js`, and the last check of `tests/auth-guard-routes.test.js`
and `tests/maps-shim-routes.test.js`, which read what the services really wrote.

## Looking for a fault in the engine

Its warnings and errors carry the error's code (`RIDE_NOT_SERVICEABLE`,
`INVALID_TOKEN`), which is usually enough. The line for every request, the pool of
drivers and the SQL are at `INFO` and `DEBUG`, and are no longer written.

On a dev stack, write `DEBUG` in place of `WARNING` in
`stack/engine-config/common.dhall` and restart the two programs. On the server
that brings everybody's requests back into the log: only with the owner's
agreement, for a short time, and by a release like any other change. Afterwards
put `WARNING` back and create the containers again, or the lines stay:

    cd /opt/ny/local-stack
    docker compose up -d --no-deps --force-recreate rider-app driver-app

How to check an edit of that file before it leaves: [outgoing.md](outgoing.md#changing-a-setting-in-engine-config).
