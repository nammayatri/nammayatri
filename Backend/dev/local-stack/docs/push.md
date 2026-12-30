# Push notifications

Firebase for Android, the push relay for iPhones, and what each notification says.

> Moved here from the local-stack README on 2026-10-08 (phase 7), word for word: dates and measurements are as they were taken. Commands written `./x.sh` run from `stack/`. Back to the [README](../README.md).

## Push notifications — `./apply-fcm.sh`

Live since 2026-08-18, Firebase project **`movin-dz`**. Worth reading before
touching, because almost everything written down about this was wrong.

**Push was never missing.** `Kernel.External.FCM.Flow` is compiled into both
binaries, eleven message types exist, and the rider app has been collecting
device tokens since it shipped. The only broken thing was the key: upstream's
placeholder ships with `project_id: jp-beckn-dev` and a private key that is
literally `xxxxxxx`, so every send died at JWT signing with

```
[FCM] |> error while sending message to person with id … : "Bad RSA key!"
```

Three columns and a restart fixed it. **No rebuild, no new container** — the same
trick as maps and routing.

```bash
./apply-fcm.sh /path/to/service-account.json              # a new key
./apply-fcm.sh --set-relay /path/to/service-account.json  # a new stack: the address too
```

**It changes the key and never the address (2026-12-30).** Written before the
relay below, it used to put Google's own address back on both sides: every
iPhone would have gone silent, with no error. Now it leaves `fcm_url` alone and
stops, changing nothing, when an address is not our relay's or when the key is
of another Firebase project. It also empties what Redis keeps (the row, and the
access token made with the old key) and restarts `ny-rider`, `ny-driver` and
`ny-maps-shim`: a few seconds, so choose a moment with no ride in progress.
`tests/apply-fcm.test.js`.

It writes **both** sides: `atlas_app.merchant` for the rider and
`atlas_driver_offer_bpp.transporter_config` for the driver, which carried the
same dead placeholder under different column names. One Firebase service account
is scoped to the *project*, not to an app, so the key installed today already
serves the driver app the day it exists.

### `fcm_url` must be the whole endpoint

Neither binary contains a `projects` or `messages:send` string, so nothing is
assembled at runtime — the column holds the complete URL, project id included:

```
https://fcm.googleapis.com/v1/projects/movin-dz/messages:send
```

That was a guess until the first real send put the path in the log. Since
2026-09-16 both columns hold our relay's address instead, built the same way
(*iPhones — the push relay*, below).

### Reading the result

The three outcomes are easy to tell apart and only one is a problem:

| In the log | Means |
|---|---|
| `Bad RSA key!` | the key did not take |
| `404` on the URL | `fcm_url` is wrong |
| `INVALID_ARGUMENT` on `message.token` | **everything is right** — that device token is not a real FCM token |

The last one is what a probe will always produce, because probes invent their
device tokens. It is a pass, not a failure.

### The text is English in the binary, and it does not matter

The notification wording is compiled in — `"Driver assigned!"`, `"Karim will be
your driver for this trip."` — with **no template table and no merchant column**
to override it. Checked by searching the executable and by listing every table in
both schemas. The client wants French only, which looks like a rebuild.

It is not, because of one detail in the payload:

```json
{"message":{"token":"…","apns":{…},"android":{"data":{…}}}}
```

The Android half carries **`data` and no `notification` block**. Android renders
a `notification` message itself, with the server's words, and cannot be stopped.
A **data-only** message it does not render at all — it wakes the app and hands
the payload over. So the server says *what happened* (`notification_type`) and
the app chooses every word. The French text lives in the app, in
`src/lib/notifications.ts`.

### The eleven types

`QUOTE_RECEIVED`, `DRIVER_QUOTE_INCOMING`, `DRIVER_ASSIGNMENT`,
`DRIVER_ON_THE_WAY`, `DRIVER_HAS_REACHED`, `TRIP_STARTED`, `TRIP_FINISHED`,
`CANCELLED_PRODUCT`, `REALLOCATE_PRODUCT`, `EXPIRED_CASE`,
`REGISTRATION_APPROVED`.

Four are shown, on the client's instruction: a driver answered, ride confirmed,
driver on the way, driver arrived. The rest are translated and silent.

### The device tokens already in the table are useless

44 of 55 riders have a `device_token` and **not one is an FCM token** — the app
minted them with `Math.random` as a stand-in while push was believed impossible.
Firebase rejects every one. No existing rider receives anything until they open a
build that registers a real token and posts it to `/v2/profile`.

### iPhones — the push relay, `maps-shim/push-relay.js`, since 2026-09-16

**`fcm_url` no longer points at Google.** Both sides point at the shim:

```
atlas_app.merchant                        http://localhost:8030/push/rider/v1/projects/movin-dz/messages:send
atlas_driver_offer_bpp.transporter_config http://localhost:8030/push/driver/v1/projects/movin-dz/messages:send
```

iPhones received nothing, for two reasons that stack. iOS hands the app an
**APNs** token, which Firebase rejects. And even with a real FCM token, iOS would
draw the backend's own `apns.alert` itself — the English compiled into the binary,
for **every** type, including the ones the client keeps silent. The payload has
no `mutable-content` (searched in the binary: `FCMApnsConfig`, `FCMaps`,
`FCMAlert` are there; `content-available` and `mutable-content` are not), so the
app cannot rewrite it. Both fixes in the backend are rebuilds; the relay is not.

What it does with each send:

| Token | Goes to | Words |
|---|---|---|
| FCM (long, contains `:`) | Google, with the backend's own bearer: **the token, the type and the urgency, nothing else** (since 2026-12-30) | the app's, as before |
| `apns:{fr\|ar\|en}:{hex}` (app since 2026-09-16) | APNs directly | the app's shown entries, in that language |
| bare 64-hex (older iOS builds) | APNs directly | French |

**What Google may read is the type.** The engine puts the whole request or offer in
its Android message; the app never read any of it, it draws its own words from
`notification_type`. So `forGoogle` rebuilds the message from an allow-list, and a
message with no readable type is refused. Do not go back to forwarding the body:
`tests/push-relay.test.js` sends the engine's real shape and fails on any address,
place, name, price or id that gets through. A new field the app needs is added to
the allow-list by name, and only if it says nothing about a person.

The words are a **copy** of the shown entries in the app's
`src/lib/notifications.ts` — change a word or a `shown` flag there, then in
`push-relay.js`. `tests/push-words.test.js` compares the two when the app's
checkout is on the same machine (`MOVA_APP_DIR`), in the three languages
(2026-12-30). A silent type answers `200` and sends nothing. Loopback callers
only; the edge does not expose `/push/`.

**The APNs key** is not in git: `key.p8` and `config.json`
(`keyId`, `teamId` `3T75H4J6T7`, `topic` `net.movinapp.app`) inside
`ny-maps-shim:/data/avatars/.apns/` — the shim's one persistent volume, and a
path `avatars.js` cannot serve (it only resolves hash-named `.jpg`/`.png`). Read
on every send, so installing it needs no restart. `/healthz` → `push.apns`.

**Proving it without an iPhone:** POST a send with a fake token
`apns:fr:000…0` (64 zeros) to the relay. `400 BadDeviceToken` from Apple means
the key was **accepted**; `InvalidProviderToken` means key id, team or key is
wrong. Measured 2026-09-16: `BadDeviceToken`.

**The switch needed a cache drop.** Both backends cache this config in Redis —
`app-backend:CachedQueries:Merchant:Id-…` and
`driver-offer:CachedQueries:TransporterConfig:MerchantId-…` — so an `UPDATE` and a
restart alone would have changed nothing until the entries expired. True of every
column on those two tables.

Rollback: replace `http://localhost:8030/push/{rider,driver}/` with
`https://fcm.googleapis.com/` in both tables, drop the two cache keys, restart
`ny-rider ny-driver`. The pre-switch values are in
`backups/fcm-url-pre-relay-20260916T102737Z.txt` on the server.

### A request waiting: `NEW_RIDE_AVAILABLE` — 2026-11-30

The driver backend pushes this to every online driver near a search the moment it is made (measured on the
owner's phone: data-only, English text, a fare in rupees, so **never shown as it comes**). The app treats it as
a known type since the 2026-11-30 build and draws its own words (« Nouvelle demande de course »), with no
place or price; the relay's iPhone words carry the same line (`DRIVER` table, one `apns-collapse-id`
`new-ride-request` so the next request replaces it). Test: `tests/push-relay.test.js` (a driver is told, a rider
is silent, one slot).

- **Not proven on a phone with the screen locked.** FCM accepts every send (relay `fcm 200`) and Android hands it
  to the app (`c2dm.intent.RECEIVE`), but in the 2026-11-30 test no line of the app's JavaScript saw it after the
  14:29 build, although it did at 14:23 on the build before. Cause not found (not the notification code: tried
  without it). Re-test on the next store build before relying on it.
- **One device token per driver on the server.** The backend keeps the last token it was given; a driver signed in
  on two phones is alerted on the one that synced last.

### Telling drivers where the passengers are — `maps-shim/demand-alerts.js`, 2026-12-27

The boss (2026-12-24): drivers forget to go « En service », so tell them when passengers search near them,
and, the owner's addition, which area is busy so a driver further away can go there. « From time to time. »
**Off unless the server's `.env` says `DEMAND_ALERTS=on`** (compose passes it to maps-shim).

| | « Des passagers cherchent près de vous » | « Beaucoup de demandes à X en ce moment » |
|---|---|---|
| When | every search | the 3rd different passenger within 2 km in 20 min |
| Who | drivers within 5 km, **online and offline**, however many cars are near | drivers 3 to 20 km away, online and offline |
| Never | not approved, blocked, in a ride, other country, not seen for 14 days, no credit (`restricted.js`, the list dispatch uses), no phone token | same |
| Limits | one alert per driver per 2 h and 3 per local day, both kinds together; day and night | also one per zone per hour |

The owner's rules, 2026-12-27. X is `geo.locality_of` (the nearest city, town, borough or suburb), with its
`name_ar` in the Arabic line. "Same city" is a distance, not the wilaya: Bab Ezzouar → El Harrach is in,
a wilaya the size of Tamanrasset would not be a neighbourhood.

- **When is « a search »:** `/fleet/fare-preview`, which the app asks with the pickup point right after it sends
  the search (price-first, 2026-12-09). `server.js` calls `note()` after the answer, never in its way. An app
  older than price-first triggers nothing. The virtual passenger never asks it, so a test ride tells nobody.
- **Online drivers get two notifications for one search:** this one, then the server's own
  `NEW_RIDE_AVAILABLE` (above). Agreed: this is the heads-up, that is the request, and the 2-hour limit keeps it rare.
- **Drawn by the phone, not the app** (`driver-push.js` `alert`). Everything else is data-only and needs the
  app woken first, which a Samsung with the app swiped away delays or drops; an offline driver's app is
  usually not running. So: an FCM `notification` block, `priority: high`, `ttl: 600s`, one slot per kind
  (`collapse_key` and `tag` `demand-nearby` / `demand-zone`), the app's `course` channel. No app update:
  1.0.3 shows it as it is. iPhones: the relay's `appleAlert`, in the token's language.
- **The driver's language and switch, from app 1.0.4** (approved by the owner, 2026-12-27): the app sends
  `PUT /fleet/driver-alerts {language, alerts}` (`driver-alert-prefs.js`, the token's driver only) into
  `movin.driver_alert_pref` (`db/driver-alert-prefs.sql`). Switched off in Profil → never told. A row means
  1.0.4: its own words in its language, on its own channel `demandes` (« Demandes à proximité », mutable alone).
  No row → an older app: the French title over the Arabic one, on `course`, as before. iPhones take the language
  from the token either way, and their payload carries `notification_type` too, so the app reads both alike.
- **What 1.0.4 does with them:** a tap opens the duty screen with « Passer en ligne »; with the app open, a
  banner in the duty screen instead of the system pop-up. **The Android data repeats the words** (`title`,
  `body`, exactly what the notification block shows): a tap in the tray hands the app only the data, never
  the title the phone drew, and without them the card lost the zone's place name (phone test, 2026-12-27). The canvas the owner approved:
  « Mova 1.0.4 — driver demand alerts » (his private artifacts).
- **Its `notification_type` (`DEMAND_NEARBY`, `DEMAND_ZONE`) is unknown to the app on purpose:** if the app is
  running and sees it, `present()` draws nothing, so it never appears twice.
- **In memory only:** the last 20 minutes of searches (point and passenger id, to count different passengers)
  and when each driver was last told. A restart forgets them: at worst one extra alert per driver. Nothing is
  written to the database. The log says only counts per country:
  `[demand] DEMAND_NEARBY DZ: 3 told, 1 held by the limit, 0 without credit, 0 failed`.

Test: `tests/demand-alerts.test.js` (the driver query for real in PGlite; who is told and who never is, the
switch, language and channel, the limits, the local day, the zone; four mutations caught),
`tests/driver-alert-prefs.test.js` (the route: token, defaults, partial changes, refusals; one mutation caught),
and the Android shape in `tests/driver-push.test.js`.

**Switching it on** (after the release that ships it): add `DEMAND_ALERTS=on` to `/opt/ny/local-stack/.env`,
then `docker compose up -d --no-deps maps-shim`. Off: the same with `off`, or delete the line. **On since
2026-12-27**, at the owner's request, after the release; the `.env` before it is kept beside it.

**Phone test, 2026-12-27** (the owner's phone on 1.0.4): the real module run as a separate process inside
maps-shim with every driver row but the test driver's dropped before sending, so no other driver was told
(two were in range of the zone case); its own limits, so the live counters were untouched. Nearby and zone,
offline and online, a cold start, Arabic, the switch off: as designed. « told » counts what Google
accepted: a phone where the app was force-stopped from the settings receives nothing (Android's rule).
