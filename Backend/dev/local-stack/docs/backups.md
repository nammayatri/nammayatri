# Backups

The nightly encrypted backup: what it takes, what it skips, where it goes, and how to restore.

> Moved here from the local-stack README on 2026-10-08 (phase 7), word for word: dates and measurements are as they were taken. Commands written `./x.sh` run from `stack/`. Back to the [README](../README.md).

## Backups — `./backup.sh`

```bash
./backup.sh              # take one now
./backup.sh restore F    # restore F into a scratch database and check it
./backup.sh list         # what we hold, and how old the newest is
./backup.sh install      # install the nightly systemd timer (02:30)
```

Nightly, encrypted with GPG AES-256, uploaded off the server with `rclone`.
**1.8 MB** per backup out of a 183 MB database, which is the whole point of the
next two sections.

**What runs is the file a release ships, `/opt/ny/local-stack/backup.sh`.**
Since phase 4 (2026-10-06) the units are in git too — `stack/systemd/
movin-backup.service` and `.timer` — and a release installs them into
`/etc/systemd/system`, so a change to the backup is live after `ops/deploy.sh`
and nothing else. Before that, `movin-backup.service` ran a hand copy in
`/root/backup.sh` that no release touched: until 2026-10-04 it was the only
copy of the 488-line script (driver papers, the `movin` schema), with git and
`/opt` holding two older versions. The three were made identical on
2026-10-04, and the unit switched to the shipped one in phase 4.

**The off-site copy has an expiry date.** On 2026-10-04 rclone warned:
*« This remote uses rclone's shared Google Drive client_id, which is being
retired and will stop working during 2026. »* When it stops, every backup stays
on the VPS — the script says `upload failed` in the journal, which nobody
reads (the night is also marked failed since 2026-12-30). The fix is a Google Cloud client id of the company's own, set once in
`rclone config` (https://rclone.org/drive/#making-your-own-client-id); it needs
the Google account that owns the Drive.

**Done 2026-10-08: the remote uses our own client id.** Google Cloud project
*Movin backup*, OAuth app *Movin backup* — External, **In production** (in
*Testing* the refresh token expires after 7 days and the upload quietly stops),
one scope, `drive.file`, a *Desktop app* client. The owner set it on the server
with `rclone config` (edit `movin-drive`, new client id and secret, refresh the
token through `rclone authorize` on the laptop); the previous settings are kept
beside the config as `rclone.conf.before-own-client`. A manual run of the unit
then uploaded `movin-20261008T101330Z.tar.gz.gpg` (47 MB) with no warning.

`drive.file` means rclone sees **only the files its own client created**. So
the old folder, renamed **`movin-backups-old`** in Drive, is invisible to
rclone: the backups up to 2026-10-08 — and phase 6's
`subscription-final-20261007T184106Z.sql.gpg` — are downloaded from it in the
browser, not with `rclone`. New backups go to a fresh `movin-backups`. The
narrow scope is kept on purpose: this server's key cannot read anything else
in that Drive.

### What a restore does not bring back (2026-12-30)

`restore.sh` applies `db/unused-services.sql` and `db/whatsapp-provider.sql` to
every backup it puts back, live or rehearsed, inside the same transaction as the
data: the outside services Mova removed from upstream's settings do not return
with an old backup, and if that step fails nothing is restored. The rows it
removed are printed table by table, and the check of every table against the
dump allows for exactly those. `tests/restore-settings.test.js` runs it on a
real Postgres, without Docker. A live restore ends by asking whether the
engine's firewall is on ([outgoing.md](outgoing.md)).

### The copies off the server: 30 days, and a failure is seen (2026-12-30)

- **Copies older than 30 days are removed from the Drive every night** (the
  owner's decision; `KEEP_OFFSITE_DAYS`, `0` keeps everything). Before that
  nothing ever removed one. The date is the one in the file's name, and only
  files named exactly like our backups are touched.
- **It removes nothing** when the night's own copy did not arrive, when the list
  cannot be read, or when fewer than 7 recent copies would remain: if uploads
  stop, the old copies are all there is.
- **What is removed stays 30 more days in the Drive's bin**, which Google empties
  itself. A mistake can be undone there, from a browser.
- **A copy that does not leave marks the night as failed.** The backup is still
  made and kept here, but the script ends with 4 and `movin-backup.service` shows
  *failed*, where it used to say *success*. 1 means there is no backup at all.
  `restore.sh live` and `launch-cleanup.sh` accept a 4 for their safety backup.

What the next night would remove, without removing it (on the server):

    RCLONE_REMOTE=movin-drive:movin-backups ./backup.sh prune-offsite --dry-run

The old folder `movin-backups-old` is invisible to the server (see above): its
files stay until someone removes them in the browser.
`tests/backup-offsite.test.sh`.

### It is not `pg_dump atlas_dev`, for two reasons

**The encryption keys are in a different container.** `atlas_app` stores rider
phone numbers encrypted, and the keys live in passetto's own Postgres. A dump of
`ny-postgres` alone restores perfectly and leaves every number permanently
unreadable — a backup that looks complete and is not. Both databases go into the
archive, and a restore is only meaningful with both.

**Which key database: the one the live passetto reads**, taken from its own
connection string, never a name written in the script. Since the key rotation
of 2026-10-13 (`stack/key-rotation/`) that is `ny-passetto-keys-db`; the first
nightly backup after it still dumped the old `ny-passetto-db` by name and could
not have been restored, which is how this rule came about (2026-10-14). The new
keys open only with their **master password**, and the hashes match only their
**salt** -- both in `/opt/ny/secrets` alone -- so they travel in the backup too,
as `key-secrets.env` inside the encrypted bundle. `restore.sh` runs passetto
with that password, stops a live restore if this server's secrets are not the
backup's, and puts them in place on a server that has none. Proved the same
day: a backup taken after the fix, rehearsed in 73 s, 20 of 20 sampled numbers
decrypted with the new keys.

**Most of the database is rebuildable, and skipping it is 183 MB → 1.8 MB:**

| Schema | Size | In the backup? |
|---|---|---|
| `geo` | 155 MB | no — `./geocoder-prepare.sh` rebuilds it in ~5 min |
| `public` | 7 MB | no — PostGIS `spatial_ref_sys`, ships with the extension |
| `tiger`, `tiger_data`, `topology` | 2 MB | no — PostGIS reference data |
| `atlas_app` | 3.9 MB | **yes** — riders, bookings, rides |
| `atlas_driver_offer_bpp` | 3.6 MB | **yes** — drivers, fares, the BPP side |
| `atlas_registry` | 40 kB | **yes** |
| `movin` | small | **yes** — wallets, top-up receipts, drivers' papers, deletion requests |

An include list has one failure mode: a schema added later is left out silently.
So the script **refuses to run if the schema set has changed**, and says which
one is new. That guard earned itself on its first run by catching `tiger_data`.

#### It earned itself a second time, and the second time is the useful lesson

`movin` was created on **26 August**. From the 27th the backup **refused to run
every night**, exited 1, and printed exactly which schema was new. That is the
guard doing its job perfectly — it chose no backup over a backup silently
missing the subscription payments.

Nobody read it. Found on **30 August** while checking something else: four
consecutive nights with no backup, the newest archive four days old, locally
and on Drive. Fixed by adding `movin` to `DATA_SCHEMAS`; a manual run then
produced `movin-20260830T150531Z.tar.gz.gpg`, 3.5 MB, copied offsite, and the
gap is closed.

Two habits come out of it, and they are worth more than the one-line fix:

- **A schema added to this database is not finished until it is named in
  `DATA_SCHEMAS` or `REBUILDABLE_SCHEMAS`.** Adding it is part of the migration,
  not a follow-up.
- **A failure nobody is told about is a failure that continues.** After any
  schema change, run `systemctl status movin-backup.service`. Better still,
  give the unit an `OnFailure=` that actually speaks — the timer will otherwise
  keep failing politely for as long as you let it.

### Setting it up

```bash
openssl rand -base64 32 > /root/.movin-backup-pass
chmod 600 /root/.movin-backup-pass

rclone config                                        # once, interactively
./backup.sh install    # copies systemd/movin-backup.* in (the remote is named there)
```

On the live server the release does that `install` itself; it is only for a box
that has never had one.

```bash
```

**The passphrase must not live only on this server.** It is the one thing
standing between the uploaded archive and every rider's phone number, and the
backups exist for the case where this machine is gone. Keep it wherever the
Android signing key is kept. Changing it later does **not** re-encrypt existing
backups, so the old value has to be kept too.

With `RCLONE_REMOTE` unset the backup still runs and says loudly that it stayed
on this server. That is deliberate — a local-only backup is worth something, and
a script that implied it went offsite when it did not would be worth less than
nothing.

### Putting one back — `./restore.sh` (2026-10-08)

    ./restore.sh rehearse offsite:latest   # into a throwaway copy, checked, removed
    ./restore.sh live <file | offsite:…>   # into the live stack

The step-by-step, and what `live` stops, is the
[rollback runbook](runbooks/rollback.md). The first rehearsal, on the server
from the offsite copy, took 71 s: 106 tables each with exactly the rows of the
dump, 20 of 20 sampled phone numbers decrypted by passetto on the restored
keys, 58 329 Arabic names, 25 documents. `tests/restore.test.sh` runs the
whole thing in CI on invented data, including a broken archive (refused, data
unchanged) and a live restore that brings back changed rows.

**The Arabic place names are in the backup since 2026-10-08** (`geo-arabic.csv`,
by OSM `place_id`). The index itself is still rebuilt rather than backed up, but
a rebuild drops `name_ar`, and the hand-reviewed names in git are keyed on
`geo.place.id`, which a rebuild renumbers — so until then 58 329 names were in
no backup at all.

### Redis is not in the backup, and has a named volume (2026-12-29)

Almost all of Redis is copies of rows, which come back by themselves. Three
things are only there: the drivers' counters, the position during a ride and
the points of a ride not yet measured. They are short-lived, so they are not
backed up; but they should outlive the container, so `/data` is the named
volume `ny-redis-data`. Before that it was the image's own unnamed volume,
which a `docker compose down` leaves behind for good.

A server already running needs one step, once, **just before** the release
that brings the volume, or Redis starts empty:

    ops/redis-volume.sh            # says what it would do
    ops/redis-volume.sh --apply    # saves Redis and copies the save across

It stops nothing and removes nothing. The release then recreates Redis: a few
seconds during which both servers answer errors, so choose a moment with no
ride in progress. `restore.sh` still empties Redis on purpose.

### Verifying, rather than assuming

`./backup.sh restore` decrypts into a **scratch database**, never the live one,
and checks the row counts against the manifest inside the archive. Do it against
a copy pulled back down from the remote, not the local file — that is the copy
that will actually be used.

Two traps met while building this, both silent:

- `docker exec -i` inside `ssh host "bash -s" <<EOF` **consumes the rest of the
  script** from stdin; the first query runs and nothing after it does.
- A unit that works when you run it can still fail under systemd. Fire
  `systemctl start movin-backup.service` and read the journal, the same way the
  certbot timer had to be checked.
