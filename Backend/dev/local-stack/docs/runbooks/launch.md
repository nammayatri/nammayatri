# Runbook — launch

The launch plan as a procedure: from the day the boss names the date, to the end of the first week. It is the plan the owner and the boss agreed, written down with the commands that carry each step and what to read in their output. Written 2026-10-18, before the date was set.

Two things govern everything below.

- **A production step is the owner's to run.** Anything that changes the live server (a release, an erase, a restore) goes through the owner, with one explicit OK for each, after a dry run that says what restarts and who notices ([release runbook](release.md)). The tools here print a dry run first and change nothing until `--apply`.
- **One batch, one proof.** Every measurement in this project was taken against the binaries that run today, and a backend rebuild is 44 minutes cold ([ours and upstream's](../ours-and-upstream.md)). Before launch, fix what is wrong with config, SQL or a shim; do not start a backend rebuild in the last days unless something forces it.

The notice the stores need is set by the slowest of: Google Play's account type, Apple's review and the reviewers' sign-in (the app repository's `docs/store-readiness.md`). Ask for the date with that in hand.

## 1. When the date is known — the final versions

1. **Everything green.** On the day: `(cd tests && npm ci) && bash tests/run-all.sh` (23+ files), CI green on the commit the server runs ([testing](../testing.md)), and the console's **Tests** page: all 16 scenarios, English and Arabic.
2. **Server = git.** `Backend/dev/local-stack/ops/deploy.sh status` says `no: all … shipped files are exactly as released`. If someone edited the server by hand, the next release stops: find out who and why before launch, not on it.
3. **The apps** (the app repository, `docs/build-and-release.md` and `docs/store-readiness.md`): `before-ios-build.sh`, the iOS build and its TestFlight upload, `VARIANT=Release FORMAT=aab ./scripts/build-android.sh`, `verify-apk.py` on the result, then the store submissions, the store pages and the privacy labels.
4. **The privacy page matches the app.** The website release and the in-app text go together (`docs/store-readiness.md`, section 4).
5. **No release in the last 48 hours** except for a fault. A change that is not needed is a change that is not proven.

## 2. While the stores review

**First drivers.** They sign up in the app (an unknown number is texted a code, or signs in by WhatsApp), send their papers, and the agency decides on the console's **Validation** page. A driver cannot work until he is enabled **and** has credit for a day: no top-up, no work ([wallet](../wallet.md), *No top-up, no work*). So a first driver's first act is a top-up, which is the next check.

**The top-up, with a small real payment.** One in each country, by a person who will not mind the amount: the smallest top-up is two days, **60 MRU** (Moosyl) and **200 DA** (Chargily). Run `sudo ./launch-gate.sh` first: it fails if Chargily is still on its test address or a test key. Then, after paying:

- the console's **Porte-monnaie**: the top-up is there, and the driver has his day;
- `select count(*) from movin.wallet_check where drift <> 0` is `0` (the gate asks it);
- the driver can go online, and a search from another phone finds his car.

**One real ride in each country**, a real driver and one of us as the passenger, on real phones with the store builds or the release APK. After it: the ride is in the console, the receipt is right, and the driver was charged his day once (30 MRU / 100 DA), not twice. Watch for the two things that failed before: no estimate (his position is stale, so he is ignored) and an offer nobody answers.

**Reviewers' sign-in** (the app repository's `docs/store-readiness.md`, section 2): if a review number is used, it is added to `SMS_BYPASS` the day before the submission and **removed the day the review ends**. The gate fails while any bypass is open.

## 3. The day before — clean the server

The plan's three jobs, in this order. Each of the first two has a rehearsal.

### 3a. Rehearse on a copy (any time before; nothing live is touched)

    cd /opt/ny/local-stack
    REHEARSE_HOOK='./launch-cleanup.sh --rehearsal "$R_PG" --apply' \
      ./restore.sh rehearse offsite:latest

This restores last night's off-site backup into throwaway containers (about 70 seconds), proves the restore, runs the clean-up **on that copy**, and removes the copy. Read the clean-up's output for: *the accounts to remove* (12 drivers and 2 passengers, or fewer if some are already gone), *what stays* and any warning, and *none of the listed numbers can be found any more*. It also proves the backup itself can be put back, which is the last item of this day.

**Rehearsed 2026-10-18, passed (105 s).** On the backup of 20261018T003335Z (the 106 tables exact, 20 numbers decrypted, 25 documents): the script found exactly **12 drivers and 2 passengers**, with the number formats the simulator had written (Algerian drivers `+213` with the trunk zero, Mauritanian `+222` without; the two passengers `+213 0555000199` and `+222 22778899`); no uploaded papers; **39 wallet-ledger entries** belonging to those cars, which stay by design (see below). Each erase touched 6 rows per car and 4 per passenger, left every person row in place (56 drivers and 84 passengers before and after), wrote 14 audit rows and found none of the numbers afterwards. 6 drivers still have a number on record: the real ones.

### 3b. Remove the 12 simulated cars and the 4 test passengers

> **First, switch off the virtual passenger** (since 2026-11-16, [testing.md](../testing.md#the-virtual-passenger--maps-shimvirtual-riderjs-since-2026-11-16)): it books with the four test passengers this step erases (two per country since 2026-11-18). Remove `VIRTUAL_RIDER=on` from `/opt/ny/local-stack/.env`, then `docker compose up -d maps-shim` from `/opt/ny/local-stack`, and check `docker exec ny-maps-shim node virtual-rider.js "+213 0555000000" 1` answers « éteint ». `launch-gate.sh` says no-go while it is on (since 2026-11-18). The console's Tests page then answers « éteint » too.

> Since 2026-10-25 the list also names the two **review accounts** made for the stores' reviewers: `+222 22000701` (passenger) and `+222 22000702` (driver), so up to 14 drivers and 4 passengers. Their bypass (`SMS_BYPASS` in `/opt/ny/secrets/test-accounts.env`) must already be gone: remove it the day the review ends.
>
> Since 2026-11-22 it also names the **owner's two Algerian test accounts**, `+213 0555000197` (passenger) and `+213 0555000196` (driver) -- and, since 2026-11-25, two more passengers, `+213 0555000195` and `+213 0555000194` -- made while WhatsApp was banned and the office SIM silent. Remove them from `SMS_BYPASS` and empty `DZ_TEST_NUMBERS` in the app's `src/config.ts` (the build after that no longer shows them « Continuer avec SMS »).

    sudo ./launch-cleanup.sh              # who would go, and what stays. Writes nothing.
    sudo ./launch-cleanup.sh --apply      # does it

> **While Apple or Google is still reviewing** (the launch plan of 2026-12-07: the clean-up runs the evening before, the reviews may not be over), add `--keep-review` to both commands: every account that has an `SMS_BYPASS` number — the two review accounts (`+222 22000701` passenger, `22000702` driver) and the owner's Algerian ones (`+213 0555000194..197`) — is left exactly as it is, out of the list and out of the « nobody is left » check, and `SMS_BYPASS` is not touched (the owner keeps it for the reviews: a bypass number whose account was erased signs into an empty account, and a driver's has no car and no approval). **The welcome gift of a kept account** (2026-12-07: 200 DA on `+213 0555000196`, from testing the acceptance) is NOT taken back while the reviews last: taking it back would leave that driver short of a day's credit, and « no top-up, no work » would keep the review driver offline. **Launch day (2026-12-08), the owner: it is NOT taken back at all.** Both reviews had ended, but the driver had worked one day of it (100 DA left): taking back 200 would have put the review driver at -100 and kept him offline at the next store review. The 100 left is his day of credit for that review; the console counts from 8 December, so the gift is in no figure. From launch day a given gift is normal, so the gate's « gift already given » warning means nothing any more. Before a later store review, check that account still has a day of credit. **Since the evening of 2026-12-07 the review accounts are never deleted** (the owner: « don't delete them ever »; the reviewers sign in again at every store update): `SMS_BYPASS` keeps exactly those numbers, `launch-reset.sh` (3f) keeps them whatever its list says, and `launch-gate.sh` shows them as a WARN, not a FAIL (any OTHER bypass number is still a FAIL). Never run `launch-cleanup.sh` without `--keep-review` again: it would erase them.

`--apply` takes a fresh backup first, dumps the three account schemas into `/root/pre-launch-clean/` (root-only: it is the way back if a number was wrong, and it holds **real** people's data), stops and removes the simulated fleet **before** erasing (otherwise the daemon signs the cars back in), erases each account with the console's own `anonymise.sql` (one transaction each, an audit row each), drops their Redis sessions and checks again. It asks you to type `erase N accounts`, N being what it found (16 with every test account still there, more with the review accounts).

What it does **not** do, and you do:

- **Papers on the documents volume.** If a target has uploaded papers it stops and names the files; delete them, then re-run with `--papers-handled`.
- **Profile photographs** on the maps-shim avatars volume, keyed by person id: the simulated cars have none unless someone gave them one.
- **`auth-guard/driver-codes.json`**: the script warns if a target's number is in it.
- **The rides and the wallet ledger stay**, on purpose ([deleting an account](../account-deletion.md)). The console keeps counting the test rides and the test day-charges (« test accounts are counted, not excluded », the owner, 2026-09-15). **Decided 2026-12-07:** the console counts from launch day (website `COUNT_FROM`), and the same evening the owner had the whole pre-launch history deleted: 3f.

### 3c. Remove the temporary safety copies

What a person can find lying around from the phone-number protection work and the earlier clean-ups. Look first; remove each only after deciding it is no longer the way back:

    ls -la /root /opt/ny/secrets /var/backups/movin /opt/ny
    ls -la /root/pre-removal /root/pre-launch-clean 2>/dev/null

| What | Why it exists | When it can go |
|---|---|---|
| `/root/pre-removal/` | dump of the account schemas before the 2026-10-01 erase, numbers under the **old** keys | once the launch has settled: it can no longer be read after the key rotation without the old store, and it holds real data |
| `/root/pre-launch-clean/` | dump taken by 3b | after the first week without a problem |
| `/root/pre-launch-reset/` | dump taken by 3f, before everything was deleted | after the first week without a problem |
| `/opt/ny/secrets/*.before-*` | the pre-launch `SMS_BYPASS` and driver-codes files | now: they list numbers that no longer exist |
| `/opt/ny/local-stack.prev` | the one-level rollback of the last release | never by hand: the next release replaces it |
| `ny-passetto-db`, `/root/key-rotation.*` | the old key store and the rotation's work folders | **already removed**, 2026-10-15 (`key-rotation/cleanup.sh`) |
| Drive `movin-backups-old` | backups from before the Drive client changed, browser-download only | the owner's decision, in the browser |

### 3d. A fresh backup, and proof it can be restored

    sudo systemctl start movin-backup.service    # waits until it is done; it is a oneshot
    sudo journalctl -u movin-backup.service -n 20 --no-pager
    sudo ./restore.sh rehearse offsite:latest

**Through the unit, not `sudo ./backup.sh`**: the off-site destination (`RCLONE_REMOTE`) is set in the unit, so a backup started by hand stays on the server only and says `BAD RCLONE_REMOTE is not set` (seen on 2026-12-07: the backup `launch-cleanup.sh --apply` takes itself is local for the same reason; it is still the way back, kept in `/var/backups/movin`). The last command is 3a without the hook. It must end *rehearsal passed*, with every table's rows exact and the sample of phone numbers decrypted. A backup nobody has restored is a hope.

### 3e. The gate

    sudo ./launch-gate.sh

It is read-only and ends **NO FAIL** or the list of what blocks the launch: a container down, a health check, Chargily on test, a bypass open, the fleet still there, a wallet that disagrees with its ledger, a backup older than 26 hours, a key that no longer opens the numbers, a certificate near its end, the disk. A **WARN** is read and decided on; a **FAIL** is not launched over. Run it again in the morning.

### 3f. The launch reset: everything before launch deleted (the owner, 2026-12-07)

3b erases test accounts and keeps the history; the console then counted from launch day, and still listed the erased accounts as « supprimé » and every old report, sanction, message, proposed place and wallet line. The owner wanted it all at zero, so that everything in the console from launch on is real: `stack/launch-reset.sh` **deletes** every ride, search, rating, report, sanction, message, proposed place and wallet movement, and every account that is not on a keep list, the erased ones included.

**Who stays** is a list of numbers in `/opt/ny/secrets/launch-keep.numbers`, one per line (`+213 05XXXXXXXX`, `+222 2XXXXXXX`; `#` comments), written by the owner on the server and **never in git** (this repository is public). A kept number keeps its driver and its passenger account; followed by `passenger` or `driver` (`+213 05XXXXXXXX passenger`), it keeps only that one and the other goes (added the same evening: the owner's own number stays a passenger, its driver application went). The console's history of driver decisions (Validation, « Décisions ») goes too, kept drivers' included; their approval is on the driver's own record and stays. A kept account keeps its papers, approval, sessions, saved places and its wallet **balance** (one « opening balance » line; a welcome gift's row stays, for `take-back.sql`). The six store-review numbers are kept always, whatever the file says. Prices, merchants, maps, settings, message templates, the console's users and `admin_audit` are not touched.

    sudo nano /opt/ny/secrets/launch-keep.numbers && sudo chmod 600 /opt/ny/secrets/launch-keep.numbers
    sudo REHEARSE_HOOK='./launch-reset.sh --rehearsal "$R_PG" --apply' ./restore.sh rehearse offsite:latest
    sudo ./launch-reset.sh                               # the whole reset, rolled back: lists and counts
    sudo ./launch-reset.sh --apply 2>&1 | tee ~/launch-reset.log

The dry run does the real deletes in one transaction and rolls them back, so its table of « before / after » is exactly what `--apply` does. It refuses, changing nothing, on a keep list with a line that is not a number or a number that matches no account (a typo would delete the person meant), on an account made after the list was read (`NEW_SINCE`; `--include-new` once looked at), on a ride in progress or an open deletion request, and, inside the transaction, if a review or kept account would be lost, an unlisted one would remain, or a wallet would no longer equal its ledger. `--apply` takes an off-site backup (`movin-backup.service`) and a dump into `/root/pre-launch-reset/` first, asks you to type `delete everything before launch`, then drops the old rides' Redis keys and those of deleted people, and removes the paper folders of deleted drivers and every profile photograph that is not a kept person's. The way back is the backup: `restore.sh live`. Tested in `tests/launch-reset.test.js` (PGlite, mutation-checked).

Afterwards: `sudo ./launch-gate.sh`, the console (every count at zero, the lists only the kept people), and one sign-in with a kept account and one with a review account.

## 4. Launch day

- The apps go live; the owner and the boss do that in App Store Connect and the Play Console.
- **Nothing is released to the server** unless a user-facing fault needs it, and then one change, with the owner's OK, a dry run, and the [release runbook](release.md).
- **Watch**, in this order: the console's **Serveur** and **Courses**, **Validation**, **Signalements**; the first rides end to end.
- What a problem looks like, and what it usually is:

| You see | Usually |
|---|---|
| a passenger finds no car, no error | no driver is online, or his position is stale: dispatch ignores old positions. Nobody to fix; ask a driver to go online |
| an offer is made and never answered | the driver's app is in the background without the location permission, or he has no credit for the day |
| « compte bloqué » on a driver's phone | the profile is cached: drop `driver-offer:CachedQueries:DriverInformation:DriverId-…` in Redis (the backend clears it before it writes the row, so a read in between can re-cache the old state) |
| sign-in codes not arriving in Mauritania | the SMS budget or the gateway: `gateway` in the guard's `/healthz` says which; Algeria has no SMS by design (WhatsApp, or an SMS the person sends) |
| a top-up paid and not credited | the gateway's webhook: read `docker logs ny-maps-shim` and the top-up row's `status`; never credit by hand without the ledger entry |

- If a release made it worse: [rollback](rollback.md). A rollback does not undo SQL.

## 5. The first week

**Every morning, ten minutes:**

1. The console's **Serveur** and **Courses**: is everything up, and did people ride last night?
2. `sudo ./launch-gate.sh` on the server (since 2026-12-30 it also refuses without the engine's firewall), and `Backend/dev/local-stack/ops/deploy.sh status` from the laptop.
3. The console, in this order: **Validation** (drivers waiting: the answer a driver is owed is a decision, not a queue), **Suppressions** (an account-deletion request is a 30-day promise: do it, then the two backend steps on that page), **Signalements** (a passenger's report about a driver, possibly one still on the road), **Notes** (low ratings with a comment), **Annulations**, **Porte-monnaie** (negative balances, a top-up that did not arrive).
4. Write down every complaint with the time, the country and the phone model: the fixes are chosen from this list, not from the loudest message.

**Once, on the third day:** `./restore.sh rehearse offsite:latest` again (the backups now contain real people).

**Fixes:** batch them. Config, SQL and shims first; each release alone, with its dry run and its proof from outside. An app fix is a store build and a review, so it waits for a batch worth a build, unless it blocks a ride.

**On the seventh day:** remove `/root/pre-launch-clean/` if nothing sent anyone back to it, and write what the week taught into [gotchas](../gotchas.md).

## What is not in this runbook

- Store accounts, listings and screenshots: the app repository's `docs/store-readiness.md` and `docs/store-listing.md`.
- The Moorsyl sender and template for « Mova » (the sign-in keyword is `MOVA` now, `MOVIN` still read): [the rename note](../gotchas.md#the-product-is-called-mova-2026-10-18--what-moved-here-and-what-did-not).
- Anything about the Beckn gateway or the registry: they have not changed since the pilot.
