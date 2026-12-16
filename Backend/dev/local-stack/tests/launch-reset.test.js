'use strict';
// stack/launch-reset.sh and launch-reset.sql, the real script and its SQL, run
// against a real Postgres (PGlite) through a stand-in `docker`
// (lib/fake-docker.js). 2026-12-07.
//
//   cd Backend/dev/local-stack/tests && npm ci && node launch-reset.test.js
//
// What must hold for a script that deletes everything before a launch:
//   * the store-review accounts stay, ALWAYS, whatever the keep list says, in
//     both stored forms of an Algerian number;
//   * a kept number keeps its driver and its passenger, and nothing else does --
//     not the same digits in the other country, not an erased « supprimé » row;
//     with `passenger` or `driver` after it, only that side stays;
//   * the ADMIN rows of the driver side are never touched;
//   * every pre-launch record goes, whoever it belongs to;
//   * a kept driver keeps his balance, as one opening line, with the ledger
//     still summing to it, and a welcome gift's own row survives for take-back;
//   * a dry run writes nothing; one failure inside the reset changes nothing;
//   * it refuses on a bad keep list, a typo, an unfinished ride, an open
//     deletion request, an account made after the list was read, or more
//     accounts than it was written for.
const fs = require('fs');
const os = require('os');
const path = require('path');
const { spawn } = require('child_process');
const { open } = require('./lib/db');
const fakes = require('./lib/fakes');
const fakeDocker = require('./lib/fake-docker');

const STACK = path.join(__dirname, '..', 'stack');
const SCRIPT = path.join(STACK, 'launch-reset.sh');

const run = (args, env) => new Promise((resolve) => {
  const p = spawn('bash', [SCRIPT, ...args], { env, stdio: ['ignore', 'pipe', 'pipe'] });
  let out = '';
  p.stdout.on('data', (d) => { out += d; });
  p.stderr.on('data', (d) => { out += d; });
  p.on('close', (code) => resolve({ code, out: out.replace(/\x1b\[[0-9;]*m/g, '') }));
});

// The tables the reset touches that the shared test schema does not have:
// cut down to the columns the SQL names, with the real foreign keys, so the
// order of the deletes is tested and not assumed.
const SCHEMA = `
  ALTER TABLE atlas_driver_offer_bpp.person ADD COLUMN mobile_country_code text, ADD COLUMN first_name text,
    ADD COLUMN created_at timestamptz NOT NULL DEFAULT '2026-11-01';
  ALTER TABLE atlas_app.person ADD COLUMN mobile_country_code text, ADD COLUMN first_name text,
    ADD COLUMN role text NOT NULL DEFAULT 'USER', ADD COLUMN mobile_number_hash bytea,
    ADD COLUMN created_at timestamptz NOT NULL DEFAULT '2026-11-01';
  ALTER TABLE atlas_driver_offer_bpp.driver_information ADD FOREIGN KEY (driver_id) REFERENCES atlas_driver_offer_bpp.person (id);

  CREATE TABLE atlas_app.registration_token (id text PRIMARY KEY, token text, entity_id text);
  CREATE TABLE atlas_app.saved_location (id text PRIMARY KEY, rider_id text REFERENCES atlas_app.person (id));
  CREATE TABLE atlas_app.person_flow_status (person_id text PRIMARY KEY REFERENCES atlas_app.person (id), flow_status json, updated_at timestamptz);
  CREATE TABLE atlas_app.search_request_location (id text PRIMARY KEY);
  CREATE TABLE atlas_app.search_request (id text PRIMARY KEY, from_location_id text REFERENCES atlas_app.search_request_location (id));
  CREATE TABLE atlas_app.estimate (id text PRIMARY KEY, request_id text REFERENCES atlas_app.search_request (id));
  CREATE TABLE atlas_app.estimate_breakup (id text PRIMARY KEY, estimate_id text REFERENCES atlas_app.estimate (id));
  CREATE TABLE atlas_app.driver_offer (id text PRIMARY KEY, estimate_id text REFERENCES atlas_app.estimate (id));
  CREATE TABLE atlas_app.quote (id text PRIMARY KEY, driver_offer_id text REFERENCES atlas_app.driver_offer (id));
  CREATE TABLE atlas_app.booking_location (id text PRIMARY KEY);
  ALTER TABLE atlas_app.booking ADD COLUMN quote_id text REFERENCES atlas_app.quote (id),
    ADD COLUMN from_location_id text REFERENCES atlas_app.booking_location (id);
  ALTER TABLE atlas_app.ride ADD FOREIGN KEY (booking_id) REFERENCES atlas_app.booking (id);
  CREATE TABLE atlas_app.booking_cancellation_reason (booking_id text REFERENCES atlas_app.booking (id));
  CREATE TABLE atlas_app.fare_breakup (id text PRIMARY KEY, booking_id text REFERENCES atlas_app.booking (id));
  CREATE TABLE atlas_app.call_status (id text PRIMARY KEY, ride_id text REFERENCES atlas_app.ride (id));
  CREATE TABLE atlas_app.on_search_event (id text);
  CREATE TABLE atlas_app.beckn_request (id text);

  CREATE TABLE atlas_driver_offer_bpp.registration_token (id text PRIMARY KEY, token text, entity_id text);
  CREATE TABLE atlas_driver_offer_bpp.driver_stats (driver_id text PRIMARY KEY REFERENCES atlas_driver_offer_bpp.person (id));
  CREATE TABLE atlas_driver_offer_bpp.driver_location (driver_id text PRIMARY KEY REFERENCES atlas_driver_offer_bpp.person (id));
  CREATE TABLE atlas_driver_offer_bpp.vehicle (driver_id text PRIMARY KEY REFERENCES atlas_driver_offer_bpp.person (id));
  CREATE TABLE atlas_driver_offer_bpp.driver_license (id text PRIMARY KEY, driver_id text REFERENCES atlas_driver_offer_bpp.person (id));
  CREATE TABLE atlas_driver_offer_bpp.image (id text PRIMARY KEY, person_id text REFERENCES atlas_driver_offer_bpp.person (id));
  CREATE TABLE atlas_driver_offer_bpp.driver_rc_association (id text PRIMARY KEY, driver_id text REFERENCES atlas_driver_offer_bpp.person (id));
  CREATE TABLE atlas_driver_offer_bpp.idfy_verification (id text PRIMARY KEY, driver_id text REFERENCES atlas_driver_offer_bpp.person (id));
  CREATE TABLE atlas_driver_offer_bpp.driver_flow_status (person_id text PRIMARY KEY REFERENCES atlas_driver_offer_bpp.person (id), flow_status json, updated_at timestamptz);
  CREATE TABLE atlas_driver_offer_bpp.search_request_location (id text PRIMARY KEY);
  CREATE TABLE atlas_driver_offer_bpp.search_request (id text PRIMARY KEY, from_location_id text REFERENCES atlas_driver_offer_bpp.search_request_location (id));
  CREATE TABLE atlas_driver_offer_bpp.search_request_for_driver (id text PRIMARY KEY,
    search_request_id text REFERENCES atlas_driver_offer_bpp.search_request (id), driver_id text REFERENCES atlas_driver_offer_bpp.person (id));
  CREATE TABLE atlas_driver_offer_bpp.fare_parameters (id text PRIMARY KEY);
  CREATE TABLE atlas_driver_offer_bpp.driver_quote (id text PRIMARY KEY, driver_id text REFERENCES atlas_driver_offer_bpp.person (id),
    search_request_id text REFERENCES atlas_driver_offer_bpp.search_request (id),
    search_request_for_driver_id text REFERENCES atlas_driver_offer_bpp.search_request_for_driver (id),
    fare_parameters_id text REFERENCES atlas_driver_offer_bpp.fare_parameters (id));
  CREATE TABLE atlas_driver_offer_bpp.rider_details (id text PRIMARY KEY);
  CREATE TABLE atlas_driver_offer_bpp.booking_location (id text PRIMARY KEY);
  CREATE TABLE atlas_driver_offer_bpp.booking (id text PRIMARY KEY, rider_id text REFERENCES atlas_driver_offer_bpp.rider_details (id),
    from_location_id text REFERENCES atlas_driver_offer_bpp.booking_location (id),
    fare_parameters_id text REFERENCES atlas_driver_offer_bpp.fare_parameters (id));
  ALTER TABLE atlas_driver_offer_bpp.ride ADD COLUMN booking_id text REFERENCES atlas_driver_offer_bpp.booking (id);
  CREATE TABLE atlas_driver_offer_bpp.ride_details (id text PRIMARY KEY);
  CREATE TABLE atlas_driver_offer_bpp.booking_cancellation_reason (booking_id text REFERENCES atlas_driver_offer_bpp.booking (id),
    ride_id text REFERENCES atlas_driver_offer_bpp.ride (id), driver_id text REFERENCES atlas_driver_offer_bpp.person (id));
  CREATE TABLE atlas_driver_offer_bpp.call_status (id text PRIMARY KEY, ride_id text REFERENCES atlas_driver_offer_bpp.ride (id));
  CREATE TABLE atlas_driver_offer_bpp.rating (id text PRIMARY KEY, driver_id text);
  CREATE TABLE atlas_driver_offer_bpp.business_event (id text);
  CREATE TABLE atlas_driver_offer_bpp.beckn_request (id text);
  CREATE TABLE atlas_driver_offer_bpp.allocator_job (id text);
  CREATE TABLE atlas_driver_offer_bpp.message (id text PRIMARY KEY);
  CREATE TABLE atlas_driver_offer_bpp.message_translation (message_id text REFERENCES atlas_driver_offer_bpp.message (id));
  CREATE TABLE atlas_driver_offer_bpp.message_report (message_id text REFERENCES atlas_driver_offer_bpp.message (id),
    driver_id text REFERENCES atlas_driver_offer_bpp.person (id));

  CREATE TABLE movin.welcome_credit (driver_id text PRIMARY KEY, entry_id bigint);
  CREATE TABLE movin.driver_document (driver_id text, stored_path text);
  CREATE TABLE movin.driver_validation (id bigserial PRIMARY KEY, driver_id text);
  CREATE TABLE movin.driver_declaration (driver_id text PRIMARY KEY);
  CREATE TABLE movin.driver_declaration_correction (driver_id text PRIMARY KEY);
  CREATE TABLE movin.ride_report (id bigserial PRIMARY KEY);
  CREATE TABLE movin.driver_sanction (id bigserial PRIMARY KEY, driver_id text, report_id bigint REFERENCES movin.ride_report (id) ON DELETE SET NULL);
  CREATE TABLE movin.driver_rider_rating (ride_id text);
  CREATE TABLE movin.suggested_place_decision (id bigserial PRIMARY KEY);
  CREATE TABLE movin.message_send (message_id text);
  CREATE TABLE movin.admin_audit (actor_email text, action text);
`;

(async () => {
  const t = fakes.checker();
  const db = await open();
  await db.exec(SCHEMA);
  const MR = 'favorit0-0000-0000-0000-00000favorit';
  const DZ = 'algeria0-0000-0000-0000-00000algeria';
  const driver = (id, cc, num, name, m = MR, role = 'DRIVER') => db.sql(
    'INSERT INTO atlas_driver_offer_bpp.person (id, merchant_id, role, unencrypted_mobile_number, mobile_country_code, first_name) VALUES ($1,$2,$3,$4,$5,$6)',
    [id, m, role, num, cc, name]);
  const rider = (id, cc, num, name) => db.sql(
    "INSERT INTO atlas_app.person (id, unencrypted_mobile_number, mobile_country_code, first_name, mobile_number_hash) VALUES ($1,$2,$3,$4,decode(md5($1),'hex'))",
    [id, num, cc, name]);

  // Kept by the list (one Algerian number stored without its trunk zero on one side).
  await driver('k-dz-d', '+213', '0563000001', 'Kept DZ driver', DZ);
  await rider('k-dz-r', '+213', '563000001', 'Kept DZ passenger, same number');
  await driver('k-mr-d', '+222', '28000001', 'Kept MR driver');
  await rider('k-mr-r', '+222', '36000001', 'Kept MR passenger');
  // The store-review accounts: never in the keep file, kept anyway.
  await driver('rv-d1', '+222', '22000702', 'Review driver');
  await rider('rv-r1', '+222', '22000701', 'Review passenger');
  await driver('rv-d2', '+213', '555000196', 'Review DZ driver', DZ);
  // One side only: « +213 0790000001 passenger » and « +222 33000001 driver ».
  await driver('p-only-d', '+213', '0790000001', 'His driver application', DZ);
  await rider('p-only-r', '+213', '0790000001', 'Kept as passenger only');
  await driver('d-only-d', '+222', '33000001', 'Kept as driver only');
  await rider('d-only-r', '+222', '33000001', 'His passenger account');
  await rider('rv-r2', '+213', '0555000197', 'Review DZ passenger');
  // Gone: real-looking people not on the list, the same digits in the other
  // country, erased rows, the 2022 sample drivers.
  await driver('g-live-d', '+213', '0611000001', 'Not on the list', DZ);
  await rider('g-live-r', '+222', '22334455', 'Not on the list either');
  await driver('g-other-cc', '+222', '0563000001', 'Kept digits, other country');
  await driver('g-erased-d', '+222', null, 'supprimé');
  await rider('g-erased-r', '+213', null, 'supprimé');
  await driver('g-seed', '+91', '9999999999', 'Sample 2022');
  // The platform's own row on the driver side: never considered.
  await driver('admin-1', null, null, 'Admin', MR, 'ADMIN');
  const KEPT_D = ['admin-1', 'd-only-d', 'k-dz-d', 'k-mr-d', 'rv-d1', 'rv-d2'];
  const KEPT_R = ['k-dz-r', 'k-mr-r', 'p-only-r', 'rv-r1', 'rv-r2'];

  const history = async () => {
    await db.exec(`
      INSERT INTO atlas_app.search_request_location VALUES ('sl1');
      INSERT INTO atlas_app.search_request VALUES ('sr1','sl1');
      INSERT INTO atlas_app.estimate VALUES ('e1','sr1');
      INSERT INTO atlas_app.estimate_breakup VALUES ('eb1','e1');
      INSERT INTO atlas_app.driver_offer VALUES ('do1','e1');
      INSERT INTO atlas_app.quote VALUES ('q1','do1');
      INSERT INTO atlas_app.booking_location VALUES ('bl1');
      INSERT INTO atlas_app.booking VALUES ('b1','k-mr-r','q1','bl1'), ('b2','g-live-r','q1','bl1');
      INSERT INTO atlas_app.ride VALUES ('r1','b1','COMPLETED'), ('r2','b2','CANCELLED');
      INSERT INTO atlas_app.booking_cancellation_reason VALUES ('b2');
      INSERT INTO atlas_app.fare_breakup VALUES ('fb1','b1');
      INSERT INTO atlas_app.call_status VALUES ('c1','r1');
      INSERT INTO atlas_app.on_search_event VALUES ('o1');
      INSERT INTO atlas_app.beckn_request VALUES ('br1');
      INSERT INTO atlas_driver_offer_bpp.search_request_location VALUES ('dsl1');
      INSERT INTO atlas_driver_offer_bpp.search_request VALUES ('dsr1','dsl1');
      INSERT INTO atlas_driver_offer_bpp.search_request_for_driver VALUES ('f1','dsr1','k-dz-d'), ('f2','dsr1','g-live-d');
      INSERT INTO atlas_driver_offer_bpp.fare_parameters VALUES ('fp1');
      INSERT INTO atlas_driver_offer_bpp.driver_quote VALUES ('dq1','g-live-d','dsr1','f2','fp1');
      INSERT INTO atlas_driver_offer_bpp.rider_details VALUES ('rd1');
      INSERT INTO atlas_driver_offer_bpp.booking_location VALUES ('dbl1');
      INSERT INTO atlas_driver_offer_bpp.booking VALUES ('db1','rd1','dbl1','fp1');
      INSERT INTO atlas_driver_offer_bpp.ride (id, driver_id, status, booking_id) VALUES ('dr1','k-dz-d','COMPLETED','db1'), ('dr2','g-live-d','CANCELLED','db1');
      INSERT INTO atlas_driver_offer_bpp.ride_details VALUES ('dr1');
      INSERT INTO atlas_driver_offer_bpp.booking_cancellation_reason VALUES ('db1','dr2','g-live-d');
      INSERT INTO atlas_driver_offer_bpp.call_status VALUES ('dc1','dr1');
      INSERT INTO atlas_driver_offer_bpp.rating VALUES ('ra1','k-dz-d');
      INSERT INTO atlas_driver_offer_bpp.business_event VALUES ('be1');
      INSERT INTO atlas_driver_offer_bpp.beckn_request VALUES ('dbr1');
      INSERT INTO atlas_driver_offer_bpp.allocator_job VALUES ('aj1');
      INSERT INTO atlas_driver_offer_bpp.message VALUES ('m1');
      INSERT INTO atlas_driver_offer_bpp.message_translation VALUES ('m1');
      INSERT INTO atlas_driver_offer_bpp.message_report VALUES ('m1','k-dz-d'), ('m1','g-live-d');
      INSERT INTO movin.ride_report DEFAULT VALUES;
      INSERT INTO movin.driver_sanction (driver_id, report_id) SELECT 'k-dz-d', max(id) FROM movin.ride_report;
      INSERT INTO movin.driver_rider_rating VALUES ('r1');
      INSERT INTO movin.deletion_request (side, person_id, status) VALUES ('rider','g-erased-r','done');
      INSERT INTO movin.suggested_place (proposed_name, proposed_type, name, type, lat, lon, country, author_side, author_id)
        VALUES ('Boulangerie','shop','Boulangerie','shop',18.08,-15.95,'MR','rider','k-mr-r');
      INSERT INTO movin.suggested_place_decision DEFAULT VALUES;
      INSERT INTO movin.message_send VALUES ('m1');
    `);
    await db.sql("INSERT INTO movin.suggested_place_photo (suggested_place_id, n, content_type, bytes) SELECT max(id), 1, 'image/jpeg', decode('ffd8ff000000000000000000','hex') FROM movin.suggested_place");
  };
  await history();

  // What each person has, beyond the history.
  await db.exec(`
    INSERT INTO atlas_driver_offer_bpp.driver_information (driver_id) VALUES ('k-dz-d'),('rv-d1'),('g-live-d'),('g-erased-d');
    INSERT INTO atlas_driver_offer_bpp.driver_stats VALUES ('k-dz-d'),('g-live-d');
    INSERT INTO atlas_driver_offer_bpp.driver_location VALUES ('k-dz-d'),('g-live-d');
    INSERT INTO atlas_driver_offer_bpp.vehicle VALUES ('k-dz-d'),('g-live-d');
    INSERT INTO atlas_driver_offer_bpp.driver_license VALUES ('l1','g-live-d');
    INSERT INTO atlas_driver_offer_bpp.image VALUES ('i1','g-live-d');
    INSERT INTO atlas_driver_offer_bpp.driver_rc_association VALUES ('rc1','g-live-d');
    INSERT INTO atlas_driver_offer_bpp.idfy_verification VALUES ('iv1','g-live-d');
    INSERT INTO atlas_driver_offer_bpp.driver_flow_status VALUES ('k-dz-d','{"status":"GOT_SEARCH_REQUEST","requestId":"dsr1"}',now()), ('g-live-d','{"status":"IDLE"}',now());
    INSERT INTO atlas_driver_offer_bpp.registration_token VALUES ('t1','tok-k-dz-d','k-dz-d'), ('t2','tok-g-live-d','g-live-d'), ('t3','tok-admin','admin-1');
    INSERT INTO atlas_app.registration_token VALUES ('t4','tok-k-mr-r','k-mr-r'), ('t5','tok-g-live-r','g-live-r');
    INSERT INTO atlas_app.saved_location VALUES ('s1','k-mr-r'), ('s2','g-live-r');
    INSERT INTO atlas_app.person_flow_status VALUES ('k-mr-r','{"status":"PENDING_RATING","rideId":"r1"}',now()), ('g-live-r','{"status":"IDLE"}',now());
    INSERT INTO movin.driver_document VALUES ('k-dz-d','k-dz-d/licence.jpg'), ('g-live-d','g-live-d/licence.jpg');
    INSERT INTO movin.driver_validation (driver_id) VALUES ('k-dz-d'), ('g-live-d'), ('p-only-d');
    INSERT INTO movin.driver_declaration VALUES ('g-live-d');
    INSERT INTO movin.driver_declaration_correction VALUES ('g-live-d');
    INSERT INTO movin.admin_audit VALUES ('owner@movin', 'deletion.anonymise');
    -- Wallets. The kept DZ driver: 600 in, one day of 100 out = 500.
    INSERT INTO movin.wallet (driver_id, balance) VALUES ('k-dz-d', 500), ('rv-d2', 100), ('g-live-d', 300), ('g-erased-d', -90);
    INSERT INTO movin.wallet_entry (driver_id, kind, amount, topup_id) VALUES ('k-dz-d','topup',600,'tx1');
    INSERT INTO movin.wallet_entry (driver_id, kind, amount, ride_id) VALUES ('k-dz-d','day',-100,'dr1');
    INSERT INTO movin.wallet_topup (transaction_id, driver_id, amount, status) VALUES ('tx1','k-dz-d',600,'paid'), ('tx2','k-dz-d',200,'pending'), ('tx3','g-live-d',300,'paid');
    INSERT INTO movin.wallet_entry (driver_id, kind, amount) VALUES ('g-live-d','topup',300), ('g-erased-d','day',-90);
    -- The review driver's welcome gift (200) and one day worked (-100) = 100.
    INSERT INTO movin.wallet_entry (driver_id, kind, amount) VALUES ('rv-d2','gift',200), ('rv-d2','day',-100);
    INSERT INTO movin.welcome_credit (driver_id, entry_id) SELECT 'rv-d2', id FROM movin.wallet_entry WHERE driver_id = 'rv-d2' AND kind = 'gift';
  `);

  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'launch-reset-'));
  const keep = path.join(dir, 'keep.numbers');
  const KEEP = '# the owner\'s list\n+213 0563000001\n+222 28000001\n+222   36000001  # spaces are fine\n\n+213 0563000001\n'
    + '+213 0790000001 passenger  # his own number: not a driver\n+222 33000001   driver\n';
  fs.writeFileSync(keep, KEEP);
  const fd = await fakeDocker.start(db);
  const env = { ...process.env, PATH: `${fd.bin}:${process.env.PATH}`, KEEP_FILE: keep, NEW_SINCE: '2026-12-01 00:00:00+00', FAKE_DOCKER_PORT: '' };
  const q = (sql) => db.sql(sql);
  const ids = async (tbl, where = '') => (await q(`SELECT id::text AS id FROM ${tbl} ${where} ORDER BY id`)).map((r) => r.id).join();
  const n = async (tbl) => Number((await q(`SELECT count(*) AS c FROM ${tbl}`))[0].c);
  const snapshot = async () => JSON.stringify(await q(`SELECT
      (SELECT count(*) FROM atlas_driver_offer_bpp.person) a, (SELECT count(*) FROM atlas_app.person) b,
      (SELECT count(*) FROM atlas_app.ride) c, (SELECT count(*) FROM atlas_driver_offer_bpp.ride) d,
      (SELECT count(*) FROM movin.wallet_entry) e, (SELECT count(*) FROM movin.suggested_place) f,
      (SELECT string_agg(flow_status::text, ',') FROM atlas_app.person_flow_status) g`));

  try {
    t.section('1. a dry run shows who stays and who goes, and writes nothing');
    const before = await snapshot();
    let r = await run(['--rehearsal', 'fake-pg'], env);
    t.ok(r.code === 0, 'exit 0', r.out.slice(-600));
    const stays = (r.out.split('== who stays')[1] || '').split('== who goes')[0];
    for (const name of ['Kept DZ driver', 'Kept DZ passenger, same number', 'Kept MR driver', 'Kept MR passenger', 'Review driver', 'Review passenger', 'Review DZ driver', 'Review DZ passenger', 'Kept as passenger only', 'Kept as driver only']) {
      t.ok(stays.includes(name), `stays: ${name}`);
    }
    t.ok((stays.match(/STORE REVIEW/g) || []).length === 4, 'the four review accounts are marked as such');
    const goes = (r.out.split('== who goes')[1] || '').split('== the reset')[0];
    for (const name of ['Not on the list', 'Not on the list either', 'Kept digits, other country', 'Sample 2022', 'His driver application', 'His passenger account']) t.ok(goes.includes(name), `goes: ${name}`);
    t.ok(!/His (driver application|passenger account)/.test(stays), 'the side the list did not name is not in « who stays »', stays);
    t.ok(!/Kept|Review/.test(goes.replace('Kept digits, other country', '')), 'no kept or review account is in « who goes »', goes);
    t.ok(/1 driver\(s\) and 1 passenger\(s\)/.test(goes), 'the erased rows are counted');
    t.ok(/kept: 5 driver\(s\), 5 passenger\(s\), of which 4 store-review/.test(r.out), 'kept: 5 + 5, of which 4 review accounts', r.out.split('\n').filter((l) => /kept:/.test(l)).join());
    t.ok(/5 driver\(s\) and 3 passenger\(s\) would be deleted/.test(r.out), 'five drivers and three passengers would go', r.out.split('\n').filter((l) => /would be deleted/.test(l)).join());
    t.ok(/dry run: all of that was rolled back/.test(r.out), 'says it rolled back');
    t.ok((await snapshot()) === before, 'and nothing changed');

    t.section('2. it refuses, changing nothing');
    const refuse = async (label, args, envOver, rx) => {
      const rr = await run(args, { ...env, ...envOver });
      t.ok(rr.code === 1 && rx.test(rr.out), label, rr.out.slice(-300));
      t.ok((await snapshot()) === before, `${label}: nothing changed`);
    };
    await refuse('no keep file', ['--rehearsal', 'fake-pg', '--apply'], { KEEP_FILE: path.join(dir, 'nope') }, /keep list .* is missing/);
    fs.writeFileSync(path.join(dir, 'empty'), '# nothing\n\n');
    await refuse('a keep file with no number', ['--rehearsal', 'fake-pg', '--apply'], { KEEP_FILE: path.join(dir, 'empty') }, /has no number in it/);
    fs.writeFileSync(path.join(dir, 'bad'), '+213 0563000001\n+213 0563000001; DROP TABLE x\n');
    await refuse('a line that is not a number', ['--rehearsal', 'fake-pg', '--apply'], { KEEP_FILE: path.join(dir, 'bad') }, /not a Mauritanian .* or Algerian/);
    fs.writeFileSync(path.join(dir, 'typo'), '+213 0563000001\n+222 28000009\n');
    await refuse('a number that matches no account (a typo)', ['--rehearsal', 'fake-pg', '--apply'], { KEEP_FILE: path.join(dir, 'typo') }, /match no account.*\+222 28000009/s);
    fs.writeFileSync(path.join(dir, 'side'), '+213 0563000001\n+222 28000001 passenger\n');
    await refuse('a side that number does not have (a driver kept as « passenger »)', ['--rehearsal', 'fake-pg', '--apply'], { KEEP_FILE: path.join(dir, 'side') }, /match no account.*\+222 28000001 passenger/s);
    fs.writeFileSync(path.join(dir, 'word'), '+213 0563000001 chauffeur\n');
    await refuse('a word after the number that is not passenger or driver', ['--rehearsal', 'fake-pg', '--apply'], { KEEP_FILE: path.join(dir, 'word') }, /not a Mauritanian .* or Algerian/);
    await refuse('more drivers than it was written for', ['--rehearsal', 'fake-pg', '--apply'], { MAX_GONE_DRIVERS: '3' }, /5 drivers would go; at most 3/);
    await db.sql("UPDATE atlas_driver_offer_bpp.ride SET status = 'INPROGRESS' WHERE id = 'dr2'");
    await refuse('a ride in progress', ['--rehearsal', 'fake-pg', '--apply'], {}, /1 ride\(s\) are not finished/);
    await db.sql("UPDATE atlas_driver_offer_bpp.ride SET status = 'CANCELLED' WHERE id = 'dr2'");
    await db.sql("INSERT INTO movin.deletion_request (side, person_id, status) VALUES ('rider','g-live-r','open')");
    await refuse('an open deletion request', ['--rehearsal', 'fake-pg', '--apply'], {}, /1 deletion request\(s\) are still open/);
    await db.sql("DELETE FROM movin.deletion_request WHERE status = 'open'");
    await db.sql("INSERT INTO atlas_app.person (id, unencrypted_mobile_number, mobile_country_code, first_name, created_at) VALUES ('g-new','22445566','+222','Signed up tonight', now())");
    const before2 = await snapshot();
    let rr = await run(['--rehearsal', 'fake-pg', '--apply'], env);
    t.ok(rr.code === 1 && /NEW SINCE THE LIST: passenger ?\| ?\+222 ?\| ?22445566 ?\| ?Signed up tonight/.test(rr.out) && /--include-new/.test(rr.out), 'an account made after the list was read: stopped, naming it', rr.out.slice(-400));
    t.ok((await snapshot()) === before2, 'and nothing changed');
    rr = await run(['--rehearsal', 'fake-pg', '--include-new'], env);
    t.ok(rr.code === 0 && /4 passenger\(s\) would be deleted/.test(rr.out), 'with --include-new it goes on (dry run here)', rr.out.slice(-300));

    t.section('3. one failure inside the reset changes nothing');
    await db.exec("CREATE TABLE atlas_app.stranger (ride_id text REFERENCES atlas_app.ride (id)); INSERT INTO atlas_app.stranger VALUES ('r1');");
    const before3 = await snapshot();
    rr = await run(['--rehearsal', 'fake-pg', '--apply', '--include-new'], env);
    t.ok(rr.code === 1 && /the reset failed/.test(rr.out), 'a delete that fails stops it', rr.out.slice(-300));
    t.ok((await snapshot()) === before3, 'and the whole transaction is rolled back');
    await db.exec('DROP TABLE atlas_app.stranger');

    t.section('4. the rehearsal deletes everything before launch, and only that');
    r = await run(['--rehearsal', 'fake-pg', '--apply', '--include-new'], env);
    t.ok(r.code === 0, 'exit 0', r.out.slice(-600));
    t.ok((await ids('atlas_driver_offer_bpp.person')) === KEPT_D.join(), 'drivers left: the kept ones, the review ones and the admin row', await ids('atlas_driver_offer_bpp.person'));
    t.ok((await ids('atlas_app.person')) === KEPT_R.join(), 'passengers left: the kept ones and the review ones', await ids('atlas_app.person'));
    const HISTORY = ['atlas_app.ride', 'atlas_app.booking', 'atlas_app.booking_location', 'atlas_app.quote', 'atlas_app.driver_offer',
      'atlas_app.estimate', 'atlas_app.estimate_breakup', 'atlas_app.search_request', 'atlas_app.search_request_location',
      'atlas_app.booking_cancellation_reason', 'atlas_app.fare_breakup', 'atlas_app.call_status', 'atlas_app.on_search_event', 'atlas_app.beckn_request',
      'atlas_driver_offer_bpp.ride', 'atlas_driver_offer_bpp.ride_details', 'atlas_driver_offer_bpp.booking', 'atlas_driver_offer_bpp.booking_location',
      'atlas_driver_offer_bpp.rider_details', 'atlas_driver_offer_bpp.driver_quote', 'atlas_driver_offer_bpp.search_request_for_driver',
      'atlas_driver_offer_bpp.search_request', 'atlas_driver_offer_bpp.search_request_location', 'atlas_driver_offer_bpp.fare_parameters',
      'atlas_driver_offer_bpp.rating', 'atlas_driver_offer_bpp.business_event', 'atlas_driver_offer_bpp.beckn_request', 'atlas_driver_offer_bpp.allocator_job',
      'atlas_driver_offer_bpp.message', 'atlas_driver_offer_bpp.message_translation', 'atlas_driver_offer_bpp.message_report',
      'atlas_driver_offer_bpp.booking_cancellation_reason', 'atlas_driver_offer_bpp.call_status',
      'movin.ride_report', 'movin.driver_sanction', 'movin.driver_rider_rating', 'movin.deletion_request',
      'movin.suggested_place', 'movin.suggested_place_photo', 'movin.suggested_place_decision', 'movin.message_send'];
    const left = [];
    for (const tbl of HISTORY) if ((await n(tbl)) !== 0) left.push(tbl);
    t.ok(left.length === 0, `every pre-launch record is gone (${HISTORY.length} tables)`, left.join());
    t.ok((await q("SELECT 1 FROM atlas_app.person_flow_status WHERE flow_status::text <> '{\"status\":\"IDLE\"}' UNION ALL SELECT 1 FROM atlas_driver_offer_bpp.driver_flow_status WHERE flow_status::text <> '{\"status\":\"IDLE\"}'")).length === 0,
      'a kept person in the middle of something is back to IDLE');
    t.ok((await q('SELECT person_id FROM atlas_app.person_flow_status')).map((x) => x.person_id).join() === 'k-mr-r', 'only the kept passenger\'s state row is left');
    t.ok((await q('SELECT token FROM atlas_driver_offer_bpp.registration_token ORDER BY token')).map((x) => x.token).join() === 'tok-admin,tok-k-dz-d', 'sessions: the kept driver\'s and the admin\'s stay, the gone driver\'s go');
    t.ok((await q('SELECT token FROM atlas_app.registration_token')).map((x) => x.token).join() === 'tok-k-mr-r', 'the kept passenger stays signed in');
    t.ok((await q('SELECT rider_id FROM atlas_app.saved_location')).map((x) => x.rider_id).join() === 'k-mr-r', 'saved places: the kept passenger\'s stay');
    for (const tbl of ['driver_information', 'driver_stats', 'driver_location', 'vehicle']) {
      t.ok((await q(`SELECT driver_id FROM atlas_driver_offer_bpp.${tbl}`)).every((x) => KEPT_D.includes(x.driver_id)), `${tbl}: only kept drivers`);
    }
    for (const tbl of ['driver_license', 'image', 'driver_rc_association', 'idfy_verification']) t.ok((await n(`atlas_driver_offer_bpp.${tbl}`)) === 0, `${tbl}: the gone driver's rows are gone`);
    t.ok((await q('SELECT driver_id FROM movin.driver_document')).map((x) => x.driver_id).join() === 'k-dz-d', 'papers: the kept driver\'s stay, the gone driver\'s go');
    t.ok((await n('movin.driver_validation')) === 0, 'the console\'s history of decisions is gone, the kept drivers\' too');
    t.ok((await q("SELECT 1 FROM atlas_driver_offer_bpp.driver_information WHERE driver_id = 'k-dz-d'")).length === 1, 'and the kept driver\'s own record (his approval) stays');
    t.ok((await q("SELECT 1 FROM atlas_driver_offer_bpp.person WHERE id IN ('p-only-d', 'd-only-r') UNION ALL SELECT 1 FROM atlas_app.person WHERE id = 'd-only-r'")).length === 0, 'the side the list did not name is deleted');
    t.ok((await n('movin.driver_declaration')) === 0 && (await n('movin.driver_declaration_correction')) === 0, 'the gone driver\'s declaration and correction are gone');
    t.ok((await n('movin.admin_audit')) === 1, 'admin_audit is untouched');

    t.section('5. money: a kept driver keeps his balance, as one opening line');
    const wallets = await q('SELECT driver_id, balance FROM movin.wallet ORDER BY driver_id');
    t.ok(wallets.map((w) => `${w.driver_id}:${w.balance}`).join() === 'k-dz-d:500,rv-d2:100', 'wallets left: the kept driver (500) and the review driver (100)', JSON.stringify(wallets));
    const kd = await q("SELECT kind, amount, note FROM movin.wallet_entry WHERE driver_id = 'k-dz-d'");
    t.ok(kd.length === 1 && kd[0].kind === 'adjustment' && Number(kd[0].amount) === 500 && /opening balance/.test(kd[0].note), 'the kept driver: one opening line of 500', JSON.stringify(kd));
    const rv = await q("SELECT kind, amount FROM movin.wallet_entry WHERE driver_id = 'rv-d2' ORDER BY kind");
    t.ok(rv.map((e) => `${e.kind}:${e.amount}`).join() === 'adjustment:-100,gift:200', 'the review driver: his gift row stays (for take-back), plus an opening line of -100', JSON.stringify(rv));
    t.ok((await q('SELECT 1 FROM movin.welcome_credit w JOIN movin.wallet_entry e ON e.id = w.entry_id')).length === 1, 'the welcome credit still points at its ledger row');
    const drift = await q('SELECT w.driver_id FROM movin.wallet w WHERE w.balance <> (SELECT coalesce(sum(amount),0) FROM movin.wallet_entry e WHERE e.driver_id = w.driver_id)');
    t.ok(drift.length === 0, 'every balance is still the sum of its ledger');
    t.ok((await q('SELECT transaction_id FROM movin.wallet_topup')).map((x) => x.transaction_id).join() === 'tx1', 'top-ups: the kept driver\'s paid one stays; his unpaid one and the gone driver\'s go');

    t.section('6. run again: nothing more to delete, nothing lost');
    const after = await snapshot();
    r = await run(['--rehearsal', 'fake-pg', '--apply'], env);
    t.ok(r.code === 0 && /0 driver\(s\) and 0 passenger\(s\) would be deleted/.test(r.out), 'a second run deletes no one', r.out.slice(-300));
    t.ok((await snapshot()) === after, 'and changes nothing');
    t.ok((await q("SELECT count(*) AS c FROM movin.wallet_entry WHERE driver_id = 'k-dz-d'"))[0].c == 1, 'the opening line is not doubled');

    t.section('7. the live mode needs root, and the rehearsal hook exists');
    if (typeof process.getuid === 'function' && process.getuid() !== 0) {
      r = await run([], env);
      t.ok(r.code === 1 && /run it with sudo/.test(r.out), 'the live mode refuses without root');
    }
    t.ok(/REHEARSE_HOOK/.test(fs.readFileSync(path.join(STACK, 'restore.sh'), 'utf8')), 'restore.sh rehearse has the REHEARSE_HOOK');
    t.ok(!fs.readFileSync(path.join(STACK, 'launch-reset.sh'), 'utf8').match(/\b0(5|6|7)\d{8}\b/g)?.some((m) => !/^05550001(9[4-7])$/.test(m)),
      'the script names no phone number but the review ones (this repository is public)');
  } finally {
    await fd.stop();
    fs.rmSync(dir, { recursive: true, force: true });
  }
  await db.close();
  t.finish();
})().catch((e) => { console.error(e); process.exit(2); });
