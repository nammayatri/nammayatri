'use strict';
// One average per driver, whoever writes it (stack/db/ratings-average.sql).
// The file runs for real, in PGlite, and the driver server's own writes are
// replayed after ours, in the order they come on the server.
//
//   cd Backend/dev/local-stack/tests && npm ci && node ratings-average.test.js
const fs = require('fs');
const path = require('path');
const { open } = require('./lib/db');
const fakes = require('./lib/fakes');

const FILE = path.join(__dirname, '..', 'stack', 'db', 'ratings-average.sql');
const SQL = fs.readFileSync(FILE, 'utf8').split('\n').filter((l) => !/^\s*\\/.test(l)).join('\n');

(async () => {
  const t = fakes.checker();
  const db = await open();
  await db.exec(`
    ALTER TABLE atlas_driver_offer_bpp.person ADD COLUMN rating double precision, ADD COLUMN first_name text;
    CREATE TABLE atlas_driver_offer_bpp.rating (id text PRIMARY KEY, ride_id text NOT NULL,
      rating_value bigint NOT NULL, driver_id character(36) NOT NULL);
    INSERT INTO atlas_driver_offer_bpp.person (id, merchant_id, first_name, rating) VALUES
      ('a', 'm', 'A', 3.67), ('b', 'm', 'B', 4.8), ('c', 'm', 'C', NULL);
    INSERT INTO atlas_driver_offer_bpp.rating VALUES ('r1', '1', 2, 'a'), ('r2', '2', 2, 'a'), ('r3', '3', 5, 'a');`);
  const stars = async (id) => (await db.sql('SELECT rating FROM atlas_driver_offer_bpp.person WHERE id = $1', [id]))[0].rating;
  const rate = (id, driver, value) => db.sql('INSERT INTO atlas_driver_offer_bpp.rating VALUES ($1, $1, $2, $3)', [id, value, driver]);

  t.section('1. installed, twice: the averages are right');
  await db.exec(SQL); await db.exec(SQL);
  t.ok(await stars('a') === 3, 'a wrong average is corrected (2, 2, 5 -> 3)');
  t.ok(await stars('b') === null && await stars('c') === null, 'no rating behind it: no stars');

  t.section('2. a rating given, changed, removed');
  await rate('r4', 'a', 5);
  t.ok(await stars('a') === 3.5, 'given: 3.5');
  await db.sql(`UPDATE atlas_driver_offer_bpp.rating SET rating_value = 4 WHERE id = 'r4'`);
  t.ok(await stars('a') === 3.25, 'changed: 3.25');
  await db.sql(`DELETE FROM atlas_driver_offer_bpp.rating WHERE id = 'r4'`);
  t.ok(await stars('a') === 3, 'removed: 3 again');

  t.section('3. the driver server writes its own, after ours');
  await rate('r5', 'b', 5); await rate('r6', 'b', 5); await rate('r7', 'b', 4);
  await db.sql(`UPDATE atlas_driver_offer_bpp.person SET rating = 4.666666666666667 WHERE id = 'b'`);
  t.ok(await stars('b') === 4.67, 'its unrounded average does not stay: 4.67', String(await stars('b')));
  await db.sql(`UPDATE atlas_driver_offer_bpp.person SET first_name = 'B2', rating = NULL WHERE id = 'b'`);
  t.ok(await stars('b') === 4.67, 'nor an older value put back by a save of the whole row');

  t.section('4. a write that does not name the column');
  await db.sql(`UPDATE atlas_driver_offer_bpp.person SET first_name = 'B3' WHERE id = 'b'`);
  const b = (await db.sql(`SELECT first_name, rating FROM atlas_driver_offer_bpp.person WHERE id = 'b'`))[0];
  t.ok(b.first_name === 'B3' && b.rating === 4.67, 'the name changes, the stars do not');

  t.section('5. the file, applied by a release, prints no name');
  t.ok(!/select[^;]*first_name[^;]*;/i.test(SQL), 'no driver named in the release log');

  await db.close();
  t.finish();
})().catch((e) => { console.error(e); process.exit(2); });
