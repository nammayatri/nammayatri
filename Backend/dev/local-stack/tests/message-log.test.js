'use strict';
// The engine's log of Beckn messages, kept for a set number of days
// (maps-shim/message-log.js). Its SQL runs for real, in PGlite.
//
//   cd Backend/dev/local-stack/tests && npm ci && node message-log.test.js
const path = require('path');
const { open } = require('./lib/db');
const fakes = require('./lib/fakes');
const log = require(path.join(__dirname, '..', 'stack', 'maps-shim', 'message-log.js'));

const SIDES = ['atlas_app', 'atlas_driver_offer_bpp'];

(async () => {
  const t = fakes.checker();
  const db = await open();
  // As the engine's own migrations make them.
  for (const s of SIDES) {
    await db.exec(`CREATE TABLE ${s}.beckn_request (id character(36) PRIMARY KEY, beckn_request text NOT NULL,
      signature_header text NOT NULL, time_stamp timestamptz NOT NULL DEFAULT now())`);
  }
  const add = (side, n, age) => db.sql(
    `INSERT INTO ${side}.beckn_request SELECT gen_random_uuid()::text, '{}', 's', now() - $1::interval FROM generate_series(1, ${n})`, [age]);
  const left = async (side) => Number((await db.sql(`SELECT count(*) AS n FROM ${side}.beckn_request`))[0].n);

  t.section('1. what is older than the limit goes, on both sides, and nothing else');
  await add('atlas_app', 3, '31 days'); await add('atlas_app', 2, '29 days'); await add('atlas_app', 1, '0 days');
  await add('atlas_driver_offer_bpp', 4, '90 days'); await add('atlas_driver_offer_bpp', 5, '1 day');
  t.ok(await log.trim(db.pool, 30) === 7, 'seven old messages deleted');
  t.ok(await left('atlas_app') === 3 && await left('atlas_driver_offer_bpp') === 5, 'the recent ones stay');
  t.ok(await log.trim(db.pool, 30) === 0, 'a second pass finds nothing');

  t.section('2. more than one step');
  await add('atlas_app', log.STEP * 2 + 7, '40 days');
  t.ok(await log.trim(db.pool, 30) === log.STEP * 2 + 7, 'a long backlog goes in one pass, step by step');
  t.ok(await left('atlas_app') === 3, 'and the recent ones still stay');

  t.section('3. the setting');
  t.ok(log.days(undefined) === 30 && log.days('') === 30, 'nothing said: 30 days');
  t.ok(log.days('45') === 45 && log.days('7') === 7, 'a number of days is obeyed');
  t.ok(['3', '-1', 'abc', '10.5'].every((v) => log.days(v) === 30), 'a typing error gives 30, never less');
  await add('atlas_app', 2, '400 days');
  t.ok(await log.trim(db.pool, log.days('0')) === 0 && await left('atlas_app') === 5, '0 keeps everything');

  await db.close();
  t.finish();
})().catch((e) => { console.error(e); process.exit(2); });
