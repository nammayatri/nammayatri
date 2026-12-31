'use strict';
// db/whatsapp-provider.sql, in a real Postgres (PGlite). 2026-12-30.
//
// The engine must have no WhatsApp provider of its own, on the live server and
// on a database rebuilt from upstream's files. So: the file empties every
// merchant's list and touches nothing else, a second run changes nothing, and
// setup.sh runs it at the one moment that works -- after the migrations that
// write the list, before the Redis copies are dropped.
const assert = require('assert');
const fs = require('fs');
const path = require('path');

const STACK = path.join(__dirname, '..', 'stack');
// `\set` is psql's, not SQL.
const SQL = fs.readFileSync(path.join(STACK, 'db', 'whatsapp-provider.sql'), 'utf8').replace(/^\\set .*$/m, '');
const SETUP = fs.readFileSync(path.join(STACK, 'setup.sh'), 'utf8');

(async () => {
  const { PGlite } = await import('@electric-sql/pglite');
  const db = new PGlite();
  let n = 0;
  const check = (what, ok) => { assert.ok(ok, what); n += 1; console.log(`  ok  ${what}`); };

  // As upstream's two migrations leave it.
  for (const s of ['atlas_app', 'atlas_driver_offer_bpp']) {
    await db.exec(`
      CREATE SCHEMA ${s};
      CREATE TABLE ${s}.merchant_service_usage_config (
        merchant_id text PRIMARY KEY, get_routes text NOT NULL,
        sms_providers_priority_list text[] NOT NULL,
        whatsapp_providers_priority_list text[] NOT NULL);
      INSERT INTO ${s}.merchant_service_usage_config VALUES
        ('m1', 'Google', '{MyValueFirst}', '{"ProviderA"}'), ('m2', 'OSRM', '{MyValueFirst}', '{"ProviderA"}');`);
  }
  const rows = async () => (await db.query(`
    SELECT 'r' AS side, *, xmin::text AS written FROM atlas_app.merchant_service_usage_config
    UNION ALL SELECT 'd', *, xmin::text FROM atlas_driver_offer_bpp.merchant_service_usage_config
    ORDER BY 1, 2`)).rows;

  await db.exec(SQL);
  const first = await rows();
  check('every merchant of both sides: an empty list',
    first.length === 4 && first.every((r) => Array.isArray(r.whatsapp_providers_priority_list)
      && r.whatsapp_providers_priority_list.length === 0));
  check('the other choices of the row are untouched',
    first.every((r) => r.sms_providers_priority_list[0] === 'MyValueFirst'
      && r.get_routes === (r.merchant_id === 'm1' ? 'Google' : 'OSRM')));

  await db.exec(SQL);
  assert.deepStrictEqual(await rows(), first);
  check('a second run writes no row', true);

  const body = SETUP.slice(SETUP.indexOf('\nseed_maps() {'), SETUP.indexOf('\nplace_drivers_in_algiers() {'));
  const applied = body.indexOf('$PG -q -v ON_ERROR_STOP=1 -f /tmp/whatsapp-provider.sql');
  check('setup.sh applies it, before the Redis copies are dropped',
    applied > 0 && applied < body.indexOf('redis-cli FLUSHALL'));

  console.log(`whatsapp-provider: ${n} checks passed`);
})().catch((e) => { console.error(e); process.exit(1); });
