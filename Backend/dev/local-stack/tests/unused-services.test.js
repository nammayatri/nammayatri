'use strict';
// db/unused-services.sql, in a real Postgres (PGlite). 2026-12-30.
// The three outside services' rows go, on both sides and for every merchant;
// what Mova uses stays; a second run writes nothing; setup.sh applies it at the
// moment that works.
//   node tests/unused-services.test.js
const assert = require('assert');
const fs = require('fs');
const path = require('path');
const fakes = require('./lib/fakes');

const STACK = path.join(__dirname, '..', 'stack');
const SQL = fs.readFileSync(path.join(STACK, 'db', 'unused-services.sql'), 'utf8').replace(/^\\set .*$/m, '');
const SETUP = fs.readFileSync(path.join(STACK, 'setup.sh'), 'utf8');

(async () => {
  const { PGlite } = await import('@electric-sql/pglite');
  const db = new PGlite();
  const t = fakes.checker();
  for (const s of ['atlas_app', 'atlas_driver_offer_bpp']) {
    await db.exec(`
      CREATE SCHEMA ${s};
      CREATE TABLE ${s}.merchant_service_config (merchant_id char(36), service_name varchar(30), config_json json);
      CREATE TABLE ${s}.merchant_service_usage_config (merchant_id char(36), sms_providers_priority_list text[]);
      INSERT INTO ${s}.merchant_service_config SELECT m, v, '{}' FROM unnest(ARRAY['m1','m2']) m,
        unnest(ARRAY['Maps_Google','Maps_OSRM','Maps_MMI','Sms_MyValueFirst','Sms_ExotelSms','Whatsapp_GupShup']) v;
      INSERT INTO ${s}.merchant_service_usage_config VALUES ('m1','{MyValueFirst,ExotelSms}'), ('m2','{MyValueFirst}');`);
  }
  await db.exec(`CREATE SCHEMA atlas_registry; CREATE TABLE atlas_registry.subscriber (subscriber_id varchar(255), subscriber_url varchar(255));
    INSERT INTO atlas_registry.subscriber VALUES ('NSDL.BG.1','https://gateway-1.example/v1'), ('JUSPAY.BG.1','http://localhost:8015/v1'), ('MOVIN.DZ.PROVIDER','http://localhost:8016/x');`);
  const all = async () => {
    const out = {};
    for (const s of ['atlas_app', 'atlas_driver_offer_bpp']) {
      out[s] = (await db.query(`SELECT trim(merchant_id) m, service_name v, xmin::text x FROM ${s}.merchant_service_config ORDER BY 1, 2`)).rows;
      out[`${s}.sms`] = (await db.query(`SELECT sms_providers_priority_list l, xmin::text x FROM ${s}.merchant_service_usage_config ORDER BY merchant_id`)).rows;
    }
    out.registry = (await db.query('SELECT subscriber_id s, xmin::text x FROM atlas_registry.subscriber ORDER BY 1')).rows;
    return out;
  };

  await db.exec(SQL);
  const first = await all();
  for (const s of ['atlas_app', 'atlas_driver_offer_bpp']) {
    for (const m of ['m1', 'm2']) {
      t.ok(first[s].filter((r) => r.m === m).map((r) => r.v).join() === 'Maps_Google,Maps_OSRM,Sms_MyValueFirst', `${s} ${m}: our three rows, and only those`);
    }
    t.ok(first[`${s}.sms`].every((r) => r.l.join() === 'MyValueFirst'), `${s}: one SMS provider, ours`);
  }
  t.ok(first.registry.map((r) => r.s).join() === 'JUSPAY.BG.1,MOVIN.DZ.PROVIDER', 'the registry keeps our own entries');
  await db.exec(SQL);
  assert.deepStrictEqual(await all(), first);
  t.ok(true, 'a second run writes no row');

  const body = SETUP.slice(SETUP.indexOf('\nseed_maps() {'), SETUP.indexOf('\nplace_drivers_in_algiers() {'));
  const at = body.indexOf('$PG -q -v ON_ERROR_STOP=1 -f /tmp/unused-services.sql');
  t.ok(at > 0 && at < body.indexOf('redis-cli FLUSHALL'), 'setup.sh applies it, before the Redis copies are dropped');
  t.finish();
})().catch((e) => { console.error(e); process.exit(1); });
