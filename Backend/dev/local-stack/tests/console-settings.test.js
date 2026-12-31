'use strict';
// The console's Réglages, applied by maps-shim (2026-12-02): console-settings.js
// and settings.js, their SQL run for real (PGlite) against cut-down copies of
// the two upstream fare tables, and a fake Redis holding the fare caches.
//
//   cd Backend/dev/local-stack/tests && npm ci && node console-settings.test.js
//
// What must hold: a price changes in ONE country and ONE vehicle; a value that
// changed since the screen read it writes nothing (409); both fare caches are
// cleared and nothing else in Redis is; the supplement's bands change for every
// vehicle of one country; the driver's day follows movin.wallet_setting, and a
// row that makes no sense, or no table at all, leaves the environment's price.
const path = require('path');
const { Readable } = require('stream');
const { open } = require('./lib/db');
const fakes = require('./lib/fakes');

const MR = 'favorit0-0000-0000-0000-00000favorit';
const DZ = 'algeria0-0000-0000-0000-00000algeria';
const VARIANTS = ['HATCHBACK', 'SEDAN', 'SUV', 'AUTO_RICKSHAW'];
const SHIM = path.join(__dirname, '..', 'stack', 'maps-shim');

// The upstream columns console-settings.js touches, typed as on the live
// server (read 2026-12-02: merchant ids are character, the approach integer).
const FARE_TABLES = `
  CREATE TABLE atlas_driver_offer_bpp.fare_policy (
    id character(36) PRIMARY KEY DEFAULT gen_random_uuid()::text,
    merchant_id character(36) NOT NULL,
    vehicle_variant text NOT NULL,
    base_distance_fare double precision NOT NULL,
    per_extra_km_fare double precision NOT NULL,
    dead_km_fare integer NOT NULL,
    updated_at timestamptz NOT NULL DEFAULT now());
  CREATE TABLE atlas_driver_offer_bpp.restricted_extra_fare (
    id character(36) PRIMARY KEY,
    merchant_id character(36) NOT NULL,
    vehicle_variant text NOT NULL,
    min_trip_distance double precision NOT NULL,
    driver_max_extra_fare double precision NOT NULL);
`;
// The website's migration 024, as far as the shim reads it.
const WALLET_SETTING = `
  CREATE TABLE movin.wallet_setting (
    country text PRIMARY KEY CHECK (country IN ('MR', 'DZ')),
    day_price integer NOT NULL,
    min_topup integer NOT NULL,
    updated_by_email text,
    updated_at timestamptz NOT NULL DEFAULT now());
`;
// The website's migrations 001 and 024: where a change is recorded.
const HISTORY = `
  CREATE TABLE movin.setting_change (
    id bigserial PRIMARY KEY,
    country text NOT NULL CHECK (country IN ('MR', 'DZ')),
    section text NOT NULL CHECK (section IN ('tariff', 'bands', 'wallet')),
    item text, field text NOT NULL, before_value text NOT NULL, after_value text NOT NULL,
    user_id uuid, actor_email text NOT NULL, created_at timestamptz NOT NULL DEFAULT now());
  CREATE TABLE movin.admin_audit (
    id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    user_id uuid, actor_email text, action text NOT NULL, subject text, at timestamptz NOT NULL DEFAULT now());
`;
const BANDS = {
  MR: [[0, 25], [2000, 35], [4000, 45]],
  DZ: [[0, 85], [2000, 115], [4000, 150]],
};

(async () => {
  const t = fakes.checker();
  const db = await open();
  const redis = await fakes.redis();
  Object.assign(process.env, { REDIS_HOST: '127.0.0.1', REDIS_PORT: String(redis.port) });
  const cs = require(path.join(SHIM, 'console-settings.js'));
  const settings = require(path.join(SHIM, 'settings.js'));
  const wallet = require(path.join(SHIM, 'wallet.js'));
  const restricted = require(path.join(SHIM, 'restricted.js'));

  await db.exec(FARE_TABLES);
  const prices = { MR: [8, 12, 20], DZ: [25, 40, 65] };
  for (const [country, merchant] of [['MR', MR], ['DZ', DZ]]) {
    for (const v of VARIANTS) {
      const [base, km, approach] = prices[country];
      await db.sql(
        `INSERT INTO atlas_driver_offer_bpp.fare_policy (merchant_id, vehicle_variant, base_distance_fare, per_extra_km_fare, dead_km_fare)
         VALUES ($1, $2, $3, $4, $5)`, [merchant, v, base, km, approach]);
      for (const [from, cap] of BANDS[country]) {
        await db.sql(
          `INSERT INTO atlas_driver_offer_bpp.restricted_extra_fare VALUES (gen_random_uuid()::text, $1, $2, $3, $4)`,
          [merchant, v, from, cap]);
      }
    }
  }
  const fare = async (merchant, variant) => (await db.sql(
    `SELECT base_distance_fare AS b, per_extra_km_fare AS k, dead_km_fare AS a
       FROM atlas_driver_offer_bpp.fare_policy WHERE merchant_id = $1 AND vehicle_variant = $2`, [merchant, variant]))[0];
  const bandsOf = async (merchant) => (await db.sql(
    `SELECT vehicle_variant AS v, min_trip_distance AS f, driver_max_extra_fare AS c
       FROM atlas_driver_offer_bpp.restricted_extra_fare WHERE merchant_id = $1 ORDER BY 1, 2`, [merchant]));
  const caches = () => {
    redis.values.clear();
    redis.values.set('driver-offer:CachedQueries:FarePolicy:a', '1');
    redis.values.set('driver-offer:CachedQueries:FarePolicy:b', '1');
    redis.values.set('driver-offer:CachedQueries:RestrictExtraFee:c', '1');
    redis.values.set('app-backend:session:someone', 'keep me');
    redis.values.set('driver-offer:CachedQueries:DriverInformation:x', 'keep me too');
  };

  t.section('1. a price changes in one country, for one vehicle');
  caches();
  let r = await cs.act(db.pool, {
    action: 'tariff', country: 'DZ', variant: 'SEDAN',
    set: { base_fare: 30, per_km: 45, approach: 70 }, expect: { base_fare: 25, per_km: 40, approach: 65 },
  });
  t.ok(r.status === 200, 'applied (200)', JSON.stringify(r));
  const sedan = await fare(DZ, 'SEDAN');
  t.ok(sedan.b === 30 && sedan.k === 45 && sedan.a === 70, 'the Algerian car now 30 + 45/km, approach 70', JSON.stringify(sedan));
  t.ok(JSON.stringify(r.body.before) === JSON.stringify({ base_fare: 25, per_km: 40, approach: 65 }), 'the answer says what it was');
  const others = await Promise.all(['HATCHBACK', 'SUV', 'AUTO_RICKSHAW'].map((v) => fare(DZ, v)));
  t.ok(others.every((o) => o.k === 40), 'the other Algerian vehicles are untouched');
  const mr = await Promise.all(VARIANTS.map((v) => fare(MR, v)));
  t.ok(mr.every((o) => o.b === 8 && o.k === 12 && o.a === 20), 'Mauritania is untouched (never the other country)');
  t.ok(r.body.cleared === 3, 'both fare caches cleared (3 keys)', String(r.body.cleared));
  t.ok(redis.values.has('app-backend:session:someone') && redis.values.has('driver-offer:CachedQueries:DriverInformation:x'),
    'nothing else in Redis is touched (sessions, driver state)');

  t.section('2. a price that changed since the screen read it: 409, nothing written');
  caches();
  r = await cs.act(db.pool, {
    action: 'tariff', country: 'DZ', variant: 'SEDAN',
    set: { base_fare: 99, per_km: 99, approach: 99 }, expect: { base_fare: 25, per_km: 40, approach: 65 },
  });
  t.ok(r.status === 409 && r.body.current.per_km === 45, '409, with the price as it now is', JSON.stringify(r));
  t.ok((await fare(DZ, 'SEDAN')).k === 45, 'the price is still 45');
  t.ok(redis.values.size === 5, 'and no cache was cleared');

  t.section('3. values that cannot be a price are refused');
  const bad = [
    [{ base_fare: 30, per_km: 0, approach: 70 }, 'a km at 0'],
    [{ base_fare: -1, per_km: 45, approach: 70 }, 'a negative start'],
    [{ base_fare: 30, per_km: 45, approach: 70.5 }, 'an approach that is not whole (the column is integer)'],
    [{ base_fare: 30, per_km: '45', approach: 70 }, 'a number sent as text'],
    [{ base_fare: 30, per_km: 2e6, approach: 70 }, 'a km above any real price'],
  ];
  for (const [set, why] of bad) {
    r = await cs.act(db.pool, { action: 'tariff', country: 'DZ', variant: 'SEDAN', set, expect: { base_fare: 30, per_km: 45, approach: 70 } });
    t.ok(r.status === 400, `400: ${why}`, JSON.stringify(r));
  }
  r = await cs.act(db.pool, { action: 'tariff', country: 'FR', variant: 'SEDAN', set: { base_fare: 1, per_km: 1, approach: 1 }, expect: { base_fare: 30, per_km: 45, approach: 70 } });
  t.ok(r.status === 400, '400: a country that is neither');
  r = await cs.act(db.pool, { action: 'tariff', country: 'DZ', variant: 'TRUCK', set: { base_fare: 1, per_km: 1, approach: 1 }, expect: { base_fare: 30, per_km: 45, approach: 70 } });
  t.ok(r.status === 400, '400: a vehicle that is not one of the four');
  t.ok((await fare(DZ, 'SEDAN')).k === 45, 'and nothing changed');

  t.section('4. the supplement bands: every vehicle of one country');
  caches();
  const newBands = [{ from_metres: 0, cap: 90 }, { from_metres: 3000, cap: 130 }];
  const oldDz = BANDS.DZ.map(([from_metres, cap]) => ({ from_metres, cap }));
  r = await cs.act(db.pool, { action: 'bands', country: 'DZ', bands: newBands, expect: oldDz });
  t.ok(r.status === 200 && r.body.cleared === 3, 'applied, caches cleared', JSON.stringify(r));
  const dzBands = await bandsOf(DZ);
  t.ok(dzBands.length === 8 && VARIANTS.every((v) => dzBands.filter((b) => b.v === v).map((b) => `${b.f}:${b.c}`).join() === '0:90,3000:130'),
    'the 4 Algerian vehicles each have the 2 new bands');
  t.ok((await bandsOf(MR)).length === 12, 'Mauritania keeps its 3 bands x 4 vehicles');
  r = await cs.act(db.pool, { action: 'bands', country: 'DZ', bands: oldDz, expect: oldDz });
  t.ok(r.status === 409 && r.body.current.length === 2, 'stale bands: 409 with the current ones');
  for (const [bands, why] of [
    [[{ from_metres: 500, cap: 90 }], 'the first band not from 0 m'],
    [[{ from_metres: 0, cap: 90 }, { from_metres: 0, cap: 100 }], 'two bands from the same distance'],
    [[], 'no band at all'],
    [[{ from_metres: 0, cap: -5 }], 'a negative cap'],
  ]) {
    r = await cs.act(db.pool, { action: 'bands', country: 'DZ', bands, expect: newBands });
    t.ok(r.status === 400, `400: ${why}`);
  }
  t.ok((await bandsOf(DZ)).length === 8, 'and the bands are still the 2 new ones');

  t.section('5. Redis down: the price is written, and the answer says the cache was not cleared');
  caches();
  redis.down = true;
  r = await cs.act(db.pool, {
    action: 'tariff', country: 'MR', variant: 'HATCHBACK',
    set: { base_fare: 9, per_km: 13, approach: 20 }, expect: { base_fare: 8, per_km: 12, approach: 20 },
  });
  redis.down = false;
  t.ok(r.status === 200 && r.body.cleared === null && typeof r.body.cacheError === 'string', 'written; cleared: null and the reason', JSON.stringify(r));
  t.ok((await fare(MR, 'HATCHBACK')).k === 13, 'the price is in the table');

  t.section("6. the driver's day: the environment's price until a setting exists");
  settings.reset();
  let now = await settings.load(db.pool);
  t.ok(now.MR.price === 30 && now.DZ.price === 100 && now.DZ.source === 'default', 'no table yet: 30 MRU and 100 DA, the defaults');
  await db.exec(WALLET_SETTING);
  now = await settings.load(db.pool);
  t.ok(now.MR.price === 30 && now.MR.source === 'default', 'an empty table: still the defaults');
  await db.sql(`INSERT INTO movin.wallet_setting (country, day_price, min_topup) VALUES ('DZ', 150, 300)`);
  r = await cs.act(db.pool, { action: 'refresh' });
  t.ok(r.status === 200 && r.body.wallet.DZ.price === 150, 'refresh: Algeria now 150 DA a day', JSON.stringify(r.body));
  t.ok(wallet.COUNTRIES.DZ.price === 150 && wallet.COUNTRIES.DZ.minTopup === 300 && wallet.COUNTRIES.DZ.maxTopup === 15000,
    'the wallet charges and bounds top-ups with it (max = 100 days)');
  t.ok(wallet.COUNTRIES.MR.price === 30, 'Mauritania keeps its own price');

  // Dispatch reads the same number: a driver with 120 DA could start a day at 100, not at 150.
  await db.sql(`INSERT INTO atlas_driver_offer_bpp.person (id, merchant_id, role) VALUES ('dz-120', $1, 'DRIVER')`, [DZ]);
  await db.sql(`INSERT INTO movin.wallet (driver_id, balance) VALUES ('dz-120', 120)`);
  const ids = await restricted.refresh(db.pool, 'test');
  t.ok(ids.includes('dz-120'), 'dispatch skips a driver with 120 DA when a day costs 150');

  await db.sql(`UPDATE movin.wallet_setting SET min_topup = 100 WHERE country = 'DZ'`);
  now = await settings.load(db.pool);
  t.ok(now.DZ.price === 150, 'a setting whose smallest top-up is under one day is ignored, the last good price kept');
  await db.sql(`DELETE FROM movin.wallet_setting`);
  now = await settings.load(db.pool);
  t.ok(now.DZ.price === 100 && now.DZ.source === 'default', 'the row deleted: back to the default 100 DA');
  db.pool.failNext = 1;
  await db.sql(`INSERT INTO movin.wallet_setting (country, day_price, min_topup) VALUES ('DZ', 150, 300)`);
  now = await settings.load(db.pool);
  t.ok(now.DZ.price === 100, 'the database not answering: the last values stay');

  t.section('7. the route: callers from inside only');
  const request = (address, body, method = 'POST') => Object.assign(Readable.from([Buffer.from(JSON.stringify(body))]), { method, socket: { remoteAddress: address } });
  const call = (address, body, method) => new Promise((resolve) => {
    const res = fakes.res();
    const end = res.end;
    res.end = (x) => { end(x); resolve(res); };
    const { send } = require(path.join(SHIM, 'reply.js'));
    cs.handle(db.pool, request(address, body, method), res, send);
  });
  t.ok((await call('203.0.113.9', { action: 'refresh' })).status === 403, 'a public address: 403');
  t.ok((await call('127.0.0.1', { action: 'refresh' }, 'GET')).status === 405, 'GET: 405');
  t.ok((await call('::ffff:172.18.0.4', { action: 'refresh' })).status === 200, 'admin-api from the docker bridge: 200');
  t.ok((await call('127.0.0.1', { action: 'nonsense' })).status === 400, 'an unknown action: 400');

  t.section('8. the history goes with the price, in one transaction (2026-12-29)');
  const actor = { id: '11111111-1111-4111-8111-111111111111', email: 'admin@example.test' };
  const rows = () => db.sql('SELECT country, section, item, field, before_value, after_value, user_id, actor_email FROM movin.setting_change ORDER BY id');
  const trail = () => db.sql('SELECT user_id, actor_email, action, subject FROM movin.admin_audit ORDER BY id');
  const tariff = (perKm, wasKm, history) => cs.act(db.pool, {
    action: 'tariff', country: 'MR', variant: 'SUV', history,
    set: { base_fare: 8, per_km: perKm, approach: 20 }, expect: { base_fare: 8, per_km: wasKm, approach: 20 },
  });
  const change = (before, after) => ({ actor, changes: [{ field: 'per_km', before_value: before, after_value: after }] });
  await db.exec('DROP TABLE IF EXISTS movin.setting_change; DROP TABLE IF EXISTS movin.admin_audit CASCADE');
  r = await tariff(14, 12, change('12', '14')).catch((e) => ({ threw: e.message }));
  t.ok('threw' in r && (await fare(MR, 'SUV')).k === 12, 'the history cannot be written: the price does not change either', JSON.stringify(r));
  await db.exec(HISTORY);
  r = await tariff(14, 12, change('12', '14'));
  t.ok(r.status === 200 && r.body.recorded === true && (await fare(MR, 'SUV')).k === 14, 'price and history written, and it says so', JSON.stringify(r));
  t.ok(JSON.stringify(await rows()) === JSON.stringify([{ country: 'MR', section: 'tariff', item: 'SUV', field: 'per_km', before_value: '12', after_value: '14', user_id: actor.id, actor_email: actor.email }]),
    'one history row, as the console writes it');
  t.ok(JSON.stringify(await trail()) === JSON.stringify([{ user_id: actor.id, actor_email: actor.email, action: 'settings.tariff', subject: 'MR SUV.per_km 12 -> 14' }]),
    'one audit line');
  r = await tariff(99, 12, change('12', '99'));
  t.ok(r.status === 409 && (await rows()).length === 1, 'a refused change leaves no history');
  for (const [history, why] of [
    [{ changes: change('14', '15').changes }, 'nobody named'],
    [{ actor, changes: [] }, 'no change in it'],
    [{ actor, changes: [{ field: 'day_price', before_value: '14', after_value: '15' }] }, 'a field that is not of a tariff'],
  ]) {
    r = await tariff(15, 14, history);
    t.ok(r.status === 400 && (await fare(MR, 'SUV')).k === 14, `400, nothing written: ${why}`);
  }
  r = await tariff(15, 14, undefined);
  t.ok(r.status === 200 && r.body.recorded === false && (await rows()).length === 1, 'without a history (an older console): applied, and it says it recorded none');
  const mrBands = BANDS.MR.map(([from_metres, cap]) => ({ from_metres, cap }));
  r = await cs.act(db.pool, { action: 'bands', country: 'MR', bands: [{ from_metres: 0, cap: 30 }], expect: mrBands,
    history: { actor, changes: [{ field: 'bands', before_value: 'old', after_value: '0 m: 30' }] } });
  t.ok(r.status === 200 && r.body.recorded === true, 'the bands too');
  const last = (await rows()).pop();
  t.ok(last.section === 'bands' && last.item === null && last.after_value === '0 m: 30', 'with their own row', JSON.stringify(last));

  t.section('9. the RESP reader');
  t.ok(JSON.stringify(cs.parse(Buffer.from('*2\r\n$1\r\n0\r\n*1\r\n$3\r\nabc\r\n')).value) === '["0",["abc"]]', 'a SCAN reply');
  t.ok(cs.parse(Buffer.from('*2\r\n$1\r\n0\r\n*1\r\n$3\r\nab')) === null, 'an incomplete reply waits for more bytes');
  t.ok(cs.parse(Buffer.from(':4\r\n')).value === 4, 'an integer');

  redis.close(); await db.close();
  t.finish();
})().catch((e) => { console.error(e); process.exit(2); });
