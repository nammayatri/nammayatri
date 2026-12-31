'use strict';
// « Des passagers cherchent près de vous » and « Beaucoup de demandes à X »
// (maps-shim/demand-alerts.js, 2026-12-27). The driver query runs for real in
// PGlite; the country, the place name, the credit list, the clock and the
// phone are stubbed. Proves who is told (online and offline, within 5 km; the
// zone 3-20 km away), who never is (in a ride, blocked, not approved, other
// country, not seen for 14 days, no credit, no phone), and the limits (2 h,
// 3 a local day, one zone alert an hour).
//   node tests/demand-alerts.test.js
const fs = require('fs');
const path = require('path');
const { open } = require('./lib/db');

let failed = 0;
const ok = (cond, label, detail = '') => {
  console.log(`${cond ? '  ok  ' : '  BAD '} ${label}${detail ? '  -- ' + detail : ''}`);
  if (!cond) failed = 1;
};

const DZ = 'algeria0-0000-0000-0000-00000algeria';
const MR = 'favorit0-0000-0000-0000-00000favorit';
const KM = 0.009; // about one kilometre of latitude
const P = { lat: 36.72, lon: 3.18 }; // the passengers' corner (an invented point)

(async () => {
  const db = await open();
  await db.sql(`ALTER TABLE atlas_driver_offer_bpp.person ADD COLUMN device_token text`);
  await db.sql(`ALTER TABLE atlas_driver_offer_bpp.driver_information
    ADD COLUMN enabled boolean NOT NULL DEFAULT true,
    ADD COLUMN blocked boolean NOT NULL DEFAULT false,
    ADD COLUMN active boolean NOT NULL DEFAULT false`);
  await db.exec(fs.readFileSync(path.join(__dirname, '..', 'stack', 'db', 'driver-alert-prefs.sql'), 'utf8'));
  await db.sql(`CREATE TABLE atlas_driver_offer_bpp.driver_location (
    driver_id text PRIMARY KEY, lat float8 NOT NULL, lon float8 NOT NULL,
    updated_at timestamptz NOT NULL DEFAULT now())`);

  async function driver(id, km, extra = {}) {
    const d = { merchant: DZ, token: `tok-${id}`, active: false, onRide: false, enabled: true, blocked: false, days: 0, ...extra };
    await db.sql(`INSERT INTO atlas_driver_offer_bpp.person (id, merchant_id, device_token) VALUES ($1, $2, $3)`,
      [id, d.merchant, d.token]);
    await db.sql(`INSERT INTO atlas_driver_offer_bpp.driver_information (driver_id, on_ride, enabled, blocked, active)
      VALUES ($1, $2, $3, $4, $5)`, [id, d.onRide, d.enabled, d.blocked, d.active]);
    await db.sql(`INSERT INTO atlas_driver_offer_bpp.driver_location (driver_id, lat, lon, updated_at)
      VALUES ($1, $2, $3, now() - make_interval(days => $4::int))`, [id, P.lat + km * KM, P.lon, d.days]);
  }
  await driver('off-near', 1);
  await driver('on-near', 2, { active: true });
  await driver('in-ride', 1, { active: true, onRide: true });
  await driver('blocked', 1, { blocked: true });
  await driver('pending', 1, { enabled: false });
  await driver('stale', 1, { days: 20 });
  await driver('unpaid', 1);
  await driver('no-phone', 1, { token: '' });
  await driver('mauritanian', 1, { merchant: MR });
  await driver('switched-off', 1);
  await driver('arabic-104', 1.5);
  await db.sql(`INSERT INTO movin.driver_alert_pref (driver_id, alerts, language) VALUES
    ('switched-off', false, 'fr'), ('arabic-104', true, 'ar')`);
  await driver('zone-far', 10);
  await driver('too-far', 30);

  const demand = require(path.join(__dirname, '..', 'stack', 'maps-shim', 'demand-alerts.js'));
  const sent = [];
  let now = Date.parse('2026-12-27T06:00:00Z'); // 07:00 in Algiers
  let country = DZ;
  const deps = {
    now: () => now,
    merchantAt: async () => country,
    placeName: async () => ({ name: 'El Harrach', nameAr: 'الحراش' }),
    unpaid: async () => ['unpaid'],
    send: async (pool, token, kind, words, collapse, how) => {
      sent.push({ id: token.replace(/^tok-/, ''), kind, words, collapse, how });
      return { ok: true };
    },
  };
  const search = (rider, km = 0) => demand.note(db.pool, { rider, lat: P.lat + km * KM, lon: P.lon }, deps);
  const ids = (kind) => sent.filter((s) => !kind || s.kind === kind).map((s) => s.id).sort().join(',');
  const MIN = 60 * 1000;

  // ── off unless switched on ───────────────────────────────────────────────
  delete process.env.DEMAND_ALERTS;
  ok((await search('rider-a')) === null && sent.length === 0, 'off by default: nothing is sent');
  process.env.DEMAND_ALERTS = 'on';

  // ── who is told ──────────────────────────────────────────────────────────
  const r1 = await search('rider-a');
  ok(ids() === 'arabic-104,off-near,on-near', 'a search tells the drivers within 5 km, offline AND online', ids());
  ok(!ids().includes('switched-off'), 'never a driver who switched « Demandes à proximité » off (1.0.4)');
  const ar = sent.find((x) => x.id === 'arabic-104');
  const old = sent.find((x) => x.id === 'off-near');
  ok(ar && ar.how.lang === 'ar' && ar.how.channel === 'demandes', '1.0.4: in its language, on its own channel');
  ok(old && old.how.lang === null && old.how.channel === 'course', 'an older app: French over Arabic, on « Courses »');
  ok(r1 && r1.nearby.unpaid === 1, 'the one without credit is left out (no top-up, no work)');
  const w = sent[0] && sent[0].words;
  ok(w && w.fr[0] === 'Des passagers cherchent près de vous' && w.ar[0] === 'ركاب يبحثون عن سيارة بالقرب منك'
     && sent[0].kind === 'DEMAND_NEARBY' && sent[0].collapse === 'demand-nearby', 'in the agreed words, one slot');
  ok(!/in-ride|blocked|pending|stale|no-phone|mauritanian|zone-far|too-far/.test(ids()),
     'never: in a ride, blocked, not approved, not seen for 14 days, no phone, other country, beyond 5 km');

  // ── the 2-hour limit ─────────────────────────────────────────────────────
  sent.length = 0;
  now += 10 * MIN;
  const r2 = await search('rider-b', 0.5);
  ok(sent.length === 0 && r2.nearby.held === 3, 'a second search 10 min later: all three held by the 2-hour limit');

  // ── the busy zone: the third different passenger within 2 km ─────────────
  now += 1 * MIN;
  const r3 = await search('rider-b', 0.7); // the same passenger again: still two
  ok(r3.zone === null, 'two different passengers are not yet a busy zone (a repeat is not a new one)');
  now += 1 * MIN;
  const r4 = await search('rider-c', 1);
  ok(ids('DEMAND_ZONE') === 'zone-far', 'the third passenger: the driver 10 km away is told, not the 30 km one',
     ids('DEMAND_ZONE'));
  const z = sent.find((s) => s.kind === 'DEMAND_ZONE');
  ok(z && z.words.fr[0] === 'Beaucoup de demandes à El Harrach en ce moment' && z.words.ar[0].includes('الحراش')
     && z.collapse === 'demand-zone', 'named after the place, in both scripts', z && z.words.fr[0]);
  ok(r4.zone && r4.zone.place === 'El Harrach', 'the result names the zone');

  await driver('zone-new', 12);
  sent.length = 0;
  now += 5 * MIN;
  const r5 = await search('rider-d', 0.2);
  ok(r5.zone === null && !ids().includes('zone-new'), 'the same zone again within the hour: no second zone alert');

  // ── 3 a local day ────────────────────────────────────────────────────────
  sent.length = 0;
  now = Date.parse('2026-12-27T08:01:00Z');
  await search('rider-e');
  now = Date.parse('2026-12-27T10:02:00Z');
  await search('rider-f');
  ok(sent.filter((s) => s.id === 'off-near').length === 2, 'two hours later, and again: told (2nd and 3rd of the day)');
  sent.length = 0;
  now = Date.parse('2026-12-27T12:03:00Z');
  await search('rider-g');
  ok(!ids().includes('off-near') && !ids().includes('on-near') && !ids().includes('arabic-104'),
     'the 4th of the same local day: held');
  now = Date.parse('2026-12-27T23:30:00Z'); // 00:30 on the 28th in Algiers
  await search('rider-h');
  ok(ids().includes('off-near'), 'after local midnight (UTC+1), a new day: told again, at night too');

  // ── the other country, nowhere, and failures ─────────────────────────────
  sent.length = 0;
  country = MR;
  await search('rider-mr');
  ok(ids() === 'mauritanian', 'a passenger in Mauritania tells only the Mauritanian driver', ids());
  sent.length = 0;
  country = null;
  ok((await search('rider-x')) === null && sent.length === 0, 'a point outside both countries: nothing');
  country = DZ;
  // The real country lookup, so the first query is the database's.
  const { merchantAt, ...realCountry } = deps;
  void merchantAt;
  db.pool.failNext = 1;
  sent.length = 0;
  ok((await demand.note(db.pool, { rider: 'rider-y', lat: P.lat, lon: P.lon }, realCountry)) === null
     && sent.length === 0, 'a database failure: skipped, never thrown');
  ok((await demand.note(db.pool, { rider: 'rider-z', lat: NaN, lon: 3 }, deps)) === null, 'no position: nothing');

  await db.close();
  console.log(failed ? 'FAILED' : 'ALL PASSED');
  process.exit(failed);
})().catch((e) => { console.error(e); process.exit(2); });
