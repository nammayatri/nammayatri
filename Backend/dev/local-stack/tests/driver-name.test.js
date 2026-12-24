'use strict';
// maps-shim/driver-name.js -- a driver's name the driver server's rule refuses
// (Arabic, accents, hyphens), saved for the auth guard (2026-12-21) -- against
// a real Postgres (PGlite) and the fake « whose token is this ».
//
//   1. the write: only the token's own driver, only the two name columns
//   2. what is refused: no token, a forged one, not a name, no database
//   3. the route in server.js: loopback POST only
//
// The guard's half is auth-guard-driver-name.test.js.
const http = require('http');
const path = require('path');
const { spawn } = require('child_process');
const { open } = require('./lib/db');
const fakes = require('./lib/fakes');

const SHIM = path.join(__dirname, '..', 'stack', 'maps-shim');
const { saveName } = require(path.join(SHIM, 'driver-name.js'));
const PORT = 8095;
const D1 = 'd1d1d1d1-0000-4000-8000-000000000001';
const D2 = 'd2d2d2d2-0000-4000-8000-000000000002';
const M = 'algeria0-0000-0000-0000-00000algeria';

function post(p, body) {
  return new Promise((resolve) => {
    const data = body === undefined ? undefined : JSON.stringify(body);
    const req = http.request({ host: '127.0.0.1', port: PORT, path: p, method: data ? 'POST' : 'GET',
      headers: data ? { 'content-type': 'application/json' } : {} }, (res) => {
      let b = '';
      res.on('data', (c) => { b += c; });
      res.on('end', () => { let j = null; try { j = JSON.parse(b); } catch { /* text */ } resolve({ status: res.statusCode, json: j }); });
    });
    req.on('error', () => resolve({ status: 0, json: null }));
    if (data) req.write(data);
    req.end();
  });
}

(async () => {
  const t = fakes.checker();
  const db = await open();
  const who = await fakes.backends();
  who.drivers.set('tok-d1', D1);
  who.drivers.set('tok-d2', D2);

  // The live columns, which the shared fixture leaves out.
  await db.pool.query(`ALTER TABLE atlas_driver_offer_bpp.person
    ADD COLUMN first_name character varying(255) NOT NULL DEFAULT 'Driver',
    ADD COLUMN last_name character varying(255),
    ADD COLUMN middle_name character varying(255),
    ADD COLUMN updated_at timestamptz NOT NULL DEFAULT '2026-01-01'`);
  for (const id of [D1, D2]) {
    await db.pool.query(`INSERT INTO atlas_driver_offer_bpp.person (id, merchant_id) VALUES ($1, $2)`, [id, M]);
  }
  const row = async (id) => (await db.pool.query(
    `SELECT first_name, last_name, middle_name, updated_at FROM atlas_driver_offer_bpp.person WHERE id = $1`, [id])).rows[0];
  const save = (token, f, l, pool = db.pool) => saveName(pool, who.url, token, f, l);

  t.section('1. the write');
  let r = await save('tok-d1', 'عائشة', 'بن علي');
  let p = await row(D1);
  t.ok(r.status === 200 && p.first_name === 'عائشة' && p.last_name === 'بن علي', 'Arabic first and last name: saved as typed', JSON.stringify({ r, p }));
  t.ok(p.updated_at > new Date('2026-06-01'), 'updated_at moves', String(p.updated_at));
  t.ok((await row(D2)).first_name === 'Driver', 'the other driver is untouched');
  r = await save('tok-d1', 'Rédha', undefined);
  p = await row(D1);
  t.ok(r.status === 200 && p.first_name === 'Rédha' && p.last_name === 'بن علي', 'only a first name sent: the last name is kept', JSON.stringify(p));
  r = await save('tok-d1', undefined, "N'Diaye-Ba");
  p = await row(D1);
  t.ok(r.status === 200 && p.first_name === 'Rédha' && p.last_name === "N'Diaye-Ba", 'only a last name sent: the first name is kept', JSON.stringify(p));
  t.ok(p.middle_name === null, 'middle_name never written');

  t.section('2. what is refused');
  const before = JSON.stringify(await row(D1));
  r = await save('', 'Aïcha', undefined);
  t.ok(r.status === 401, 'no token: 401', JSON.stringify(r));
  r = await save('tok-forged', 'Aïcha', undefined);
  t.ok(r.status === 401, 'a forged token: 401', JSON.stringify(r));
  r = await save(undefined, 'Aïcha', undefined);
  t.ok(r.status === 401, 'a token that is not a string: 401', JSON.stringify(r));
  for (const [label, f, l] of [['nothing', undefined, undefined], ['empty', '', undefined], ['digits', 'Ali2', undefined],
    ['a control character', 'Ali\u0000x', undefined], ['too long', 'a'.repeat(51), undefined], ['not a string', 42, undefined],
    ['a bad last name', 'Aïcha', '3']]) {
    r = await save('tok-d1', f, l);
    t.ok(r.status === 400 && r.body.error === 'bad_name', `${label}: 400 bad_name`, JSON.stringify(r));
  }
  t.ok(JSON.stringify(await row(D1)) === before, 'and none of those changed anything');
  r = await save('tok-d1', 'Aïcha', undefined, null);
  t.ok(r.status === 503, 'no database: 503', JSON.stringify(r));

  t.section('3. the route in server.js');
  const shim = spawn(process.execPath, [path.join(SHIM, 'server.js')], {
    env: { PATH: process.env.PATH, PORT: String(PORT), DRIVER_URL: who.url, RIDER_URL: who.url },
    stdio: 'ignore',
  });
  let up = { status: 0 };
  for (let i = 0; i < 50 && up.status === 0; i += 1) {
    await new Promise((res) => setTimeout(res, 100));
    up = await post('/healthz');
  }
  r = await post('/internal/driver-name');
  t.ok(r.status === 405, 'a GET: 405', JSON.stringify(r));
  r = await post('/internal/driver-name', { token: 'tok-d1', firstName: 'Aïcha' });
  t.ok(r.status === 503, 'a POST reaches driver-name.js (no database in this shim: 503)', JSON.stringify(r));
  shim.kill();

  who.close();
  t.finish();
})().catch((e) => { console.error(e); process.exit(1); });
