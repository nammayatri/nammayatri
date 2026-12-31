'use strict';
// GET/PUT /fleet/driver-alerts (maps-shim/driver-alert-prefs.js, app 1.0.4,
// 2026-12-27): a driver's switch for the demand alerts and his app's language,
// in PGlite with the real migration, behind a fake driver server that knows
// one token. Proves: no token, no answer; the driver is the token's, whatever
// the body says; the default is on; a change keeps what it does not name; bad
// bodies are refused.
//   node tests/driver-alert-prefs.test.js
const fs = require('fs');
const http = require('http');
const path = require('path');
const { open } = require('./lib/db');

let failed = 0;
const ok = (cond, label, detail = '') => {
  console.log(`${cond ? '  ok  ' : '  BAD '} ${label}${detail ? '  -- ' + detail : ''}`);
  if (!cond) failed = 1;
};

const DRIVER = 'ccc203ea-1615-4d8f-960d-fcc2ca7941e6';

(async () => {
  const db = await open();
  await db.exec(fs.readFileSync(path.join(__dirname, '..', 'stack', 'db', 'driver-alert-prefs.sql'), 'utf8'));

  const driverServer = http.createServer((req, res) => {
    const good = req.url === '/ui/driver/profile' && req.headers.token === 'good-token';
    res.writeHead(good ? 200 : 401, { 'content-type': 'application/json' });
    res.end(good ? JSON.stringify({ id: DRIVER, firstName: 'Test' }) : '{}');
  });
  await new Promise((r) => driverServer.listen(0, '127.0.0.1', r));
  const driverUrl = `http://127.0.0.1:${driverServer.address().port}`;

  const prefs = require(path.join(__dirname, '..', 'stack', 'maps-shim', 'driver-alert-prefs.js'));
  const shim = http.createServer((req, res) => prefs.handle({ req, res, pool: db.pool, driverUrl }));
  await new Promise((r) => shim.listen(0, '127.0.0.1', r));
  const base = `http://127.0.0.1:${shim.address().port}/fleet/driver-alerts`;
  const call = async (method, token, body) => {
    const r = await fetch(base, {
      method,
      headers: { ...(token ? { token } : {}), 'content-type': 'application/json' },
      ...(body === undefined ? {} : { body: typeof body === 'string' ? body : JSON.stringify(body) }),
    });
    return { status: r.status, body: await r.json() };
  };

  ok((await call('GET', '')).status === 401, 'no token: 401');
  ok((await call('GET', 'bad-token')).status === 401, 'a token the driver server refuses: 401');

  let r = await call('GET', 'good-token');
  ok(r.status === 200 && r.body.alerts === true && r.body.language === null, 'never set: on, no language', JSON.stringify(r.body));

  r = await call('PUT', 'good-token', { language: 'ar' });
  ok(r.status === 200 && r.body.alerts === true && r.body.language === 'ar', 'the language alone: kept on');
  r = await call('PUT', 'good-token', { alerts: false });
  ok(r.status === 200 && r.body.alerts === false && r.body.language === 'ar', 'switched off: the language is kept');
  const rows = await db.sql('SELECT driver_id, alerts, language FROM movin.driver_alert_pref');
  ok(rows.length === 1 && rows[0].driver_id === DRIVER && rows[0].alerts === false, 'one row, for the token\'s driver');

  r = await call('PUT', 'good-token', { alerts: true, driver_id: 'someone-else' });
  ok(r.status === 400, 'a key that is not ours (another driver\'s id): refused');
  for (const bad of [{}, { alerts: 'no' }, { language: 'de' }, '[1]', 'not json']) {
    r = await call('PUT', 'good-token', bad);
    ok(r.status === 400, `refused: ${JSON.stringify(bad)}`);
  }
  ok((await call('DELETE', 'good-token')).status === 405, 'DELETE: 405');
  r = await call('GET', 'good-token');
  ok(r.body.alerts === false && r.body.language === 'ar', 'nothing refused changed anything');

  shim.close();
  driverServer.close();
  await db.close();
  console.log(failed ? 'FAILED' : 'ALL PASSED');
  process.exit(failed);
})().catch((e) => { console.error(e); process.exit(2); });
