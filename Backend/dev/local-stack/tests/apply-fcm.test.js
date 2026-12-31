'use strict';
// stack/apply-fcm.sh, the real script, on PGlite through lib/fake-docker.js.
// 2026-12-30. Changing Google's key must never cut the iPhones: the address in
// both tables is our relay's, and it stays.
const fs = require('fs');
const os = require('os');
const path = require('path');
const { spawn } = require('child_process');
const { open } = require('./lib/db');
const fakes = require('./lib/fakes');
const fakeDocker = require('./lib/fake-docker');

const SCRIPT = path.join(__dirname, '..', 'stack', 'apply-fcm.sh');
const RELAY = (side, p = 'mova-test') => `http://localhost:8030/push/${side}/v1/projects/${p}/messages:send`;

(async () => {
  const t = fakes.checker();
  const db = await open();
  for (const table of ['atlas_app.merchant', 'atlas_driver_offer_bpp.transporter_config']) {
    await db.sql(`CREATE TABLE IF NOT EXISTS ${table} (id text)`);
    await db.sql(`ALTER TABLE ${table} ADD COLUMN IF NOT EXISTS fcm_url text, ADD COLUMN IF NOT EXISTS fcm_service_account text`);
    await db.sql(`DELETE FROM ${table}`);
  }
  const cols = async (table) => new Set((await db.sql(
    `SELECT column_name FROM information_schema.columns WHERE table_schema || '.' || table_name = $1`, [table])).map((r) => r.column_name));
  const key = (await cols('atlas_driver_offer_bpp.transporter_config')).has('merchant_id') ? 'merchant_id' : 'id';
  await db.sql(`INSERT INTO atlas_app.merchant (id, fcm_url, fcm_service_account) VALUES ('m', $1, 'old')`, [RELAY('rider')]);
  for (const m of ['a', 'b', 'c']) {
    await db.sql(`INSERT INTO atlas_driver_offer_bpp.transporter_config (${key}, fcm_url, fcm_service_account) VALUES ($1, $2, 'old')`, [m, RELAY('driver')]);
  }
  const rows = () => db.sql(`SELECT 'rider' AS side, fcm_url, fcm_service_account AS sa FROM atlas_app.merchant
     UNION ALL SELECT 'driver', fcm_url, fcm_service_account FROM atlas_driver_offer_bpp.transporter_config`);

  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'fcm-'));
  const keyFile = (project) => {
    const f = path.join(dir, `${project}.json`);
    fs.writeFileSync(f, JSON.stringify({ type: 'service_account', project_id: project,
      private_key: '-----BEGIN PRIVATE KEY-----\nTESTONLY\n-----END PRIVATE KEY-----\n', client_email: `push@${project}.example` }));
    return f;
  };
  const fd = await fakeDocker.start(db);
  const REDIS = ['app-backend:x:mobility:fcm_token', 'dynamic-offer-driver-app:y:mobility:fcm_token',
    'app-backend:CachedQueries:Merchant:Id-m', 'driver-offer:CachedQueries:TransporterConfig:MerchantId-a'];
  const reset = () => { fd.keys.clear(); [...REDIS, 'dynamic-offer-driver-app:movin:unpaid'].forEach((k) => fd.keys.add(k)); fd.restarted.length = 0; };
  const run = (...args) => new Promise((resolve) => {
    const p = spawn('bash', [SCRIPT, ...args], { env: { ...process.env, PATH: `${fd.bin}:${process.env.PATH}` }, stdio: ['ignore', 'pipe', 'pipe'] });
    let out = '';
    p.stdout.on('data', (d) => { out += d; }); p.stderr.on('data', (d) => { out += d; });
    p.on('close', (code) => resolve({ code, out }));
  });
  const b64 = (f) => fs.readFileSync(f).toString('base64');

  t.section('1. a new key of the same project');
  reset();
  const good = keyFile('mova-test');
  let r = await run(good);
  let now = await rows();
  t.ok(r.code === 0 && now.length === 4 && now.every((x) => x.sa === b64(good)), 'the key is on both sides, every row', r.out);
  t.ok(now.every((x) => x.fcm_url === RELAY(x.side)), 'the address is still our relay\'s, each side its own');
  t.ok(REDIS.every((k) => !fd.keys.has(k)) && fd.keys.size === 1, 'the engine\'s copies are gone from Redis, and nothing else');
  t.ok(['ny-rider', 'ny-driver', 'ny-maps-shim'].every((c) => fd.restarted.includes(c)), 'the three that keep a token restart');
  t.ok(fd.copied.size === 0 && !r.out.includes('TESTONLY') && !r.out.includes(b64(good)), 'no copy of the key left behind, none shown');

  t.section('2. it stops, changing nothing');
  const refused = async (what, args, prepare) => {
    if (prepare) await prepare();
    reset();
    const before = JSON.stringify(await rows());
    r = await run(...args);
    t.ok(r.code !== 0 && JSON.stringify(await rows()) === before && fd.keys.size === 5 && fd.restarted.length === 0, what, r.out);
  };
  await refused('a key of another project', [keyFile('someone-else')]);
  await refused('Google\'s own address on one side', [good], () =>
    db.sql("UPDATE atlas_driver_offer_bpp.transporter_config SET fcm_url = 'https://fcm.example/v1/projects/mova-test/messages:send'"));
  await refused('one row different from the others', [good], async () => {
    await db.sql('UPDATE atlas_driver_offer_bpp.transporter_config SET fcm_url = $1', [RELAY('driver')]);
    await db.sql(`UPDATE atlas_driver_offer_bpp.transporter_config SET fcm_url = $1 WHERE ${key} = 'b'`, [RELAY('rider')]);
  });
  await refused('no file', []);

  t.section('3. a new stack: --set-relay');
  reset();
  await db.sql("UPDATE atlas_app.merchant SET fcm_url = 'http://localhost:4545/'");
  r = await run('--set-relay', good);
  now = await rows();
  t.ok(r.code === 0 && now.every((x) => x.fcm_url === RELAY(x.side) && x.sa === b64(good)), 'key and address, each side its own', r.out);

  await fd.stop();
  fs.rmSync(dir, { recursive: true, force: true });
  t.finish();
})().catch((e) => { console.error(e); process.exit(1); });
