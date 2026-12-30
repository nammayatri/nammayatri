'use strict';
// maps-shim/topup-check.js: the top-ups nobody came back for, against a real
// Postgres (PGlite) and the two gateways faked. 2026-12-30.
//
//   cd Backend/dev/local-stack/tests && npm ci && node topup-check.test.js
//
//   1. paid, the notice lost, the app closed: credited, once
//   2. over (expired, failed, cancelled): written, after an hour, never before
//   3. the gateway never answered at the start: failed, after an hour
//   4. what is not known is never written
const path = require('path');
const { open } = require('./lib/db');
const fakes = require('./lib/fakes');

const MR = 'favorit0-0000-0000-0000-00000favorit';
const DZ = 'algeria0-0000-0000-0000-00000algeria';

(async () => {
  const t = fakes.checker();
  const db = await open();
  const gw = await fakes.gateways();
  const redis = await fakes.redis();
  Object.assign(process.env, {
    MOOSYL_BASE: gw.url, MOOSYL_SECRET_KEY: 'moosyl-test',
    CHARGILY_BASE: gw.url, CHARGILY_SECRET_KEY: 'chargily-test',
    PUBLIC_URL: 'https://example.test',
    REDIS_HOST: '127.0.0.1', REDIS_PORT: String(redis.port),
  });
  const shim = path.join(__dirname, '..', 'stack', 'maps-shim');
  const wallet = require(path.join(shim, 'wallet.js'));
  const { check } = require(path.join(shim, 'topup-check.js'));

  await db.sql("INSERT INTO atlas_driver_offer_bpp.person (id, merchant_id) VALUES ('mr', $1), ('dz', $2)", [MR, DZ]);
  const add = (id, driver, ref, minutes, status = 'pending') => db.sql(
    `INSERT INTO movin.wallet_topup (transaction_id, driver_id, amount, currency, payment_ref, status, created_at)
     VALUES ($1, $2, 500, $3, $4, $5, now() - make_interval(mins => $6))`,
    [id, driver, driver === 'dz' ? 'DZD' : 'MRU', ref, status, minutes]);
  const row = async (id) => (await db.sql('SELECT status, credited_at, invoice_no FROM movin.wallet_topup WHERE transaction_id = $1', [id]))[0];
  const balance = async (d) => ((await db.sql('SELECT balance FROM movin.wallet WHERE driver_id = $1', [d]))[0] || { balance: 0 }).balance;

  t.section('1. paid, and nobody came back');
  await add('t-mr', 'mr', 'sess_mr', 10);
  await add('t-dz', 'dz', 'chk_dz', 3000);
  gw.paid.add('sess_mr'); gw.paid.add('chk_dz');
  let did = await check(db.pool);
  t.ok(did.credited === 2 && (await balance('mr')) === 500 && (await balance('dz')) === 500,
    'both credited, Moosyl and Chargily', JSON.stringify(did));
  const paid = await row('t-dz');
  t.ok(paid.status === 'paid' && paid.credited_at && paid.invoice_no, 'paid, with its receipt number', JSON.stringify(paid));
  const asked = gw.asked.length;
  did = await check(db.pool);
  t.ok(did.credited === 0 && gw.asked.length === asked && (await balance('mr')) === 500, 'the next turn: nothing asked, nothing twice');

  await add('t-race', 'mr', 'sess_race', 10);
  gw.paid.add('sess_race');
  await Promise.all([
    check(db.pool),
    wallet.webhook(db.pool, fakes.req({ data: { id: 'sess_race' } }), fakes.res()),
    check(db.pool),
  ]);
  t.ok((await balance('mr')) === 1000, 'the notice and this at the same moment: credited once', String(await balance('mr')));

  await add('t-now', 'mr', 'sess_now', 1);
  gw.paid.add('sess_now');
  await check(db.pool);
  t.ok((await row('t-now')).status === 'pending', 'a minute old: left to the app and the notice');

  t.section('2. over, and not paid');
  const words = [['expired', 'expired'], ['failed', 'failed'], ['cancelled', 'cancelled'], ['canceled', 'cancelled']];
  for (const [said] of words) {
    await add(`o-${said}`, 'dz', `chk_${said}`, 90); gw.over.set(`chk_${said}`, said);
    await add(`y-${said}`, 'dz', `chky_${said}`, 30); gw.over.set(`chky_${said}`, said);
  }
  did = await check(db.pool);
  for (const [said, ours] of words) {
    t.ok((await row(`o-${said}`)).status === ours, `the gateway says « ${said} » after an hour: ${ours}`);
    t.ok((await row(`y-${said}`)).status === 'pending', `« ${said} » within the hour: still pending, he may try another card`);
  }
  t.ok(did.closed === 4 && (await balance('dz')) === 500, 'four closed, no money moved', JSON.stringify(did));
  gw.over.delete('chk_expired'); gw.paid.add('chk_expired');
  await wallet.webhook(db.pool, fakes.req({ data: { id: 'chk_expired' } }), fakes.res());
  t.ok((await balance('dz')) === 1000 && (await row('o-expired')).status === 'paid', 'a notice after the closing still credits');

  t.section('3. the gateway never answered at the start');
  await add('n-old', 'mr', null, 5000);
  await add('n-new', 'mr', null, 30);
  await check(db.pool);
  t.ok((await row('n-old')).status === 'failed', 'no number at the gateway, after an hour: failed');
  t.ok((await row('n-new')).status === 'pending', 'within the hour: left alone');

  t.section('4. what is not known is never written');
  await db.sql("DELETE FROM movin.wallet_topup WHERE status = 'pending'");
  await add('u-open', 'dz', 'chk_open', 200);
  await add('u-word', 'dz', 'chk_word', 200); gw.over.set('chk_word', 'constructor');
  await add('u-late', 'dz', 'chk_late', 60 * 24 * 8); gw.over.set('chk_late', 'expired');
  let before = gw.asked.length;
  await check(db.pool);
  t.ok((await row('u-open')).status === 'pending' && (await row('u-word')).status === 'pending', 'still open, or a word we do not know: pending');
  t.ok(gw.asked.length === before + 2 && (await row('u-late')).status === 'pending', 'more than a week old: not asked about any more');

  gw.silent = true;
  await add('s-dz', 'dz', 'chk_open2', 200);
  await add('s-mr', 'mr', 'sess_open', 200);
  before = gw.asked.length;
  did = await check(db.pool);
  t.ok(did.closed === 0 && (await row('s-mr')).status === 'pending', 'the gateways silent: nothing written');
  t.ok(new Set(gw.asked.slice(before).map((u) => u.split('/')[1])).size === 2 && gw.asked.length === before + 2,
    'each asked about one row, not about all of them', String(gw.asked.length - before));
  gw.silent = false;

  db.pool.failNext = 1;
  did = await check(db.pool);
  t.ok(did.credited === 0 && did.closed === 0, 'database down: nothing, and the next turn works');
  gw.paid.add('chk_open');
  t.ok((await check(db.pool)).credited === 1, 'which it does');

  gw.close(); redis.close();
  t.finish();
})().catch((e) => { console.error(e); process.exit(1); });
