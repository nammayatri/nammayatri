'use strict';
//
// The console's Réglages, applied (2026-12-02: the boss, « migrate some
// configuration into the admin panel ... the price per km », admin only).
//
//   POST /internal/console-settings      admin-api only (loopback, docker bridge)
//     {action: 'tariff',  country, variant, set: {base_fare, per_km, approach}, expect: {...}}
//     {action: 'bands',   country, bands: [{from_metres, cap}], expect: [...]}
//     {action: 'refresh'}                  re-read movin.wallet_setting now
//   A tariff or bands change may carry `history: {actor: {id, email}, changes: [...]}`:
//   the console's history rows and its audit line, written in the SAME
//   transaction as the price (2026-12-29), and answered `recorded: true`.
//   Without it nothing is recorded here and the caller writes its own.
//
// ── Why here and not in admin-api ──────────────────────────────────────────
// The website's critical rule 1: its code never writes the upstream schemas.
// The prices are upstream rows (`atlas_driver_offer_bpp.fare_policy`,
// `restricted_extra_fare`), and applying them was already the backend's job
// (`apply-tariff.sh`). admin-api checks who is asking, the bounds and the
// words of the history; this file does the write the script did, the same way:
//
//   1. one transaction, the rows locked, and `expect` compared first: a value
//      that changed since the screen read it is a 409, and nothing is written
//      -- two people editing the same price never silently overwrite;
//   2. then BOTH fare caches cleared, by pattern (never FLUSHALL: the same
//      Redis holds the sign-in sessions). Without that the driver service
//      keeps quoting the old price, with no error anywhere
//      (docs/fares-and-dispatch.md). The second key is spelt `RestrictExtraFee`
//      while its table is `restricted_extra_fare`: a scan for *Fare* misses it.
//
// A change applies to the next search. A ride already priced keeps its price.

const net = require('net');
const settings = require('./settings');
const restricted = require('./restricted');

const MERCHANT = {
  MR: 'favorit0-0000-0000-0000-00000favorit',
  DZ: 'algeria0-0000-0000-0000-00000algeria',
};
const VARIANTS = new Set(['HATCHBACK', 'SEDAN', 'SUV', 'AUTO_RICKSHAW']);
const CACHES = ['driver-offer:CachedQueries:FarePolicy:*', 'driver-offer:CachedQueries:RestrictExtraFee:*'];
const REDIS_HOST = process.env.REDIS_HOST || 'localhost';
const REDIS_PORT = Number(process.env.REDIS_PORT || 6379);
/** Far above any real price in either currency: a bound on typing errors, not a business rule. */
const CEILING = 1000000;

/* ── Redis: SCAN and DEL, spoken directly (restricted.js does SET the same way) ── */

/** One complete RESP value from `buf` at `at`, or null if more bytes are needed. */
function parse(buf, at = 0) {
  const eol = buf.indexOf('\r\n', at);
  if (eol < 0) return null;
  const type = String.fromCharCode(buf[at]);
  const line = buf.toString('utf8', at + 1, eol);
  const next = eol + 2;
  if (type === '+' || type === '-') return { value: type === '-' ? new Error(line) : line, end: next };
  if (type === ':') return { value: Number(line), end: next };
  if (type === '$') {
    const n = Number(line);
    if (n < 0) return { value: null, end: next };
    if (buf.length < next + n + 2) return null;
    return { value: buf.toString('utf8', next, next + n), end: next + n + 2 };
  }
  if (type === '*') {
    const n = Number(line);
    const items = [];
    let end = next;
    for (let i = 0; i < n; i += 1) {
      const item = parse(buf, end);
      if (item === null) return null;
      items.push(item.value);
      end = item.end;
    }
    return { value: items, end };
  }
  return { value: new Error(`unexpected reply ${type}`), end: buf.length };
}

/** One command, its parsed reply. Rejects on a connection error or a 5 s silence. */
function command(parts) {
  return new Promise((resolve, reject) => {
    const wire = `*${parts.length}\r\n` + parts.map((p) => `$${Buffer.byteLength(String(p))}\r\n${p}\r\n`).join('');
    const sock = net.createConnection({ host: REDIS_HOST, port: REDIS_PORT });
    let buf = Buffer.alloc(0);
    let done = false;
    const finish = (err, value) => {
      if (done) return;
      done = true;
      sock.destroy();
      if (err) reject(err); else resolve(value);
    };
    sock.setTimeout(5000, () => finish(new Error('redis timeout')));
    sock.on('error', (e) => finish(e));
    sock.on('connect', () => sock.write(wire));
    sock.on('data', (chunk) => {
      buf = Buffer.concat([buf, chunk]);
      const r = parse(buf);
      if (r !== null) finish(r.value instanceof Error ? r.value : null, r.value);
    });
    sock.on('close', () => finish(new Error('redis closed the connection')));
  });
}

/** Every key matching each pattern, deleted. Returns how many. */
async function clearCaches() {
  let cleared = 0;
  for (const pattern of CACHES) {
    let cursor = '0';
    do {
      const [next, keys] = await command(['SCAN', cursor, 'MATCH', pattern, 'COUNT', '500']);
      cursor = String(next);
      if (Array.isArray(keys) && keys.length > 0) cleared += Number(await command(['DEL', ...keys])) || 0;
    } while (cursor !== '0');
  }
  return cleared;
}

/* ── the two writes ──────────────────────────────────────────────────────── */

const num = (v) => (typeof v === 'number' && Number.isFinite(v) ? v : NaN);
const sameNumber = (a, b) => Math.abs(Number(a) - Number(b)) < 1e-9;

/** {base_fare, per_km, approach} that can be written, or null. */
function tariffValues(v) {
  if (v === null || typeof v !== 'object') return null;
  const out = { base_fare: num(v.base_fare), per_km: num(v.per_km), approach: num(v.approach) };
  const ok =
    out.base_fare >= 0 && out.base_fare <= CEILING &&
    out.per_km > 0 && out.per_km <= CEILING &&
    Number.isInteger(out.approach) && out.approach >= 0 && out.approach <= CEILING;
  return ok ? out : null;
}

/** Bands in order, the first from 0 metres, each from further than the last; or null. */
function bandValues(list) {
  if (!Array.isArray(list) || list.length < 1 || list.length > 20) return null;
  const out = list.map((b) => ({ from_metres: num(b && b.from_metres), cap: num(b && b.cap) }));
  for (let i = 0; i < out.length; i += 1) {
    const b = out[i];
    if (!(Number.isInteger(b.from_metres) && b.from_metres >= 0 && b.from_metres <= 1000000)) return null;
    if (!(b.cap >= 0 && b.cap <= CEILING)) return null;
    if (i === 0 && b.from_metres !== 0) return null;
    if (i > 0 && b.from_metres <= out[i - 1].from_metres) return null;
  }
  return out;
}

async function inTransaction(pool, work) {
  const client = await pool.connect();
  try {
    await client.query('BEGIN');
    const out = await work(client);
    await client.query(out.rollback ? 'ROLLBACK' : 'COMMIT');
    return out;
  } catch (e) {
    try { await client.query('ROLLBACK'); } catch { /* the connection is gone */ }
    throw e;
  } finally {
    client.release();
  }
}

/* ── the console's history, with the price ───────────────────────────────── */

const FIELDS = { tariff: ['base_fare', 'per_km', 'approach'], bands: ['bands'] };
const text = (v, max) => typeof v === 'string' && v.length > 0 && v.length <= max;

/** undefined: none sent; null: sent, and not usable; else {actor, changes}. */
function historyValues(body) {
  if (body.history === undefined) return undefined;
  const { actor, changes } = body.history || {};
  if (!actor || !text(String(actor.id ?? ''), 64) || !text(actor.email, 320)) return null;
  if (!Array.isArray(changes) || changes.length < 1 || changes.length > 3) return null;
  const item = body.action === 'tariff' ? body.variant : null;
  const good = changes.every((c) => c && FIELDS[body.action].includes(c.field) && text(c.before_value, 2000) && text(c.after_value, 2000));
  if (!good) return null;
  return { actor, changes: changes.map((c) => ({ section: body.action, item, field: c.field, before: c.before_value, after: c.after_value })) };
}

/** The same rows the website's `record()` writes (apps/api, modules/settings), in the caller's transaction. */
async function record(db, country, history) {
  const { actor, changes } = history;
  for (const c of changes) {
    await db.query(
      `INSERT INTO movin.setting_change (country, section, item, field, before_value, after_value, user_id, actor_email)
       VALUES ($1, $2, $3, $4, $5, $6, $7, $8)`,
      [country, c.section, c.item, c.field, c.before, c.after, actor.id, actor.email],
    );
  }
  const what = changes.map((c) => `${c.item ?? c.section}.${c.field} ${c.before} -> ${c.after}`).join('; ');
  await db.query(
    `INSERT INTO movin.admin_audit (user_id, actor_email, action, subject) VALUES ($1, $2, $3, $4)`,
    [actor.id, actor.email, `settings.${changes[0].section}`, `${country} ${what}`],
  );
}

async function applyTariff(pool, body, history) {
  const merchant = MERCHANT[body.country];
  const set = tariffValues(body.set);
  const expect = tariffValues(body.expect);
  if (!merchant || !VARIANTS.has(body.variant) || !set || !expect) return { status: 400, body: { error: 'bad request' } };

  const out = await inTransaction(pool, async (db) => {
    const { rows } = await db.query(
      `SELECT base_distance_fare AS base_fare, per_extra_km_fare AS per_km, dead_km_fare AS approach
         FROM atlas_driver_offer_bpp.fare_policy
        WHERE merchant_id = $1 AND vehicle_variant = $2
        FOR UPDATE`,
      [merchant, body.variant],
    );
    if (rows.length !== 1) return { rollback: true, status: 404, body: { error: 'no fare for this vehicle' } };
    const before = { base_fare: Number(rows[0].base_fare), per_km: Number(rows[0].per_km), approach: Number(rows[0].approach) };
    if (!['base_fare', 'per_km', 'approach'].every((k) => sameNumber(before[k], expect[k]))) {
      return { rollback: true, status: 409, body: { error: 'changed meanwhile', current: before } };
    }
    await db.query(
      `UPDATE atlas_driver_offer_bpp.fare_policy
          SET base_distance_fare = $3, per_extra_km_fare = $4, dead_km_fare = $5, updated_at = now()
        WHERE merchant_id = $1 AND vehicle_variant = $2`,
      [merchant, body.variant, set.base_fare, set.per_km, set.approach],
    );
    if (history) await record(db, body.country, history);
    return { status: 200, body: { before, after: set, recorded: Boolean(history) } };
  });
  return out;
}

async function currentBands(db, merchant) {
  const { rows } = await db.query(
    `SELECT min_trip_distance AS from_metres, driver_max_extra_fare AS cap
       FROM atlas_driver_offer_bpp.restricted_extra_fare
      WHERE merchant_id = $1
      ORDER BY min_trip_distance
      FOR UPDATE`,
    [merchant],
  );
  // One set of bands per country, repeated for each vehicle: kept once.
  const seen = new Map();
  for (const r of rows) seen.set(Number(r.from_metres), Number(r.cap));
  return [...seen].map(([from_metres, cap]) => ({ from_metres, cap }));
}

async function applyBands(pool, body, history) {
  const merchant = MERCHANT[body.country];
  const bands = bandValues(body.bands);
  const expect = bandValues(body.expect);
  if (!merchant || !bands || !expect) return { status: 400, body: { error: 'bad request' } };

  return inTransaction(pool, async (db) => {
    const before = await currentBands(db, merchant);
    const same =
      before.length === expect.length &&
      before.every((b, i) => b.from_metres === expect[i].from_metres && sameNumber(b.cap, expect[i].cap));
    if (!same) return { rollback: true, status: 409, body: { error: 'changed meanwhile', current: before } };
    const variants = (await db.query(
      `SELECT DISTINCT vehicle_variant AS v FROM atlas_driver_offer_bpp.fare_policy WHERE merchant_id = $1`,
      [merchant],
    )).rows.map((r) => r.v);
    await db.query('DELETE FROM atlas_driver_offer_bpp.restricted_extra_fare WHERE merchant_id = $1', [merchant]);
    for (const v of variants) {
      for (const b of bands) {
        await db.query(
          `INSERT INTO atlas_driver_offer_bpp.restricted_extra_fare
                  (id, merchant_id, vehicle_variant, min_trip_distance, driver_max_extra_fare)
           VALUES (gen_random_uuid()::text, $1, $2, $3, $4)`,
          [merchant, v, b.from_metres, b.cap],
        );
      }
    }
    if (history) await record(db, body.country, history);
    return { status: 200, body: { before, after: bands, recorded: Boolean(history) } };
  });
}

/* ── the route ────────────────────────────────────────────────────────────── */

async function act(pool, body) {
  if (!pool) return { status: 503, body: { error: 'no database' } };
  if (body.action === 'refresh') {
    const now = await settings.load(pool);
    void restricted.refresh(pool, 'settings');
    return { status: 200, body: { wallet: now } };
  }
  const run = body.action === 'tariff' ? applyTariff : body.action === 'bands' ? applyBands : null;
  if (!run) return { status: 400, body: { error: 'unknown action' } };
  const history = historyValues(body);
  if (history === null) return { status: 400, body: { error: 'bad history' } };
  const out = await run(pool, body, history);
  if (out.status !== 200) return out;
  // Written. A cache that cannot be cleared is said, not hidden: the price is
  // in the table, and the driver service would go on quoting the old one.
  try {
    out.body.cleared = await clearCaches();
  } catch (e) {
    console.error('[console-settings] written, but the fare caches could not be cleared:', e.message);
    out.body.cleared = null;
    out.body.cacheError = e.message;
  }
  console.log(`[console-settings] ${body.action} ${body.country} ${body.variant || ''} applied, ${out.body.cleared ?? 'NO'} cache key(s) cleared`.replace(/ {2,}/g, ' '));
  return out;
}

const fromInside = (req) => {
  const from = String(req.socket.remoteAddress || '').replace(/^::ffff:/, '');
  return from === '127.0.0.1' || from === '::1' || /^172\.(1[6-9]|2\d|3[01])\./.test(from);
};

/** The HTTP side: local callers only, POST, a small JSON body. */
function handle(pool, req, res, send) {
  if (!fromInside(req)) return send(res, 403, { error: 'local callers only' });
  if (req.method !== 'POST') return send(res, 405, { error: 'method not allowed' });
  const chunks = [];
  let size = 0;
  req.on('data', (c) => {
    size += c.length;
    if (size > 8192) return void req.destroy();
    chunks.push(c);
  });
  req.on('end', async () => {
    let body = {};
    try { body = JSON.parse(Buffer.concat(chunks).toString('utf8')); } catch { /* 400 below */ }
    try {
      const out = await act(pool, body && typeof body === 'object' ? body : {});
      send(res, out.status, out.body);
    } catch (e) {
      console.error('[console-settings] failed, nothing written:', e.message);
      send(res, 500, { error: 'failed, nothing written' });
    }
  });
  return undefined;
}

module.exports = { handle, act, clearCaches, parse, tariffValues, bandValues, MERCHANT, CACHES };
