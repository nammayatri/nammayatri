'use strict';
//
// GET/PUT /fleet/driver-alerts -- a driver's switch for the demand alerts and
// his app's language (app 1.0.4, the owner, 2026-12-27). See
// db/driver-alert-prefs.sql for the table and demand-alerts.js for the reader.
//
//   GET  -> 200 {alerts: true|false, language: 'fr'|'ar'|'en'|null}
//   PUT  {alerts?: boolean, language?: 'fr'|'ar'|'en'} -> 200, the same shape
//   401 without a driver token; 400 for anything else in the body.
//
// The driver is the token's (identity.driverFromToken), never one named in the
// request. Under /fleet/ because the edge already sends that prefix here.

const identity = require('./identity');
const { send } = require('./reply');

const LANGUAGES = new Set(['fr', 'ar', 'en']);
const MAX_BODY = 1024;

const READ_SQL = `SELECT alerts, language FROM movin.driver_alert_pref WHERE driver_id = $1`;
const WRITE_SQL = `
  INSERT INTO movin.driver_alert_pref AS p (driver_id, alerts, language, updated_at)
  VALUES ($1, coalesce($2::boolean, true), $3::text, now())
  ON CONFLICT (driver_id) DO UPDATE
     SET alerts = coalesce($2::boolean, p.alerts),
         language = coalesce($3::text, p.language),
         updated_at = now()
  RETURNING alerts, language`;

const shape = (row) => ({ alerts: row ? row.alerts !== false : true, language: (row && row.language) || null });

function readBody(req) {
  return new Promise((resolve) => {
    let raw = '';
    req.on('data', (c) => {
      raw += c;
      if (raw.length > MAX_BODY) req.destroy();
    });
    req.on('end', () => {
      try {
        resolve(JSON.parse(raw || '{}'));
      } catch {
        resolve(null);
      }
    });
    req.on('error', () => resolve(null));
  });
}

/** The body, checked: {alerts, language} with nulls for "unchanged", or null. */
function parse(body) {
  if (!body || typeof body !== 'object' || Array.isArray(body)) return null;
  const keys = Object.keys(body);
  if (!keys.length || keys.some((k) => k !== 'alerts' && k !== 'language')) return null;
  if ('alerts' in body && typeof body.alerts !== 'boolean') return null;
  if ('language' in body && !LANGUAGES.has(body.language)) return null;
  return { alerts: 'alerts' in body ? body.alerts : null, language: body.language || null };
}

async function handle({ req, res, pool, driverUrl }) {
  if (!pool) return send(res, 503, { error: 'no database' });
  if (req.method !== 'GET' && req.method !== 'PUT') return send(res, 405, { error: 'method not allowed' });
  const me = await identity.driverFromToken(driverUrl, req.headers.token || '');
  if (!me) return send(res, 401, { error: 'sign in first' });
  try {
    if (req.method === 'GET') {
      return send(res, 200, shape((await pool.query(READ_SQL, [me.id])).rows[0]));
    }
    const change = parse(await readBody(req));
    if (!change) return send(res, 400, { error: 'alerts (true/false) and/or language (fr, ar, en)' });
    const row = (await pool.query(WRITE_SQL, [me.id, change.alerts, change.language])).rows[0];
    console.log(`[driver-alerts] ${me.id.slice(0, 8)}: alerts ${row.alerts ? 'on' : 'off'}, ${row.language || '?'}`);
    return send(res, 200, shape(row));
  } catch (e) {
    console.error('[driver-alerts] failed:', e.message);
    return send(res, 500, { error: 'failed' });
  }
}

module.exports = { handle, parse };
