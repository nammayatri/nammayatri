'use strict';
//
// The driver's day, per country, as the office set it in the console (Réglages,
// 2026-12-02: the boss asked for « all what I can configure myself »).
//
// Two numbers per country: what a worked day costs (`price`) and the smallest
// top-up (`minTopup`). They used to be environment variables only
// (WALLET_DAY_PRICE, WALLET_MIN_TOPUP, ..._DZ), so changing one was a release.
// Now the console writes them into `movin.wallet_setting` (the website's
// migration 024) and this module reads them:
//
//   * at start, every minute, and the instant the console says it saved
//     (`/internal/console-settings`, action `refresh`);
//   * a country with no row, a row that makes no sense, a table that does not
//     exist yet, a database that does not answer: the ENVIRONMENT value, exactly
//     as before. A bad read never leaves a country without a price.
//
// wallet.js (the charge, the top-up bounds, `canWork`) and restricted.js (who
// dispatch skips) both read `get(country)` at the moment they need it, so the
// two can never disagree about the price -- the reason they used to share one
// environment variable.

const DEFAULTS = Object.freeze({
  MR: Object.freeze({
    price: Number(process.env.WALLET_DAY_PRICE || 30),
    minTopup: Number(process.env.WALLET_MIN_TOPUP || 60),
  }),
  DZ: Object.freeze({
    price: Number(process.env.WALLET_DAY_PRICE_DZ || 100),
    minTopup: Number(process.env.WALLET_MIN_TOPUP_DZ || 200),
  }),
});
const EVERY_MS = Number(process.env.WALLET_SETTINGS_REFRESH_MS || 60 * 1000);

/** What each country charges right now: a setting when there is a good one, else the default. */
const current = {
  MR: { ...DEFAULTS.MR, source: 'default' },
  DZ: { ...DEFAULTS.DZ, source: 'default' },
};

/** A whole, positive amount; a top-up of at least one day. Anything else is ignored. */
function sane(row) {
  const price = Number(row.day_price);
  const minTopup = Number(row.min_topup);
  return Number.isInteger(price) && price > 0 && Number.isInteger(minTopup) && minTopup >= price;
}

/**
 * Read the table and update `current`. Returns what it now holds.
 * Never throws: a failure keeps the last good values and says so in the log.
 */
async function load(pool) {
  if (!pool) return snapshot();
  try {
    const exists = await pool.query(`SELECT to_regclass('movin.wallet_setting') IS NOT NULL AS ok`);
    const rows = exists.rows[0] && exists.rows[0].ok
      ? (await pool.query('SELECT country, day_price, min_topup FROM movin.wallet_setting')).rows
      : [];
    const seen = new Set();
    for (const row of rows) {
      const c = String(row.country || '').trim();
      if (!(c in current)) continue;
      if (!sane(row)) {
        console.error(`[settings] ${c}: ignoring a setting that makes no sense, keeping ${current[c].price}/${current[c].minTopup}`);
        seen.add(c);
        continue;
      }
      const next = { price: Number(row.day_price), minTopup: Number(row.min_topup), source: 'setting' };
      if (next.price !== current[c].price || next.minTopup !== current[c].minTopup || current[c].source !== 'setting') {
        console.log(`[settings] ${c}: day ${current[c].price} -> ${next.price}, smallest top-up ${current[c].minTopup} -> ${next.minTopup}`);
      }
      current[c] = next;
      seen.add(c);
    }
    // A row that was deleted: back to the environment's value.
    for (const c of Object.keys(current)) {
      if (!seen.has(c) && current[c].source === 'setting') {
        console.log(`[settings] ${c}: no setting any more, back to the default ${DEFAULTS[c].price}/${DEFAULTS[c].minTopup}`);
        current[c] = { ...DEFAULTS[c], source: 'default' };
      }
    }
  } catch (e) {
    console.error('[settings] could not read movin.wallet_setting, keeping the last values:', e.message);
  }
  return snapshot();
}

const get = (country) => current[country === 'DZ' ? 'DZ' : 'MR'];
const snapshot = () => ({ MR: { ...current.MR }, DZ: { ...current.DZ } });

function start(pool) {
  if (!pool) return;
  void load(pool);
  const timer = setInterval(() => void load(pool), EVERY_MS);
  if (typeof timer.unref === 'function') timer.unref();
}

/** For a test: forget what was read. */
function reset() {
  current.MR = { ...DEFAULTS.MR, source: 'default' };
  current.DZ = { ...DEFAULTS.DZ, source: 'default' };
}

module.exports = { get, load, start, snapshot, reset, DEFAULTS };
