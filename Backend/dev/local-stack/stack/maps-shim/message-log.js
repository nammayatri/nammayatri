'use strict';
//
// The engine writes every signed Beckn message it receives into a table of its
// own, `beckn_request`, one on each side, and never removes one. They serve to
// understand a recent fault, so they are kept for a set number of days and then
// deleted (the owner, 2026-12-29: 30 days unless MESSAGE_LOG_DAYS says other).
//
//   MESSAGE_LOG_DAYS=30   days kept; 0 keeps everything
//
// Nothing reads these tables: not the engine, not the shims, not the console.
// In small steps, so the engine's own inserts never wait behind a long delete.

const DEFAULT_DAYS = 30;
/** Under a week is taken for a typing error: too short to look into a complaint. */
const MIN_DAYS = 7;
const TABLES = ['atlas_app.beckn_request', 'atlas_driver_offer_bpp.beckn_request'];
const STEP = 1000;
const FIRST_MS = 10 * 60 * 1000;
const EVERY_MS = 6 * 60 * 60 * 1000;

/** The number of days to keep, or 0 for all of them. Nonsense gives the default. */
function days(value = process.env.MESSAGE_LOG_DAYS) {
  if (value === undefined || value === '') return DEFAULT_DAYS;
  const n = Number(value);
  if (n === 0) return 0;
  if (Number.isInteger(n) && n >= MIN_DAYS) return n;
  console.error(`[message-log] MESSAGE_LOG_DAYS must be 0 or a whole number from ${MIN_DAYS}: keeping ${DEFAULT_DAYS} days`);
  return DEFAULT_DAYS;
}

/** Delete what is older than `keep` days. Returns how many rows went, both sides together. */
async function trim(pool, keep = days()) {
  if (keep === 0) return 0;
  let gone = 0;
  for (const table of TABLES) {
    let n;
    do {
      const r = await pool.query(
        `DELETE FROM ${table}
          WHERE id IN (SELECT id FROM ${table}
                        WHERE time_stamp < now() - make_interval(days => $1)
                        LIMIT ${STEP})`,
        [keep],
      );
      n = r.rowCount;
      gone += n;
    } while (n === STEP);
  }
  if (gone > 0) console.log(`[message-log] ${gone} message(s) older than ${keep} days deleted`);
  return gone;
}

function start(pool) {
  if (!pool || days() === 0) return;
  const run = () => trim(pool).catch((e) => console.error('[message-log] not trimmed, next try in 6 h:', e.message));
  setTimeout(run, FIRST_MS).unref();
  setInterval(run, EVERY_MS).unref();
}

module.exports = { start, trim, days, STEP };
