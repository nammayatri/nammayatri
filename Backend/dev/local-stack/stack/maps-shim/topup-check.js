'use strict';
//
// Read the unfinished top-ups again, so that none stays « pending » for ever
// (the owner, 2026-12-30).
//
// A payment is credited when the gateway's notice arrives, or when the app asks
// from its wallet screen. If the notice is lost AND the app was closed during the
// payment, nobody asks: the driver has paid and has no credit. This asks.
//
//   • with a number at the gateway: ask the gateway. Paid -> credited, by the
//     same function as the notice and the app, so never twice. Expired, failed or
//     cancelled -> written on the row, once it is an hour old: until then he may
//     still be on the page, trying another card.
//   • without one: the gateway did not answer when the page was asked for, so the
//     driver was never sent anywhere and nothing can have been paid. After an
//     hour the row says `failed`.
//
// What the gateway did not say is never written: no answer, or a word we do not
// know, leaves the row as it is, and a week later it is no longer asked about.
// A row closed here can still be credited by a late notice or by the app: both
// look at `credited_at`, not at the status.

const wallet = require('./wallet');

const EVERY_MS = 5 * 60 * 1000;
const FIRST_MS = 2 * 60 * 1000;
/** Per turn. Newest first: a driver waiting for his credit has just paid. */
const LIMIT = 100;

/** The gateways' words for « over, not paid », and ours (db/driver-wallet.sql). */
const OVER = { failed: 'failed', expired: 'expired', cancelled: 'cancelled', canceled: 'cancelled' };

let running = false;

/** One turn. Returns what it did: `{ credited, closed }`. */
async function check(pool, ask = wallet.creditIfPaid) {
  const done = { credited: 0, closed: 0 };
  if (!pool || running) return done;
  running = true;
  try {
    const never = await pool.query(
      `UPDATE movin.wallet_topup SET status = 'failed', updated_at = now()
        WHERE status = 'pending' AND payment_ref IS NULL AND credited_at IS NULL
          AND created_at < now() - interval '1 hour'`,
    );
    done.closed += never.rowCount;

    const { rows } = await pool.query(
      `SELECT transaction_id, driver_id, amount, currency, status, payment_ref, credited_at,
              created_at < now() - interval '1 hour' AS old
         FROM movin.wallet_topup
        WHERE status = 'pending' AND payment_ref IS NOT NULL AND credited_at IS NULL
          AND created_at < now() - interval '2 minutes'
          AND created_at > now() - interval '7 days'
        ORDER BY created_at DESC
        LIMIT ${LIMIT}`,
    );
    const silent = new Set(); // a gateway that does not answer is not asked again this turn
    for (const row of rows) {
      if (silent.has(row.currency)) continue;
      let state;
      try {
        state = await ask(pool, row);
      } catch (e) {
        silent.add(row.currency);
        console.error(`[topup-check] ${row.currency}: the gateway does not answer, next try in 5 min: ${e.message}`);
        continue;
      }
      if (state === 'completed') { done.credited += 1; continue; }
      const word = Object.hasOwn(OVER, String(state)) ? OVER[state] : null;
      if (!word || !row.old) continue;
      const r = await pool.query(
        `UPDATE movin.wallet_topup SET status = $2, updated_at = now()
          WHERE transaction_id = $1 AND status = 'pending' AND credited_at IS NULL`,
        [row.transaction_id, word],
      );
      done.closed += r.rowCount;
    }
    if (done.credited || done.closed) {
      console.log(`[topup-check] ${done.credited} paid and credited, ${done.closed} closed unpaid`);
    }
  } catch (e) {
    console.error('[topup-check]', e.message);
  } finally {
    running = false;
  }
  return done;
}

function start(pool) {
  if (!pool) return;
  const run = () => void check(pool);
  setTimeout(run, FIRST_MS).unref();
  setInterval(run, EVERY_MS).unref();
}

module.exports = { start, check };
