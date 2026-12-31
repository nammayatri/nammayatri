'use strict';
/**
 * A driver's name the driver server's own rule refuses, saved here for the
 * auth guard (2026-12-21, the owner's decision: Arabic letters, accents,
 * hyphens and apostrophes are names too). The whole story, and the rule, are
 * in `auth-guard/driver-name.js`; this is only the write.
 *
 *   POST /internal/driver-name  {token, firstName?, lastName?}
 *     200 {ok: true}                 saved
 *     400 {error: 'bad_name'}        not a name (the guard checked it already)
 *     401 {error: 'sign in first'}   the token is nobody's
 *
 * Loopback only (server.js), like /internal/ride-start-code: the guard is the
 * one caller. The driver is whoever the driver server says the token belongs
 * to (identity.driverFromToken): the id is never an input. Only the two name
 * columns and `updated_at` are written, the same columns the driver server
 * writes; no Redis entry holds a person, so nothing has to be dropped after.
 * Names are never logged.
 */
const identity = require('./identity');

/** A last line of defence, not the rule: the guard applies the rule. */
function plausible(s) {
  return typeof s === 'string' && s.length > 0 && s.length <= 50 && !/[\p{N}\p{C}]/u.test(s);
}

async function saveName(pool, driverUrl, token, firstName, lastName) {
  if (!pool) return { status: 503, body: { error: 'unavailable' } };
  const hasFirst = firstName !== undefined && firstName !== null;
  const hasLast = lastName !== undefined && lastName !== null;
  if (!hasFirst && !hasLast) return { status: 400, body: { error: 'bad_name' } };
  if ((hasFirst && !plausible(firstName)) || (hasLast && !plausible(lastName))) {
    return { status: 400, body: { error: 'bad_name' } };
  }
  const driver = await identity.driverFromToken(driverUrl, typeof token === 'string' ? token : '');
  if (!driver) return { status: 401, body: { error: 'sign in first' } };
  const { rowCount } = await pool.query(
    `UPDATE atlas_driver_offer_bpp.person
        SET first_name = CASE WHEN $2 THEN $3 ELSE first_name END,
            last_name  = CASE WHEN $4 THEN $5 ELSE last_name END,
            updated_at = now()
      WHERE id = $1`,
    [driver.id, hasFirst, hasFirst ? firstName : null, hasLast, hasLast ? lastName : null],
  );
  if (rowCount !== 1) return { status: 401, body: { error: 'sign in first' } };
  console.log(`[driver-name] saved for driver …${driver.id.slice(-4)}`);
  return { status: 200, body: { ok: true } };
}

module.exports = { saveName };
