'use strict';
/**
 * ── A driver's name, in any alphabet (2026-12-21, the owner's decision) ─────
 * After launch, about one new Algerian driver in two could not save his name.
 * The driver server we run (upstream 03a7531) takes a first name only if it is
 * three characters or more of A-Z and spaces, and a last name only if it is
 * not empty and the same -- its refusal reads `firstName matches regex
 * /^[ A-Za-z]*$/`. So « عائشة », « Aïcha », « Rédha », « Ben-Ali » and
 * « N'Diaye » were all refused, and so was a driver who left the last name
 * empty, which the app marks « Facultatif » and still sent as "".
 *
 * Our rule instead, in the app (`src/lib/driver/name-rule.ts`) and here:
 *   - letters of any alphabet (with their accents and marks), words separated
 *     by one space, hyphen or apostrophe;
 *   - no digits (NAME_HAS_DIGITS), nothing else (NAME_BAD_CHARACTER);
 *   - a first name of 3 letters at least (FIRST_NAME_TOO_SHORT), a last name
 *     of 2 (LAST_NAME_TOO_SHORT: Ba, Sy, Ly are Mauritanian family names);
 *   - 50 characters at most each (NAME_TOO_LONG).
 * A refusal is 400 `{errorCode: 'INVALID_NAME', errorMessage: <the reason>}`,
 * and the app says the reason in words.
 *
 * ── How a name the driver server would refuse is still saved ────────────────
 *   POST /ui/driver/profile  {firstName, lastName, ...}
 * Empty names are dropped first (an empty last name means "none", not ""). A
 * name the driver server takes goes on to it unchanged, as before. One it
 * would refuse is written by maps-shim (`/internal/driver-name`, loopback
 * only), for the driver his OWN token belongs to, into the same two columns;
 * the rest of the request then goes on to the driver server without the
 * names, so the app still gets the driver server's own answer, read after
 * the write. The day the backend is rebuilt for another reason, its rule
 * becomes this one and this file goes.
 *
 * Fails CLOSED: maps-shim unreachable or refusing -> 502, nothing half-saved.
 * Names are never logged.
 */
const { WALLET_URL: SHIM_URL } = require('./driver-rules'); // the same maps-shim
const PROFILE = /^\/ui\/driver\/profile\/?$/;

const WORD = '[\\p{L}\\p{M}]+';
const SHAPE = new RegExp(`^${WORD}(?:[ '’-]${WORD})*$`, 'u');
const LETTER = /\p{L}/gu;
const DIGIT = /\p{N}/u;
const MAX = 50;
const ASCII = /^[ A-Za-z]*$/;

/** One spelling: composed accents, no outer spaces, one space between words. */
function clean(s) {
  return String(s).normalize('NFC').trim().replace(/\s+/g, ' ');
}

const letters = (s) => (s.match(LETTER) || []).length;

/** The reason one name is refused, or null. */
function problem(name, minLetters, tooShort) {
  if (DIGIT.test(name)) return 'NAME_HAS_DIGITS';
  if (name.length > MAX) return 'NAME_TOO_LONG';
  if (!SHAPE.test(name)) return 'NAME_BAD_CHARACTER';
  if (letters(name) < minLetters) return tooShort;
  return null;
}

/** The reason these names are refused, or null. Either may be undefined (not sent). */
function nameProblem(first, last) {
  if (first !== undefined) {
    const p = problem(first, 3, 'FIRST_NAME_TOO_SHORT');
    if (p) return p;
  }
  if (last !== undefined) return problem(last, 2, 'LAST_NAME_TOO_SHORT');
  return null;
}

/** Whether the driver server's own rule takes these, so they can go to it as they are. */
function serverTakes(first, last) {
  const okFirst = first === undefined || (first.length >= 3 && ASCII.test(first));
  const okLast = last === undefined || (last.length > 0 && ASCII.test(last));
  return okFirst && okLast;
}

/**
 * What to do with this request:
 *   {body}             forward this body (maybe the one that came)
 *   {refuse: reason}   answer 400 INVALID_NAME
 *   {fail: true}       maps-shim could not save it: answer 502
 */
async function driverName(pathname, method, body, token) {
  if (method !== 'POST' || !PROFILE.test(pathname)) return { body };
  let parsed;
  try {
    parsed = JSON.parse(body.toString('utf8'));
  } catch {
    return { body };
  }
  if (!parsed || typeof parsed !== 'object' || Array.isArray(parsed)) return { body };
  if (typeof parsed.firstName !== 'string' && typeof parsed.lastName !== 'string') return { body };

  const out = { ...parsed };
  for (const k of ['firstName', 'middleName', 'lastName']) {
    if (typeof out[k] !== 'string') continue;
    out[k] = clean(out[k]);
    if (out[k] === '') delete out[k];
  }
  const first = typeof out.firstName === 'string' ? out.firstName : undefined;
  const last = typeof out.lastName === 'string' ? out.lastName : undefined;

  const reason = nameProblem(first, last);
  if (reason) {
    console.log(`[guard] driver: name refused (${reason})`);
    return { refuse: reason };
  }
  if (serverTakes(first, last)) return { body: Buffer.from(JSON.stringify(out), 'utf8') };

  try {
    const r = await fetch(`${SHIM_URL}/internal/driver-name`, {
      method: 'POST',
      headers: { 'content-type': 'application/json' },
      body: JSON.stringify({ token: String(token || ''), firstName: first, lastName: last }),
      signal: AbortSignal.timeout(4000),
    });
    if (!r.ok) {
      console.warn(`[guard] driver: name not saved by maps-shim (${r.status})`);
      return { fail: true };
    }
  } catch (err) {
    console.warn(`[guard] driver: name not saved, maps-shim unreachable (${err.message})`);
    return { fail: true };
  }
  console.log('[guard] driver: a name outside A-Z saved by maps-shim');
  delete out.firstName;
  delete out.lastName;
  return { body: Buffer.from(JSON.stringify(out), 'utf8') };
}

module.exports = { driverName, nameProblem, serverTakes, clean };
