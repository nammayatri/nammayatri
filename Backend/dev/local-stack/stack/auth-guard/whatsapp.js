'use strict';
/**
 * The WhatsApp Cloud API webhook -- where Meta delivers the messages people
 * send to Movin's WhatsApp number (+213 783 07 91 61, "MovinApp").
 *
 * ── Why here, in the guard ──────────────────────────────────────────────────
 * The plan (2026-09-27) is sign-in by WhatsApp with no template: the app opens
 * WhatsApp to our number with `MOVIN 483920` already typed, the passenger
 * presses Send, and the message proves he holds that number -- the sender is
 * WhatsApp's word, not something he typed. Messages people send us are free
 * and need no approval from Meta. The guard owns sign-in sessions, so the
 * message lands next to the session waiting for it.
 *
 * Since 2026-09-27 (evening) the sign-in path reads it: server.js starts a
 * WhatsApp sign-in with `expect()`, asks `codeFrom()` whether the message has
 * come, and the verify route opens the session only when it has -- signed,
 * from the number signing in. When it arrives, the sender is answered on
 * WhatsApp so he knows to go back to the app. Free: it is a reply inside the
 * 24 hours his own message opened, which needs no template.
 *
 * ── The wrong WhatsApp (2026-12-16, the boss approved) ──────────────────────
 * After launch, people typed one number in the app and sent the code from a
 * WhatsApp on another -- a dual-SIM phone, WhatsApp on the other SIM. The code
 * is refused, as it must be, and they were told nothing: WhatsApp stayed
 * silent and the app kept waiting. Now, when a signed code arrives that a
 * sign-in is waiting for UNDER ANOTHER NUMBER, the sender is told so, once per
 * ten minutes. It never says which number, and it opens nothing: `codeFrom()`
 * still answers only for the number that sent. A code nobody is waiting for
 * (late, mistyped, already used) is still answered with silence -- "this code
 * is for another number" would be untrue there.
 *
 * ── The two halves of Meta's contract ───────────────────────────────────────
 *   GET  ?hub.mode=subscribe&hub.verify_token=…&hub.challenge=…
 *        Meta checking the URL when somebody presses "Verify and save". The
 *        token is ours (WHATSAPP_VERIFY_TOKEN); the answer is the challenge,
 *        as plain text, and nothing else.
 *   POST the messages, signed: X-Hub-Signature-256 is an HMAC-SHA256 of the
 *        raw body with the APP SECRET (not the access token). Checked whenever
 *        WHATSAPP_APP_SECRET is set. Until it is, messages are kept marked
 *        `signed: false`, and the sign-in path must refuse those -- anybody
 *        could post an unsigned one.
 *
 * Always 200 for a POST we could read, fast: Meta retries a slow or failed
 * delivery for days, and a retry storm is not a thing to invite.
 *
 * ── What is logged ──────────────────────────────────────────────────────────
 * Counts and the last three digits of a sender, never a message: this is
 * people's WhatsApp, and a log line is the one place nobody protects.
 */
const crypto = require('crypto');

const VERIFY_TOKEN = process.env.WHATSAPP_VERIFY_TOKEN || '';
const APP_SECRET = process.env.WHATSAPP_APP_SECRET || '';
/** For answering on WhatsApp. Without them the sign-in still works; nobody is answered. */
const TOKEN = process.env.WHATSAPP_TOKEN || '';
const PHONE_NUMBER_ID = process.env.WHATSAPP_PHONE_NUMBER_ID || '';
/** Movin's WhatsApp number, digits only -- where the app sends people. */
const NUMBER = (process.env.WHATSAPP_NUMBER || '').replace(/\D/g, '');
const GRAPH = 'https://graph.facebook.com/v21.0';

/**
 * One spelling of a number, whichever side wrote it. WhatsApp sends E.164
 * digits without the plus -- 22241234567, 213555123456 -- while the guard keeps
 * what the app sent: +22241234567, and for Algeria +2130555123456, WITH the
 * trunk zero the backend insists on. Both become country code + national
 * number with no trunk zero.
 */
function normal(number) {
  let d = String(number || '').replace(/\D/g, '');
  for (const cc of ['222', '213']) {
    if (d.startsWith(`${cc}0`)) d = cc + d.slice(cc.length + 1);
  }
  return d;
}

/** Sign-ins waiting for their message: number → the code it must carry. */
const expected = new Map();

/** How long a received message waits for the sign-in that asked for it. */
const KEEP_MS = 10 * 60 * 1000;
/** Enough for a busy morning; a flood cannot grow it past this. */
const KEEP_MAX = 5000;

/** Sender (digits, no +) → the latest message from him. */
const inbox = new Map();
/** Sender → when he was last told his code is for another number. */
const warned = new Map();
const WRONG_NUMBER =
  'Mova : ce code a été demandé pour un autre numéro. Pour vous connecter, entrez dans ' +
  'l’application le numéro de ce WhatsApp, ou choisissez la connexion par SMS.';
let received = 0;
let rejected = 0;

/**
 * `MOVA 483920`, however it was spaced or cased -- and `MOVIN 483920`, still.
 *
 * The word people send was MOVIN until 2026-10-21 (the product was Movin), and
 * every build already on a phone writes it, so BOTH are accepted, and will be:
 * dropping MOVIN would lock out whoever has not updated. What this server
 * tells the app to write (`expect`) is MOVA.
 */
const CODE = /\b(?:MOVA|MOVIN)\s*[-:]?\s*(\d{6})\b/i;

function prune(now) {
  for (const [from, m] of inbox) if (now - m.at > KEEP_MS) inbox.delete(from);
  for (const [from, e] of expected) if (now - e.at > KEEP_MS) expected.delete(from);
  for (const [from, at] of warned) if (now - at > KEEP_MS) warned.delete(from);
  while (warned.size > KEEP_MAX) warned.delete(warned.keys().next().value);
  while (expected.size > KEEP_MAX) expected.delete(expected.keys().next().value);
  while (inbox.size > KEEP_MAX) inbox.delete(inbox.keys().next().value);
}

/** Whether a sign-in under a number other than `from` is waiting for this code. */
function waitingElsewhere(code, from, now) {
  for (const [number, e] of expected) {
    if (number !== from && e.code === code && now - e.at <= KEEP_MS) return true;
  }
  return false;
}

/** The text messages in one delivery. Anything else (status, image) is counted and skipped. */
function messagesIn(payload) {
  const out = [];
  for (const entry of payload?.entry ?? []) {
    for (const change of entry?.changes ?? []) {
      if (change?.field !== 'messages') continue;
      for (const m of change?.value?.messages ?? []) {
        if (typeof m?.from !== 'string') continue;
        out.push({
          from: m.from.replace(/\D/g, ''),
          id: m.id,
          type: m.type,
          text: m.type === 'text' ? String(m.text?.body ?? '') : '',
          at: Number(m.timestamp) * 1000 || Date.now(),
        });
      }
    }
  }
  return out;
}

function signatureOk(raw, header) {
  if (typeof header !== 'string' || !header.startsWith('sha256=')) return false;
  const want = crypto.createHmac('sha256', APP_SECRET).update(raw).digest();
  const got = Buffer.from(header.slice(7), 'hex');
  return got.length === want.length && crypto.timingSafeEqual(got, want);
}

const mask = (from) => `…${from.slice(-3)}`;

/** GET: Meta's check of the URL. Returns [status, text]. */
function handshake(url) {
  const q = new URLSearchParams(url.split('?')[1] || '');
  if (!VERIFY_TOKEN) return [503, 'webhook not configured'];
  if (q.get('hub.mode') === 'subscribe' && q.get('hub.verify_token') === VERIFY_TOKEN) {
    console.log('[whatsapp] Meta verified the webhook URL');
    return [200, q.get('hub.challenge') || ''];
  }
  console.warn('[whatsapp] webhook check refused: wrong verify token');
  return [403, 'forbidden'];
}

/** POST: a delivery. Returns [status, text]. */
function deliver(raw, headers) {
  const signed = APP_SECRET !== '';
  if (signed && !signatureOk(raw, headers['x-hub-signature-256'])) {
    rejected += 1;
    console.warn('[whatsapp] delivery refused: bad signature');
    return [401, 'bad signature'];
  }
  let payload;
  try {
    payload = JSON.parse(raw.toString('utf8'));
  } catch {
    return [400, 'not json'];
  }
  const now = Date.now();
  prune(now);
  for (const m of messagesIn(payload)) {
    received += 1;
    const code = CODE.exec(m.text)?.[1] ?? null;
    const from = normal(m.from);
    inbox.set(from, { code, id: m.id, at: now, signed });
    const waiting = expected.get(from);
    if (signed && code && waiting && waiting.code === code && now - waiting.at <= KEEP_MS) {
      expected.delete(from);
      void answer(m.from, 'Mova : votre numéro est vérifié ✅ Retournez dans l’application.');
    } else if (signed && code && waitingElsewhere(code, from, now) && !warned.has(from)) {
      warned.set(from, now);
      void answer(m.from, WRONG_NUMBER);
      console.log(`[whatsapp] the code from ${mask(m.from)} is for another number: told him`);
    }
    console.log(
      `[whatsapp] message from ${mask(m.from)} (${m.type}${code ? ', with a sign-in code' : ''}` +
        `${signed ? '' : ', UNSIGNED'})`,
    );
  }
  return [200, 'ok'];
}

/**
 * For the sign-in path, when it exists: the code this number sent in the last
 * ten minutes, or null. Unsigned messages are never an answer.
 */
function codeFrom(number) {
  const m = inbox.get(normal(number));
  if (!m || !m.signed || Date.now() - m.at > KEEP_MS) return null;
  return m.code;
}

/** A reply inside the service window. Best effort: the sign-in never waits on it. */
async function answer(to, text) {
  if (!TOKEN || !PHONE_NUMBER_ID) return;
  try {
    const r = await fetch(`${GRAPH}/${PHONE_NUMBER_ID}/messages`, {
      method: 'POST',
      headers: { authorization: `Bearer ${TOKEN}`, 'content-type': 'application/json' },
      body: JSON.stringify({ messaging_product: 'whatsapp', to, type: 'text', text: { body: text } }),
      signal: AbortSignal.timeout(8000),
    });
    if (!r.ok) console.warn(`[whatsapp] reply to ${mask(to)} refused: ${r.status}`);
  } catch (e) {
    console.warn(`[whatsapp] reply to ${mask(to)} failed: ${e.message}`);
  }
}

/**
 * Only when every piece a trustworthy sign-in needs is present: a number to
 * send people to, and the app secret -- without it no message can be believed,
 * so offering the button would be offering something that can never finish.
 */
function ready() {
  return NUMBER !== '' && APP_SECRET !== '' && VERIFY_TOKEN !== '';
}

/** A sign-in is waiting for this code from this number. Returns the link that writes it. */
function expect(number, code) {
  expected.set(normal(number), { code, at: Date.now() });
  const text = `MOVA ${code}`;
  return { number: NUMBER, text, link: `https://wa.me/${NUMBER}?text=${encodeURIComponent(text)}` };
}

/** For /healthz: whether it is set up, and how much has come in. Never a secret. */
function health() {
  return {
    ready: ready(),
    verifyToken: VERIFY_TOKEN !== '',
    signatureChecked: APP_SECRET !== '',
    replies: TOKEN !== '' && PHONE_NUMBER_ID !== '',
    received,
    rejected,
    waiting: inbox.size,
  };
}

module.exports = { handshake, deliver, codeFrom, health, ready, expect, normal };
