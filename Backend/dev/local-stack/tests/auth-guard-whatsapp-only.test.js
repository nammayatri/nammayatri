// WhatsApp only, in both countries (the boss, 2026-11-29: « we start with
// WhatsApp only for both countries and leave SMS for later »).
//
// It is a setting, not a code path: `SMS_COUNTRIES` empty (no number is texted)
// and `SMS_INBOX_NUMBERS` empty (no office SIM). What this file proves is that
// the empty setting really means none -- it used to fall back to Mauritania --
// and that everything else keeps working: WhatsApp in both countries, a test
// number on the bypass list, and the apps' answer from /auth/channels.
const http = require('http');
const crypto = require('crypto');
const path = require('path');
const { spawn } = require('child_process');

const GUARD = path.join(__dirname, '..', 'stack', 'auth-guard', 'server.js');
const UP = 18126, RIDER = 18123, PORT = 18151;
let hits = 0;
const APP_SECRET = 'test-app-secret';

const fake = http.createServer((req, res) => {
  let b = '';
  req.on('data', (c) => (b += c));
  req.on('end', () => {
    res.setHeader('content-type', 'application/json');
    if (req.method === 'POST' && /^\/(ui|v2)\/auth\/?$/.test(req.url)) {
      hits += 1;
      return res.end(JSON.stringify({ authId: `auth-${hits}`, attempts: 3 }));
    }
    if (req.method === 'POST' && /\/verify$/.test(req.url)) {
      return res.end(JSON.stringify({ token: 'tok', person: {} }));
    }
    res.statusCode = 404;
    res.end('{}');
  });
});

let failed = 0;
let said = ''; // what the guard writes in its log
const check = (name, ok, detail) => {
  console.log(`${ok ? 'ok  ' : 'FAIL'} ${name}${ok ? '' : `  ${JSON.stringify(detail)}`}`);
  if (!ok) failed += 1;
};
const wait = (ms) => new Promise((r) => setTimeout(r, ms));
async function call(method, url, body) {
  const r = await fetch(`http://127.0.0.1:${PORT}${url}`, {
    method,
    headers: { 'content-type': 'application/json' },
    body: body ? JSON.stringify(body) : undefined,
  });
  const text = await r.text();
  let json = null;
  try { json = JSON.parse(text); } catch { /* plain text */ }
  return { status: r.status, json, text };
}

(async () => {
  await new Promise((r) => fake.listen(UP, '127.0.0.1', r));
  const guard = spawn(process.execPath, [GUARD], {
    env: {
      ...process.env,
      PORT: String(PORT),
      UPSTREAM_URL: `http://127.0.0.1:${UP}`,
      DRIVER_UPSTREAM_URL: `http://127.0.0.1:${UP}`,
      MOORSYL_API_KEY: '',
      OPEN_COUNTRIES: '+222,+213',
      // THE SETTINGS UNDER TEST: both empty, not absent.
      SMS_COUNTRIES: '',
      SMS_INBOX_NUMBERS: '',
      // A test number still gets through by its private code.
      SMS_BYPASS: '+2130555000197,+22222000701',
      SMS_BYPASS_CODE: '482916',
      WALLET_URL: 'http://127.0.0.1:1',
      WHATSAPP_VERIFY_TOKEN: 'vt',
      WHATSAPP_APP_SECRET: APP_SECRET,
      WHATSAPP_NUMBER: '213783079161',
    },
    stdio: ['ignore', 'pipe', 'pipe'],
  });
  guard.stdout.on('data', (d) => { said += d; });
  guard.stderr.on('data', (d) => { said += d; });
  await wait(1500);

  // What the apps ask before drawing the buttons.
  for (const prefix of ['/v2', '/ui']) {
    const ch = await call('GET', `${prefix}/auth/channels`);
    check(`${prefix}/auth/channels: no SMS, no SMS-to-us, WhatsApp on`,
      ch.status === 200 && JSON.stringify(ch.json) === JSON.stringify({ sms: [], smsIn: [], whatsapp: true }), ch);
  }
  const h = await call('GET', '/healthz');
  check('healthz: both countries open, no country texted',
    JSON.stringify(h.json.countries) === JSON.stringify({ open: ['+222', '+213'], sms: [] }), h.json.countries);

  // An SMS start is refused for BOTH countries, before the backend is asked,
  // for passengers (/v2) and for drivers (/ui).
  for (const [prefix, code, number] of [
    ['/v2', '+222', '22123456'],
    ['/v2', '+213', '0555123456'],
    ['/ui', '+222', '22123457'],
    ['/ui', '+213', '0555123457'],
  ]) {
    const before = hits;
    const sms = await call('POST', `${prefix}/auth`, { mobileCountryCode: code, mobileNumber: number, merchantId: 'm' });
    check(`${prefix} ${code} by SMS -> 403 SMS_NOT_AVAILABLE, backend never asked`,
      sms.status === 403 && sms.text.includes('SMS_NOT_AVAILABLE') && hits === before, { sms, hits });
  }

  // The same for « confirm by texting us »: there is no SIM any more.
  for (const [code, number] of [['+222', '22123458'], ['+213', '0555123458']]) {
    const sin = await call('POST', '/v2/auth/sms-in', { mobileCountryCode: code, mobileNumber: number, merchantId: 'm' });
    check(`${code} by SMS to us -> refused (no SIM)`, sin.status === 503 && sin.text.includes('SMS_IN_UNAVAILABLE'), sin);
  }

  // WhatsApp is the way in, in both countries, for both roles.
  for (const [prefix, code, number] of [
    ['/v2', '+222', '22123459'],
    ['/v2', '+213', '0555123459'],
    ['/ui', '+222', '22123460'],
    ['/ui', '+213', '0555123460'],
  ]) {
    const wa = await call('POST', `${prefix}/auth/whatsapp`, { mobileCountryCode: code, mobileNumber: number, merchantId: 'm' });
    const w = wa.json && wa.json.whatsapp;
    check(`${prefix} ${code} by WhatsApp -> 200 with a code and a wa.me link`,
      wa.status === 200 && w && /^\d{6}$/.test(w.code) && /^https:\/\/wa\.me\//.test(w.link), wa);
  }

  // The whole sign-in for a MAURITANIAN number -- the live country, and the one
  // the WhatsApp proof of 2026-11-26 did not cover: 8 digits, no trunk zero.
  const mr = await call('POST', '/v2/auth/whatsapp', { mobileCountryCode: '+222', mobileNumber: '41999999', merchantId: 'm' });
  const mrId = mr.json.authId;
  const mrCode = mr.json.whatsapp.code;
  const mrDone = () => call('GET', `/v2/auth/${mrId}/whatsapp`).then((r) => r.json && r.json.confirmed);
  check('a Mauritanian number is not confirmed before its message', (await mrDone()) === false);
  const delivery = (from, text) => JSON.stringify({
    object: 'whatsapp_business_account',
    entry: [{ changes: [{ field: 'messages', value: { messages: [
      { from, id: `wamid.${Math.random()}`, timestamp: String(Math.floor(Date.now() / 1000)), type: 'text', text: { body: text } },
    ] } }] }],
  });
  const deliver = (raw) => fetch(`http://127.0.0.1:${PORT}/whatsapp/webhook`, {
    method: 'POST',
    headers: { 'content-type': 'application/json', 'x-hub-signature-256': 'sha256=' + crypto.createHmac('sha256', APP_SECRET).update(raw).digest('hex') },
    body: raw,
  });
  await deliver(delivery('22241999998', `MOVA ${mrCode}`));
  check('the right code from ANOTHER Mauritanian number confirms nothing', (await mrDone()) === false);
  await deliver(delivery('22241999999', `MOVA ${mrCode}`));
  check('signed message from +222 41999999 with the code -> confirmed', (await mrDone()) === true);

  // A resend would text a code: refused for a Mauritanian session too.
  const s = await call('POST', '/v2/auth/whatsapp', { mobileCountryCode: '+222', mobileNumber: '22123461', merchantId: 'm' });
  const rs = await call('POST', `/v2/auth/otp/${s.json.authId}/resend`);
  check('resend on a +222 session -> 403 SMS_NOT_AVAILABLE, nothing sent',
    rs.status === 403 && rs.text.includes('SMS_NOT_AVAILABLE'), rs);

  // The owner's test numbers still start, as they always did where we do not text.
  const before = hits;
  const test = await call('POST', '/v2/auth', { mobileCountryCode: '+213', mobileNumber: '0555000197', merchantId: 'm' });
  check('a bypass-listed test number can still start', test.status === 200 && hits === before + 1, test);

  // The Play review account (2026-11-30): three wrong codes lock the session, and
  // « Renvoyer le code » must still work for it -- with SMS off, a resend used to
  // be refused for EVERY +222 session, exempt or not, and the reviewer waited 15 minutes.
  const rv = await call('POST', '/v2/auth', { mobileCountryCode: '+222', mobileNumber: '22000701', merchantId: 'm' });
  check('the review number starts (200, an authId)', rv.status === 200 && rv.json && rv.json.authId, rv);
  const rid = rv.json.authId;
  const wrong = [];
  for (let i = 0; i < 3; i += 1) wrong.push((await call('POST', `/v2/auth/${rid}/verify`, { otp: '000000', deviceToken: 'd' })).status);
  check('three wrong codes: 400, 400, then locked (429)', JSON.stringify(wrong) === JSON.stringify([400, 400, 429]), wrong);
  const locked = await call('POST', `/v2/auth/${rid}/verify`, { otp: '482916', deviceToken: 'd' });
  check('locked: even the right code is refused (429)', locked.status === 429, locked);
  const again = await call('POST', `/v2/auth/${rid}/resend`.replace('/auth/', '/auth/otp/'));
  check('« Renvoyer le code » on the exempt number -> 200, nothing sent', again.status === 200 && again.json && again.json.authId === rid, again);
  const okv = await call('POST', `/v2/auth/${rid}/verify`, { otp: '482916', deviceToken: 'd' });
  check('after the resend the private code signs in (200, a token)', okv.status === 200 && okv.json && okv.json.token, okv);
  // The cap still holds.
  const cap = await call('POST', '/v2/auth', { mobileCountryCode: '+222', mobileNumber: '22000701', merchantId: 'm' });
  const statuses = [];
  for (let i = 0; i < 4; i += 1) statuses.push((await call('POST', `/v2/auth/otp/${cap.json.authId}/resend`)).status);
  check('the resend cap still applies to it: 200, 200, 200, then 429', JSON.stringify(statuses) === JSON.stringify([200, 200, 200, 429]), statuses);

  // docs/logs.md: the exempt numbers too, in the line at the start and after it.
  check('no whole number in the log', /2 number\(s\) EXEMPT/.test(said) && !/\d{8,}/.test(said), (said.match(/.*\d{8,}.*/g) || []).length);

  guard.kill();
  fake.close();
  console.log(failed ? `${failed} FAILED` : 'ALL PASSED');
  process.exitCode = failed ? 1 : 0;
})().catch((e) => {
  console.error(e);
  process.exit(2);
});
