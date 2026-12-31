'use strict';
// A driver's name through the auth guard (2026-12-21, the owner's decision):
// Arabic letters, accents, hyphens and apostrophes accepted, digits refused,
// a clear reason for every refusal, an empty last name treated as none.
// Against a fake driver server and a fake maps-shim, so every request each of
// them receives is seen. The names are invented.
const http = require('http');
const path = require('path');
const { spawn } = require('child_process');

const GUARD = path.join(__dirname, '..', 'stack', 'auth-guard', 'server.js');
const UP = 18216, SHIM = 18230, RIDER = 18213, PORT = 18241;

const upGot = [];
const shimGot = [];
let shimStatus = 200;

function server(port, onBody) {
  const s = http.createServer((req, res) => {
    let b = '';
    req.on('data', (c) => (b += c));
    req.on('end', () => {
      let j = null;
      try { j = JSON.parse(b); } catch { /* none */ }
      onBody(req, j, res);
    });
  });
  return new Promise((r) => s.listen(port, '127.0.0.1', () => r(s)));
}

let failed = 0;
const check = (name, ok, detail) => {
  console.log(`${ok ? 'ok  ' : 'FAIL'} ${name}${ok ? '' : `  ${JSON.stringify(detail)}`}`);
  if (!ok) failed += 1;
};
const wait = (ms) => new Promise((r) => setTimeout(r, ms));
async function save(body, token = 'tok-d1') {
  upGot.length = 0;
  shimGot.length = 0;
  const r = await fetch(`http://127.0.0.1:${PORT}/ui/driver/profile`, {
    method: 'POST',
    headers: { 'content-type': 'application/json', token },
    body: JSON.stringify(body),
  });
  const text = await r.text();
  let json = null;
  try { json = JSON.parse(text); } catch { /* text */ }
  return { status: r.status, json };
}

(async () => {
  const up = await server(UP, (req, j, res) => {
    upGot.push({ url: req.url, method: req.method, body: j });
    res.setHeader('content-type', 'application/json');
    res.end(JSON.stringify({ id: 'd1', firstName: 'from-the-driver-server' }));
  });
  const shim = await server(SHIM, (req, j, res) => {
    shimGot.push({ url: req.url, body: j });
    res.statusCode = shimStatus;
    res.setHeader('content-type', 'application/json');
    res.end(JSON.stringify(shimStatus === 200 ? { ok: true } : { error: 'x' }));
  });
  const guard = spawn(process.execPath, [GUARD], {
    env: {
      ...process.env,
      PORT: String(PORT),
      UPSTREAM_URL: `http://127.0.0.1:${RIDER}`,
      DRIVER_UPSTREAM_URL: `http://127.0.0.1:${UP}`,
      WALLET_URL: `http://127.0.0.1:${SHIM}`,
      MOORSYL_API_KEY: '',
      OPEN_COUNTRIES: '+222,+213',
    },
    stdio: ['ignore', 'pipe', 'pipe'],
  });
  let log = '';
  guard.stdout.on('data', (d) => { log += d; });
  guard.stderr.on('data', (d) => { log += d; });
  await wait(1500);

  // ── what the driver server takes goes to it, as before ───────────────────
  let r = await save({ firstName: 'Mohamed', lastName: 'Benali' });
  check('Latin names: forwarded with the names, maps-shim not asked',
    r.status === 200 && upGot.length === 1 && upGot[0].body.firstName === 'Mohamed' && upGot[0].body.lastName === 'Benali' && shimGot.length === 0,
    { r, upGot, shimGot });

  r = await save({ firstName: 'Mohamed', lastName: '' });
  check('an EMPTY last name (the app marks it optional): dropped, not refused',
    r.status === 200 && upGot.length === 1 && !('lastName' in upGot[0].body) && upGot[0].body.firstName === 'Mohamed' && shimGot.length === 0,
    { r, upGot });

  r = await save({ firstName: 'Oumar', lastName: 'Ba' });
  check('a two-letter family name (Ba, Sy, Ly in Mauritania): accepted, and forwarded',
    r.status === 200 && upGot.length === 1 && upGot[0].body.lastName === 'Ba' && shimGot.length === 0, { r, upGot });

  r = await save({ firstName: '  Mohamed   Amine ', lastName: ' Benali ' });
  check('spaces tidied: one between words, none outside',
    upGot[0] && upGot[0].body.firstName === 'Mohamed Amine' && upGot[0].body.lastName === 'Benali', upGot);

  // ── what it would refuse is saved by maps-shim ───────────────────────────
  for (const [label, first, last] of [
    ['Arabic', 'عائشة', 'بن علي'],
    ['accents', 'Aïcha', 'Rédha'],
    ['a hyphen', 'Mohamed', 'Ben-Ali'],
    ['an apostrophe', 'Fatou', "N'Diaye"],
  ]) {
    r = await save({ firstName: first, lastName: last });
    check(`${label}: saved by maps-shim with the driver's own token, then the rest forwarded WITHOUT the names`,
      r.status === 200 && shimGot.length === 1 && shimGot[0].url === '/internal/driver-name' &&
        shimGot[0].body.token === 'tok-d1' && shimGot[0].body.firstName === first && shimGot[0].body.lastName === last &&
        upGot.length === 1 && !('firstName' in upGot[0].body) && !('lastName' in upGot[0].body) &&
        r.json && r.json.firstName === 'from-the-driver-server',
      { label, r, shimGot, upGot });
  }

  r = await save({ firstName: 'Aïcha', lastName: '' });
  check('accented first name, empty last name: only the first name to maps-shim',
    r.status === 200 && shimGot.length === 1 && shimGot[0].body.firstName === 'Aïcha' && !('lastName' in shimGot[0].body), { shimGot });

  r = await save({ firstName: 'A\u0308icha' });
  check('a decomposed accent is composed before it is saved',
    shimGot[0] && shimGot[0].body.firstName === 'Äicha', shimGot);

  // ── refused, with the reason, and nobody asked ───────────────────────────
  for (const [label, body, reason] of [
    ['a digit in the first name', { firstName: 'Mohamed2', lastName: 'Benali' }, 'NAME_HAS_DIGITS'],
    ['a digit in the last name', { firstName: 'Mohamed', lastName: 'Ben1' }, 'NAME_HAS_DIGITS'],
    ['Arabic digits', { firstName: 'محمد٣' }, 'NAME_HAS_DIGITS'],
    ['a first name of 2 letters', { firstName: 'Mo', lastName: 'Benali' }, 'FIRST_NAME_TOO_SHORT'],
    ['a last name of 1 letter', { firstName: 'Mohamed', lastName: 'B' }, 'LAST_NAME_TOO_SHORT'],
    ['a symbol', { firstName: 'Moh@med' }, 'NAME_BAD_CHARACTER'],
    ['a hyphen with no word after it', { firstName: 'Ben-' }, 'NAME_BAD_CHARACTER'],
    ['51 letters', { firstName: 'a'.repeat(51) }, 'NAME_TOO_LONG'],
  ]) {
    r = await save(body);
    check(`${label}: 400 INVALID_NAME ${reason}, neither the driver server nor maps-shim asked`,
      r.status === 400 && r.json && r.json.errorCode === 'INVALID_NAME' && r.json.errorMessage === reason &&
        upGot.length === 0 && shimGot.length === 0,
      { label, r, upGot, shimGot });
  }

  // ── fails closed ─────────────────────────────────────────────────────────
  shimStatus = 401;
  r = await save({ firstName: 'Aïcha' });
  check('maps-shim refuses (a forged token): 502, and the driver server is not asked',
    r.status === 502 && upGot.length === 0, { r, upGot });
  shimStatus = 200;

  // ── nothing else changes ─────────────────────────────────────────────────
  r = await save({ deviceToken: 'push-token' });
  check('a profile request without names: forwarded exactly as it came, maps-shim not asked',
    r.status === 200 && upGot.length === 1 && JSON.stringify(upGot[0].body) === JSON.stringify({ deviceToken: 'push-token' }) && shimGot.length === 0,
    { upGot, shimGot });

  check('names are never written to the log',
    !/Aïcha|عائشة|Benali|Mohamed|Diaye/.test(log), log.split('\n').filter((l) => /driver/.test(l)));

  guard.kill();
  up.close();
  shim.close();
  console.log(failed ? `${failed} FAILED` : 'ALL PASSED');
  process.exitCode = failed ? 1 : 0;
})().catch((e) => {
  console.error(e);
  process.exit(2);
});
