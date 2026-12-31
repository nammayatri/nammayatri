'use strict';
// maps-shim answers a request it cannot read, and goes on answering.
//
//   node tests/maps-shim-bad-requests.test.js
//
// The real server.js runs as a process, with a scripted `pg` whose query on the
// deletion requests fails. Every request here must get an answer, and the same
// process must still be there at the end.
const net = require('net');
const path = require('path');
const { spawn } = require('child_process');
const fakes = require('./lib/fakes');

const SHIM = process.env.SHIM || path.join(__dirname, '..', 'stack', 'maps-shim', 'server.js');
const PRELOAD = path.join(__dirname, 'lib', 'fake-pg-preload.js');
const PORT = 8094;
const c = fakes.checker();

/** Sent by hand on a socket: Node's own client refuses some of these addresses. */
function ask(method, address, { token = '', body = '' } = {}) {
  return new Promise((resolve) => {
    const sock = net.connect(PORT, '127.0.0.1');
    let text = '';
    const done = () => resolve({ status: Number((/^HTTP\/1\.1 (\d+)/.exec(text) || [])[1] || 0), text });
    sock.setTimeout(6000, () => sock.destroy());
    sock.on('data', (d) => { text += d; });
    sock.on('error', done);
    sock.on('close', done);
    sock.write(`${method} ${address} HTTP/1.1\r\nhost: x\r\nconnection: close\r\n` +
      `${token ? `token: ${token}\r\n` : ''}content-length: ${Buffer.byteLength(body)}\r\n\r\n${body}`);
  });
}

(async () => {
  const who = await fakes.backends();
  who.riders.set('rider-token', '11111111-1111-1111-1111-111111111111');
  const shim = spawn(process.execPath, ['-r', PRELOAD, SHIM], {
    cwd: path.dirname(SHIM),
    env: {
      PATH: process.env.PATH, PORT: String(PORT), PG_URL: 'postgres://fake', FAKE_PG_FAIL: 'movin\\.deletion_request',
      OSRM_URL: 'http://127.0.0.1:9', MOCK_GOOGLE_URL: 'http://127.0.0.1:9', DRIVER_URL: who.url, RIDER_URL: who.url,
      REDIS_HOST: '127.0.0.1', REDIS_PORT: '9', WALLET_SWEEP_MS: '3600000', RESTRICTED_REFRESH_MS: '3600000',
      AVATAR_DIR: path.join(__dirname, 'no-such-folder'),
    },
    stdio: ['ignore', 'pipe', 'pipe'],
  });
  let log = '';
  let ended = false;
  shim.stdout.on('data', (d) => { log += d; });
  shim.stderr.on('data', (d) => { log += d; });
  shim.on('exit', () => { ended = true; });
  for (let i = 0; i < 80 && (await ask('GET', '/healthz')).status !== 200; i += 1) await new Promise((r) => setTimeout(r, 100));

  c.section('an address that cannot be read: 400');
  for (const [method, address] of [
    ['GET', '//'], ['GET', '/rating/driver/%FF'], ['GET', '/rating/phone/%'], ['GET', '/avatar/ride/%FF'],
    ['GET', '/avatar/driver/%E0%A4%A'], ['PUT', '/avatar/phone/%zz'], ['DELETE', '/avatar/driver/%FF'], ['GET', '/wallet/topup/%FF'],
  ]) {
    const r = await ask(method, address);
    c.ok(r.status === 400 && r.text.endsWith('{"error":"bad request"}'), `${method} ${address}`, `status ${r.status}`);
  }

  c.section('a readable address with nothing behind it: an answer');
  for (const address of ['/avatar/driver/%00', '/avatar/plate/%00', '/avatar/ride/%00', '/rating/driver/%00', '/rating/driver/%0d%0a',
    '/avatar/driver/..%2F..%2Fetc%2Fpasswd', '/wallet/topup/%00', '/wallet/done?x=%FF', '/fleet/nearby?lat=%FF', '/places/nearby?type=%00', '/directions/json?origin=%FF']) {
    const r = await ask('GET', address);
    c.ok(r.status >= 200 && r.status < 503, `GET ${address} (${r.status})`, `status ${r.status}`);
  }

  c.section('the database fails, or the body is not what is expected');
  for (const method of ['GET', 'POST', 'DELETE']) {
    const r = await ask(method, '/account/deletion-request', { token: 'rider-token', body: method === 'POST' ? '{}' : '' });
    c.ok(r.status === 500 && r.text.endsWith('{"error":"failed"}'), `${method} /account/deletion-request: 500, not silence`, `status ${r.status}`);
  }
  for (const body of ['null', '[]', '"x"', '{']) {
    for (const route of ['/internal/driver-push', '/internal/console-settings', '/internal/virtual-rider', '/internal/number-change',
      '/internal/driver-name', '/internal/ride-start-code', '/push/rider/v1/projects/p/messages:send', '/places/suggest', '/wallet/webhook', '/fleet/driver-alerts']) {
      const r = await ask('POST', route, { token: 'rider-token', body });
      c.ok(r.status > 0, `POST ${route} with ${body} (${r.status})`, 'no answer');
    }
  }

  c.section('afterwards');
  c.ok(!ended, 'the same process is still running', log.slice(-600));
  c.ok((await ask('GET', '/healthz')).status === 200, 'and it answers');
  c.ok(!/%FF|bad request/.test(log), 'a bad address leaves no line in the log');
  shim.kill();
  who.close();
  c.finish();
})().catch((e) => { console.error(e); process.exit(2); });
