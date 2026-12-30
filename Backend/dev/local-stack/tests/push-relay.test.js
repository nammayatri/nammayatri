'use strict';
// Local test of maps-shim/push-relay.js with a fake Firebase and a fake APNs.
// No network, no real key, no server: proves the request shapes before deploy.
//   node ~/push-relay-test.js
const crypto = require('crypto');
const fs = require('fs');
const http = require('http');
const http2 = require('http2');
const os = require('os');
const path = require('path');
const { execFileSync } = require('child_process');

let failed = 0;
const ok = (cond, label, detail = '') => {
  console.log(`${cond ? '  ok  ' : '  BAD '} ${label}${detail ? '  -- ' + detail : ''}`);
  if (!cond) failed = 1;
};

const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'relay-'));
const apnsDir = path.join(tmp, 'apns');

// ── fake Firebase ───────────────────────────────────────────────────────────
let fcmSeen = null;
const fcm = http.createServer((req, res) => {
  const chunks = [];
  req.on('data', (c) => chunks.push(c));
  req.on('end', () => {
    fcmSeen = { url: req.url, auth: req.headers.authorization, body: Buffer.concat(chunks).toString() };
    res.writeHead(200, { 'content-type': 'application/json' });
    res.end('{"name":"projects/movin-dz/messages/0:fake"}');
  });
});

// ── fake APNs (TLS http2, self-signed) ──────────────────────────────────────
execFileSync('openssl', ['req', '-x509', '-newkey', 'rsa:2048', '-nodes', '-days', '1',
  '-subj', '/CN=localhost', '-keyout', path.join(tmp, 'tls.key'), '-out', path.join(tmp, 'tls.crt')],
  { stdio: 'ignore' });
let apnsSeen = null;
let apnsStatus = 200;
const apns = http2.createSecureServer({
  key: fs.readFileSync(path.join(tmp, 'tls.key')),
  cert: fs.readFileSync(path.join(tmp, 'tls.crt')),
});
apns.on('stream', (stream, headers) => {
  let body = '';
  stream.setEncoding('utf8');
  stream.on('data', (c) => (body += c));
  stream.on('end', () => {
    apnsSeen = { headers, body };
    stream.respond({ ':status': apnsStatus });
    stream.end(apnsStatus === 200 ? '' : '{"reason":"BadDeviceToken"}');
  });
});

function post(port, pathName, obj, auth) {
  return new Promise((resolve, reject) => {
    const body = JSON.stringify(obj);
    const req = http.request({ host: '127.0.0.1', port, path: pathName, method: 'POST',
      headers: { 'content-type': 'application/json', ...(auth ? { authorization: auth } : {}) } },
    (res) => {
      let data = '';
      res.on('data', (c) => (data += c));
      res.on('end', () => resolve({ status: res.statusCode, body: data }));
    });
    req.on('error', reject);
    req.end(body);
  });
}

const listen = (server) => new Promise((r) => server.listen(0, '127.0.0.1', () => r(server.address().port)));

(async () => {
  const fcmPort = await listen(fcm);
  const apnsPort = await listen(apns);

  process.env.FCM_ORIGIN = `http://127.0.0.1:${fcmPort}`;
  process.env.APNS_DIR = apnsDir;
  process.env.NODE_TLS_REJECT_UNAUTHORIZED = '0';
  // Relative to this file, so the test runs from a clone as well as from home.
  const relay = require(path.join(__dirname, '..', 'stack', 'maps-shim', 'push-relay.js'));

  const server = http.createServer((req, res) => relay.handle(req, res, new URL(req.url, 'http://x')));
  const port = await listen(server);
  const P = '/v1/projects/movin-dz/messages:send';
  const hex = 'ab'.repeat(32);
  const android = (token, type) => ({ message: { token, android: { data: { notification_type: type } } } });

  console.log('== parsing');
  ok(relay.iosTarget(`apns:ar:${hex}`)?.lang === 'ar', 'tagged token -> ar');
  ok(relay.iosTarget(hex)?.lang === 'fr', 'bare 64-hex token -> fr (older builds)');
  ok(relay.iosTarget('fcmTok:APA91b' + 'x'.repeat(140)) === null, 'FCM token -> not iOS');
  ok(relay.readType({ a: { android: { data: { notification_type: 'TRIP_STARTED' } } } }) === 'TRIP_STARTED',
    'readType finds a nested notification_type');

  console.log('== Android token: to Firebase, with the type and nothing else');
  const fcmToken = 'dXk:APA91b' + 'y'.repeat(140);
  const sent = android(fcmToken, 'DRIVER_ASSIGNMENT');
  let r = await post(port, `/push/rider${P}`, sent, 'Bearer google-oauth');
  ok(r.status === 200, 'relay answers with Firebase status', `${r.status} ${r.body}`);
  ok(fcmSeen && fcmSeen.url === P, 'path forwarded', fcmSeen && fcmSeen.url);
  ok(fcmSeen && fcmSeen.auth === 'Bearer google-oauth', 'authorization forwarded');
  ok(fcmSeen && fcmSeen.body === JSON.stringify(sent), 'a message that is only a token and a type arrives as it was');

  // What the engine really sends (2026-12-30): the whole request, for a driver;
  // the driver, for a passenger. None of it may leave this server.
  const secrets = ['12 rue des Freres', 'Bab Ezzouar', '36.7538', '3.0588', 'Karim', 'will be your driver',
    'req-7f3a', '450', 'Clio', '0555'];
  const engine = (type, entity, body) => ({ message: {
    token: fcmToken,
    notification: { title: 'Karim', body },
    data: { note: 'Bab Ezzouar' },
    apns: { payload: { aps: { alert: { title: 'x', body }, data: { notification_type: type, entity_data: entity } } } },
    android: { priority: 'HIGH', notification: { body }, data: {
      notification_type: type, show_notification: 'true', entity_type: 'SearchRequest', entity_ids: 'req-7f3a',
      entity_data: JSON.stringify(entity), notification_json: JSON.stringify({ title: 'x', body }) } },
    a_field_added_one_day: 'Karim 0555',
  } });
  const request = { fromLocation: { lat: 36.7538, lon: 3.0588, full_address: '12 rue des Freres' },
    toLocation: { full_address: 'Bab Ezzouar' }, baseFare: 450 };
  const offer = [{ quoteDetails: { contents: { driverName: 'Karim', vehicleDesc: 'Clio' } } }];
  for (const [side, type, entity, body] of [
    ['driver', 'NEW_RIDE_AVAILABLE', request, 'A new ride for 450'],
    ['rider', 'DRIVER_QUOTE_INCOMING', offer, 'There are new driver offers!'],
    ['rider', 'DRIVER_ASSIGNMENT', {}, 'Karim will be your driver for this trip.'],
  ]) {
    fcmSeen = null;
    r = await post(port, `/push/${side}${P}`, engine(type, entity, body), 'Bearer google-oauth');
    const leaked = secrets.filter((x) => fcmSeen && fcmSeen.body.includes(x));
    ok(r.status === 200 && fcmSeen && leaked.length === 0, `${type}: no address, place, name, car, price or id`, leaked.join(', '));
    ok(fcmSeen && fcmSeen.body === JSON.stringify({ message: { token: fcmToken,
      android: { data: { notification_type: type }, priority: 'high' } } }), `${type}: exactly the token, the type and the urgency`);
  }

  fcmSeen = null;
  for (const [what, bad] of [
    ['no type', { message: { token: fcmToken, android: { data: { entity_data: 'Karim' } } } }],
    ['a sentence in place of the type', android(fcmToken, 'Karim is your driver')],
    ['no token', { message: { android: { data: { notification_type: 'TRIP_STARTED' } } } }],
    ['no message', { hello: 'Karim' }],
  ]) {
    r = await post(port, `/push/rider${P}`, bad, 'Bearer g');
    ok(r.status === 400 && fcmSeen === null, `${what}: refused, and nothing goes to Google`, String(r.status));
  }

  console.log('== iPhone token, no key installed');
  fcmSeen = null;
  r = await post(port, `/push/rider${P}`, android(`apns:fr:${hex}`, 'DRIVER_ASSIGNMENT'), 'Bearer g');
  ok(r.status === 503, 'answers 503 when APNs is not configured', r.body);
  ok(fcmSeen === null, 'and never goes to Firebase');

  console.log('== iPhone token, silent type');
  r = await post(port, `/push/rider${P}`, android(`apns:fr:${hex}`, 'TRIP_STARTED'), 'Bearer g');
  ok(r.status === 200, 'silent type -> 200 and nothing sent', r.body);

  console.log('== iPhone token, key installed');
  fs.mkdirSync(apnsDir, { recursive: true });
  const { privateKey, publicKey } = crypto.generateKeyPairSync('ec', { namedCurve: 'P-256' });
  fs.writeFileSync(path.join(apnsDir, 'key.p8'), privateKey.export({ type: 'pkcs8', format: 'pem' }));
  fs.writeFileSync(path.join(apnsDir, 'config.json'), JSON.stringify({
    keyId: 'KEY1234567', teamId: '3T75H4J6T7', topic: 'net.movinapp.app',
    host: `https://127.0.0.1:${apnsPort}`,
  }));
  ok(relay.status().apns === true, 'status() reports apns: true');

  r = await post(port, `/push/driver${P}`, android(`apns:ar:${hex}`, 'DRIVER_ASSIGNMENT'), 'Bearer g');
  ok(r.status === 200, 'driver DRIVER_ASSIGNMENT delivered', `${r.status} ${r.body}`);
  const h = apnsSeen && apnsSeen.headers;
  ok(h && h[':path'] === `/3/device/${hex}`, 'APNs path is the bare device token', h && h[':path']);
  ok(h && h['apns-topic'] === 'net.movinapp.app', 'apns-topic');
  ok(h && h['apns-push-type'] === 'alert', 'apns-push-type alert');
  const payload = apnsSeen && JSON.parse(apnsSeen.body);
  ok(payload && payload.aps.alert.title === 'تم قبول عرضك', 'Arabic DRIVER title', payload && payload.aps.alert.title);
  ok(payload && payload.type === 'DRIVER_ASSIGNMENT', 'type carried for the app');
  ok(!h['apns-collapse-id'], 'no collapse id for an ordinary alert');

  // A request waiting (2026-11-30): shown to a driver, in his language, one slot.
  r = await post(port, `/push/driver${P}`, android(`apns:fr:${hex}`, 'NEW_RIDE_AVAILABLE'), 'Bearer g');
  ok(r.status === 200 && JSON.parse(apnsSeen.body).aps.alert.title === 'Nouvelle demande de course',
    'driver NEW_RIDE_AVAILABLE -> French alert', r.body);
  ok(apnsSeen.headers['apns-collapse-id'] === 'new-ride-request', 'requests share one slot (apns-collapse-id)');
  r = await post(port, `/push/rider${P}`, android(`apns:fr:${hex}`, 'NEW_RIDE_AVAILABLE'), 'Bearer g');
  ok(r.status === 200 && JSON.parse(r.body).name.startsWith('relay/silent'), 'a rider is never told (silent)', r.body);

  // The provider token must verify against the public half of the key.
  const [head, claims, sig] = String(h && h.authorization).replace(/^bearer /, '').split('.');
  const verified = crypto.verify('sha256', Buffer.from(`${head}.${claims}`),
    { key: publicKey, dsaEncoding: 'ieee-p1363' }, Buffer.from(sig || '', 'base64url'));
  const decoded = JSON.parse(Buffer.from(head, 'base64url').toString());
  const claimSet = JSON.parse(Buffer.from(claims, 'base64url').toString());
  ok(verified, 'ES256 provider token verifies');
  ok(decoded.kid === 'KEY1234567' && claimSet.iss === '3T75H4J6T7', 'kid and iss', JSON.stringify([decoded, claimSet]));

  r = await post(port, `/push/rider${P}`, android(hex, 'DRIVER_HAS_REACHED'), 'Bearer g');
  ok(r.status === 200 && JSON.parse(apnsSeen.body).aps.alert.title === 'Votre chauffeur est arrivé',
    'bare token (older build) -> French rider text');

  apnsStatus = 400;
  r = await post(port, `/push/rider${P}`, android(`apns:en:${hex}`, 'DRIVER_ASSIGNMENT'), 'Bearer g');
  ok(r.status === 502 && /BadDeviceToken/.test(r.body), 'APNs rejection -> 502 with the reason', r.body);

  console.log('== routing guards');
  r = await post(port, `/push/nobody${P}`, sent, 'Bearer g');
  ok(r.status === 404, 'unknown side -> 404');

  console.log(failed ? '\nSOMETHING FAILED' : '\nALL RELAY TESTS PASSED');
  for (const s of [server, fcm, apns]) s.close();
  fs.rmSync(tmp, { recursive: true, force: true });
  process.exit(failed);
})().catch((e) => {
  console.error(e);
  process.exit(1);
});
