'use strict';
// maps-shim/outgoing.js: the engine's one way out. 2026-12-30.
// The list opens for Google's sign-in and for nothing else; what is refused is
// logged without anything a person could be recognised by; and the engine's two
// containers are really sent through it. Nothing here leaves this machine: the
// outside is a local server.
//   node tests/outgoing.test.js
const fs = require('fs');
const net = require('net');
const path = require('path');
const fakes = require('./lib/fakes');

const STACK = path.join(__dirname, '..', 'stack');
const { ALLOWED, PORT, create } = require(path.join(STACK, 'maps-shim', 'outgoing.js'));
const t = fakes.checker();

const listen = (server) => new Promise((r) => { server.listen(0, '127.0.0.1', () => r(server.address().port)); });
/** Send raw text, and `then` once the first answer is in; everything that came back. */
const talk = (port, first, then) => new Promise((resolve) => {
  let got = '';
  const c = net.connect(port, '127.0.0.1', () => c.write(first));
  c.setTimeout(3000, () => { c.destroy(); resolve(`${got}[timeout]`); });
  c.on('data', (d) => { got += d; if (then) { c.write(then); then = null; } });
  c.on('error', () => {});
  c.on('close', () => resolve(got));
});

(async () => {
  const outside = net.createServer((s) => { s.on('error', () => {}); s.on('data', (d) => s.end(`echo:${d}`)); });
  const outsidePort = await listen(outside);
  const dialled = [];
  const lines = [];
  let dead = false;
  const proxy = create({
    dial: (port, host) => { dialled.push(`${host}:${port}`); return net.connect(dead ? 1 : outsidePort, '127.0.0.1'); },
    log: (l) => lines.push(l),
  });
  const port = await listen(proxy);

  t.section('1. the list');
  t.ok(JSON.stringify(ALLOWED) === JSON.stringify(['oauth2.googleapis.com:443', 'www.googleapis.com:443']),
    'Google\'s sign-in, and nothing else', ALLOWED.join(', '));
  for (const a of ALLOWED) {
    const got = await talk(port, `CONNECT ${a} HTTP/1.1\r\nHost: ${a}\r\n\r\n`, 'hello');
    t.ok(/^HTTP\/1\.1 200 /.test(got) && got.endsWith('echo:hello'), `${a}: opened, both ways`, got);
  }
  t.ok(JSON.stringify(dialled) === JSON.stringify([...ALLOWED]), 'dialled exactly those', dialled.join(', '));

  t.section('2. everything else');
  dialled.length = 0;
  for (const a of ['media.smsgupshup.com:443', 'www.googleapis.com:80', 'www.googleapis.com:4430', 'www.googleapis.com.evil.net:443',
    'evil-www.googleapis.com:443', 'fcm.googleapis.com:443', '127.0.0.1:5434', '[::1]:443', 'www.googleapis.com']) {
    const got = await talk(port, `CONNECT ${a} HTTP/1.1\r\nHost: ${a}\r\n\r\n`);
    t.ok(/^HTTP\/1\.1 403 /.test(got), `${a}: refused`, got);
  }
  const got = await talk(port, 'GET http://api.example.in/optin?phone=22200000 HTTP/1.1\r\nHost: api.example.in\r\nConnection: close\r\n\r\n');
  t.ok(/^HTTP\/1\.1 403 /.test(got), 'a plain request: refused', got);
  t.ok(dialled.length === 0, 'and none of them was dialled', dialled.join(', '));
  t.ok(lines.includes('outgoing: refused media.smsgupshup.com:443') && lines.includes('outgoing: refused api.example.in'),
    'each refusal is logged with its address');
  t.ok(!lines.some((l) => /22200000|optin/.test(l)), 'and never with what was asked');

  t.section('3. Google does not answer');
  dead = true;
  t.ok(/^HTTP\/1\.1 502 /.test(await talk(port, `CONNECT ${ALLOWED[1]} HTTP/1.1\r\n\r\n`)), 'a clear refusal, no hanging');
  proxy.close(); outside.close();

  t.section('4. the engine\'s containers go through it');
  const compose = fs.readFileSync(path.join(STACK, 'docker-compose.yml'), 'utf8');
  const slice = fs.readFileSync(path.join(STACK, 'engine-outgoing.sh'), 'utf8').match(/^APPS=\((.*)\)/m)[1].split(' ');
  const image = compose.split(/\n {2}(?=[a-z][a-z0-9-]*:\n)/).filter((b) => /image: ny-rider:patched/.test(b)).map((b) => b.match(/container_name: (\S+)/)[1]);
  t.ok(image.length === 5 && image.sort().join() === slice.sort().join(), `every program of the engine's image is behind the rule: ${image.join(', ')}`);
  for (const svc of ['rider-app', 'driver-app', 'beckn-gateway', 'mock-registry', 'mock-google']) {
    const body = compose.split(new RegExp(`\\n  ${svc}:\\n`))[1].split(/\n  [a-z][a-z0-9-]*:\n/)[0];
    t.ok(body.includes(`https_proxy: "http://127.0.0.1:${PORT}"`), `${svc}: https_proxy is this port`);
    t.ok(/no_proxy: "localhost,127\.0\.0\.1"/.test(body), `${svc}: this machine stays direct`);
    t.ok(/cgroup_parent: movinengine\.slice/.test(body), `${svc}: in the slice engine-outgoing.sh matches`);
    if (!/-app$/.test(svc)) continue;
    t.ok(/- \.\/engine-config\/common\.dhall:\/opt\/app\/dhall-configs\/dev\/common\.dhall:ro/.test(body), `${svc}: reads our common.dhall`);
    if (svc === 'rider-app') t.ok(/- \.\/engine-config\/rider-app\.dhall:\/opt\/app\/dhall-configs\/dev\/rider-app\.dhall:ro/.test(body), 'rider-app: and our rider-app.dhall');
  }
  const keys = `${compose}\n${fs.readFileSync(path.join(STACK, 'key-rotation', 'compose.keys.yml'), 'utf8')}`;
  for (const c of ['ny-passetto-db', 'ny-passetto', 'ny-passetto-keys-db']) {
    const body = keys.split(`container_name: ${c}\n`)[1].split(/\n {2}[a-z][a-z0-9-]*:\n/)[0];
    t.ok(/^ {4}networks: \[keys\]$/m.test(body), `${c}: on the keys' own network`);
  }
  const bridge = fs.readFileSync(path.join(STACK, 'engine-outgoing.sh'), 'utf8').match(/^BRIDGE=(.*)$/m)[1];
  t.ok(compose.includes(`com.docker.network.bridge.name: ${bridge}\n`) && bridge.length <= 15, 'whose bridge has the name the rule looks for');
  const server = fs.readFileSync(path.join(STACK, 'maps-shim', 'server.js'), 'utf8');
  t.ok(/\n {2}outgoing\.start\(\);/.test(server), 'maps-shim opens it at its start');
  t.ok(/server\.listen\(PORT, '127\.0\.0\.1'/.test(fs.readFileSync(path.join(STACK, 'maps-shim', 'outgoing.js'), 'utf8')), 'on loopback only');
  t.finish();
})().catch((e) => { console.error(e); process.exit(1); });
