'use strict';
// The one way out for the engine (rider-app, driver-app), since 2026-12-30.
//
// The engine is upstream's program: it knows the addresses of services Mova
// never chose. Its HTTPS goes through this door (`https_proxy` in
// docker-compose.yml), and the door opens for the addresses below and for no
// other. What it still needs is Google's sign-in for notifications, and only
// that: the notifications themselves go to push-relay.js, on this machine.
//
// A CONNECT proxy: it sees an address and a port, never what is said. It
// listens on loopback only, so nothing outside this server can use it.
//
// engine-outgoing.sh is the second lock: a firewall rule that lets the engine
// reach this machine only, for whatever would not ask for the door.
// Adding an address here is the owner's decision. docs/outgoing.md.
const http = require('http');
const net = require('net');

const PORT = Number(process.env.OUTGOING_PORT || 8036);
const ALLOWED = Object.freeze(['oauth2.googleapis.com:443', 'www.googleapis.com:443']);
const CONNECT_MS = 10000;
const IDLE_MS = 120000;

const allowed = (target) => ALLOWED.includes(String(target || '').toLowerCase());

/** The proxy. `dial` and `log` are the test's to replace. */
function create({ dial = (port, host) => net.connect(port, host), log = console.log } = {}) {
  const refuse = (what) => log(`outgoing: refused ${String(what).replace(/[^\w.:-]/g, '?').slice(0, 120)}`);

  const server = http.createServer((req, res) => {
    // Plain HTTP through a proxy is written `GET http://host/…`: the address
    // only, never the path, which may carry a person's data.
    let host = 'a plain request';
    try { host = new URL(req.url).host || host; } catch { /* not a full address */ }
    refuse(host);
    res.writeHead(403, { 'content-type': 'text/plain', connection: 'close' });
    res.end('not allowed\n');
  });

  server.on('connect', (req, client, head) => {
    client.on('error', () => client.destroy());
    if (!allowed(req.url)) {
      refuse(req.url);
      client.end('HTTP/1.1 403 Forbidden\r\nConnection: close\r\n\r\n');
      return;
    }
    const [host, port] = req.url.toLowerCase().split(':');
    const out = dial(Number(port), host);
    let open = false;
    const timer = setTimeout(() => out.destroy(new Error('timeout')), CONNECT_MS);
    out.once('connect', () => {
      open = true;
      clearTimeout(timer);
      client.write('HTTP/1.1 200 Connection Established\r\n\r\n');
      if (head.length) out.write(head);
      out.pipe(client);
      client.pipe(out);
    });
    out.on('error', () => {
      clearTimeout(timer);
      if (open) client.destroy();
      else client.end('HTTP/1.1 502 Bad Gateway\r\nConnection: close\r\n\r\n');
    });
    out.on('close', () => { clearTimeout(timer); if (open) client.destroy(); });
    client.on('close', () => out.destroy());
    client.setTimeout(IDLE_MS, () => client.destroy());
  });
  return server;
}

/** Opens the door. A port already taken is said, and the shim goes on. */
function start() {
  const server = create();
  server.on('error', (e) => console.error(`outgoing: ${e.message}`));
  server.listen(PORT, '127.0.0.1', () => console.log(`outgoing: 127.0.0.1:${PORT}, ${ALLOWED.length} addresses`));
  return server;
}

module.exports = { ALLOWED, PORT, allowed, create, start };
