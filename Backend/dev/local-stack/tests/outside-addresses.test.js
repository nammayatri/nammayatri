'use strict';
// Every outside address in what this folder ships and runs, against the list
// the owner approved. 2026-12-30.
//
//   node tests/outside-addresses.test.js
//
// The rule: nothing goes to a company that was not approved first. A new
// address anywhere in stack/ or ops/ (comments included: a comment is where
// one starts) fails here until it is written below with its reason, and that
// is the owner's decision. So does an address that is no longer used: the list
// is what the server really has. docs/outgoing.md.
const { execFileSync } = require('child_process');
const fs = require('fs');
const path = require('path');
const fakes = require('./lib/fakes');

const ROOT = path.join(__dirname, '..');
const APPROVED = {
  // Ours.
  'movinapp.net': 'our domain', 'www.movinapp.net': 'our domain', 'api.movinapp.net': 'our domain',
  'admin.movinapp.net': 'our domain', 'api.169-58-139-65.sslip.io': 'our server\'s first name', 'sslip.io': 'where that name comes from (text only)',
  // Services the server calls, each for one thing.
  'api.moorsyl.com': 'sends the sign-in code by SMS (Mauritania)',
  'api.moosyl.com': 'top-ups, Mauritania', 'pay.chargily.net': 'top-ups, Algeria',
  'graph.facebook.com': 'WhatsApp sign-in (Meta)', 'wa.me': 'the WhatsApp link a phone opens',
  'fcm.googleapis.com': 'Android notifications', 'oauth2.googleapis.com': 'their sign-in', 'www.googleapis.com': 'their sign-in',
  'api.push.apple.com': 'iPhone notifications',
  // Fetched when something is built or installed. No data of ours goes there.
  'download.geofabrik.de': 'the map extract', 'github.com': 'upstream\'s source, map fonts', 'ghcr.io': 'the engine\'s image',
  'registry.npmjs.org': 'maps-shim\'s packages', 'archive.ubuntu.com': 'the image\'s packages',
  'security.ubuntu.com': 'the image\'s packages', 'old-releases.ubuntu.com': 'the image\'s packages',
  // Text only.
  'developer.apple.com': 'a link in a comment',
  // The demo map: two test pages, on loopback, opened by us through a tunnel.
  'unpkg.com': 'the demo map\'s library', 'tile.openstreetmap.org': 'the demo map\'s background',
};
// Not addresses: loopback, Docker's own network, test names, variables, and the
// two addresses the standards keep for documentation, which nobody owns
// (engine-outgoing.sh calls them to prove its rule).
const NOT_OUTSIDE = /^(192\.0\.2\.1|\[2001|localhost|127\.0\.0\.1|172\.17\.0\.1|host|host\.docker\.internal|\[::1\]|.*\.invalid|net\.movinapp\.app|.*\$.*|-?ny-.*)$/;

/** The outside addresses in a text: any http(s)/ws(s) URL, and any bare name under a common ending. */
function addresses(text) {
  const found = new Set();
  const add = (h) => {
    const host = h.toLowerCase().replace(/^\{s\}\./, '').replace(/[.|}]+$/, '').replace(/^-/, '').replace(/\$(request_uri|host).*$/, '');
    if (host && !NOT_OUTSIDE.test(host)) found.add(host);
  };
  for (const m of text.matchAll(/\b(?:https?|wss?):\/\/([^\s/:"'`<>)\\,;?#]+)/gi)) add(m[1]);
  for (const m of text.matchAll(/(?<![\w@./-])((?:[a-z0-9-]+\.)+(?:com|net|org|io|in|de|app|dev|co|ai|me|cloud|xyz))(?![\w-]|\.[a-z])/gi)) add(m[1]);
  return found;
}

const t = fakes.checker();
t.section('the scanner sees');
const seen = (s) => [...addresses(s)].join();
t.ok(seen("fetch('https://media.smsgupshup.com/GatewayAPI/rest')") === 'media.smsgupshup.com', 'an address in code');
t.ok(seen("https.request({ host: 'api.telegram.org' })") === 'api.telegram.org', 'a name without https://');
t.ok(seen('url = "https://gye1yw.api.infobip.com"') === 'gye1yw.api.infobip.com', 'a setting');
t.ok(seen('http://localhost:9/ http://127.0.0.1:8030 a.b.json') === '', 'and not this machine, nor a file name');

const files = execFileSync('git', ['ls-files', '-co', '--exclude-standard', '--', 'stack', 'ops'], { cwd: ROOT, encoding: 'utf8', maxBuffer: 1 << 26 })
  .split('\n').filter((f) => f && fs.existsSync(path.join(ROOT, f)));
const where = {};
for (const f of files) {
  const raw = fs.readFileSync(path.join(ROOT, f));
  if (raw.includes(0)) continue; // an image, an archive
  for (const h of addresses(raw.toString('utf8'))) (where[h] = where[h] || []).push(f);
}
t.section(`stack/ and ops/: ${files.length} files, ${Object.keys(where).length} outside addresses`);
t.ok(files.length > 100, 'the files are there');
const unknown = Object.keys(where).filter((h) => !APPROVED[h]);
t.ok(unknown.length === 0, 'every one is approved', unknown.map((h) => `${h} (${where[h].join(', ')})`).join('; '));
const unused = Object.keys(APPROVED).filter((h) => !where[h]);
t.ok(unused.length === 0, 'and none on the list is unused', unused.join(', '));
t.finish();
