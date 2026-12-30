'use strict';
// What the services write in their logs, docs/logs.md. 2026-12-30.
// The two route tests read what the guard and maps-shim really wrote; here:
// the masking itself, the edge's format, and the settings in the compose file.
//   node tests/log-lines.test.js
const fs = require('fs');
const path = require('path');
const fakes = require('./lib/fakes');
const { read, servers } = require('./lib/nginx');
const { mask, maskNumbers } = require('../stack/auth-guard/mask');

const t = fakes.checker();
const same = (got, want, label) => t.ok(got === want, label, `« ${got} »`);

t.section('the guard: three digits of a number');
same(mask('+22222778899'), '…899', 'a number');
same(mask(undefined), '…', 'no number');
same(maskNumbers('{"to":"+22222778899","why":"bad"}'), '{"to":"…899","why":"bad"}', 'a number the gateway repeats');
same(maskNumbers('HTTP 422, 22 77 88 99 refused in 1500 ms'), 'HTTP 422, …899 refused in 1500 ms', 'written with spaces; other figures stay');

t.section('the edge: the path, nothing after it');
const conf = read();
const map = (name) => {
  const body = new RegExp(`map \\$\\w+ \\$${name} \\{([\\s\\S]*?)\\n\\}`).exec(conf)[1];
  const rules = [...body.matchAll(/^\s*"~(\S+)"\s+"?([^";]+)"?;/gm)].map((m) => [new RegExp(m[1]), m[2]]);
  return (value) => {
    for (const [re, out] of rules) {
      const m = re.exec(value);
      if (m) return out.replace(/\$\{?(\w+)\}?/g, (_, g) => m.groups[g]);
    }
    return '-';
  };
};
const logPath = map('log_path');
same(logPath('/fleet/fare-preview?lat=36.75&lon=3.05'), '/fleet/fare-preview', 'a position');
same(logPath('/rating/phone/%2B22222778899'), '/rating/phone/x', 'a number in the path');
same(logPath('/avatar/plate/12345-116-16?v=2'), '/avatar/plate/x', 'a plate in the path');
same(logPath('/v2/profile'), '/v2/profile', 'any other path, whole');
same(map('log_from')('https://admin.movinapp.net/riders?q=22778899'), 'https://admin.movinapp.net/riders', 'the page it came from');
const all = servers(conf);
t.ok(all.length === 5 && all.every((s) => /access_log \/var\/log\/nginx\/access\.log edge;/.test(s)), `every server block uses it (${all.length})`);
t.ok(!/\$request[^_]|\$args|\$query_string|\$http_referer"/.test(/log_format edge ([\s\S]*?);/.exec(conf)[1]), 'and the format holds no whole address');

t.section('the engine and the routing server');
const compose = fs.readFileSync(path.join(__dirname, '..', 'stack', 'docker-compose.yml'), 'utf8');
const service = (name) => compose.split(new RegExp(`\\n  ${name}:\\n`))[1].split(/\n  [a-z][a-z0-9-]*:\n/)[0];
for (const s of ['rider-app', 'driver-app', 'beckn-gateway']) {
  t.ok(service(s).includes('- ./engine-config/common.dhall:/opt/app/dhall-configs/dev/common.dhall:ro'), `${s} reads our settings, log level included`);
}
t.ok(/^\s+DISABLE_ACCESS_LOGGING: "1"$/m.test(service('osrm')), 'osrm writes no line per journey');
t.finish();
