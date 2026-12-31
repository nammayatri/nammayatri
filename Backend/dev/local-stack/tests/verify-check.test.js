'use strict';
// auth-guard/gateway.js, verifyCheck: a refusal of our own key or account is an
// outage, never « wrong code ». 2026-12-30. The gateway is faked on loopback.
const assert = require('assert');
const http = require('http');
const path = require('path');

let answer = [200, {}];
const server = http.createServer((req, res) => {
  req.resume();
  req.on('end', () => {
    if (answer === null) return req.socket.destroy();
    res.writeHead(answer[0], { 'content-type': 'application/json' });
    res.end(JSON.stringify(answer[1]));
  });
});

server.listen(0, '127.0.0.1', async () => {
  try {
    const base = `http://127.0.0.1:${server.address().port}`;
    Object.assign(process.env, { MOORSYL_API_KEY: 'test', VERIFY_CHECK_URL: `${base}/check` });
    const gw = require(path.join(__dirname, '..', 'stack', 'auth-guard', 'gateway.js'));
    const cases = [
      ['the right code', [200, { status: 'approved' }], true, true],
      ['a wrong code', [200, { status: 'pending' }], true, false],
      ['a code of the wrong shape', [400, {}], true, false],
      ['a verification that is over', [404, {}], true, false],
      ['our key refused', [401, {}], false, false],
      ['our account empty', [402, {}], false, false],
      ['our account closed', [403, {}], false, false],
      ['our pace refused', [429, {}], false, false],
      ['a refusal that says approved', [401, { status: 'approved' }], false, false],
      ['a fault on their side', [500, {}], false, false],
      ['no answer', null, false, false],
    ];
    for (const [what, a, reachable, approved] of cases) {
      answer = a;
      assert.deepStrictEqual(await gw.verifyCheck('v1', '123456'), { reachable, approved }, what);
      console.log(`  ok  ${what}: ${reachable ? (approved ? 'yes' : 'wrong code') : 'unavailable, no attempt spent'}`);
    }
    answer = [401, {}];
    await gw.verifyCheck('v1', '123456');
    assert.match(gw.smsStats().lastError, /check refused: HTTP 401/);
    console.log('  ok  and the health page says which refusal');
    console.log('ALL PASSED');
    server.close(); process.exit(0);
  } catch (e) { console.error(e); process.exit(1); }
});
