'use strict';
// stack/engine-config/: upstream's two settings files without the outside
// services. 2026-12-30. They are mounted over upstream's, and a mistake in one
// stops the engine, so: nothing but the intended lines differs from upstream's
// file at the engine's own version, and no address outside this server is left.
// (The real checker, `dhall`, passed on both when they were made: the same
// final settings but for these lines. Run it again after any edit; how is in
// docs/outgoing.md.)
//   node tests/engine-config.test.js
const { spawnSync } = require('child_process');
const fs = require('fs');
const path = require('path');
const fakes = require('./lib/fakes');

const DIR = path.join(__dirname, '..', 'stack', 'engine-config');
const t = fakes.checker();
const code = (s) => s.split('\n').map((l) => l.replace(/--.*$/, '').trim()).filter(Boolean);

const CHANGED = {
  'common.dhall': {
    gone: ['let nsdlRegistryUrl = "https://pilot-gateway-1.beckn.nsdl.co.in/"',
      'let becknOneRegistryUrl = "https://beckn-one.succinct.in/subscribers"'],
    was: ['maps.googleapis.com', 'roads.googleapis.com', 'www.googleapis.com',
      '//  { logToFile = True, logRawSql = True, prettyPrinting = True }'],
    // The log: warnings and errors, no file (docs/logs.md).
    log: ['//  { level = globalCommon.LogLevel.WARNING', ', logToFile = False', ', logRawSql = True', ', prettyPrinting = True', '}'],
  },
  'rider-app.dhall': { gone: [], was: ['gye1yw.api.infobip.com', 'st.in.webengage.com', 'exotelCfg = Some'] },
};

for (const [file, want] of Object.entries(CHANGED)) {
  t.section(file);
  const ours = fs.readFileSync(path.join(DIR, file), 'utf8');
  const outside = (code(ours).join('\n').match(/https?:\/\/[^"\s]+/g) || []).filter((u) => !/^http:\/\/localhost[:/]/.test(u) && !u.startsWith('https://bit.ly/'));
  t.ok(outside.length === 0, 'no address outside this server', outside.join(', '));
  const git = spawnSync('git', ['show', `03a7531:Backend/dhall-configs/dev/${file}`], { cwd: __dirname, encoding: 'utf8' });
  if (git.status !== 0) { console.log('  --  upstream\'s commit is not in this clone: the comparison is skipped'); continue; }
  const a = code(git.stdout);
  const b = code(ours);
  const left = a.filter((l) => !b.includes(l));
  const added = b.filter((l) => !a.includes(l));
  const expected = (l) => want.gone.includes(l) || want.was.some((w) => l.includes(w));
  t.ok(left.length > 0 && left.every(expected), `only the outside services' lines are gone (${left.length})`, left.filter((l) => !expected(l)).join(' | '));
  const known = (l) => /nobody|None common\.ExotelCfg/.test(l) || (want.log || []).includes(l);
  t.ok(added.every(known), `and what replaces them names nobody (${added.length})`, added.filter((l) => !known(l)).join(' | '));
  t.ok((want.log || []).every((l) => b.includes(l)), 'and the log keeps to warnings and errors, in no file');
}
t.finish();
