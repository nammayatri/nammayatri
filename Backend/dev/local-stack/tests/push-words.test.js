'use strict';
// The words an iPhone shows exist twice: in the app (src/lib/notifications.ts,
// the source) and in maps-shim/push-relay.js, which writes them for Apple. This
// compares the two, in the three languages. 2026-12-30: until then only a
// comment said they must be the same.
//
// The app is another repository. Its checkout is looked for beside this one
// (MOVA_APP_DIR says otherwise); without it the comparison is skipped, and says so.
const assert = require('assert');
const fs = require('fs');
const os = require('os');
const path = require('path');
const vm = require('vm');

const APP = process.env.MOVA_APP_DIR || path.join(os.homedir(), 'ny-algeria-passenger');
const FILE = path.join(APP, 'src', 'lib', 'notifications.ts');
if (!fs.existsSync(FILE)) {
  console.log('  SKIPPED: the app is not on this machine, its words were not compared');
  process.exit(0);
}

/** Shown by the app itself, on the phone: no server ever sends it (its own comment says so). */
const LOCAL_ONLY = new Set(['AGENCY_MESSAGE']);

const src = fs.readFileSync(FILE, 'utf8');
/** `const NAME: Type = { ... };` as a value. The tables hold only text and booleans. */
function table(name) {
  const at = src.indexOf(`const ${name}:`);
  assert.ok(at >= 0, `${name} is not in notifications.ts any more: this test must follow the app`);
  const open = src.indexOf('= {', at) + 2;
  const close = src.indexOf('\n};', open);
  return vm.runInNewContext(`(${src.slice(open, close + 2)})`);
}
const APP_WORDS = {
  rider: { fr: table('FR_MESSAGES'), ar: table('AR_MESSAGES'), en: table('EN_MESSAGES') },
  driver: { fr: table('FR_DRIVER_MESSAGES'), ar: table('AR_DRIVER_MESSAGES'), en: table('EN_DRIVER_MESSAGES') },
};
const { WORDS } = require(path.join(__dirname, '..', 'stack', 'maps-shim', 'push-relay.js'));

let n = 0;
for (const side of ['rider', 'driver']) {
  // `shown` is written once, in the French table; the others follow it.
  const shown = Object.keys(APP_WORDS[side].fr).filter((k) => APP_WORDS[side].fr[k].shown && !LOCAL_ONLY.has(k)).sort();
  for (const lang of ['fr', 'ar', 'en']) {
    assert.deepStrictEqual(Object.keys(WORDS[side][lang]).sort(), shown,
      `${side}, ${lang}: the relay and the app do not show the same notifications`);
    for (const type of shown) {
      const app = APP_WORDS[side][lang][type] || APP_WORDS[side].fr[type];
      assert.deepStrictEqual(WORDS[side][lang][type], [app.title, app.body], `${side}, ${lang}, ${type}: the words differ`);
      n += 1;
    }
  }
  console.log(`  ok  ${side}: ${shown.join(', ')}`);
}
console.log(`push-words: ${n} texts, the same in the app and in the relay`);
