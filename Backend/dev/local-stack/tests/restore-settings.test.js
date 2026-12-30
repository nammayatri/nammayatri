'use strict';
// stack/restore.sh and the settings an old backup still holds. 2026-12-30.
// The real functions of the real script, on a real Postgres (PGlite) through a
// stand-in `docker`: tests/restore.test.sh does the whole restore, but needs
// Docker, and is skipped on a machine without it.
//
//   node tests/restore-settings.test.js
//
// What must hold: an old backup comes back without upstream's outside services,
// in the same transaction as its data; the count of its tables stays exact; a
// recent backup is untouched; and if the removal fails, nothing was restored.
const fs = require('fs');
const os = require('os');
const path = require('path');
const { spawn } = require('child_process');
const { PGlite } = require('@electric-sql/pglite');
const fakes = require('./lib/fakes');
const fakeDocker = require('./lib/fake-docker');

const STACK = path.join(__dirname, '..', 'stack');
const t = fakes.checker();
const GONE = ['Maps_MMI', 'Sms_ExotelSms', 'Whatsapp_GupShup'];

// A backup as pg_dump writes one: no search path, COPY blocks.
const dump = (services, extra) => {
  const side = (s) => `CREATE SCHEMA ${s};
CREATE TABLE ${s}.merchant_service_config (merchant_id text, service_name text);
CREATE TABLE ${s}.merchant_service_usage_config (merchant_id text, sms_providers_priority_list text[], whatsapp_providers_priority_list text[]);
COPY ${s}.merchant_service_config (merchant_id, service_name) FROM stdin;
${['mr', 'dz'].flatMap((m) => services.map((n) => `${m}\t${n}`)).join('\n')}
\\.
COPY ${s}.merchant_service_usage_config (merchant_id, sms_providers_priority_list, whatsapp_providers_priority_list) FROM stdin;
mr\t${extra ? '{MyValueFirst,ExotelSms}\t{GupShup}' : '{MyValueFirst}\t{}'}
\\.
`;
  return `SET statement_timeout = 0;
SELECT pg_catalog.set_config('search_path', '', false);
${side('atlas_app')}${side('atlas_driver_offer_bpp')}CREATE SCHEMA atlas_registry;
CREATE TABLE atlas_registry.subscriber (subscriber_id text);
COPY atlas_registry.subscriber (subscriber_id) FROM stdin;
YATRI
${extra ? 'NSDL.BG.1\n' : ''}\\.
CREATE SCHEMA movin;
CREATE TABLE movin.wallet (driver_id text, balance text);
COPY movin.wallet (driver_id, balance) FROM stdin;
d1\t120
\\.
`;
};

(async () => {
  const db = new PGlite();
  const fd = await fakeDocker.start(db);
  const box = fs.mkdtempSync(path.join(os.tmpdir(), 'restore-settings-'));
  fs.mkdirSync(path.join(box, 'db'));
  for (const f of ['unused-services.sql', 'whatsapp-provider.sql']) fs.copyFileSync(path.join(STACK, 'db', f), path.join(box, 'db', f));
  const script = fs.readFileSync(path.join(STACK, 'restore.sh'), 'utf8');
  const end = script.indexOf('\ncase "${1:-}" in\n  rehearse)');
  t.ok(end > 0, 'the script ends with its own choice of command');
  fs.writeFileSync(path.join(box, 'lib.sh'), script.slice(0, end));

  const bash = (body, dumpText) => new Promise((resolve) => {
    fs.writeFileSync(path.join(box, 'dump'), dumpText);
    const p = spawn('bash', ['-c', `source '${box}/lib.sh'; cp '${box}/dump' "$WORK/atlas.sql"; echo 'SELECT 1;' > "$WORK/passetto.sql"; ${body}`],
      { env: { ...process.env, PATH: `${fd.bin}:${process.env.PATH}` }, stdio: ['ignore', 'pipe', 'pipe'] });
    let out = '';
    p.stdout.on('data', (d) => { out += d; });
    p.stderr.on('data', (d) => { out += d; });
    p.on('close', (code) => resolve({ code, out: out.replace(/\x1b\[[0-9;]*m/g, '') }));
  });
  const all = 'restore_data pg atlas_dev pdb && verify_tables pg atlas_dev; exit $FAIL';
  const q = async (sql) => (await db.query(sql)).rows;
  const left = async () => (await q(`SELECT service_name FROM atlas_app.merchant_service_config
    UNION ALL SELECT service_name FROM atlas_driver_offer_bpp.merchant_service_config`)).map((r) => r.service_name);

  t.section('1. an old backup');
  let r = await bash(all, dump(['Maps_Google', ...GONE, 'Sms_MyValueFirst'], true));
  t.ok(r.code === 0, `it restores and its checks pass${r.code ? `: ${r.out}` : ''}`);
  t.ok((await left()).length === 8 && !(await left()).some((n) => GONE.includes(n)), 'the old services are gone in both apps and both countries, ours are there');
  t.ok((await q('SELECT subscriber_id FROM atlas_registry.subscriber')).map((x) => x.subscriber_id).join() === 'YATRI', 'so is the outside registry');
  for (const s of ['atlas_app', 'atlas_driver_offer_bpp']) {
    const [u] = await q(`SELECT sms_providers_priority_list::text AS sms, whatsapp_providers_priority_list::text AS wa FROM ${s}.merchant_service_usage_config`);
    t.ok(u.sms === '{MyValueFirst}' && u.wa === '{}', `${s}: no other provider is named`);
  }
  t.ok((await q('SELECT balance FROM movin.wallet'))[0].balance === '120', 'the data itself is as it was');
  t.ok(/6 tables, every one with exactly the rows in the dump, less the 13 old setting\(s\) removed/.test(r.out), 'and the count says how many went');
  t.ok(/atlas_app\.merchant_service_config: 6 old setting\(s\) removed/.test(r.out), 'table by table');

  t.section('2. the count is still exact');
  r = await bash('restore_data pg atlas_dev pdb; docker exec pg psql -U postgres -d atlas_dev -c "DELETE FROM atlas_app.merchant_service_config WHERE service_name = \'Maps_Google\' AND merchant_id = \'dz\'"; verify_tables pg atlas_dev; exit $FAIL',
    dump(['Maps_Google', ...GONE], true));
  t.ok(r.code === 1 && /atlas_app\.merchant_service_config: dump has 8 rows, 6 removed on purpose, restored 1/.test(r.out), 'one row lost beside them is found');

  t.section('3. a recent backup');
  r = await bash(all, dump(['Maps_Google', 'Sms_MyValueFirst'], false));
  t.ok(r.code === 0 && /every one with exactly the rows in the dump$/m.test(r.out), 'nothing to remove, and every row is counted as before');

  t.section('4. the removal fails');
  await db.exec('UPDATE movin.wallet SET balance = \'live\'');
  fs.appendFileSync(path.join(box, 'db', 'whatsapp-provider.sql'), '\nSELECT 1/0;\n');
  r = await bash(all, dump(['Maps_Google', ...GONE], true));
  t.ok(r.code === 1 && /the transaction was rolled back, nothing changed/.test(r.out), 'the restore stops and says so');
  t.ok((await q('SELECT balance FROM movin.wallet'))[0].balance === 'live', 'and the data is exactly as before it');

  t.section('5. what a wrong hand would undo');
  const sent = (await bash('settings_sql', 'x')).out;
  t.ok(!/^(BEGIN|COMMIT|ROLLBACK|\\)/m.test(sent) && /DELETE FROM atlas_app/.test(sent), 'nothing in the files ends the restore\'s transaction early');
  t.ok(/^for f in \$SETTINGS; do \[ -s "\$f" \] \|\| die/m.test(script), 'a missing file stops the script before anything');
  t.ok(script.indexOf('LIVE_FIREWALL" state') > script.indexOf('verify "$LIVE_PG"'), 'a live restore ends by asking the firewall');

  await fd.stop();
  fs.rmSync(box, { recursive: true, force: true });
  t.finish();
})().catch((e) => { console.error(e); process.exit(1); });
