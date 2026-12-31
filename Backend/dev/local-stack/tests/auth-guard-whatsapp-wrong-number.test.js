// The wrong WhatsApp (2026-12-16, the boss approved): a person types one number
// in the app and sends the code from a WhatsApp on another. The code stays
// refused; what is new is that he is TOLD, on WhatsApp, once per ten minutes,
// and only when the code really is waiting under another number.
//
// whatsapp.js is loaded on its own with a fake `fetch`, so every reply the
// guard would send to Meta is seen here. The numbers are invented.
const crypto = require('crypto');
const path = require('path');

const APP_SECRET = 'test-app-secret';
process.env.WHATSAPP_VERIFY_TOKEN = 'vt';
process.env.WHATSAPP_APP_SECRET = APP_SECRET;
process.env.WHATSAPP_TOKEN = 'test-token';
process.env.WHATSAPP_PHONE_NUMBER_ID = '1000';
process.env.WHATSAPP_NUMBER = '213700000000';

const sent = [];
globalThis.fetch = async (url, opts) => {
  sent.push({ url, ...JSON.parse(opts.body) });
  return { ok: true, status: 200 };
};
console.log = () => {};

const wa = require(path.join(__dirname, '..', 'stack', 'auth-guard', 'whatsapp.js'));

let failed = 0;
const check = (name, ok, detail) => {
  process.stdout.write(`${ok ? 'ok  ' : 'FAIL'} ${name}${ok ? '' : `  ${JSON.stringify(detail)}`}\n`);
  if (!ok) failed += 1;
};
const tick = () => new Promise((r) => setImmediate(r));

function deliver(from, text, signed = true) {
  const raw = Buffer.from(JSON.stringify({
    object: 'whatsapp_business_account',
    entry: [{ changes: [{ field: 'messages', value: { messages: [
      { from, id: `wamid.${Math.random()}`, timestamp: String(Math.floor(Date.now() / 1000)), type: 'text', text: { body: text } },
    ] } }] }],
  }));
  const headers = signed
    ? { 'x-hub-signature-256': 'sha256=' + crypto.createHmac('sha256', APP_SECRET).update(raw).digest('hex') }
    : {};
  return wa.deliver(raw, headers);
}
const repliesTo = (to) => sent.filter((m) => m.to === to).map((m) => m.text.body);
const WRONG = /ce code a été demandé pour un autre numéro/;

(async () => {
  // Typed in the app: +213 0555 111 111. His WhatsApp is on 213666222222.
  const { text } = wa.expect('+2130555111111', '482913');

  deliver('213666222222', text);
  await tick();
  let r = repliesTo('213666222222');
  check('the code from another WhatsApp -> he is told, once', r.length === 1 && WRONG.test(r[0]), r);
  check('the reply never shows the number that was typed', !r.join(' ').includes('111111'), r);
  check('and that opens nothing: no code for either number',
    wa.codeFrom('+2130555111111') === null && wa.codeFrom('+2130666222222') === '482913', null);

  deliver('213666222222', text);
  await tick();
  check('the same mistake again within ten minutes -> not told twice', repliesTo('213666222222').length === 1, repliesTo('213666222222'));

  deliver('213777333333', 'MOVA 000000');
  await tick();
  check('a code nobody is waiting for -> silence', repliesTo('213777333333').length === 0, repliesTo('213777333333'));

  deliver('213777444444', text, false);
  await tick();
  check('an UNSIGNED delivery -> silence', repliesTo('213777444444').length === 0, repliesTo('213777444444'));

  deliver('213777555555', 'Bonjour');
  await tick();
  check('a message without a code -> silence', repliesTo('213777555555').length === 0, repliesTo('213777555555'));

  // A late or mistyped code from the RIGHT number is not "for another number".
  wa.expect('+2130555888888', '111222');
  deliver('213555888888', 'MOVA 999999');
  await tick();
  check('a wrong code from the right number -> silence', repliesTo('213555888888').length === 0, repliesTo('213555888888'));

  // He then sends it from the right WhatsApp: the sign-in goes through as before.
  deliver('213555111111', text);
  await tick();
  r = repliesTo('213555111111');
  check('then from the right WhatsApp -> verified, and only that reply',
    r.length === 1 && /votre numéro est vérifié/.test(r[0]) && wa.codeFrom('+2130555111111') === '482913', r);

  deliver('213666222299', text);
  await tick();
  check('once the sign-in has its message, the code is waiting for nobody -> silence',
    repliesTo('213666222299').length === 0, repliesTo('213666222299'));

  check('every reply went to the Graph API with the right phone number id',
    sent.every((m) => m.url.endsWith('/1000/messages') && m.messaging_product === 'whatsapp'), sent);

  process.stdout.write(failed ? `${failed} FAILED\n` : 'ALL PASSED\n');
  process.exitCode = failed ? 1 : 0;
})().catch((e) => {
  process.stderr.write(String(e && e.stack) + '\n');
  process.exit(2);
});
