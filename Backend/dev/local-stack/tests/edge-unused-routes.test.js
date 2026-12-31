'use strict';
// The engine's routes for outside services, closed at the edge. 2026-12-30.
// Each address is placed the way nginx places it (tests/lib/nginx.js), and so
// is every address the app calls: closing one of those would break a phone.
//   node tests/edge-unused-routes.test.js
const fakes = require('./lib/fakes');
const { read, servers, locations, choose, label } = require('./lib/nginx');

const t = fakes.checker();
const locs = locations(servers(read()).find((s) => /server_name\s+api\./.test(s)));
const closed = (uri) => { const l = choose(locs, uri); return Boolean(l) && /^\s*return 404;\s*$/.test(l.body); };
const ID = '0f0e0d0c-1111-2222-3333-444455556666';

t.section('closed');
for (const uri of ['/v2/webengage/2/customer', '/v2/update/status', '/v2/language/translate', '/v2/whatsapp/opt',
  '/v2/exotel/call/driver/number', '/v2/exotel/call/statusCallback', `/v2/ride/${ID}/call/driver`,
  `/v2/ride/${ID}/call/statusCallback`, `/v2/ride/${ID}/call/${ID}/status`,
  '/ui/exotel/call/customer/number', '/ui/exotel/call/statusCallback', '/ui/whatsapp/opt',
  '/ui/driver/register/dl', '/ui/driver/register/rc', '/ui/driver/register/status',
  '/ui/driver/register/validateImage', '/ui/driver/register/validateImageFile',
  '/service/idfy/verification', '/dashboard/driver/list']) {
  t.ok(closed(uri), uri, label(choose(locs, uri)));
}

t.section('open, as before');
for (const uri of ['/v2/auth', '/v2/auth/whatsapp', '/v2/auth/sms-in', `/v2/auth/${ID}/verify`, `/v2/auth/${ID}/whatsapp`,
  '/v2/auth/channels', '/v2/auth/logout', '/v2/profile', '/v2/rideSearch', `/v2/rideSearch/${ID}/results`, '/v2/maps/autoComplete',
  '/v2/maps/getPlaceName', '/v2/route', '/v2/serviceability/origin', `/v2/estimate/${ID}/select2`, `/v2/rideBooking/${ID}`,
  '/v2/rideBooking/list', `/v2/ride/${ID}/driver/location`, '/v2/feedback/rateRide', '/v2/savedLocation/list', '/v2/number/change',
  '/v2/cancellationReason/list', '/ui/auth', '/ui/driver/profile', '/ui/driver/location', '/ui/driver/setActivity',
  '/ui/driver/nearbyRideRequest', '/ui/driver/ride/list', `/ui/driver/ride/${ID}/start`, '/ui/driver/searchRequest/quote/respond',
  '/ui/message/list', '/ui/number/change', '/driver/documents', '/whatsapp/webhook']) {
  const l = choose(locs, uri);
  t.ok(l && l.path !== '/' && !closed(uri) && /proxy_pass/.test(l.body), uri, label(l));
}
t.finish();
