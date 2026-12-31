'use strict';
//
// Telling drivers where the passengers are. 2026-12-27.
//
// ── What was asked ──────────────────────────────────────────────────────────
// The boss, 2026-12-24: « most drivers will forget to put themselves on » --
// send them « there are passengers nearby » as soon as a passenger searches,
// and, the owner's addition, « the Cheraga zone is full of requests » so a
// driver further away can go there if he wants. « From time to time, so we
// don't send too many annoying notifications. »
//
// The owner's rules (2026-12-27):
//   1. « Des passagers cherchent près de vous »: every driver within 5 km of
//      the passenger, ONLINE AND OFFLINE, however many cars are already near.
//   2. « Beaucoup de demandes à X en ce moment »: 3 different passengers
//      within 2 km in 20 minutes; told to the drivers 3 to 20 km away (a
//      distance, not the wilaya: Bab Ezzouar -> El Harrach is in, Tamanrasset
//      is not a neighbourhood). X is the nearest named place (geo.locality_of).
//   3. Never: a driver not approved, blocked, in a ride, of the other country,
//      not seen for 14 days, or without the credit to work (restricted.js, the
//      same list dispatch uses -- the no-top-up-no-work rule).
//   4. At most one alert per driver per 2 hours and 3 per local day, both
//      kinds together; one zone alert per zone per hour. Day and night alike.
//   5. App 1.0.4 (2026-12-27): a driver who switched « Demandes à proximité »
//      off in Profil is never told; one whose app told us its language is told
//      in it, on the app's own channel (db/driver-alert-prefs.sql).
//
// ── When ───────────────────────────────────────────────────────────────────
// At the search: the app asks /fleet/fare-preview with the pickup point right
// after it sends the search (price-first, 2026-12-09), so server.js calls
// `note` after that answer, with the passenger the token belongs to. Nothing
// here delays the passenger's price: `note` is never awaited by the route.
//
// The online drivers near him ALSO get the server's own « Nouvelle demande de
// course » for the same search (push.md). That is the request itself; this is
// the heads-up, and the 2-hour limit keeps it rare.
//
// ── What is kept, and for how long ─────────────────────────────────────────
// In memory only: the last 20 minutes of searches (a rounded point and the
// passenger's id, to count different passengers) and when each driver was
// last told. A restart forgets both, at worst one extra alert per driver.
// Nothing is written to the database and no position or passenger is logged.
//
// OFF unless the server's .env says DEMAND_ALERTS=on (docker-compose.yml).

const { REGION_SQL, MERCHANT_OF_REGION } = require('./fare-preview');
const restricted = require('./restricted');
const driverPush = require('./driver-push');

const DZ = 'algeria0-0000-0000-0000-00000algeria';
const MR = 'favorit0-0000-0000-0000-00000favorit';
const COUNTRY = { [DZ]: 'DZ', [MR]: 'MR' };
/** The local day for « 3 a day »: Algeria UTC+1, Mauritania UTC+0. */
const TIME_ZONE = { [DZ]: 'Africa/Algiers', [MR]: 'Africa/Nouakchott' };

const LIMITS = Object.freeze({
  nearMetres: 5000,
  zoneRadiusMetres: 2000,
  zoneWindowMs: 20 * 60 * 1000,
  zoneMinRiders: 3,
  zoneFromMetres: 3000,
  zoneToMetres: 20000,
  zoneGapMs: 60 * 60 * 1000,
  driverGapMs: 2 * 60 * 60 * 1000,
  driverPerDay: 3,
  seenDays: 14,
  /** Per alert, nearest first. Far above the fleet; a bound, not a policy. */
  recipients: 50,
});

/** The words. Approved by the owner before release; Arabic to be reviewed. */
function wordsFor(kind, place) {
  if (kind === 'DEMAND_ZONE') {
    const fr = place.name;
    const ar = place.nameAr || place.name;
    return {
      fr: [`Beaucoup de demandes à ${fr} en ce moment`, 'Ouvrez Mova si vous voulez y aller.'],
      ar: [`طلبات كثيرة في ${ar} الآن`, 'افتح Mova إذا أردت الذهاب إلى هناك.'],
      en: [`Many requests in ${fr} right now`, 'Open Mova if you want to go there.'],
    };
  }
  return {
    fr: ['Des passagers cherchent près de vous', 'Ouvrez Mova pour recevoir leurs demandes.'],
    ar: ['ركاب يبحثون عن سيارة بالقرب منك', 'افتح Mova لتلقي طلباتهم.'],
    en: ['Passengers are looking for a car near you', 'Open Mova to receive their requests.'],
  };
}

/**
 * The drivers who may be told, nearest first: the dispatch pool's own filters
 * (approved, not blocked, not in a ride) without `active`, because the
 * offline ones are the point. Haversine spelled out, as in fleet.js.
 */
const CANDIDATES_SQL = `
  SELECT id, device_token, language, new_app, metres FROM (
    SELECT p.id, p.device_token, ap.language, (ap.driver_id IS NOT NULL) AS new_app,
           (6371000 * acos(least(1, greatest(-1,
              cos(radians($1)) * cos(radians(l.lat)) * cos(radians(l.lon) - radians($2)) +
              sin(radians($1)) * sin(radians(l.lat))
           ))))::int AS metres
      FROM atlas_driver_offer_bpp.driver_location l
      JOIN atlas_driver_offer_bpp.person p ON p.id = l.driver_id
      JOIN atlas_driver_offer_bpp.driver_information di ON di.driver_id = l.driver_id
      LEFT JOIN movin.driver_alert_pref ap ON ap.driver_id = p.id
     WHERE p.role = 'DRIVER'
       AND coalesce(ap.alerts, true)
       AND p.merchant_id = $3::text
       AND di.enabled AND NOT di.blocked AND NOT di.on_ride
       AND coalesce(p.device_token, '') <> ''
       AND l.updated_at > now() - make_interval(days => $6::int)
  ) d
  WHERE metres BETWEEN $4 AND $5
  ORDER BY metres
  LIMIT $7`;

const PLACE_SQL = `
  SELECT l.name,
         (SELECT g.name_ar FROM geo.place g
           WHERE g.display_name = l.name AND g.name_ar IS NOT NULL
           ORDER BY g.importance DESC LIMIT 1) AS name_ar
    FROM (SELECT geo.locality_of(st_setsrid(st_makepoint($2::float8, $1::float8), 4326)::geography) AS name) l`;

const DEPS = {
  now: () => Date.now(),
  async merchantAt(pool, lat, lon) {
    const region = (await pool.query(REGION_SQL, [lat, lon])).rows[0]?.region;
    return MERCHANT_OF_REGION[region] || null;
  },
  async placeName(pool, lat, lon) {
    const row = (await pool.query(PLACE_SQL, [lat, lon])).rows[0];
    return row && row.name ? { name: row.name, nameAr: row.name_ar || null } : null;
  },
  async unpaid(pool) {
    return restricted.current() || (await restricted.compute(pool));
  },
  send: (pool, token, kind, words, collapse, how) => driverPush.alert(pool, token, kind, words, collapse, how),
};

/* ── memory ─────────────────────────────────────────────────────────────── */

let searches = []; // { at, rider, lat, lon, merchant }
const told = new Map(); // driver id -> { last, day, count }
const zones = new Map(); // merchant|place -> last alert time

function reset() {
  searches = [];
  told.clear();
  zones.clear();
}

function metresBetween(a, b) {
  const rad = Math.PI / 180;
  const x =
    Math.sin(a.lat * rad) * Math.sin(b.lat * rad) +
    Math.cos(a.lat * rad) * Math.cos(b.lat * rad) * Math.cos((b.lon - a.lon) * rad);
  return 6371000 * Math.acos(Math.min(1, Math.max(-1, x)));
}

function localDay(now, merchant) {
  return new Intl.DateTimeFormat('en-CA', { timeZone: TIME_ZONE[merchant] || 'UTC' }).format(now);
}

/** Keep the last 20 minutes, one point per passenger: his latest search. */
function remember(now, search) {
  searches = searches.filter((s) => now - s.at < LIMITS.zoneWindowMs && s.rider !== search.rider);
  searches.push(search);
  if (searches.length > 5000) searches = searches.slice(-5000);
  for (const [id, t] of told) if (now - t.last > 24 * 60 * 60 * 1000) told.delete(id);
}

/** Reserve one alert for this driver, or say the limit holds him. */
function take(id, merchant, now) {
  const day = localDay(now, merchant);
  const t = told.get(id);
  if (t && now - t.last < LIMITS.driverGapMs) return false;
  const count = t && t.day === day ? t.count : 0;
  if (count >= LIMITS.driverPerDay) return false;
  told.set(id, { last: now, day, count: count + 1 });
  return true;
}

/** Different passengers searching near this one, in this country, now. */
function busyZone(at) {
  const near = searches.filter((s) => s.merchant === at.merchant && metresBetween(s, at) <= LIMITS.zoneRadiusMetres);
  if (near.length < LIMITS.zoneMinRiders) return null;
  const lat = near.reduce((n, s) => n + s.lat, 0) / near.length;
  const lon = near.reduce((n, s) => n + s.lon, 0) / near.length;
  return { lat, lon, merchant: at.merchant, riders: near.length };
}

/* ── sending ────────────────────────────────────────────────────────────── */

async function tell(pool, deps, kind, at, from, to, words, unpaid, now) {
  const { rows } = await pool.query(CANDIDATES_SQL, [
    at.lat, at.lon, at.merchant, from, to, LIMITS.seenDays, LIMITS.recipients,
  ]);
  const out = { told: 0, held: 0, unpaid: 0, failed: 0 };
  const sends = [];
  for (const row of rows) {
    const id = String(row.id).trim();
    if (unpaid.has(id)) {
      out.unpaid += 1;
      continue;
    }
    if (!take(id, at.merchant, now)) {
      out.held += 1;
      continue;
    }
    const collapse = kind === 'DEMAND_ZONE' ? 'demand-zone' : 'demand-nearby';
    // 1.0.4 told us its language and has its own channel; older apps did not.
    const how = row.new_app
      ? { lang: row.language || null, channel: 'demandes' }
      : { lang: null, channel: 'course' };
    sends.push(
      deps.send(pool, row.device_token, kind, words, collapse, how).then((r) => {
        if (r && r.ok) out.told += 1;
        else out.failed += 1;
      }),
    );
  }
  await Promise.all(sends);
  console.log(
    `[demand] ${kind} ${COUNTRY[at.merchant] || '?'}: ${out.told} told, ${out.held} held by the limit, ` +
      `${out.unpaid} without credit, ${out.failed} failed`,
  );
  return out;
}

/**
 * One passenger has just searched from (lat, lon). Never throws, never awaited
 * by the route; resolves to what was sent (for the tests) or null.
 */
async function note(pool, { rider, lat, lon }, overrides = {}) {
  if (process.env.DEMAND_ALERTS !== 'on' || !pool || !rider) return null;
  if (!Number.isFinite(lat) || !Number.isFinite(lon) || Math.abs(lat) > 90 || Math.abs(lon) > 180) return null;
  const deps = { ...DEPS, ...overrides };
  try {
    const merchant = await deps.merchantAt(pool, lat, lon);
    if (!merchant) return null;
    const now = deps.now();
    const at = { at: now, rider: String(rider), lat, lon, merchant };
    remember(now, at);
    const unpaid = new Set((await deps.unpaid(pool)).map((id) => String(id).trim()));

    const result = {
      nearby: await tell(pool, deps, 'DEMAND_NEARBY', at, 0, LIMITS.nearMetres, wordsFor('DEMAND_NEARBY'), unpaid, now),
      zone: null,
    };

    const zone = busyZone(at);
    if (zone) {
      const place = await deps.placeName(pool, zone.lat, zone.lon);
      const key = place && `${merchant}|${place.name}`;
      if (place && !(zones.has(key) && now - zones.get(key) < LIMITS.zoneGapMs)) {
        zones.set(key, now);
        result.zone = await tell(
          pool, deps, 'DEMAND_ZONE', zone, LIMITS.zoneFromMetres, LIMITS.zoneToMetres,
          wordsFor('DEMAND_ZONE', place), unpaid, now,
        );
        result.zone.place = place.name;
      }
    }
    return result;
  } catch (e) {
    console.error('[demand] skipped:', e.message);
    return null;
  }
}

module.exports = { note, reset, wordsFor, LIMITS, CANDIDATES_SQL };
