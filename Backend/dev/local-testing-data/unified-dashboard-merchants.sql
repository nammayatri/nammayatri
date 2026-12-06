-- Local dev merchants for the unified dashboard (atlas_dashboard).
--
-- `local-testing-data/provider-dashboard.sql` seeds PEOPLE and tokens but
-- assumes merchants already exist — every insert there is
-- `SELECT ... FROM atlas_dashboard.merchant WHERE short_id = '...'`, which
-- quietly does nothing on an empty merchant table. That is what a fresh
-- atlas_dashboard looks like after the schema rename, so admin logins come up
-- with no merchants and no access.
--
-- This file creates the merchants those seeds expect. Run it BEFORE
-- provider-dashboard.sql (or re-run that file afterwards). Idempotent.
--
-- Both sides of a logical merchant are created, because the unified server
-- serves both route trees:
--   NAMMA_YATRI          BAP / rider-app     short id
--   NAMMA_YATRI_PARTNER  BPP / driver-app    short id
-- and merchant_pair links them, which cross-tree auth depends on.
--
-- MSIL_PARTNER is BPP-only: local atlas_app has no MSIL merchant, so it gets no
-- BAP row, no pair, and no APP_BACKEND server names.

-- ---------------------------------------------------------------------------
-- 1. Merchants. Fixed UUIDs so re-runs are stable and tokens keep working.
--
-- server_names drives platform routing. The BPP row lists the APP_BACKEND
-- entries too, mirroring production, so local reproduces the cross-tree
-- behaviour rather than hiding it.
INSERT INTO atlas_dashboard.merchant
  (id, short_id, server_name, created_at, default_operating_city,
   supported_operating_cities, server_names, domain, website, enabled)
VALUES
  ('7f1c9b40-0000-4000-8000-00000000ba91', 'NAMMA_YATRI', 'APP_BACKEND', now(),
   'Bangalore', ARRAY['Bangalore','Kolkata'],
   ARRAY['APP_BACKEND','APP_BACKEND_MANAGEMENT'],
   'localhost', 'http://localhost', true),
  ('7f1c9b40-0000-4000-8000-00000000bb92', 'NAMMA_YATRI_PARTNER', 'DRIVER_OFFER_BPP', now(),
   'Bangalore', ARRAY['Bangalore','Kolkata'],
   ARRAY['DRIVER_OFFER_BPP','DRIVER_OFFER_BPP_MANAGEMENT','APP_BACKEND','APP_BACKEND_MANAGEMENT'],
   'localhost', 'http://localhost', true),
  ('7f1c9b40-0000-4000-8000-00000000bb93', 'MSIL_PARTNER', 'DRIVER_OFFER_BPP', now(),
   'Delhi', ARRAY['Delhi','Hyderabad'],
   ARRAY['DRIVER_OFFER_BPP','DRIVER_OFFER_BPP_MANAGEMENT'],
   'localhost', 'http://localhost', true),
  ('7f1c9b40-0000-4000-8000-00000000bf94', 'BRIDGE_FINLAND', 'APP_BACKEND', now(),
   'Helsinki', ARRAY['Helsinki'],
   ARRAY['APP_BACKEND','APP_BACKEND_MANAGEMENT'],
   'localhost', 'http://localhost', true),
  ('7f1c9b40-0000-4000-8000-00000000bf95', 'BRIDGE_FINLAND_PARTNER', 'DRIVER_OFFER_BPP', now(),
   'Helsinki', ARRAY['Helsinki'],
   ARRAY['DRIVER_OFFER_BPP','DRIVER_OFFER_BPP_MANAGEMENT','APP_BACKEND','APP_BACKEND_MANAGEMENT'],
   'localhost', 'http://localhost', true),
  ('7f1c9b40-0000-4000-8000-00000000bc96', 'BRIDGE_CABS', 'APP_BACKEND', now(),
   'Amsterdam', ARRAY['Amsterdam'],
   ARRAY['APP_BACKEND','APP_BACKEND_MANAGEMENT'],
   'localhost', 'http://localhost', true),
  ('7f1c9b40-0000-4000-8000-00000000bc97', 'BRIDGE_CABS_PARTNER', 'DRIVER_OFFER_BPP', now(),
   'Amsterdam', ARRAY['Amsterdam'],
   ARRAY['DRIVER_OFFER_BPP','DRIVER_OFFER_BPP_MANAGEMENT','APP_BACKEND','APP_BACKEND_MANAGEMENT'],
   'localhost', 'http://localhost', true)
ON CONFLICT (short_id) DO NOTHING;

UPDATE atlas_dashboard.merchant SET has_fleet_member_hierarchy = false
WHERE short_id IN ('BRIDGE_CABS', 'BRIDGE_CABS_PARTNER') AND has_fleet_member_hierarchy IS DISTINCT FROM false;

-- ---------------------------------------------------------------------------
-- 2. Operating cities. Read by Kernel.Storage.Queries.MerchantOperatingCity;
-- without these the city picker is empty and some reads 500.
INSERT INTO atlas_dashboard.merchant_operating_city (id, city, std_code)
SELECT v.id, v.city, v.std_code
FROM (VALUES
    ('7f1c9b40-0000-4000-8000-0000000c1701', 'Bangalore', 'std:080'),
    ('7f1c9b40-0000-4000-8000-0000000c1702', 'Kolkata',   'std:033'),
    ('7f1c9b40-0000-4000-8000-0000000c1703', 'Delhi',     'std:011'),
    ('7f1c9b40-0000-4000-8000-0000000c1704', 'Hyderabad', 'std:040'),
    ('7f1c9b40-0000-4000-8000-0000000c1705', 'Helsinki',  'std:09'),
    ('7f1c9b40-0000-4000-8000-0000000c1706', 'Amsterdam', 'std:020')
) AS v(id, city, std_code)
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_dashboard.merchant_operating_city e WHERE e.city = v.city);

-- ---------------------------------------------------------------------------
-- 3. Pair the two sides. verifyServerWithPair and the pair-aware
-- merchantCityAccessCheck both read this; without it, BAP-tree calls made with
-- a BPP token are denied.
INSERT INTO atlas_dashboard.merchant_pair (logical_short_id, bap_merchant_id, bpp_merchant_id)
SELECT 'NAMMA_YATRI',
       (SELECT id FROM atlas_dashboard.merchant WHERE short_id = 'NAMMA_YATRI'),
       (SELECT id FROM atlas_dashboard.merchant WHERE short_id = 'NAMMA_YATRI_PARTNER')
ON CONFLICT (logical_short_id) DO NOTHING;

INSERT INTO atlas_dashboard.merchant_pair (logical_short_id, bap_merchant_id, bpp_merchant_id)
SELECT 'BRIDGE_FINLAND',
       (SELECT id FROM atlas_dashboard.merchant WHERE short_id = 'BRIDGE_FINLAND'),
       (SELECT id FROM atlas_dashboard.merchant WHERE short_id = 'BRIDGE_FINLAND_PARTNER')
ON CONFLICT (logical_short_id) DO NOTHING;

INSERT INTO atlas_dashboard.merchant_pair (logical_short_id, bap_merchant_id, bpp_merchant_id)
SELECT 'BRIDGE_CABS',
       (SELECT id FROM atlas_dashboard.merchant WHERE short_id = 'BRIDGE_CABS'),
       (SELECT id FROM atlas_dashboard.merchant WHERE short_id = 'BRIDGE_CABS_PARTNER')
ON CONFLICT (logical_short_id) DO NOTHING;

-- ---------------------------------------------------------------------------
-- 4. Grant every JUSPAY_ADMIN access to every merchant x city.
--
-- Keyed off the ROLE, not a hardcoded person id — provider-dashboard.sql
-- grants only '3680f4b5-dce4-4d03-aa8c-5405690e87bd', so any other local admin
-- (one you created, or one a merge produced) silently gets nothing.
INSERT INTO atlas_dashboard.merchant_access
  (id, person_id, merchant_id, merchant_short_id, operating_city, created_at)
SELECT gen_random_uuid()::text, p.id, m.id, m.short_id, c.city, now()
FROM atlas_dashboard.person p
JOIN atlas_dashboard.role r ON r.id = p.role_id AND r.name = 'JUSPAY_ADMIN'
CROSS JOIN atlas_dashboard.merchant m
CROSS JOIN LATERAL unnest(m.supported_operating_cities) AS c(city)
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_dashboard.merchant_access ma
  WHERE ma.person_id = p.id AND ma.merchant_id = m.id
    AND ma.operating_city::text = c.city);

-- ---------------------------------------------------------------------------
-- 5. Check. Expect 7 merchants, 6 cities, 3 pairs with both sides, and one
-- access row per admin x merchant x city (10 per admin).
SELECT 'merchants' AS what, count(*)::text AS n FROM atlas_dashboard.merchant
UNION ALL SELECT 'operating cities', count(*)::text FROM atlas_dashboard.merchant_operating_city
UNION ALL SELECT 'pairs (both sides set)', count(*)::text FROM atlas_dashboard.merchant_pair
  WHERE bap_merchant_id IS NOT NULL AND bpp_merchant_id IS NOT NULL
UNION ALL SELECT 'juspay_admin access rows', count(*)::text
  FROM atlas_dashboard.merchant_access ma
  JOIN atlas_dashboard.person p ON p.id = ma.person_id
  JOIN atlas_dashboard.role r ON r.id = p.role_id AND r.name = 'JUSPAY_ADMIN';
