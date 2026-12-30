-- No WhatsApp provider in the engine: Mova's own WhatsApp is in the auth guard.
--
-- Upstream's migrations (rider-app 1077, dynamic-offer-driver-app 0094) name
-- their WhatsApp provider in every merchant's list. Mova does not use it: the
-- messages of a sign-in go through `auth-guard/whatsapp.js` and Meta. With an
-- empty list the engine stops before any call, on both sides
-- (`Tools/Whatsapp.hs`: "No whatsapp service provider configured").
--
-- Set on the live server on 2026-12-30. This file is what puts it back after a
-- database rebuilt from upstream's files: setup.sh applies it (seed_maps, after
-- both apps have migrated), and Algeria's merchant copies Mauritania's row
-- (two-countries-merchants.sql). After restoring a backup older than that day,
-- run it by hand.
--
-- Both apps keep this row in Redis: after running it by hand, remove the
-- `*CachedQueries:MerchantServiceUsageConfig:*` keys. No restart is needed.
--
-- Idempotent: a second run changes no row.

\set ON_ERROR_STOP on

BEGIN;

UPDATE atlas_app.merchant_service_usage_config
   SET whatsapp_providers_priority_list = '{}'
 WHERE whatsapp_providers_priority_list <> '{}';

UPDATE atlas_driver_offer_bpp.merchant_service_usage_config
   SET whatsapp_providers_priority_list = '{}'
 WHERE whatsapp_providers_priority_list <> '{}';

COMMIT;
