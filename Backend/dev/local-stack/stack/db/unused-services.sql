-- The outside services upstream configures and Mova does not use, removed.
--
-- Upstream's migrations and seeds give every merchant a row for MapmyIndia
-- (Maps_MMI), Exotel (Sms_ExotelSms) and GupShup (Whatsapp_GupShup), list
-- Exotel as the second SMS provider, and put the Indian registry's gateway in
-- the local registry. No setting of ours chooses any of them; without the rows
-- the engine has no address to call either. docs/outgoing.md.
--
-- A release applies it once; setup.sh applies it to a rebuilt database (after
-- both apps have migrated, before Algeria's merchant copies Mauritania's rows).
-- After restoring a backup older than 2026-12-30, run it by hand.
--
-- Both apps keep these rows in Redis: after running it by hand, remove the
-- `*CachedQueries:MerchantService*` keys. No restart is needed.
--
-- Idempotent: a second run changes no row.

\set ON_ERROR_STOP on

BEGIN;

UPDATE atlas_app.merchant_service_usage_config
   SET sms_providers_priority_list = array_remove(sms_providers_priority_list, 'ExotelSms')
 WHERE 'ExotelSms' = ANY (sms_providers_priority_list);

UPDATE atlas_driver_offer_bpp.merchant_service_usage_config
   SET sms_providers_priority_list = array_remove(sms_providers_priority_list, 'ExotelSms')
 WHERE 'ExotelSms' = ANY (sms_providers_priority_list);

DELETE FROM atlas_app.merchant_service_config
 WHERE service_name IN ('Maps_MMI', 'Sms_ExotelSms', 'Whatsapp_GupShup');

DELETE FROM atlas_driver_offer_bpp.merchant_service_config
 WHERE service_name IN ('Maps_MMI', 'Sms_ExotelSms', 'Whatsapp_GupShup');

DELETE FROM atlas_registry.subscriber
 WHERE subscriber_id = 'NSDL.BG.1';

COMMIT;
