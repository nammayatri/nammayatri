-- MSIL: set kapture_callback_config on transporter_config rows.
--
-- syncChatOnResolved = false
--   MSIL fleet has no driver-side chat UI; skip the three Kapture-RESOLVED-webhook
--   chat side-effects (auto-reply append, Kapture snapshot fetch, issue_chat
--   write). Without this the webhook 500s on the missing
--   atlas_driver_offer_bpp.issue_chat relation.
--
-- driverPendingAsInProgress = true
--   For driver-created ("isOffUs=False") tickets, Kapture "Pending" status still
--   maps to IN_PROGRESS (matching the IGM path) instead of the default
--   PENDING_EXTERNAL.
--
-- Both gates default to legacy behaviour when kapture_callback_config is NULL or
-- when a given key is absent from the JSON object, so unaffected merchants need
-- no change.
UPDATE atlas_driver_offer_bpp.transporter_config
SET kapture_callback_config = '{"syncChatOnResolved": false, "driverPendingAsInProgress": true}'::jsonb,
    updated_at = now()
WHERE merchant_operating_city_id IN (
    SELECT id
    FROM atlas_driver_offer_bpp.merchant_operating_city
    WHERE merchant_short_id = 'MSIL_PARTNER'
);
