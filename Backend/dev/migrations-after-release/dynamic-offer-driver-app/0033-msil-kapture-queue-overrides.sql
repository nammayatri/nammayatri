-- MSIL: set kapture_queue_overrides on transporter_config rows.
--
-- Driver IGM tickets (buildTicket called with a Just becknIssueId from the
-- Beckn handler) route to Escalation Desk (E_E); all other driver Kapture
-- tickets created via buildTicket (becknIssueId = Nothing) route to Help
-- Centre / Command Centre (C_C). Any Nothing override falls back to
-- transporter_config.kapture_queue, so merchants without this row keep their
-- current single-queue behaviour.
UPDATE atlas_driver_offer_bpp.transporter_config
SET kapture_queue_overrides = '{"igm": "E_E", "sos": "C_C"}'::jsonb,
    updated_at = now()
WHERE merchant_operating_city_id IN (
    SELECT id
    FROM atlas_driver_offer_bpp.merchant_operating_city
    WHERE merchant_short_id = 'MSIL_PARTNER'
);
