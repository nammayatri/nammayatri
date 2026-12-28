-- Corporate shuttle: the rider's planned trip on WhatsApp when their session is finalised.
--
-- When a session is finalised (by the FinaliseShuttleSessions job, or by ops from the control centre) every rider on
-- it gets the "trip planned" push with their stop and boarding time. With
-- rider_config.corporate_shuttle_config.sendTripPlannedViaWhatsapp = true, riders opted in to WhatsApp get the same
-- on WhatsApp through the WHATSAPP_SHUTTLE_TRIP_PLANNED merchant message. Nothing else sends it: later changes by ops
-- and the driver assignment stay push-only.
--
--   WHATSAPP_SHUTTLE_TRIP_PLANNED: 3 vars, in this order
--       {#var1#} rider's first name
--       {#var2#} the stop they board at
--       {#var3#} when, in the city's local time, e.g. "29 Dec, 08:05 AM"
--
-- template_id is the GupShup template id of the account the city sends from (per account: set it per city). The
-- row is scoped to the shuttle city; other cities adopting the shuttle add their own row.
--
-- Idempotent: safe to re-run.

------------------------------------------------------------------------------------------------------
-- WhatsApp: trip planned (3 vars, no button)
------------------------------------------------------------------------------------------------------
INSERT INTO atlas_app.merchant_message (
    merchant_id,
    merchant_operating_city_id,
    message_key,
    message,
    template_id,
    contains_url_button,
    created_at,
    updated_at
)
SELECT
    moc.merchant_id,
    moc.id,
    'WHATSAPP_SHUTTLE_TRIP_PLANNED',
    'Hello {#var1#}.\n\nYour shuttle is planned.\n\nBoard at: {#var2#}\nTime: {#var3#}\n\nYou can cancel your seat from the app until the shuttle reaches your stop.',
    '<GUPSHUP_TEMPLATE_ID>',
    false,
    CURRENT_TIMESTAMP,
    CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
WHERE moc.id = 'da7e19c8-2d86-66ea-039c-edfd8e34ebdc'
ON CONFLICT DO NOTHING;
