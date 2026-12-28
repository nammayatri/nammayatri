-- Push + WhatsApp copy for RiderPush_Frfs_CancelledByOps / RiderPush_Frfs_RescheduledByOps
-- (Domain.Types.TranslationKeys) and the paired WHATSAPP_FRFS_TICKET_{CANCELLED,RESCHEDULED}_BY_OPS
-- MessageKey (spec/Storage/Merchant.yaml). Seeded for every existing city, English only; other
-- languages fall back to English until translated. The WhatsApp template_id is left blank -- the
-- send degrades to a no-op log until a real BSP template is approved and this row is updated.
INSERT INTO atlas_app.merchant_push_notification (
    fcm_notification_type,
    key,
    merchant_id,
    merchant_operating_city_id,
    title,
    body,
    language,
    should_trigger,
    created_at,
    updated_at
)
SELECT
    'CANCELLED_PRODUCT',
    copy.key,
    moc.merchant_id,
    moc.id,
    copy.title,
    copy.body,
    'ENGLISH',
    true,
    CURRENT_TIMESTAMP,
    CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
JOIN (VALUES
    ('FRFS_CANCELLED_BY_OPS', 'Your ticket was cancelled', 'Support cancelled your ticket from {#fromStation#} to {#toStation#} on your behalf.'),
    ('FRFS_RESCHEDULED_BY_OPS', 'Your ticket was rescheduled', 'Support rescheduled your ticket from {#fromStation#} to {#toStation#} to a new trip on your behalf.')
) AS copy (key, title, body) ON true
WHERE NOT EXISTS (
    SELECT 1
    FROM atlas_app.merchant_push_notification mpn
    WHERE mpn.key = copy.key
      AND mpn.merchant_operating_city_id = moc.id
      AND mpn.language = 'ENGLISH'
);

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
    msg.message_key,
    msg.message,
    '',
    false,
    CURRENT_TIMESTAMP,
    CURRENT_TIMESTAMP
FROM atlas_app.merchant_operating_city moc
CROSS JOIN (VALUES
    ('WHATSAPP_FRFS_TICKET_CANCELLED_BY_OPS', E'Support cancelled your ticket from {#fromStation#} to {#toStation#} on your behalf.'),
    ('WHATSAPP_FRFS_TICKET_RESCHEDULED_BY_OPS', E'Support rescheduled your ticket from {#fromStation#} to {#toStation#} to a new trip on your behalf.')
) AS msg (message_key, message)
ON CONFLICT DO NOTHING;
