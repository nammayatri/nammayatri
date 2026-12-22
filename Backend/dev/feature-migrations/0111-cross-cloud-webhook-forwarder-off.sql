-- Webhook cloud routing switch, seeded off. Webhooks are handled where they arrive until it is turned on.
-- To turn on: set config_value to {"enabled": true}. The cross_cloud_forwarder switch must also be on.
-- Safe to run again: an existing row is left as it is.

INSERT INTO atlas_app.system_configs (id, config_value)
VALUES ('cross_cloud_webhook_forwarder', '{"enabled": false}')
ON CONFLICT (id) DO NOTHING;

INSERT INTO atlas_driver_offer_bpp.system_configs (id, config_value)
VALUES ('cross_cloud_webhook_forwarder', '{"enabled": false}')
ON CONFLICT (id) DO NOTHING;
