-- Switch for the whole cross-cloud forwarder, seeded on in both apps. Safe to run again:
-- an existing row is left as it is. A missing row also means on.

INSERT INTO atlas_app.system_configs (id, config_value)
VALUES ('cross_cloud_forwarder', '{"enabled": true}')
ON CONFLICT (id) DO NOTHING;

INSERT INTO atlas_driver_offer_bpp.system_configs (id, config_value)
VALUES ('cross_cloud_forwarder', '{"enabled": true}')
ON CONFLICT (id) DO NOTHING;
