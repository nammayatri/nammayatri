-- Clouds on which KV cloud fallback and multi-cloud read are on, seeded off in both apps.
-- Safe to run again: an existing row is left as it is. List clouds as "AWS", "GCP" or "NAMMA".

INSERT INTO atlas_app.system_configs (id, config_value)
VALUES ('kv_cloud_configs', '{"kvCloudFallbackClouds": [], "kvMultiCloudReadClouds": []}')
ON CONFLICT (id) DO NOTHING;

INSERT INTO atlas_driver_offer_bpp.system_configs (id, config_value)
VALUES ('kv_cloud_configs', '{"kvCloudFallbackClouds": [], "kvMultiCloudReadClouds": []}')
ON CONFLICT (id) DO NOTHING;
