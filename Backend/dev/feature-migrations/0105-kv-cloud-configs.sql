-- Clouds on which KV cloud fallback and multi-cloud read are on, seeded to match the live env flags
-- (KV_CLOUD_FALLBACK_ENABLED and KV_MULTI_CLOUD_READ_ENABLED, both True on AWS and GCP) so a deploy keeps today's reads.
-- kvForceBothCloudsTables lists tables that always read every cloud and fall back to the other cloud, whatever the two cloud lists say; use it for domain rows that unrouted webhooks or Beckn calls write from the other cloud (for example driver_information, driver_stats, person_flow_status).
-- kvTransactionalTables, when present, limits both to the listed table names; every other table reads and writes only its local cloud's Redis and the DB.
-- Left out here, so every table stays cross cloud until ops sets the list, for example:
--   UPDATE atlas_driver_offer_bpp.system_configs SET config_value = '{"kvCloudFallbackClouds": [], "kvMultiCloudReadClouds": ["AWS","GCP"], "kvTransactionalTables": ["ride","booking"]}' WHERE id = 'kv_cloud_configs';
-- Safe to run again: an existing row is left as it is. List clouds as "AWS", "GCP" or "NAMMA".

INSERT INTO atlas_app.system_configs (id, config_value)
VALUES ('kv_cloud_configs', '{"kvCloudFallbackClouds": ["AWS","GCP"], "kvMultiCloudReadClouds": ["AWS","GCP"]}')
ON CONFLICT (id) DO NOTHING;

INSERT INTO atlas_driver_offer_bpp.system_configs (id, config_value)
VALUES ('kv_cloud_configs', '{"kvCloudFallbackClouds": ["AWS","GCP"], "kvMultiCloudReadClouds": ["AWS","GCP"]}')
ON CONFLICT (id) DO NOTHING;
