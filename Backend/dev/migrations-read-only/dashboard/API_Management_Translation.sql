-- {"api":"GetTranslationDomains","migration":"capability","param":"system-config.translation.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.translation.read', 'DASHBOARD', 'RIDER_MANAGEMENT/TRANSLATION/GET_TRANSLATION_DOMAINS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTranslationKeys","migration":"capability","param":"system-config.translation.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.translation.read', 'DASHBOARD', 'RIDER_MANAGEMENT/TRANSLATION/GET_TRANSLATION_KEYS' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostTranslationUpsert","migration":"capability","param":"system-config.translation.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.translation.write', 'DASHBOARD', 'RIDER_MANAGEMENT/TRANSLATION/POST_TRANSLATION_UPSERT' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetTranslationSearch","migration":"capability","param":"system-config.translation.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.translation.read', 'DASHBOARD', 'RIDER_MANAGEMENT/TRANSLATION/GET_TRANSLATION_SEARCH' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetTranslationAllKeys","migration":"capability","param":"system-config.translation.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.translation.read', 'DASHBOARD', 'RIDER_MANAGEMENT/TRANSLATION/GET_TRANSLATION_ALL_KEYS' ) ON CONFLICT DO NOTHING;
