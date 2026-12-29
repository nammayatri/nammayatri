INSERT INTO atlas_driver_offer_bpp.system_configs (id, config_value)
VALUES ('ride_end_fast_path', '{"defaultLevel": 0, "cityLevels": {}}')
ON CONFLICT (id) DO NOTHING;
