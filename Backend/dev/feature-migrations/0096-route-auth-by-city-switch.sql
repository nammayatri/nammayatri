-- Cross-cloud login routing switch, seeded off in both apps. Safe to run again: an existing
-- row is left as it is. A missing row also means off; this row stops the
-- system_configs_find_failed metric for route_auth_by_city.
-- Turning it on or off is done by hand with an UPDATE on each cloud, in both schemas
-- (see docs/backend/12-multi-cloud.md), never in a migration.

INSERT INTO atlas_app.system_configs (id, config_value)
VALUES ('route_auth_by_city', '{"enabled": false}')
ON CONFLICT (id) DO NOTHING;

INSERT INTO atlas_driver_offer_bpp.system_configs (id, config_value)
VALUES ('route_auth_by_city', '{"enabled": false}')
ON CONFLICT (id) DO NOTHING;
