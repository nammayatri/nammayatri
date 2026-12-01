-- Capabilities and roles for the permit dashboard APIs
-- (PROVIDER_PERMIT/PERMIT/...). The generator emits the capability_endpoint rows from the
-- `migrate: capability:` lines in lib/permit's Permit.yaml, but not the capability rows
-- themselves, so they are seeded here.
--
-- PICNIC_DTO, the District Transport Officer, approves or rejects every picnic application.
-- PICNIC_DC, the District Commissioner, sees every application and decides those that a
-- district rule escalates to the DC, after the DTO has approved them.
-- PICNIC_CHECKPOINT scans passes, and can cancel an approved pass with the reason.
--
-- A capability applies to an endpoint, not to a permit type. These roles are named for
-- picnic permits but are not limited to them: decide per-type access before a second
-- permit type is enabled.

INSERT INTO atlas_dashboard.capability (id, domain, description, is_system) VALUES
    ('permit.application.read', 'permit', 'View permit applications and their photos', false),
    ('permit.application.decide', 'permit', 'Approve or reject standard permit applications', false),
    ('permit.application.dc_decide', 'permit', 'Approve or reject applications reserved for the District Commissioner', false),
    ('permit.pass.verify', 'permit', 'Scan and verify permit passes', false),
    ('permit.pass.reject', 'permit', 'Cancel an approved pass at a checkpoint, with the reason', false)
ON CONFLICT (id) DO NOTHING;

INSERT INTO atlas_dashboard.role (id, name, dashboard_access_type, description, created_at, updated_at)
SELECT '8e144b6b-703c-5ace-82b5-b4ca4373ab02', 'PICNIC_DTO', 'DASHBOARD_USER', 'PICNIC_DTO (created by capability seed)', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_dashboard.role WHERE name = 'PICNIC_DTO');

INSERT INTO atlas_dashboard.role (id, name, dashboard_access_type, description, created_at, updated_at)
SELECT 'fa232d39-0a73-562d-aade-eccf159f6c1e', 'PICNIC_DC', 'DASHBOARD_USER', 'PICNIC_DC (created by capability seed)', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_dashboard.role WHERE name = 'PICNIC_DC');

INSERT INTO atlas_dashboard.role (id, name, dashboard_access_type, description, created_at, updated_at)
SELECT 'b99e8432-7531-54e8-99a9-bd2ed3a2b671', 'PICNIC_CHECKPOINT', 'DASHBOARD_USER', 'PICNIC_CHECKPOINT (created by capability seed)', now(), now()
WHERE NOT EXISTS (SELECT 1 FROM atlas_dashboard.role WHERE name = 'PICNIC_CHECKPOINT');

-- Granted by role name, so it applies in every environment.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.capability_id
FROM atlas_dashboard.role r
JOIN (VALUES
    ('PICNIC_DTO', 'permit.application.read'),
    ('PICNIC_DTO', 'permit.application.decide'),
    ('PICNIC_DC', 'permit.application.read'),
    ('PICNIC_DC', 'permit.application.dc_decide'),
    ('PICNIC_CHECKPOINT', 'permit.pass.verify'),
    ('PICNIC_CHECKPOINT', 'permit.pass.reject')
) AS c(role_name, capability_id) ON c.role_name = r.name
ON CONFLICT DO NOTHING;
