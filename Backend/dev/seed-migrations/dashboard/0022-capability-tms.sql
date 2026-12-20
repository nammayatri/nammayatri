-- Capabilities for the TMS admin proxy routes in control-center
-- (server/src/routes/tms{Contracts,Rules,Routing,Incidents,Inspections,Attendance}.ts).
-- Checked inside control-center, not bound to any dashboard endpoint, so no
-- capability_endpoint rows. Granted per role or per person from Access Control.
INSERT INTO atlas_dashboard.capability (id, domain, description, is_system) VALUES
    ('tms.contracts.read',    'tms', 'View TMS contracts and rule versions', false),
    ('tms.contracts.write',   'tms', 'Create and update TMS contracts and rule versions', false),
    ('tms.billing.read',      'tms', 'View TMS bills and bill PDFs', false),
    ('tms.billing.write',     'tms', 'Create TMS bills and change bill status', false),
    ('tms.rules.read',        'tms', 'View TMS alert rules', false),
    ('tms.rules.write',       'tms', 'Create and update TMS alert rules', false),
    ('tms.routing.read',      'tms', 'View TMS routing rules and recipient contacts', false),
    ('tms.routing.write',     'tms', 'Change TMS routing rules and recipient contacts', false),
    ('tms.incidents.read',    'tms', 'View TMS incidents', false),
    ('tms.incidents.resolve', 'tms', 'Resolve TMS incidents', false),
    ('tms.inspections.read',  'tms', 'View TMS vehicle inspections', false),
    ('tms.attendance.read',   'tms', 'View TMS crew attendance', false)
ON CONFLICT (id) DO NOTHING;

-- Keep JUSPAY_ADMIN able to use TMS, and able to grant these to other roles.
-- Roles absent on a side are skipped harmlessly.
INSERT INTO atlas_dashboard.role_capability (role_id, capability_id)
SELECT r.id, c.id FROM atlas_dashboard.role r
JOIN atlas_dashboard.capability c ON c.domain = 'tms'
WHERE r.name = 'JUSPAY_ADMIN'
ON CONFLICT DO NOTHING;
