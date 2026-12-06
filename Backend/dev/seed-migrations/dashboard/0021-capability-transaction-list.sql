-- Capability mapping for GET /listTransactions (the operator-action audit trail).
--
-- The route is DashboardAuth 'DASHBOARD_USER and the handler runs Capability.enforce, which fails
-- closed: without this row the endpoint is 403 for everyone except SUPER_ADMIN.

INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id)
VALUES ('admin.audit.read', 'DASHBOARD', 'DASHBOARD_TRANSACTION_LIST')
ON CONFLICT (capability_id, server_name, endpoint_id) DO NOTHING;
