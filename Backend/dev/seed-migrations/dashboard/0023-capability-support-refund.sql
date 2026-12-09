-- Support refunds raised in Control Center (RIDER_MANAGEMENT/SUPPORT_REFUND/*). The endpoint links
-- come from migrations-read-only/dashboard/API_Management_SupportRefund.sql; these are the
-- capabilities they point to (all city-operations.support_refund.*, so the pages sit in the City
-- Operations module). Grant them to roles from the dashboard:
--   agents and above          raise, read
--   TLs                       + approve_tl, pii_read
--   city Ops                  + approve_ops
--   Finance manager           + approve_finance, payout_record
--   Ops manager               + ops_manager (raises B4, takes escalations)
-- Which step an approver may act on is checked in the handler from these capabilities, so an
-- approver needs only their own.
INSERT INTO atlas_dashboard.capability (id, domain, description, is_system) VALUES
    ('city-operations.support_refund.raise', 'city-operations', 'Raise, edit, cancel and re-raise support refunds, and add proof', false),
    ('city-operations.support_refund.read', 'city-operations', 'View support refunds, their proof and history', false),
    ('city-operations.support_refund.pii_read', 'city-operations', 'Reveal the payee UPI id and email of a support refund (logged)', false),
    ('city-operations.support_refund.approve_tl', 'city-operations', 'Approve or reject TL steps of support refunds, and release holds', false),
    ('city-operations.support_refund.approve_ops', 'city-operations', 'Approve or reject city Ops steps of support refunds (B3 step 2, escalated TL steps), and release holds', false),
    ('city-operations.support_refund.approve_finance', 'city-operations', 'Approve or reject Finance manager steps of support refunds (B3 step 2, B4)', false),
    ('city-operations.support_refund.ops_manager', 'city-operations', 'Raise B4 support refunds and approve escalated steps', false),
    ('city-operations.support_refund.payout_record', 'city-operations', 'Record a support refund as paid (with UTR) or failed', false)
ON CONFLICT (id) DO NOTHING;

-- An endpoint is reachable with ANY of its capabilities. The generated links give approve,
-- reject and hold release to approve_tl; every approver capability reaches approve and reject,
-- and the Ops ones reach hold release.
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES
    ('city-operations.support_refund.approve_ops', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_APPROVE'),
    ('city-operations.support_refund.approve_finance', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_APPROVE'),
    ('city-operations.support_refund.ops_manager', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_APPROVE'),
    ('city-operations.support_refund.approve_ops', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REJECT'),
    ('city-operations.support_refund.approve_finance', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REJECT'),
    ('city-operations.support_refund.ops_manager', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REJECT'),
    ('city-operations.support_refund.approve_ops', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_HOLD_RELEASE'),
    ('city-operations.support_refund.ops_manager', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_HOLD_RELEASE')
ON CONFLICT DO NOTHING;
