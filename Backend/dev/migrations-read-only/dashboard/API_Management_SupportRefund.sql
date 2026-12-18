-- {"api":"GetSupportRefundRidePrefill","migration":"capability","param":"city-operations.support_refund.raise","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.raise', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_RIDE_PREFILL' ) ON CONFLICT DO NOTHING;

-- {"api":"GetSupportRefundTicketPrefill","migration":"capability","param":"city-operations.support_refund.raise","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.raise', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_TICKET_PREFILL' ) ON CONFLICT DO NOTHING;

-- {"api":"PostSupportRefundDraft","migration":"capability","param":"city-operations.support_refund.raise","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.raise', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_DRAFT' ) ON CONFLICT DO NOTHING;

-- {"api":"PostSupportRefundSubmit","migration":"capability","param":"city-operations.support_refund.raise","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.raise', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_SUBMIT' ) ON CONFLICT DO NOTHING;

-- {"api":"PostSupportRefundEdit","migration":"capability","param":"city-operations.support_refund.raise","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.raise', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_EDIT' ) ON CONFLICT DO NOTHING;

-- {"api":"PostSupportRefundCancel","migration":"capability","param":"city-operations.support_refund.raise","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.raise', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_CANCEL' ) ON CONFLICT DO NOTHING;

-- {"api":"PostSupportRefundReraise","migration":"capability","param":"city-operations.support_refund.raise","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.raise', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_RERAISE' ) ON CONFLICT DO NOTHING;

-- {"api":"PostSupportRefundProof","migration":"capability","param":"city-operations.support_refund.raise","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.raise', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_PROOF' ) ON CONFLICT DO NOTHING;

-- {"api":"GetSupportRefundList","migration":"capability","param":"city-operations.support_refund.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.read', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"GetSupportRefundInfo","migration":"capability","param":"city-operations.support_refund.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.read', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_INFO' ) ON CONFLICT DO NOTHING;

-- {"api":"GetSupportRefundProof","migration":"capability","param":"city-operations.support_refund.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.read', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/GET_SUPPORT_REFUND_PROOF' ) ON CONFLICT DO NOTHING;

-- {"api":"PostSupportRefundReveal","migration":"capability","param":"city-operations.support_refund.pii_read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.pii_read', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REVEAL' ) ON CONFLICT DO NOTHING;

-- {"api":"PostSupportRefundApprove","migration":"capability","param":"city-operations.support_refund.approve_tl","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.approve_tl', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_APPROVE' ) ON CONFLICT DO NOTHING;

-- {"api":"PostSupportRefundReject","migration":"capability","param":"city-operations.support_refund.approve_tl","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.approve_tl', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_REJECT' ) ON CONFLICT DO NOTHING;

-- {"api":"PostSupportRefundHoldRelease","migration":"capability","param":"city-operations.support_refund.approve_tl","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.approve_tl', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_HOLD_RELEASE' ) ON CONFLICT DO NOTHING;

-- {"api":"PostSupportRefundMarkPaid","migration":"capability","param":"city-operations.support_refund.payout_record","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.payout_record', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_MARK_PAID' ) ON CONFLICT DO NOTHING;

-- {"api":"PostSupportRefundMarkFailed","migration":"capability","param":"city-operations.support_refund.payout_record","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.support_refund.payout_record', 'DASHBOARD', 'RIDER_MANAGEMENT/SUPPORT_REFUND/POST_SUPPORT_REFUND_MARK_FAILED' ) ON CONFLICT DO NOTHING;
