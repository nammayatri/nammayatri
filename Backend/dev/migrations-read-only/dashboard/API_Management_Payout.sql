-- {"api":"GetPayoutPayoutScheduledPayoutConfig","migration":"capability","param":"finance.payout.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/GET_PAYOUT_PAYOUT_SCHEDULED_PAYOUT_CONFIG' ) ON CONFLICT DO NOTHING;

-- {"api":"GetPayoutAdhocLookup","migration":"capability","param":"finance.payout.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/GET_PAYOUT_ADHOC_LOOKUP' ) ON CONFLICT DO NOTHING;

-- {"api":"PostPayoutAdhocInitiate","migration":"capability","param":"finance.payout.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.write', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/POST_PAYOUT_ADHOC_INITIATE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetPayoutBatchList","migration":"capability","param":"finance.payout.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/GET_PAYOUT_BATCH_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"GetPayoutBatchOrders","migration":"capability","param":"finance.payout.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/GET_PAYOUT_BATCH_ORDERS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetPayoutExcluded","migration":"capability","param":"finance.payout.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/GET_PAYOUT_EXCLUDED' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostPayoutPayoutReleaseHold","migration":"capability","param":"finance.payout.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.write', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/POST_PAYOUT_PAYOUT_RELEASE_HOLD' ) ON CONFLICT DO NOTHING;

-- {"api":"PostPayoutBatchRecheck","migration":"capability","param":"finance.payout.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.write', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/POST_PAYOUT_BATCH_RECHECK' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetPayoutTransferNeedsReview","migration":"capability","param":"finance.payout.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.read', 'DASHBOARD', 'RIDER_MANAGEMENT/PAYOUT/GET_PAYOUT_TRANSFER_NEEDS_REVIEW' ) ON CONFLICT DO NOTHING;

-- {"api":"PostPayoutTransferResolve","migration":"capability","param":"finance.payout.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.write', 'DASHBOARD', 'RIDER_MANAGEMENT/PAYOUT/POST_PAYOUT_TRANSFER_RESOLVE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetPayoutTransferNeedsReview","migration":"capability","param":"finance.payout.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/GET_PAYOUT_TRANSFER_NEEDS_REVIEW' ) ON CONFLICT DO NOTHING;

-- {"api":"PostPayoutTransferResolve","migration":"capability","param":"finance.payout.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.write', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/POST_PAYOUT_TRANSFER_RESOLVE' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetPayoutPayoutOrderSettledEntries","migration":"capability","param":"finance.payout.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/GET_PAYOUT_PAYOUT_ORDER_SETTLED_ENTRIES' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetPayoutPayoutParked","migration":"capability","param":"finance.payout.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/GET_PAYOUT_PAYOUT_PARKED' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetPayoutPayoutOfferPayouts","migration":"capability","param":"finance.payout.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.read', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/GET_PAYOUT_PAYOUT_OFFER_PAYOUTS' ) ON CONFLICT DO NOTHING;

-- {"api":"PostPayoutPayoutApprove","migration":"capability","param":"finance.payout.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.write', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/POST_PAYOUT_PAYOUT_APPROVE' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostPayoutPayoutReject","migration":"capability","param":"finance.payout.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'finance.payout.write', 'DASHBOARD', 'PROVIDER_MANAGEMENT/PAYOUT/POST_PAYOUT_PAYOUT_REJECT' ) ON CONFLICT DO NOTHING;
