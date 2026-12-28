-- {"api":"GetCorporateShuttlePublishedRoutes","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/GET_CORPORATE_SHUTTLE_PUBLISHED_ROUTES' ) ON CONFLICT DO NOTHING;

-- {"api":"PostCorporateShuttleRoutesPublish","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_ROUTES_PUBLISH' ) ON CONFLICT DO NOTHING;

-- {"api":"GetCorporateShuttleSubscriptions","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/GET_CORPORATE_SHUTTLE_SUBSCRIPTIONS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetCorporateShuttleSessionStatus","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/GET_CORPORATE_SHUTTLE_SESSION_STATUS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetCorporateShuttleAnalysis","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/GET_CORPORATE_SHUTTLE_ANALYSIS' ) ON CONFLICT DO NOTHING;

-- {"api":"PostCorporateShuttleAnalysisCancel","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_ANALYSIS_CANCEL' ) ON CONFLICT DO NOTHING;

-- {"api":"PostCorporateShuttleSessionSelect","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_SELECT' ) ON CONFLICT DO NOTHING;

-- {"api":"PostCorporateShuttleSessionReset","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_RESET' ) ON CONFLICT DO NOTHING;

-- {"api":"PostCorporateShuttleSessionInGims","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_IN_GIMS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetCorporateShuttleHistory","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/GET_CORPORATE_SHUTTLE_HISTORY' ) ON CONFLICT DO NOTHING;

-- {"api":"PostCorporateShuttleRequestsGimsCheck","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_REQUESTS_GIMS_CHECK' ) ON CONFLICT DO NOTHING;

-- {"api":"GetCorporateShuttleCompaniesStopMode","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/GET_CORPORATE_SHUTTLE_COMPANIES_STOP_MODE' ) ON CONFLICT DO NOTHING;

-- {"api":"PostCorporateShuttleCompaniesStopMode","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_COMPANIES_STOP_MODE' ) ON CONFLICT DO NOTHING;

-- {"api":"PostCorporateShuttleManualRuns","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_MANUAL_RUNS' ) ON CONFLICT DO NOTHING;

-- {"api":"PostCorporateShuttleRequestsDecisions","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_REQUESTS_DECISIONS' ) ON CONFLICT DO NOTHING;

-- {"api":"PostCorporateShuttleSessionReplan","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_REPLAN' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostCorporateShuttleSessionFinalise","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/CORPORATE_SHUTTLE/POST_CORPORATE_SHUTTLE_SESSION_FINALISE' ) ON CONFLICT DO NOTHING;
