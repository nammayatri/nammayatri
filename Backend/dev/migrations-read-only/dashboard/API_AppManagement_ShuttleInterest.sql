-- {"api":"GetShuttleInterestList","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"GetShuttleInterestMapPoints","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_MAP_POINTS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetShuttleInterestPublishedRoutes","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_PUBLISHED_ROUTES' ) ON CONFLICT DO NOTHING;

-- {"api":"PostShuttleInterestShuttleRoutesPublish","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SHUTTLE_ROUTES_PUBLISH' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetShuttleInterestSubscriptions","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_SUBSCRIPTIONS' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetShuttleInterestSessionStatus","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_SESSION_STATUS' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetShuttleInterestAnalysis","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_ANALYSIS' ) ON CONFLICT DO NOTHING;

-- {"api":"PostShuttleInterestAnalysisCancel","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_ANALYSIS_CANCEL' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostShuttleInterestSessionSelect","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_SELECT' ) ON CONFLICT DO NOTHING;

-- {"api":"PostShuttleInterestSessionReset","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_RESET' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostShuttleInterestSessionInGims","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_IN_GIMS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetShuttleInterestHistory","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_HISTORY' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetShuttleInterestSessionTimetable","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_SESSION_TIMETABLE' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostShuttleInterestSessionWindow","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_WINDOW' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetShuttleInterestStopRequests","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_STOP_REQUESTS' ) ON CONFLICT DO NOTHING;

-- {"api":"PostShuttleInterestStopRequestsReview","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_STOP_REQUESTS_REVIEW' ) ON CONFLICT DO NOTHING;

-- {"api":"GetShuttleInterestCompaniesStopMode","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/GET_SHUTTLE_INTEREST_COMPANIES_STOP_MODE' ) ON CONFLICT DO NOTHING;

-- {"api":"PostShuttleInterestCompaniesStopMode","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_COMPANIES_STOP_MODE' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostShuttleInterestManualRuns","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_MANUAL_RUNS' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostShuttleInterestRequestsDecisions","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_REQUESTS_DECISIONS' ) ON CONFLICT DO NOTHING;

-- {"api":"PostShuttleInterestPublishedRoutesWithEdits","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_PUBLISHED_ROUTES_WITH_EDITS' ) ON CONFLICT DO NOTHING;

-- {"api":"PostShuttleInterestSessionReplan","migration":"capability","param":"corporate-shuttle.routes.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.routes.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_SESSION_REPLAN' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostShuttleInterestStopRequestsGimsCheck","migration":"capability","param":"corporate-shuttle.interest.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'corporate-shuttle.interest.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/SHUTTLE_INTEREST/POST_SHUTTLE_INTEREST_STOP_REQUESTS_GIMS_CHECK' ) ON CONFLICT DO NOTHING;
