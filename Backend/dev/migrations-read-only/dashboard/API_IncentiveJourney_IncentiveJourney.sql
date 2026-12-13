-- {"api":"GetIncentiveJourneyList","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyCreate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_CREATE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyMilestoneList","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_MILESTONE_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyMilestoneCreate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_MILESTONE_CREATE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyStatsHistory","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_STATS_HISTORY' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyStatsWaiveOff","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_STATS_WAIVE_OFF' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyPersonAssignments","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_PERSON_ASSIGNMENTS' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyCohortCreate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_COHORT_CREATE' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyCohortJourneyCreate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_COHORT_JOURNEY_CREATE' ) ON CONFLICT DO NOTHING;

-- {"api":"PutIncentiveJourneyCohortJourneyUpdate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/PUT_INCENTIVE_JOURNEY_COHORT_JOURNEY_UPDATE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyCohortJourneyList","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_COHORT_JOURNEY_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyAssign","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_ASSIGN' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyList","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyCreate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_CREATE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyMilestoneList","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_MILESTONE_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyMilestoneCreate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_MILESTONE_CREATE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyStatsHistory","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_STATS_HISTORY' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyStatsWaiveOff","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_STATS_WAIVE_OFF' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyDriverAssignments","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_DRIVER_ASSIGNMENTS' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyCohortCreate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_COHORT_CREATE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyCohortList","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_COHORT_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyCohortJourneyCreate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_COHORT_JOURNEY_CREATE' ) ON CONFLICT DO NOTHING;

-- {"api":"PutIncentiveJourneyCohortJourneyUpdate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/PUT_INCENTIVE_JOURNEY_COHORT_JOURNEY_UPDATE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyCohortJourneyList","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_COHORT_JOURNEY_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyAssign","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_ASSIGN' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyUnassign","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_UNASSIGN' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyAssignBulkFromS3","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_ASSIGN_BULK_FROM_S3' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyAssignBulkFromS3List","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_ASSIGN_BULK_FROM_S3_LIST' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyAutoApplyCohortCreate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_AUTO_APPLY_COHORT_CREATE' ) ON CONFLICT DO NOTHING;

-- {"api":"PutIncentiveJourneyAutoApplyCohortUpdate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/PUT_INCENTIVE_JOURNEY_AUTO_APPLY_COHORT_UPDATE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyAutoApplyCohortList","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_AUTO_APPLY_COHORT_LIST' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostIncentiveJourneyUnassign","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_UNASSIGN' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostIncentiveJourneyCohortJourneyRoll","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_COHORT_JOURNEY_ROLL' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyCohortJourneyRoll","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_COHORT_JOURNEY_ROLL' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostIncentiveJourneyOptIn","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_OPT_IN' ) ON CONFLICT DO NOTHING;

-- {"api":"PostIncentiveJourneyOptIn","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_OPT_IN' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostIncentiveJourneyStreakEndInspect","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_STREAK_END_INSPECT' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PutIncentiveJourneyMilestoneUpdate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'RIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/PUT_INCENTIVE_JOURNEY_MILESTONE_UPDATE' ) ON CONFLICT DO NOTHING;

-- {"api":"PutIncentiveJourneyMilestoneUpdate","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/PUT_INCENTIVE_JOURNEY_MILESTONE_UPDATE' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostIncentiveJourneyUnassignBulkFromS3","migration":"capability","param":"system-config.coins.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.write', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/POST_INCENTIVE_JOURNEY_UNASSIGN_BULK_FROM_S3' ) ON CONFLICT DO NOTHING;

-- {"api":"GetIncentiveJourneyUnassignBulkFromS3List","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_UNASSIGN_BULK_FROM_S3_LIST' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetIncentiveJourneyCohortJourneyMembers","migration":"capability","param":"system-config.coins.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'system-config.coins.read', 'DASHBOARD', 'PROVIDER_INCENTIVE_JOURNEY/INCENTIVE_JOURNEY/GET_INCENTIVE_JOURNEY_COHORT_JOURNEY_MEMBERS' ) ON CONFLICT DO NOTHING;
