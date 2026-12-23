-- {"api":"GetTicketServiceOccupancy","migration":"capability","param":"city-operations.parking_cluster.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_cluster.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_SERVICE_OCCUPANCY' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceRevenue","migration":"capability","param":"city-operations.parking_revenue.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_revenue.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_REVENUE' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketCityRevenue","migration":"capability","param":"city-operations.parking.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_CITY_REVENUE' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostTicketPlacePlateOcr","migration":"capability","param":"city-operations.parking_marshal.execute","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_marshal.execute', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_PLATE_OCR' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceViolationMedia","migration":"capability","param":"city-operations.parking_violation.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_violation.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATION_MEDIA' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceViolations","migration":"capability","param":"city-operations.parking_violation.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_violation.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATIONS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceViolations","migration":"capability","param":"city-operations.parking_violation.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_violation.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_VIOLATIONS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceViolation","migration":"capability","param":"city-operations.parking_violation.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_violation.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_VIOLATION' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketCityViolations","migration":"capability","param":"city-operations.parking.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_CITY_VIOLATIONS' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostTicketPlaceViolationRespond","migration":"capability","param":"city-operations.parking_violation.approve","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_violation.approve', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATION_RESPOND' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetTicketPlaceTowings","migration":"capability","param":"city-operations.parking_towing.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWINGS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceTowingAgencies","migration":"capability","param":"city-operations.parking_towing.dispatch","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.dispatch', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWING_AGENCIES' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceTowing","migration":"capability","param":"city-operations.parking_towing.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWING' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceTowingManage","migration":"capability","param":"city-operations.parking_towing.manage","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.manage', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_MANAGE' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceTowingAgency","migration":"capability","param":"city-operations.parking_towing.dispatch","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.dispatch', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_AGENCY' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceTowingField","migration":"capability","param":"city-operations.parking_towing.field","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.field', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_FIELD' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceTowingWaiveFee","migration":"capability","param":"city-operations.parking_towing.waive","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.waive', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_WAIVE_FEE' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostTicketPlaceDuties","migration":"capability","param":"city-operations.parking_duty.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_duty.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTIES' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceDuties","migration":"capability","param":"city-operations.parking_duty.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_duty.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_DUTIES' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceDutyUpdate","migration":"capability","param":"city-operations.parking_duty.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_duty.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTY_UPDATE' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceDutyCheckIn","migration":"capability","param":"city-operations.parking_duty.self","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_duty.self', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTY_CHECK_IN' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceDutyCheckOut","migration":"capability","param":"city-operations.parking_duty.self","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_duty.self', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTY_CHECK_OUT' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetTicketPlaceDutyOptions","migration":"capability","param":"city-operations.parking_duty.write","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_duty.write', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_DUTY_OPTIONS' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetTicketPlaceViolationKinds","migration":"capability","param":"city-operations.parking_violation.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_violation.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_VIOLATION_KINDS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceClampings","migration":"capability","param":"city-operations.parking_clamping.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_clamping.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_CLAMPINGS' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceClamping","migration":"capability","param":"city-operations.parking_clamping.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_clamping.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_CLAMPING' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceClampingManage","migration":"capability","param":"city-operations.parking_clamping.manage","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_clamping.manage', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_MANAGE' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceClampingField","migration":"capability","param":"city-operations.parking_clamping.manage","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_clamping.manage', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_FIELD' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceClampingWaiveFee","migration":"capability","param":"city-operations.parking_clamping.waive","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_clamping.waive', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_WAIVE_FEE' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetTicketPlaceRecoveries","migration":"capability","param":"city-operations.parking_towing.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_RECOVERIES' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceRecoveryAgencies","migration":"capability","param":"city-operations.parking_towing.dispatch","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.dispatch', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_RECOVERY_AGENCIES' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceRecovery","migration":"capability","param":"city-operations.parking_towing.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_RECOVERY' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceRecoveryManage","migration":"capability","param":"city-operations.parking_towing.manage","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.manage', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_RECOVERY_MANAGE' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceRecoveryAgency","migration":"capability","param":"city-operations.parking_towing.dispatch","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.dispatch', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_RECOVERY_AGENCY' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceRecoveryField","migration":"capability","param":"city-operations.parking_towing.field","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.field', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_RECOVERY_FIELD' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceRecoveryWaiveFee","migration":"capability","param":"city-operations.parking_towing.waive","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_towing.waive', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_RECOVERY_WAIVE_FEE' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"GetTicketPlaceRecoveries","migration":"capability","param":"city-operations.parking_recovery.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_recovery.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_RECOVERIES' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceRecoveryAgencies","migration":"capability","param":"city-operations.parking_recovery.dispatch","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_recovery.dispatch', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_RECOVERY_AGENCIES' ) ON CONFLICT DO NOTHING;

-- {"api":"GetTicketPlaceRecovery","migration":"capability","param":"city-operations.parking_recovery.read","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_recovery.read', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_RECOVERY' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceRecoveryManage","migration":"capability","param":"city-operations.parking_recovery.manage","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_recovery.manage', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_RECOVERY_MANAGE' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceRecoveryAgency","migration":"capability","param":"city-operations.parking_recovery.dispatch","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_recovery.dispatch', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_RECOVERY_AGENCY' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceRecoveryField","migration":"capability","param":"city-operations.parking_recovery.field","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_recovery.field', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_RECOVERY_FIELD' ) ON CONFLICT DO NOTHING;

-- {"api":"PostTicketPlaceRecoveryWaiveFee","migration":"capability","param":"city-operations.parking_recovery.waive","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_recovery.waive', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_RECOVERY_WAIVE_FEE' ) ON CONFLICT DO NOTHING;


------- SQL updates -------

-- {"api":"PostTicketPlaceClampingField","migration":"capability","param":"city-operations.parking_clamping.field","schema":"atlas_dashboard"}
INSERT INTO atlas_dashboard.capability_endpoint (capability_id, server_name, endpoint_id) VALUES ( 'city-operations.parking_clamping.field', 'DASHBOARD', 'RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_FIELD' ) ON CONFLICT DO NOTHING;
