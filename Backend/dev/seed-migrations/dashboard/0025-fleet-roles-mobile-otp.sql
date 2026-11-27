-- A phone OTP is the only login a fleet owner or an operator has. While a merchant is in ENFORCE it is
-- refused for anyone who holds a role whose two_fa_mode is not MOBILE_OTP, so the fleet-side roles are
-- set to MOBILE_OTP as data. Run this once per environment before switching any merchant to ENFORCE.
-- (Replaces the earlier two_fa_exempt = true seed: two_fa_exempt is no longer read by the app.)
UPDATE atlas_dashboard.role
   SET two_fa_mode = 'MOBILE_OTP'
 WHERE dashboard_access_type IN ('FLEET_OWNER', 'RENTAL_FLEET_OWNER', 'DASHBOARD_OPERATOR');
