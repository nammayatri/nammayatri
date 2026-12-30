-- rider-app rotates the dashboard session tokens it verifies (Tools.Auth.Common.rotateToken), which rewrites the
-- login's row. 0109 gave it only SELECT and DELETE on registration_token, so grant exactly the columns rotation sets.
DO $$
BEGIN
  IF EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'atlas_app_user') THEN
    GRANT UPDATE (token, prev_token, rotated_at) ON atlas_dashboard.registration_token TO atlas_app_user;
  END IF;
END $$;
