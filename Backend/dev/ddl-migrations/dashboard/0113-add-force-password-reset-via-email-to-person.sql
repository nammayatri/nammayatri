-- Set together with force_password_change by the super-admin force reset: such a person must
-- set the new password through the emailed reset link, not with the current password.
-- Admin Change Password leaves it false, so its temporary password still works in the popup.
ALTER TABLE atlas_dashboard.person
  ADD COLUMN IF NOT EXISTS force_password_reset_via_email boolean;
