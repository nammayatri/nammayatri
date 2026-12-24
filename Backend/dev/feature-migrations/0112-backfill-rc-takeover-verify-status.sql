-- driver_rc_association.takeover_verify_status for RC takeover photo checks done before the column existed.
-- The verdict is already in the stored check (takeover_verify_response ->> 'result'); this only copies it.
-- Run after the column migration. Safe to run again: fills empty rows only, never a verdict the app wrote.
-- Photos of those checks can't be backfilled: only their hash and size were kept.
--
-- Rollback: not needed for the app, which never reads the column to decide anything. To undo, set it back to
-- NULL where takeover_verify_response ->> 'verifiedAt' is before the release that added the column.
UPDATE atlas_driver_offer_bpp.driver_rc_association
SET takeover_verify_status = takeover_verify_response ->> 'result'
WHERE takeover_verify_status IS NULL
  AND takeover_verify_response ->> 'result' IN ('VALID', 'INVALID');
