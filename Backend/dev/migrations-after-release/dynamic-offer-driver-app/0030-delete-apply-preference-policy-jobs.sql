-- The ApplyPreferencePolicy job is removed: preference locks are applied when read. Its rows (master only, never in
-- prod) can no longer be decoded by the allocator, so delete them.
DELETE FROM atlas_driver_offer_bpp.scheduler_job WHERE job_type = 'ApplyPreferencePolicy';
