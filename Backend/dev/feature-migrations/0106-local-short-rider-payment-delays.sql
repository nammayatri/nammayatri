-- Local test environment only (feature migrations are re-applied by the config sync, never shipped).
-- The ride fare's settle delay comes from prod (60 s) and every card suite waits it out before the
-- capture lands; 5 s keeps the deferred-settle path exercised without the wait.
UPDATE atlas_app.rider_charge_policy
SET settle_delay_sec = 5
WHERE purpose = 'RideFare' AND settle_delay_sec IS NOT NULL AND settle_delay_sec > 5;
