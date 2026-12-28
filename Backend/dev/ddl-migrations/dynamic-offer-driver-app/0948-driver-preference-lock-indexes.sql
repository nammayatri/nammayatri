-- driver_preference_lock is read by (locker_type, locker_id) on every lock lookup, and by locker_type when a city's
-- lock flag is rebuilt. One row per locker: the save upserts on (locker_type, locker_id).
CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS idx_driver_preference_lock_locker_unique
  ON atlas_driver_offer_bpp.driver_preference_lock USING btree (locker_type, locker_id);

CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_driver_preference_lock_locker_id
  ON atlas_driver_offer_bpp.driver_preference_lock USING btree (locker_id);
