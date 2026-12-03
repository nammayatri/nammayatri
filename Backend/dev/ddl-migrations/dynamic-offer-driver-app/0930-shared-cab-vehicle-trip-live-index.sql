-- vehicle_trip: a plate's ACTIVE trip, for findActiveByVehicleNumber. Hand-written because the storage YAML cannot express a partial
-- (WHERE) index. Not unique: vehicle_trip is on KV, so a unique index would only fire at drain time; one ACTIVE trip per plate is held
-- by the plate lock in code (SharedLogic.SharedCab.Trip).
-- Guarded: vehicle_trip was removed (spec deleted, table dropped by migrations-after-release 0023) and nothing creates it any more,
-- so on a fresh database this must be a no-op rather than a hard failure.


-- DO NOT RUN IF ALREADY RAN THIS IS ONLY FOR BUILD FIXING


DO $$
BEGIN
  IF to_regclass('atlas_driver_offer_bpp.vehicle_trip') IS NOT NULL THEN
    CREATE INDEX IF NOT EXISTS idx_vehicle_trip_active_vehicle_number
      ON atlas_driver_offer_bpp.vehicle_trip (vehicle_number)
      WHERE status = 'ACTIVE';
  END IF;
END $$;
