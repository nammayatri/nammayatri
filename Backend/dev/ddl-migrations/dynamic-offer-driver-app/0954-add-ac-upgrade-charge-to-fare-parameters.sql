-- Charge added when the rider upgrades a ride on a non-AC tier to AC and the driver accepts
-- (see the AC rule in ride_edit_charge_config); part of the fare sum and its own AC_UPGRADE_CHARGE breakup line.
ALTER TABLE atlas_driver_offer_bpp.fare_parameters ADD COLUMN IF NOT EXISTS ac_upgrade_charge numeric;
