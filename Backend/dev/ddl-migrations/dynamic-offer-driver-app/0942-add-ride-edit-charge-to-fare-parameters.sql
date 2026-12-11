-- Charge added when a rider's edit during the ride changes the route distance (see ride_edit_charge_config);
-- part of the fare sum and its own RIDE_EDIT_CHARGE breakup line.
ALTER TABLE atlas_driver_offer_bpp.fare_parameters ADD COLUMN ride_edit_charge double precision;
