-- A shared-route run's fare policy detail: one row prices the run (the driver's fare) and its seats (each rider's fare);
-- and the fare parameters detail its calculations leave behind. See Domain.Types.FarePolicy.FPSharedRouteDetails.
CREATE TABLE atlas_driver_offer_bpp.fare_policy_shared_route_details (
  fare_policy_id character varying(36) PRIMARY KEY,
  base_fare numeric(30, 2) NOT NULL,
  per_km_rate numeric(30, 2) NOT NULL,
  per_min_rate numeric(30, 2),
  per_seat_charge numeric(30, 2) NOT NULL,
  min_seats integer NOT NULL,
  seat_base_fare numeric(30, 2) NOT NULL,
  per_km_seat_rate numeric(30, 2),
  per_stop_seat_rate numeric(30, 2),
  max_seat_fare numeric(30, 2),
  seat_occupancy_discounts json,
  currency character varying(255),
  night_shift_charge json,
  free_waiting_time integer,
  waiting_charge json
);

CREATE TABLE atlas_driver_offer_bpp.fare_parameters_shared_route_details (
  fare_parameters_id character varying(36) PRIMARY KEY,
  distance_fare numeric(30, 2) NOT NULL,
  time_fare numeric(30, 2) NOT NULL,
  seats_fare numeric(30, 2) NOT NULL,
  seats_charged integer NOT NULL,
  occupancy_discount numeric(30, 2) NOT NULL,
  priced_for_seat boolean NOT NULL,
  currency character varying(255)
);
