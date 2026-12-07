-- Ops-managed per-vehicle cancellation reason templates (vehicle_service_tier = a ServiceTierType name such as 'SEDAN').
-- There is no default row: a vehicle without a row gets the existing (legacy dynamic-logic) list.
CREATE TABLE IF NOT EXISTS atlas_app.cancellation_reason_template (
  id character(36) NOT NULL PRIMARY KEY,
  merchant_id character(36) NOT NULL,
  merchant_operating_city_id character(36) NOT NULL,
  vehicle_service_tier character varying(60) NOT NULL,
  reasons jsonb NOT NULL,
  created_at timestamp with time zone NOT NULL DEFAULT now(),
  updated_at timestamp with time zone NOT NULL DEFAULT now()
);

CREATE UNIQUE INDEX IF NOT EXISTS cancellation_reason_template_city_vehicle_uniq
  ON atlas_app.cancellation_reason_template (merchant_operating_city_id, vehicle_service_tier);
