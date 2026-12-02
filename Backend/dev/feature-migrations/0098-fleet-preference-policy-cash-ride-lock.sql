-- Fleet drivers have never been able to change cash ride; the code keeps that as an implicit CashRide lock for any
-- policy without a CashRide rule. This writes that lock into stored policies so the dashboard shows it. Re-runnable.
UPDATE atlas_driver_offer_bpp.fleet_config
SET preference_policy = jsonb_set(
      preference_policy,
      '{rules}',
      COALESCE(preference_policy -> 'rules', '[]'::jsonb) || '[{"preference": "CashRide", "mode": "Locked", "value": null}]'::jsonb
    ),
    updated_at = now()
WHERE jsonb_typeof(preference_policy) = 'object'
  AND NOT (COALESCE(preference_policy -> 'rules', '[]'::jsonb) @> '[{"preference": "CashRide"}]'::jsonb);
