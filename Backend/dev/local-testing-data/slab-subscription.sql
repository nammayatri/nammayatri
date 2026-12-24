-- Local only: subscription setup for the slab subscription tests in
-- integration-tests/collections/SlabSubscriptionFlow (Helsinki, Amsterdam, Bangalore).
-- The synced master config leaves these cities unable to bill a new driver's rides.
-- Applied with the other local-testing-data seeds. Idempotent.

-- Amsterdam has no YATRI_SUBSCRIPTION config: copy Helsinki's.
CREATE TEMP TABLE slab_subscription_config AS
SELECT sc.*
FROM atlas_driver_offer_bpp.subscription_config sc
JOIN atlas_driver_offer_bpp.merchant_operating_city moc ON moc.id = sc.merchant_operating_city_id
WHERE moc.merchant_short_id = 'BRIDGE_FINLAND_PARTNER'
  AND moc.city = 'Helsinki'
  AND sc.service_name = 'YATRI_SUBSCRIPTION';

UPDATE slab_subscription_config
SET merchant_id = moc.merchant_id,
    merchant_operating_city_id = moc.id
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE moc.merchant_short_id = 'BRIDGE_CABS_PARTNER'
  AND moc.city = 'Amsterdam';

INSERT INTO atlas_driver_offer_bpp.subscription_config
SELECT * FROM slab_subscription_config
ON CONFLICT DO NOTHING;

DROP TABLE slab_subscription_config;

-- Rides are only billed for vehicle categories listed here.
UPDATE atlas_driver_offer_bpp.subscription_config sc
SET execution_enabled_for_vehicle_categories = ARRAY(
      SELECT DISTINCT unnest(COALESCE(sc.execution_enabled_for_vehicle_categories, '{}') || '{CAR}'::text[]))
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE sc.merchant_operating_city_id = moc.id
  AND sc.service_name = 'YATRI_SUBSCRIPTION'
  AND (moc.merchant_short_id, moc.city) IN (('BRIDGE_FINLAND_PARTNER', 'Helsinki'), ('BRIDGE_CABS_PARTNER', 'Amsterdam'));

-- Test drivers are new: no free trial, so their first rides are billed.
UPDATE atlas_driver_offer_bpp.transporter_config tc
SET free_trial_days = 0
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE tc.merchant_operating_city_id = moc.id
  AND (moc.merchant_short_id, moc.city) IN (('BRIDGE_FINLAND_PARTNER', 'Helsinki'), ('BRIDGE_CABS_PARTNER', 'Amsterdam'), ('NAMMA_YATRI_PARTNER', 'Bangalore'));

-- The synced RC configs are AnyFleet only, so an individual driver cannot add a vehicle:
-- add the individual copy the onboarding split (feature-migrations/0097) would keep.
CREATE TEMP TABLE slab_individual_rc AS
SELECT dvc.*
FROM atlas_driver_offer_bpp.document_verification_config dvc
JOIN atlas_driver_offer_bpp.merchant_operating_city moc ON moc.id = dvc.merchant_operating_city_id
WHERE dvc.document_type = 'VehicleRegistrationCertificate'
  AND dvc.onboarding_type = 'AnyFleet'
  AND (moc.merchant_short_id, moc.city) IN (('BRIDGE_FINLAND_PARTNER', 'Helsinki'), ('BRIDGE_CABS_PARTNER', 'Amsterdam'), ('NAMMA_YATRI_PARTNER', 'Bangalore'));

UPDATE slab_individual_rc
SET onboarding_type = 'Individual_Commercial_DriverOwned_NoCompany',
    applicable_to = 'INDIVIDUAL';

INSERT INTO atlas_driver_offer_bpp.document_verification_config
SELECT * FROM slab_individual_rc
ON CONFLICT DO NOTHING;

DROP TABLE slab_individual_rc;

-- Helsinki pays subscriptions from the wallet, the fleet's wallet when the fleet has a plan (as in sandbox).
INSERT INTO atlas_driver_offer_bpp.finance_account_config
  (id, account_type, counterparty_type, merchant_id, merchant_operating_city_id, allow_negative_balance,
   instant_transfer_out_enabled, transfer_in_enabled, transfer_out_enabled, min_retained_balance, min_transfer_out_amount,
   redeemable_cutoff, subscription_from_balance, enforce_min_balance)
SELECT md5('slab-subscription-' || moc.id || '-' || counterparty), 'Liability', counterparty, moc.merchant_id, moc.id, true,
       true, true, true, 0, 0,
       '{"days": 7, "timeOfDay": null, "tzOffsetSeconds": 10800}'::json, true, true
FROM atlas_driver_offer_bpp.merchant_operating_city moc
CROSS JOIN (VALUES ('DRIVER'), ('FLEET_OWNER')) AS counterparties(counterparty)
WHERE moc.merchant_short_id = 'BRIDGE_FINLAND_PARTNER'
  AND moc.city = 'Helsinki'
  AND NOT EXISTS (
        SELECT 1 FROM atlas_driver_offer_bpp.finance_account_config fac
         WHERE fac.merchant_operating_city_id = moc.id
           AND fac.counterparty_type = counterparty
           AND fac.account_type = 'Liability'
           AND fac.sub_ledger IS NULL);
