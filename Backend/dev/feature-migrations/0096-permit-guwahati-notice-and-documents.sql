-- Picnic permits for Guwahati:
--   * Five days' notice instead of seven: LEAD_TIME blocks a trip less than 5 days ahead.
--   * The District Transport Officer decides every trip of up to 90 minutes' drive: the step
--     that sent drives over 60 minutes to the District Commissioner (DC_ROUTE) is removed.
--     LONG_DRIVE still refuses drives over 90 minutes.
--   * The form no longer asks about challans or the four driver questions (licence suspended,
--     recent conviction, medically fit, knows the route), nor whether the vehicle needs a
--     fitness certificate or a speed limiter. The rules that read those answers are removed.
--   * Fewer documents: only the RC, the driving licence and the applicant's photo ID must be
--     uploaded, and the vehicle permit for a hired vehicle. The rest stay as optional uploads.
--     The RC and the licence are checked with government records.
--   * The rejection reason about challans is dropped.
-- In production this is MEGHALAYA_ONE_PARTNER / Guwahati; NAMMA_YATRI_PARTNER / Guwahati is
-- where 0093-permit-config-guwahati.sql sets it up for local runs. Safe to run again.
-- The permit library caches a city's settings in Redis for an hour; after changing these
-- rows, delete the key permit:settings:<merchant_operating_city_id>:PICNIC.

UPDATE atlas_driver_offer_bpp.permit_rule
SET conditions = '{"<":[{"var":"trip.daysAhead"},5]}'::json, updated_at = now()
WHERE permit_type = 'PICNIC' AND code = 'LEAD_TIME'
  AND merchant_operating_city_id IN (
    SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city
    WHERE merchant_short_id IN ('MEGHALAYA_ONE_PARTNER', 'NAMMA_YATRI_PARTNER') AND city = 'Guwahati'
  );

DELETE FROM atlas_driver_offer_bpp.permit_rule
WHERE permit_type = 'PICNIC'
  AND code IN ('UNPAID_CHALLAN', 'CHALLAN_COUNT', 'LICENCE_SUSPENDED', 'DRIVER_CONVICTION', 'DRIVER_UNFIT', 'ROUTE_UNFAMILIAR',
               'NEEDS_FITNESS', 'NEEDS_SPEED_LIMITER', 'DC_ROUTE')
  AND merchant_operating_city_id IN (
    SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city
    WHERE merchant_short_id IN ('MEGHALAYA_ONE_PARTNER', 'NAMMA_YATRI_PARTNER') AND city = 'Guwahati'
  );

UPDATE atlas_driver_offer_bpp.permit_rule
SET conditions = '{"==":[{"var":"vehicle.usage"},"HIRED"]}'::json, enabled = true, updated_at = now()
WHERE permit_type = 'PICNIC' AND code = 'NEEDS_VEHICLE_PERMIT'
  AND merchant_operating_city_id IN (
    SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city
    WHERE merchant_short_id IN ('MEGHALAYA_ONE_PARTNER', 'NAMMA_YATRI_PARTNER') AND city = 'Guwahati'
  );

UPDATE atlas_driver_offer_bpp.permit_document_config
SET is_mandatory = document_type IN ('RC', 'DRIVING_LICENCE', 'APPLICANT_AADHAAR'), updated_at = now()
WHERE permit_type = 'PICNIC'
  AND merchant_operating_city_id IN (
    SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city
    WHERE merchant_short_id IN ('MEGHALAYA_ONE_PARTNER', 'NAMMA_YATRI_PARTNER') AND city = 'Guwahati'
  );

UPDATE atlas_driver_offer_bpp.permit_config
SET rejection_reasons = array_remove(rejection_reasons, 'Unpaid challans or too many challans'), updated_at = now()
WHERE permit_type = 'PICNIC'
  AND 'Unpaid challans or too many challans' = ANY (rejection_reasons)
  AND merchant_operating_city_id IN (
    SELECT id FROM atlas_driver_offer_bpp.merchant_operating_city
    WHERE merchant_short_id IN ('MEGHALAYA_ONE_PARTNER', 'NAMMA_YATRI_PARTNER') AND city = 'Guwahati'
  );
