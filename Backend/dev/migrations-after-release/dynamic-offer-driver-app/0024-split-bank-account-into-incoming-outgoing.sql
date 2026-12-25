-- Split the single "BANK A/C" entry in SAP accountMapping into two directional
-- accounts:
--   "BANK_INCOMING A/C" — money arriving at the platform (PG orders, buyer-app
--                         settlements, payout reversals).
--   "BANK_OUTGOING A/C" — money leaving the platform (driver payouts,
--                         PG refunds, PG chargebacks).
--
-- Both start with the existing "BANK A/C" GL code; finance will replace the
-- outgoing GL code with the real one later.
--
-- Only touches rows that still have the old "BANK A/C" key; re-running the
-- migration after it has been applied is a no-op.

UPDATE atlas_driver_offer_bpp.merchant_service_config AS msc
SET
  config_json =
    jsonb_set(
      jsonb_set(
        msc.config_json::jsonb,
        '{accountMapping,BANK_INCOMING A/C}',
        msc.config_json::jsonb -> 'accountMapping' -> 'BANK A/C',
        true
      ),
      '{accountMapping,BANK_OUTGOING A/C}',
      msc.config_json::jsonb -> 'accountMapping' -> 'BANK A/C',
      true
    )
    #- '{accountMapping,BANK A/C}'
WHERE service_name = 'SAP_Journal'
  AND msc.config_json::jsonb -> 'accountMapping' ? 'BANK A/C';
