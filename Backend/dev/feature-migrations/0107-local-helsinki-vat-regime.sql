-- Local test environment only. The prod_international bundle leaves Helsinki's transporter_config
-- without a tax regime, so every tax split (cancellation fee VAT leg, commission VAT) computes as
-- zero and the International / Refund suites' VAT assertions fail. Prod carries VAT for Finland.
UPDATE atlas_driver_offer_bpp.transporter_config tc
SET tax_config = jsonb_set(COALESCE(tc.tax_config::jsonb, '{}'::jsonb), '{taxRegime}', '"VAT"', true)::json
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE moc.id = tc.merchant_operating_city_id
  AND moc.city = 'Helsinki'
  AND COALESCE(tc.tax_config::jsonb ->> 'taxRegime', '') <> 'VAT';
