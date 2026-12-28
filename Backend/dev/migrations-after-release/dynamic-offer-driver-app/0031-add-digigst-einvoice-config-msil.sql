INSERT INTO atlas_driver_offer_bpp.merchant_service_config (
    merchant_id,
    merchant_operating_city_id,
    service_name,
    config_json,
    created_at,
    updated_at
)
SELECT
    moc.merchant_id,
    moc.id,
    'GSTEInvoice_DigiGST',
    '{
      "url": "https://eapi.digigstey.in/bcappapi",
      "userName": "api.maruti1103",
      "password": "0.1.0|0|FTj1wOJXkvjzNLoEUjCNYhoFyKfwdltzeK1tewB6k3jux2BeFotGwwXnuI95gM5+Zc/fVDWJg7OzFnez84Ta7U0=",
      "gstin": "36AAACM0829Q1Z5",
      "sellerGstinLegalName": "MARUTI SUZUKI INDIA LIMITED",
      "sellerGstinTradeName": "MARUTI SUZUKI INDIA LIMITED",
      "sellerGstinAddr": "Gowra Palladium, Survey No.83/1, Hyderabad Knowledge City",
      "sellerGstinAddr2": "Raidurg Panmaktha Village, Serilingampally Mandal, Hyderabad",
      "sellerGstinLocation": "Rangareddy",
      "sellerGstinPinCode": 500081,
      "sellerGstinStcd": "36"
    }'::json,
    NOW(),
    NOW()
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE moc.merchant_short_id = 'MSIL_PARTNER'
  AND moc.city = 'Hyderabad'
  AND NOT EXISTS (
    SELECT 1
    FROM atlas_driver_offer_bpp.merchant_service_config msc
    WHERE msc.merchant_operating_city_id = moc.id
      AND msc.service_name = 'GSTEInvoice_DigiGST'
  );
