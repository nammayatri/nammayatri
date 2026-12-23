WITH new_items (ord, component, item) AS (
  VALUES
    (1, 'AirportConvenienceFeeComponent', '{"key": "AIRPORT_CONVENIENCE_FEE", "node": ["AirportConvenienceFeeComponent"]}'::json),
    (2, 'ServiceChargeComponent', '{"key": "SERVICE_CHARGE", "node": ["ServiceChargeComponent"]}'::json),
    (3, 'StopChargeComponent', '{"key": "STOP_CHARGES", "node": ["StopChargeComponent"]}'::json),
    (4, 'PetChargeComponent', '{"key": "PET_CHARGES", "node": ["PetChargeComponent"]}'::json),
    (5, 'ParkingChargeComponent', '{"key": "PARKING_CHARGE", "node": ["ParkingChargeComponent"]}'::json)
),
target AS (
  SELECT tc.merchant_operating_city_id, tc.customer_payable_fare_breakup_sub_items_config AS config
  FROM atlas_driver_offer_bpp.transporter_config tc
  JOIN atlas_driver_offer_bpp.merchant_operating_city moc ON moc.id = tc.merchant_operating_city_id
  WHERE moc.merchant_short_id = 'MSIL_PARTNER'
    AND moc.city = 'Delhi'
    AND tc.customer_payable_fare_breakup_sub_items_config IS NOT NULL
),
all_items AS (
  SELECT t.merchant_operating_city_id,
         CASE WHEN e.item ->> 'key' IN ('TAX', 'CUSTOMER_DISCOUNT') THEN 3 ELSE 1 END AS part,
         e.ord,
         e.item
  FROM target t
  CROSS JOIN LATERAL json_array_elements(t.config) WITH ORDINALITY AS e (item, ord)
  UNION ALL
  SELECT t.merchant_operating_city_id, 2, n.ord, n.item
  FROM target t
  CROSS JOIN new_items n
  WHERE position('"' || n.component || '"' IN t.config::text) = 0
),
merged AS (
  SELECT merchant_operating_city_id, json_agg(item ORDER BY part, ord) AS config
  FROM all_items
  GROUP BY merchant_operating_city_id
)
UPDATE atlas_driver_offer_bpp.transporter_config tc
SET customer_payable_fare_breakup_sub_items_config = merged.config,
    updated_at = CURRENT_TIMESTAMP
FROM merged
WHERE tc.merchant_operating_city_id = merged.merchant_operating_city_id;
