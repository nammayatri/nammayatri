-- cancellation_dues_details.cancellation_amount was declared integer in the spec while the domain
-- type is HighPrecMoney: Postgres rounded every customer cancellation due to whole units (a 6.20 EUR
-- due read 6), which the BAP dashboard's dues breakup then showed. The spec now takes the DSL's
-- default column type for HighPrecMoney (double precision, as the generated read-only migration
-- creates it on a fresh database); this brings existing databases in line.
ALTER TABLE atlas_driver_offer_bpp.cancellation_dues_details ALTER COLUMN cancellation_amount TYPE double precision;
