ALTER TABLE atlas_driver_offer_bpp.finance_invoice
  ADD COLUMN IF NOT EXISTS unverified_pdf_s3_path text;
