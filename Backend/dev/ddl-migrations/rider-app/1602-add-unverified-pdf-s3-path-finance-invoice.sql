ALTER TABLE atlas_app.finance_invoice
  ADD COLUMN IF NOT EXISTS unverified_pdf_s3_path text;
