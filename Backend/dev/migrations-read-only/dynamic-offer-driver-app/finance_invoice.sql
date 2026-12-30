CREATE TABLE atlas_driver_offer_bpp.finance_invoice ();

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN created_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN currency text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN due_at timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN id character varying(36) NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN invoice_number text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN invoice_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN issued_at timestamp with time zone NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN issued_by_address text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN issued_by_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN issued_by_name text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN issued_by_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN issued_to_address text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN issued_to_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN issued_to_name text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN issued_to_type text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN line_items jsonb NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN merchant_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN merchant_operating_city_id text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN payment_order_id text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN status text NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN subtotal double precision NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN supplier_address text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN supplier_gstin text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN supplier_id text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN supplier_name text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN tax_breakdown text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN total_amount double precision NOT NULL;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN updated_at timestamp with time zone NOT NULL default CURRENT_TIMESTAMP;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD PRIMARY KEY ( id);



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN supplier_tax_no text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN irn text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN reference_id text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN payment_mode text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN merchant_gstin text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN period_start timestamp with time zone ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN period_end timestamp with time zone ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN signed_qr_code text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN updated_by_id text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN updated_by text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN created_by_id text ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN created_by text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN reference_invoice_number text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN entity_reference_id text ;



------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN rendered_invoice_json jsonb ;
ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN pdf_s3_path text ;


------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN place_of_supply text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN unsigned_qr_code text ;


------- SQL updates -------




------- SQL updates -------




------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN issued_to_gstin text ;


------- SQL updates -------

ALTER TABLE atlas_driver_offer_bpp.finance_invoice ADD COLUMN unverified_pdf_s3_path text ;