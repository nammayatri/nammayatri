-- Must be run outside a transaction block (CONCURRENTLY requires it).
-- Rows with NULL txn_id are excluded — consistent with old dedup behavior.
CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS idx_pg_settlement_dedup
  ON atlas_driver_offer_bpp.pg_payment_settlement_report
  (COALESCE(txn_id, ''), COALESCE(utr, ''), COALESCE(refund_id, ''), COALESCE(dispute_id, ''))
  WHERE txn_id IS NOT NULL;
