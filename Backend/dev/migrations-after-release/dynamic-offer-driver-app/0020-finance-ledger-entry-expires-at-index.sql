-- Index for lapsed-lot reads. CONCURRENTLY: if it fails, DROP INDEX CONCURRENTLY IF EXISTS atlas_driver_offer_bpp.finance_ledger_entry_to_account_expires_at; and re-run.
CREATE INDEX CONCURRENTLY IF NOT EXISTS finance_ledger_entry_to_account_expires_at
  ON atlas_driver_offer_bpp.finance_ledger_entry USING btree (to_account_id, expires_at);
