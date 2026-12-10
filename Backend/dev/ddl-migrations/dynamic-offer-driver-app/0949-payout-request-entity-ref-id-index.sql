-- The payout request of an offer amount, by its booking, read at ride end by findAllByEntityRefId.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_payout_request_entity_ref_id ON atlas_driver_offer_bpp.payout_request USING btree (entity_ref_id) WHERE entity_ref_id IS NOT NULL;
