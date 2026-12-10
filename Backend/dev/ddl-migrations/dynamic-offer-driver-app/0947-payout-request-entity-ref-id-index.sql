-- The payouts made for a paid item, such as the ride of an offer amount credit, read by findAllByEntityRefIds.
-- Only those payouts set entity_ref_id, so the index leaves out the rest.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_payout_request_entity_ref_id ON atlas_driver_offer_bpp.payout_request USING btree (entity_ref_id) WHERE entity_ref_id IS NOT NULL;
