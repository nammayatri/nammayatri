CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS finance_state_transition_payout_order_uniq
  ON atlas_driver_offer_bpp.finance_state_transition USING btree (entity_id, event)
  WHERE entity_type = 'PayoutOrder';
