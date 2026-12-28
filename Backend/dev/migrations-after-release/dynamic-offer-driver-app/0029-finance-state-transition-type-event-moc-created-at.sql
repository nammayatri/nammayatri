CREATE INDEX CONCURRENTLY IF NOT EXISTS finance_state_transition_payout_order_event_moc_created_at_idx
  ON atlas_driver_offer_bpp.finance_state_transition USING btree (event, merchant_operating_city_id, created_at)
  WHERE entity_type = 'PayoutOrder';
