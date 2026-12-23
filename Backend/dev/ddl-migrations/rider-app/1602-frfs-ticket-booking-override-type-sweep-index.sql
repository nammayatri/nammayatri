-- OnePassSweep pages frfs_ticket_booking on (merchant_operating_city_id, updated_at) where
-- override_type = 'PassOverride', every 15 minutes per city. Partial on that exact constant, so the
-- index only ever covers pass-funded rows rather than the whole (mostly non-pass) table.
CREATE INDEX CONCURRENTLY IF NOT EXISTS frfs_ticket_booking_partial_idx_moc_updated_at_pass_override ON atlas_app.frfs_ticket_booking USING btree (merchant_operating_city_id, updated_at) WHERE override_type = 'PassOverride';
