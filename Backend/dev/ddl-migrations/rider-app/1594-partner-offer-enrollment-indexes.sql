-- Replay lookup of the partner offer enrollment API: (mobile hash, partner, requestId).
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_partner_offer_enrollment_replay ON atlas_app.partner_offer_enrollment USING btree (mobile_number_hash, partner_org_id, request_id);
-- Partner reports: enrollments of one partner by date.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_partner_offer_enrollment_partner_created ON atlas_app.partner_offer_enrollment USING btree (partner_org_id, created_at);
-- Enrollments of one rider.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_partner_offer_enrollment_person ON atlas_app.partner_offer_enrollment USING btree (person_id);
