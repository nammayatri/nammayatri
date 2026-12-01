-- Replay lookup of the partner offer enrollment API: (partner, requestId, mobile hash).
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_partner_offer_enrollment_mobile_hash ON atlas_app.partner_offer_enrollment USING btree (mobile_number_hash);
-- Partner reports: enrollments of one partner by date.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_partner_offer_enrollment_partner_created ON atlas_app.partner_offer_enrollment USING btree (partner_org_id, created_at);
-- Enrollments of one rider.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_partner_offer_enrollment_person ON atlas_app.partner_offer_enrollment USING btree (person_id);
