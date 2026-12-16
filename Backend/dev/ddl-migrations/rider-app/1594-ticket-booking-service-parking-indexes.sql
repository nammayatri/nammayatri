-- Parking reads: a zone's stays by start date (capacity check, bookings list, revenue), a plate's paid stays, a stay's extensions.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_ticket_booking_service_service_visit_date ON atlas_app.ticket_booking_service USING btree (ticket_service_id, visit_date);
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_ticket_booking_service_vehicle_number ON atlas_app.ticket_booking_service USING btree (vehicle_number) WHERE vehicle_number IS NOT NULL;
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_ticket_booking_service_parent_booking_service_id ON atlas_app.ticket_booking_service USING btree (parent_booking_service_id) WHERE parent_booking_service_id IS NOT NULL;
