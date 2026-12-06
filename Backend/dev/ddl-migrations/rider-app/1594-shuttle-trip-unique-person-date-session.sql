-- Corporate shuttle: one trip row per employee, service date and session. Hand-written because the storage YAML cannot
-- express a multi-column unique constraint.
CREATE UNIQUE INDEX IF NOT EXISTS shuttle_trip_person_date_session_key
  ON atlas_app.shuttle_trip (person_id, service_date, session);
