-- Corporate shuttle: an employee's trip on one date and session is a search request (Storage.Queries.ShuttleTrip, the
-- shuttle_* columns of search_request). Partial indexes: only those trips have a shuttle session, so ride searches are not
-- in them.

-- One trip per employee, date and session (as shuttle_trip_person_date_session_key had it on the shuttle_trip table).
CREATE UNIQUE INDEX CONCURRENTLY IF NOT EXISTS search_request_shuttle_rider_date_session_key
  ON atlas_app.search_request (rider_id, shuttle_service_date, shuttle_session)
  WHERE shuttle_session IS NOT NULL;

-- A run's riders: the trips of one trip id on a date.
CREATE INDEX CONCURRENTLY IF NOT EXISTS search_request_shuttle_trip_id_date_idx
  ON atlas_app.search_request (shuttle_trip_id, shuttle_service_date)
  WHERE shuttle_trip_id IS NOT NULL;

-- A city's trips on a date and session.
CREATE INDEX CONCURRENTLY IF NOT EXISTS search_request_shuttle_city_date_session_idx
  ON atlas_app.search_request (merchant_operating_city_id, shuttle_service_date, shuttle_session)
  WHERE shuttle_session IS NOT NULL;
