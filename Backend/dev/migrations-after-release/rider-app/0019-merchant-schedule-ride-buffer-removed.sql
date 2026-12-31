-- The rider app no longer decides what a scheduled ride is or when it becomes active: the driver platform does
-- (transporter_config.schedule_ride_buffer_time), and says so in its on_search (search_request.is_scheduled) and in
-- its assignment and activation events (the ride's UPCOMING / NEW). The rider merchant's own copy of the buffer goes.
-- After the release only: a rider-app build still reading the column must be gone first. Mixed builds are fine while
-- the column exists (a cached merchant row the old build cannot decode is dropped and re-read from the table).
ALTER TABLE atlas_app.merchant DROP COLUMN IF EXISTS schedule_ride_buffer_time;
