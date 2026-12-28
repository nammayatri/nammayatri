-- corporate shuttle: no longer written or read (the plans keep their trips in memory and Redis; GIMS has the base)
DROP TABLE IF EXISTS atlas_app.shuttle_published_trip;
