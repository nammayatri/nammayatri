-- Mova — each driver's choice about the demand alerts, and his app's language.
--
-- The demand alerts (maps-shim/demand-alerts.js, 2026-12-27) are drawn by the
-- phone itself, so the server writes their words. The server never learned the
-- app's language, so until now an Android driver got a French title over an
-- Arabic one. App 1.0.4 (approved by the owner, 2026-12-27) tells us here:
--   language  'fr' | 'ar' | 'en', the language chosen in the app;
--   alerts    his switch « Demandes à proximité » in Profil (on by default).
-- A driver with no row is on an older app: he gets the alerts, in French over
-- Arabic, on the « Courses » channel, as before. A row means 1.0.4 or later,
-- which has its own channel, « Demandes à proximité ».
--
-- Written only by maps-shim (/fleet/driver-alerts), for the driver the token
-- belongs to; read before every alert. Not personal data beyond the choice
-- itself; a deleted account's row is harmless and keyed by an id nobody has.
CREATE SCHEMA IF NOT EXISTS movin;

CREATE TABLE IF NOT EXISTS movin.driver_alert_pref (
  driver_id   text PRIMARY KEY,
  language    text CHECK (language IN ('fr', 'ar', 'en')),
  alerts      boolean NOT NULL DEFAULT true,
  updated_at  timestamptz NOT NULL DEFAULT now()
);
