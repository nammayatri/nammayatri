-- One driver overlay per kind of stop change on a one-way ride (#17992), each with its own title and image.
-- The image is copied too: set each key's image_url directly in the DB.
-- Copies every UPDATE_STOPS_FCM row (added by 0096-one-way-stop-change-overlay.sql, run that first), so the
-- description, buttons and actions stay the same. Only English gets the new titles; other languages keep their
-- current title until it is translated. Without these rows the BPP uses UPDATE_STOPS_FCM.
-- Idempotent (NOT EXISTS); md5 id is deterministic per source row and key.

INSERT INTO atlas_driver_offer_bpp.merchant_overlay
  (id, language, merchant_id, merchant_operating_city_id, overlay_key, udf1, vehicle_category, title, description,
   ok_button_text, cancel_button_text, image_url, actions, actions2, secondary_actions, secondary_actions2, link,
   end_point, method, req_body, delay, contact_support_number, toast_message, social_media_links,
   show_push_notification)
SELECT
  md5(mo.id || '-' || c.overlay_key),
  mo.language,
  mo.merchant_id,
  mo.merchant_operating_city_id,
  c.overlay_key,
  mo.udf1,
  mo.vehicle_category,
  CASE WHEN mo.language = 'ENGLISH' THEN c.title ELSE mo.title END,
  mo.description,
  mo.ok_button_text,
  mo.cancel_button_text,
  mo.image_url,
  mo.actions,
  mo.actions2,
  mo.secondary_actions,
  mo.secondary_actions2,
  mo.link,
  mo.end_point,
  mo.method,
  mo.req_body,
  mo.delay,
  mo.contact_support_number,
  mo.toast_message,
  mo.social_media_links,
  mo.show_push_notification
FROM atlas_driver_offer_bpp.merchant_overlay mo
CROSS JOIN (VALUES
  ('UPDATE_STOPS_FCM_STOP_ADDED', 'New stop requested'),
  ('UPDATE_STOPS_FCM_TWO_STOPS_ADDED', 'Additional stop requested'),
  ('UPDATE_STOPS_FCM_STOP_EDITED', 'Stop change requested'),
  ('UPDATE_STOPS_FCM_STOPS_SWITCHED', 'Stops switch requested'),
  ('UPDATE_STOPS_FCM_STOP_REMOVED', 'Stop remove requested'),
  ('UPDATE_STOPS_FCM_BOTH_STOPS_REMOVED', 'Both stops remove requested'),
  ('UPDATE_STOPS_FCM_FIRST_STOP_REMOVED', 'Stop remove requested'),
  ('UPDATE_STOPS_FCM_SECOND_STOP_REMOVED', 'Stop remove requested')
) AS c (overlay_key, title)
WHERE mo.overlay_key = 'UPDATE_STOPS_FCM'
  AND NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.merchant_overlay existing
    WHERE existing.id = md5(mo.id || '-' || c.overlay_key)
  );
