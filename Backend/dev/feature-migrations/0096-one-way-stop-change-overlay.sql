-- UPDATE_STOPS_FCM: the driver overlay for a rider's stop change on a one-way ride (#17992). One row per
-- existing UPDATE_LOC_FCM row (city, language, udf1 RIDE_PICKUP / RIDE_INPROGRESS, vehicle category), with the
-- same buttons and actions, so Accept / Reject keep calling /edit/result/{#bookingUpdateRequestId#}.
-- {#stopAddress#} is replaced with the stops still to be reached. English gets stop-change wording; other
-- languages keep their own title and show the stops as the description until ops translate it.
-- Without these rows the BPP falls back to UPDATE_LOC_FCM, so this only improves the wording.
-- Idempotent (NOT EXISTS); md5 id is deterministic per source row.

INSERT INTO atlas_driver_offer_bpp.merchant_overlay
  (id, language, merchant_id, merchant_operating_city_id, overlay_key, udf1, vehicle_category, title, description,
   ok_button_text, cancel_button_text, image_url, actions, actions2, secondary_actions, secondary_actions2, link,
   end_point, method, req_body, delay, contact_support_number, toast_message, social_media_links,
   show_push_notification)
SELECT
  md5(mo.id || '-UPDATE_STOPS_FCM'),
  mo.language,
  mo.merchant_id,
  mo.merchant_operating_city_id,
  'UPDATE_STOPS_FCM',
  mo.udf1,
  mo.vehicle_category,
  CASE WHEN mo.language = 'ENGLISH' THEN 'Customer changed the stops' ELSE mo.title END,
  CASE WHEN mo.language = 'ENGLISH' THEN 'Stops: {#stopAddress#}' ELSE '{#stopAddress#}' END,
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
WHERE mo.overlay_key = 'UPDATE_LOC_FCM'
  AND NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.merchant_overlay existing
    WHERE existing.id = md5(mo.id || '-UPDATE_STOPS_FCM')
  );
