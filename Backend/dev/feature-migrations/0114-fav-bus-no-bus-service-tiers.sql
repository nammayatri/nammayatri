-- Favourite bus reminder: the "no bus" push names the rider's chosen bus types.
-- {#serviceTiers#} is empty for a reminder with no choice, else e.g. "Deluxe / AC " (with the trailing space).
-- Only the English wording is known here; other language rows keep their text and simply name no bus type.
--
-- Scope: ONLY merchant_operating_city_id = c7e3c3eb-cc15-46d4-ba04-5af55ac87874
-- (merchant_id = 4b17bd06-ae7e-48e9-85bf-282fb310209c), where 0101 added the row.
-- Prod: run with merchant_operating_city_id = fc87c15e-29aa-492b-835f-bda8ff00c840
-- (merchant_id = 19dded4d-51dd-4dcd-a07d-d353649d8595) in place of the ids above.
--
-- Idempotent: safe to re-run.
UPDATE atlas_app.merchant_push_notification
SET title = 'No {#serviceTiers#}buses currently found on route {#routeName#}',
    body = 'Tap to search other buses.',
    updated_at = CURRENT_TIMESTAMP
WHERE key = 'FAV_BUS_REMINDER_NO_BUS'
  AND language = 'ENGLISH'
  AND merchant_operating_city_id = 'c7e3c3eb-cc15-46d4-ba04-5af55ac87874'
  AND merchant_id = '4b17bd06-ae7e-48e9-85bf-282fb310209c';
