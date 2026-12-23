-- A campaign's AutoAssignTiers lock now lives in its own CampaignAutoAssign row, applied in the campaign's auto-assign
-- hours; its Campaign row (preference hours) keeps the rest. Move each Campaign row's AutoAssignTiers rule there.
-- After release: the old build can't read a CampaignAutoAssign row. Idempotent: a moved rule is no longer found.

INSERT INTO atlas_driver_offer_bpp.driver_preference_lock
  (id, locker_type, locker_id, policy, priority, merchant_id, merchant_operating_city_id, created_at, updated_at)
SELECT
  md5(random()::text || clock_timestamp()::text || l.id)::uuid::text,
  'CampaignAutoAssign',
  l.locker_id,
  jsonb_build_object(
    'hidden', '[]'::jsonb,
    'rules', (SELECT jsonb_agg(rule) FROM jsonb_array_elements(l.policy -> 'rules') rule
              WHERE rule -> 'value' ->> 'tag' = 'AutoAssignTiers')),
  l.priority,
  l.merchant_id,
  l.merchant_operating_city_id,
  l.created_at,
  now()
FROM atlas_driver_offer_bpp.driver_preference_lock l
WHERE l.locker_type = 'Campaign'
  AND jsonb_path_exists(l.policy, '$.rules[*] ? (@.value.tag == "AutoAssignTiers")')
ON CONFLICT (locker_type, locker_id) DO NOTHING;

UPDATE atlas_driver_offer_bpp.driver_preference_lock l
SET policy = jsonb_set(
      l.policy, '{rules}',
      COALESCE((SELECT jsonb_agg(rule) FROM jsonb_array_elements(l.policy -> 'rules') rule
                WHERE rule -> 'value' ->> 'tag' IS DISTINCT FROM 'AutoAssignTiers'), '[]'::jsonb)),
    updated_at = now()
WHERE l.locker_type = 'Campaign'
  AND jsonb_path_exists(l.policy, '$.rules[*] ? (@.value.tag == "AutoAssignTiers")')
  AND EXISTS (SELECT 1 FROM atlas_driver_offer_bpp.driver_preference_lock aa
              WHERE aa.locker_type = 'CampaignAutoAssign' AND aa.locker_id = l.locker_id);
