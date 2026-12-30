-- The label of the "Refund" deduction row on the driver's ride earnings card (Earnings.Label.Refund in
-- Domain.Types.TranslationKeys), shown on a ride whose refund was taken from the driver. Shared rows (no city),
-- in the languages of 0090. The non-English texts are machine-written and should be checked by a native speaker.

INSERT INTO atlas_driver_offer_bpp.translations (id, message_key, language, message, created_at, updated_at)
SELECT md5(t.message_key || '-' || t.language), t.message_key, t.language, t.message, now(), now()
FROM (VALUES
  ('Earnings.Label.Refund', 'ENGLISH', 'Refund'),
  ('Earnings.Label.Refund', 'DUTCH', 'Terugbetaling'),
  ('Earnings.Label.Refund', 'SWEDISH', 'Återbetalning'),
  ('Earnings.Label.Refund', 'GERMAN', 'Rückerstattung'),
  ('Earnings.Label.Refund', 'FRENCH', 'Remboursement'),
  ('Earnings.Label.Refund', 'FINNISH', 'Hyvitys'),
  ('Earnings.Label.Refund', 'ARABIC', 'استرداد'),
  ('Earnings.Label.Refund', 'SOMALI', 'Lacag celin')
) AS t(message_key, language, message)
WHERE NOT EXISTS (
  SELECT 1 FROM atlas_driver_offer_bpp.translations existing
  WHERE existing.message_key = t.message_key AND existing.language = t.language AND existing.merchant_operating_city_id IS NULL
);
