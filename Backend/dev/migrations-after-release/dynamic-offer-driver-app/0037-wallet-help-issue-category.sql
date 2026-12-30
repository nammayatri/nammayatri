-- Wallet help: the issue category a wallet help request is filed under (POST /wallet/help/support).
-- The backend finds it by its name, 'Wallet', in the driver's city. It starts inactive, so it does
-- not show in the app's general help list; ops turn it on per city if they want it listed there.
-- Safe to run again.

INSERT INTO atlas_driver_offer_bpp.issue_category
  (id, category, logo_url, priority, igm_category, merchant_id, category_type, created_at, updated_at,
   is_ride_required, is_active, merchant_operating_city_id, label, is_ticket_required)
SELECT
  md5('wallet-help-cat-' || moc.id)::uuid::text,
  'Wallet', 'https://assets.moving.tech/beckn/common/common/images/ic_ride_related.png', 40, NULL,
  moc.merchant_id, 'Category', now(), now(), false, false, moc.id, 'WALLET_HELP', true
FROM atlas_driver_offer_bpp.merchant_operating_city moc
WHERE NOT EXISTS (
    SELECT 1 FROM atlas_driver_offer_bpp.issue_category
    WHERE category = 'Wallet' AND merchant_operating_city_id = moc.id
  );
