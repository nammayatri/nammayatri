-- Driver partial-payment dispute: the app opens the dispute screen for the Help → Fare option labelled
-- CUSTOMER_PAID_LESS, and keeps the normal chat for every other option. Only an option that means a partial
-- payment gets the label. One that also covers "left without paying" (master: Amman, Amsterdam, Helsinki) is
-- left as it is: ops split it first, then label only its "paid less" half.
--
-- Matched on the option text, not ids, so the same file runs on master and prod. Idempotent: only rows with no
-- label are changed, and the backend reads no label but SHOW_FARE_BREAKUP.
--
-- Rollback:
--   UPDATE atlas_driver_offer_bpp.issue_option SET label = NULL, updated_at = CURRENT_TIMESTAMP
--   WHERE label = 'CUSTOMER_PAID_LESS';

UPDATE atlas_driver_offer_bpp.issue_option
SET label = 'CUSTOMER_PAID_LESS',
    updated_at = CURRENT_TIMESTAMP
WHERE lower(trim(option)) IN ('customer paid less', 'customer paid less than the fare')
  AND (label IS NULL OR trim(label) = '');
