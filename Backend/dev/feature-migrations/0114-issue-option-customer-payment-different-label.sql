-- Driver payment report: the app opens the payment report screen for the Help → Fare option labelled
-- CUSTOMER_PAYMENT_DIFFERENT, and keeps the normal chat for every other option. The driver enters the amount the
-- customer paid, and the backend decides from it whether the customer paid less or more than the fare.
--
-- Exactly one option per city gets the label: the existing "customer paid less" one, which ops rename to
-- "Customer paid a different amount". A second labelled option would file a ticket under an option that says the
-- opposite of what happened. The "customer paid more" option is turned off, so drivers see one option for both and
-- a ride can't get a paid-more chat ticket next to a dispute; its old reports keep pointing at it. An option that also
-- covers "left without paying" (master: Amman, Amsterdam, Helsinki) is left as it is: ops split it first.
--
-- Matched on the option text, not ids, so the same file runs on master and prod. Idempotent: only rows with no label
-- are labelled and only active "customer paid more" rows are turned off. The backend reads no label but
-- SHOW_FARE_BREAKUP.
--
-- Rollback:
--   UPDATE atlas_driver_offer_bpp.issue_option SET label = NULL, updated_at = CURRENT_TIMESTAMP
--   WHERE label = 'CUSTOMER_PAYMENT_DIFFERENT';
--   UPDATE atlas_driver_offer_bpp.issue_option SET is_active = true, updated_at = CURRENT_TIMESTAMP
--   WHERE lower(trim(option)) IN ('customer paid more', 'customer paid more than the fare') AND NOT is_active;

UPDATE atlas_driver_offer_bpp.issue_option
SET label = 'CUSTOMER_PAYMENT_DIFFERENT',
    updated_at = CURRENT_TIMESTAMP
WHERE lower(trim(option)) IN ('customer paid less', 'customer paid less than the fare', 'customer paid a different amount')
  AND (label IS NULL OR trim(label) = '');

UPDATE atlas_driver_offer_bpp.issue_option
SET is_active = false,
    updated_at = CURRENT_TIMESTAMP
WHERE lower(trim(option)) IN ('customer paid more', 'customer paid more than the fare')
  AND is_active;
