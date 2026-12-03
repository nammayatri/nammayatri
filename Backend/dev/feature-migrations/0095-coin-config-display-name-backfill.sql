-- Backfill human-readable display_name on coin_config from "Coin Event Names" sheet.
-- History API falls back to these when coin_history.display_name is null (legacy rows).
-- event_function is the Haskell Show form stored in coin_config / coin_history.

UPDATE atlas_driver_offer_bpp.coin_config
SET display_name = CASE event_function
  WHEN 'BookingCancellation' THEN 'Cancellation Penalty'
  WHEN 'BookingCancellationCompensation' THEN 'Cancellation Compensation'
  WHEN 'BookingCancellationPenalisaton' THEN 'Cancellation Penalty'
  WHEN 'BulkUploadFunction' THEN 'Special One Time Bonus'
  WHEN 'CustomerReferral' THEN 'Customer Referral Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 1' THEN '1 Ride Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 2' THEN '2 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 3' THEN '3 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 4' THEN '4 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 5' THEN '5 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 6' THEN '6 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 8' THEN '8 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 10' THEN '10 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 13' THEN '13 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 15' THEN '15 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 18' THEN '18 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 20' THEN '20 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompleted 25' THEN '25 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompletedSlot Evening_Peak_4_9 1' THEN 'Evening 1 Ride Bonus'
  WHEN 'DriverIncentiveCohortRidesCompletedSlot Evening_Peak_4_9 2' THEN 'Evening 2 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompletedSlot Evening_Peak_4_9 3' THEN 'Evening 3 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompletedSlot Evening_Peak_4_9 4' THEN 'Evening 4 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompletedSlot Evening_Peak_4_9 5' THEN 'Evening 5 Rides Bonus'
  WHEN 'DriverIncentiveCohortRidesCompletedSlot Evening_Peak_4_9 7' THEN 'Evening 7 Rides Bonus'
  WHEN 'DriverReferral' THEN 'Driver Referral Bonus'
  WHEN 'EightPlusRidesInOneDay' THEN '8 Rides Bonus'
  WHEN 'FiveRidesCompleted' THEN '5 Rides Bonus'
  WHEN 'FiveStarRating' THEN '5★ Rating Bonus'
  WHEN 'GoldTierRideCompleted' THEN 'Gold Ride Bonus'
  WHEN 'LeaderBoardTopFiveHundred' THEN 'Top 500 Driver Bonus'
  WHEN 'MetroRideCompleted FromMetro' THEN 'Metro Pickup Bonus'
  WHEN 'MetroRideCompleted FromMetro 3' THEN '3 Metro Rides Bonus'
  WHEN 'MetroRideCompleted FromOrToMetro' THEN 'Metro Ride Bonus'
  WHEN 'MetroRideCompleted FromOrToMetro 3' THEN '3 Metro Rides Bonus'
  WHEN 'MetroRideCompleted FromOrToMetro 5' THEN '5 Metro Rides Bonus'
  WHEN 'MetroRideCompleted ToMetro' THEN 'Metro Drop Bonus'
  WHEN 'OneOrTwoStarRating' THEN 'Low Rating Penalty'
  WHEN 'PurpleRideCompleted' THEN 'Purple Ride Bonus'
  WHEN 'RideCompleted' THEN 'Ride Completed Bonus'
  WHEN 'RidesCompleted 1' THEN '1 Ride Bonus'
  WHEN 'RidesCompleted 2' THEN '2 Rides Bonus'
  WHEN 'RidesCompleted 3' THEN '3 Rides Bonus'
  WHEN 'RidesCompleted 4' THEN '4 Rides Bonus'
  WHEN 'RidesCompleted 5' THEN '5 Rides Bonus'
  WHEN 'RidesCompleted 6' THEN '6 Rides Bonus'
  WHEN 'RidesCompleted 7' THEN '7 Rides Bonus'
  WHEN 'RidesCompleted 8' THEN '8 Rides Bonus'
  WHEN 'RidesCompleted 9' THEN '9 Rides Bonus'
  WHEN 'RidesCompleted 10' THEN '10 Rides Bonus'
  WHEN 'RidesCompleted 13' THEN '13 Rides Bonus'
  WHEN 'RidesCompletedInSpecialLocation Drop_b4365d87-1242-475b-b615-ce25d1172b5b 1' THEN 'Special Drop 1 Ride Bonus'
  WHEN 'RidesCompletedInSpecialLocation Drop_b4365d87-1242-475b-b615-ce25d1172b5b 2' THEN 'Special Drop 2 Rides Bonus'
  WHEN 'RidesCompletedInSpecialLocation Drop_b4365d87-1242-475b-b615-ce25d1172b5b 3' THEN 'Special Drop 3 Rides Bonus'
  WHEN 'RidesCompletedOnServiceTier AUTO_LITE 1' THEN 'Auto Lite 1 Ride Bonus'
  WHEN 'RidesCompletedOnServiceTier AUTO_LITE 2' THEN 'Auto Lite 2 Rides Bonus'
  WHEN 'TenRidesCompleted' THEN '10 Rides Bonus'
  WHEN 'TrainingCompleted' THEN 'Training Completed Bonus'
  WHEN 'TwoRidesCompleted' THEN '2 Rides Bonus'
  ELSE display_name
END
WHERE display_name IS NULL
  AND event_function IN (
    'BookingCancellation',
    'BookingCancellationCompensation',
    'BookingCancellationPenalisaton',
    'BulkUploadFunction',
    'CustomerReferral',
    'DriverIncentiveCohortRidesCompleted 1',
    'DriverIncentiveCohortRidesCompleted 2',
    'DriverIncentiveCohortRidesCompleted 3',
    'DriverIncentiveCohortRidesCompleted 4',
    'DriverIncentiveCohortRidesCompleted 5',
    'DriverIncentiveCohortRidesCompleted 6',
    'DriverIncentiveCohortRidesCompleted 8',
    'DriverIncentiveCohortRidesCompleted 10',
    'DriverIncentiveCohortRidesCompleted 13',
    'DriverIncentiveCohortRidesCompleted 15',
    'DriverIncentiveCohortRidesCompleted 18',
    'DriverIncentiveCohortRidesCompleted 20',
    'DriverIncentiveCohortRidesCompleted 25',
    'DriverIncentiveCohortRidesCompletedSlot Evening_Peak_4_9 1',
    'DriverIncentiveCohortRidesCompletedSlot Evening_Peak_4_9 2',
    'DriverIncentiveCohortRidesCompletedSlot Evening_Peak_4_9 3',
    'DriverIncentiveCohortRidesCompletedSlot Evening_Peak_4_9 4',
    'DriverIncentiveCohortRidesCompletedSlot Evening_Peak_4_9 5',
    'DriverIncentiveCohortRidesCompletedSlot Evening_Peak_4_9 7',
    'DriverReferral',
    'EightPlusRidesInOneDay',
    'FiveRidesCompleted',
    'FiveStarRating',
    'GoldTierRideCompleted',
    'LeaderBoardTopFiveHundred',
    'MetroRideCompleted FromMetro',
    'MetroRideCompleted FromMetro 3',
    'MetroRideCompleted FromOrToMetro',
    'MetroRideCompleted FromOrToMetro 3',
    'MetroRideCompleted FromOrToMetro 5',
    'MetroRideCompleted ToMetro',
    'OneOrTwoStarRating',
    'PurpleRideCompleted',
    'RideCompleted',
    'RidesCompleted 1',
    'RidesCompleted 2',
    'RidesCompleted 3',
    'RidesCompleted 4',
    'RidesCompleted 5',
    'RidesCompleted 6',
    'RidesCompleted 7',
    'RidesCompleted 8',
    'RidesCompleted 9',
    'RidesCompleted 10',
    'RidesCompleted 13',
    'RidesCompletedInSpecialLocation Drop_b4365d87-1242-475b-b615-ce25d1172b5b 1',
    'RidesCompletedInSpecialLocation Drop_b4365d87-1242-475b-b615-ce25d1172b5b 2',
    'RidesCompletedInSpecialLocation Drop_b4365d87-1242-475b-b615-ce25d1172b5b 3',
    'RidesCompletedOnServiceTier AUTO_LITE 1',
    'RidesCompletedOnServiceTier AUTO_LITE 2',
    'TenRidesCompleted',
    'TrainingCompleted',
    'TwoRidesCompleted'
  );
