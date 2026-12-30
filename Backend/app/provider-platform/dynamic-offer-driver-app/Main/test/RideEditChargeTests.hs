{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | The charge for a rider's edit during the ride: a slab on the distance changed (vs the accepted distance)
-- gives a percentage of the accepted ride fare, capped by maxCharge.
module RideEditChargeTests (tests) where

import "time" Data.Time (UTCTime (..), fromGregorian)
import "dynamic-offer-driver-app" Domain.Types.BookingUpdateRequest (BookingUpdateRequestChangeType (..))
import "dynamic-offer-driver-app" Domain.Types.Common (ServiceTierType (..))
-- The AC rule shares field names (enabled, slabs, maxCharge) with the config: hidden so updates here stay unambiguous.
import "dynamic-offer-driver-app" Domain.Types.RideEditChargeConfig hiding (AcUpgradeChargeRule (..))
import "mobility-core" Kernel.Types.Common (HighPrecMoney, Meters (..))
import "mobility-core" Kernel.Types.Id (Id (..))
import "dynamic-offer-driver-app" SharedLogic.RideEditCharge (computeRideEditCharge, rideEditChargeAfterEdit, rideEditChargeConfigErrors)
import "dynamic-offer-driver-app" Storage.ConfigPilot.Config.RideEditChargeConfig (forTier)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "ride edit charge"
    [ testCase "under 1 km shorter falls in the 0% slab: no charge" $
        charge config STOPS 10000 9500 @?= Nothing,
      testCase "2 km shorter: 5% of the accepted ride fare" $
        charge config STOPS 10000 8000 @?= Just 21,
      testCase "4 km shorter: 10%" $
        charge config STOPS 10000 6000 @?= Just 42,
      testCase "8 km shorter: the open-ended last slab, 15%" $
        charge config STOPS 10000 2000 @?= Just 63,
      testCase "a slab includes its start and excludes its end: exactly 3 km shorter is in 3-5 km" $
        charge config STOPS 10000 7000 @?= Just 42,
      testCase "the cap applies" $
        charge config {maxCharge = Just 30} STOPS 10000 2000 @?= Just 30,
      testCase "no cap when maxCharge is empty" $
        charge config {maxCharge = Nothing, slabs = [slab SHORTER 0 Nothing 100]} STOPS 10000 2000 @?= Just 420,
      testCase "a longer ride gets nothing without LONGER slabs" $
        charge config STOPS 10000 12000 @?= Nothing,
      testCase "a longer ride uses LONGER slabs when they exist" $
        charge config {slabs = slab LONGER 1000 Nothing 3 : config.slabs} STOPS 10000 12000 @?= Just 12.6,
      testCase "an unchanged distance gets nothing" $
        charge config {slabs = [slab SHORTER 0 Nothing 10, slab LONGER 0 Nothing 10]} STOPS 10000 10000 @?= Nothing,
      testCase "a change type the config doesn't cover gets nothing" $
        charge config DESTINATION 10000 2000 @?= Nothing,
      testCase "a destination edit is charged when the config covers it" $
        charge config {changeTypes = [STOPS, DESTINATION]} DESTINATION 10000 6000 @?= Just 42,
      testCase "a disabled config gets nothing" $
        charge config {enabled = False} STOPS 10000 2000 @?= Nothing,
      testGroup
        "after a later edit"
        [ testCase "a covered edit replaces the earlier charge" $
            after (Just config) STOPS earlier accepted 6000 @?= Just 42,
          testCase "a covered edit back near the accepted distance removes it" $
            after (Just config) STOPS earlier accepted 9500 @?= Nothing,
          testCase "an edit type the config doesn't cover keeps the earlier charge" $
            after (Just config) DESTINATION earlier accepted 2000 @?= earlier,
          testCase "a disabled config keeps the earlier charge" $
            after (Just config {enabled = False}) STOPS earlier accepted 2000 @?= earlier,
          testCase "no config keeps the earlier charge" $
            after Nothing STOPS earlier accepted 2000 @?= earlier,
          testCase "no accepted distance keeps the earlier charge" $
            after (Just config) STOPS earlier Nothing 2000 @?= earlier
        ],
      testGroup
        "config checks"
        [ testCase "the example config is valid" $
            rideEditChargeConfigErrors config @?= [],
          testCase "slabs given out of order are fine" $
            rideEditChargeConfigErrors config {slabs = reverse config.slabs} @?= [],
          testCase "each direction is checked on its own" $
            rideEditChargeConfigErrors config {slabs = slab LONGER 0 Nothing 2 : config.slabs} @?= [],
          testCase "a gap between slabs" $
            length (rideEditChargeConfigErrors config {slabs = [slab SHORTER 0 (Just 1000) 0, slab SHORTER 2000 Nothing 5]}) @?= 1,
          testCase "overlapping slabs" $
            length (rideEditChargeConfigErrors config {slabs = [slab SHORTER 0 (Just 3000) 0, slab SHORTER 2000 Nothing 5]}) @?= 1,
          testCase "an open-ended slab that isn't the last" $
            length (rideEditChargeConfigErrors config {slabs = [slab SHORTER 0 Nothing 0, slab SHORTER 2000 Nothing 5]}) @?= 1,
          testCase "a slab that ends where it starts" $
            length (rideEditChargeConfigErrors config {slabs = [slab SHORTER 1000 (Just 1000) 5]}) @?= 1,
          testCase "a percentage over 100" $
            length (rideEditChargeConfigErrors config {slabs = [slab SHORTER 0 Nothing 150]}) @?= 1,
          testCase "a negative cap" $
            length (rideEditChargeConfigErrors config {maxCharge = Just (-1)}) @?= 1
        ],
      testGroup
        "rows for a tier"
        [ testCase "the tier's row when there is one" $
            ids (forTier (Just SEDAN) [cityRow, sedanRow]) @?= ["sedan"],
          testCase "the city's row without a tier otherwise" $
            ids (forTier (Just SUV) [cityRow, sedanRow]) @?= ["city"],
          testCase "nothing when neither exists" $
            ids (forTier (Just SUV) [sedanRow]) @?= [],
          testCase "no tier (the dashboard): every row" $
            ids (forTier Nothing [cityRow, sedanRow]) @?= ["city", "sedan"]
        ]
    ]
  where
    after cfg changeType earlierCharge acceptedDistanceAndFare new = rideEditChargeAfterEdit cfg changeType earlierCharge acceptedDistanceAndFare (Meters new)
    earlier = Just 21
    accepted = Just (Meters 10000, acceptedRideFare)
    charge cfg changeType accepted new = computeRideEditCharge cfg changeType (Meters accepted) (Meters new) acceptedRideFare
    cityRow = config {id = Id "city"}
    sedanRow = config {id = Id "sedan", vehicleServiceTier = Just SEDAN}
    ids = map (\row -> row.id.getId)

-- | The accepted ride fare: base 100 + distance 280 + ride time 30 + dead km 10.
acceptedRideFare :: HighPrecMoney
acceptedRideFare = 420

config :: RideEditChargeConfig
config =
  RideEditChargeConfig
    { id = Id "config",
      merchantId = Id "merchant",
      merchantOperatingCityId = Id "city",
      vehicleServiceTier = Nothing,
      enabled = True,
      changeTypes = [STOPS],
      slabs =
        [ slab SHORTER 0 (Just 1000) 0,
          slab SHORTER 1000 (Just 3000) 5,
          slab SHORTER 3000 (Just 5000) 10,
          slab SHORTER 5000 Nothing 15
        ],
      maxCharge = Just 150,
      acUpgradeCharge = Nothing,
      createdAt = epoch,
      updatedAt = epoch
    }
  where
    epoch = UTCTime (fromGregorian 2026 1 1) 0

slab :: RideEditChargeDirection -> Int -> Maybe Int -> Double -> RideEditChargeSlab
slab direction minChangeMeters maxChangeMeters percentage = RideEditChargeSlab {..}
