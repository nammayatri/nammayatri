{-# LANGUAGE PackageImports #-}

-- | The expected end sent to the location service at ride start. It keeps intercity and rental rides linked to the
-- driver's GPS past the service's 24h default, and must stay absent for every other trip.
module LtsExpectedEndTests (tests) where

import Data.Time (UTCTime, addUTCTime)
import "dynamic-offer-driver-app" Domain.Action.UI.Ride.StartRide.Internal (ltsExpectedEndTs)
import "beckn-spec" Domain.Types.Trip
import Kernel.Types.Common (Seconds (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "expected end sent to the location service"
    [ testCase "round trip: the booked return" $
        expectedEnd interCity (Just nineHours) (Just $ hoursAfterStart 48) @?= Just (startTs + 48 * 3600),
      testCase "round trip started late: the estimated end, when that is after the return" $
        expectedEnd interCity (Just nineHours) (Just $ hoursAfterStart 5) @?= Just (startTs + 9 * 3600),
      testCase "one way: the estimated end" $
        expectedEnd interCity (Just nineHours) Nothing @?= Just (startTs + 9 * 3600),
      testCase "rental: the estimated end" $
        expectedEnd (Rental OnDemandStaticOffer) (Just nineHours) Nothing @?= Just (startTs + 9 * 3600),
      testCase "no estimate and no return: the start" $
        expectedEnd interCity Nothing Nothing @?= Just startTs,
      testCase "city ride: nothing, even with a return time" $
        expectedEnd (OneWay OneWayOnDemandDynamicOffer) (Just nineHours) (Just $ hoursAfterStart 48) @?= Nothing
    ]
  where
    expectedEnd category = ltsExpectedEndTs category start
    interCity = InterCity OneWayOnDemandStaticOffer Nothing
    nineHours = Seconds (9 * 3600)
    startTs = 1797740489
    start = read "2026-12-20 04:21:29 UTC" :: UTCTime
    hoursAfterStart h = addUTCTime (h * 3600) start
