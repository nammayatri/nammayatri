{-# LANGUAGE OverloadedStrings #-}

-- | Collect-payment preview: why end ride may bill a different fare
-- (Domain.Action.UI.Ride.EndRide.FareChangeReason).
--
-- The surge warning must be raised exactly when end ride would recompute the congestion charge from
-- live demand, so the driver app can show "fare may change" instead of a fare it cannot promise.
module CollectPaymentFareChangeReasonTests (tests) where

import Data.Aeson (encode)
import Domain.Action.UI.Ride.EndRide.FareChangeReason
import Kernel.Prelude
import Test.Tasty
import Test.Tasty.HUnit

-- | A recomputed 12 km ride in a city that does not recompute surge at end ride, no toll pending.
base :: FareChangeFacts
base =
  FareChangeFacts
    { tollPendingConfirmation = False,
      recomputeCongestionOnEndRide = False,
      fareRecomputed = True,
      chargeableDistance = 12000,
      pricedByFareAdjustment = False
    }

surgeOn :: FareChangeFacts
surgeOn = base {recomputeCongestionOnEndRide = True}

tests :: TestTree
tests =
  testGroup
    "Collect payment: fare change reasons"
    [ testCase "surge recompute off and no toll pending -> no reasons (the fare is final)" $
        fareChangeReasons base @?= [],
      testCase "toll pending confirmation -> TollPendingConfirmation" $
        fareChangeReasons base {tollPendingConfirmation = True} @?= [TollPendingConfirmation],
      testCase "city recomputes surge at end ride -> SurgeRecomputedAtEnd" $
        fareChangeReasons surgeOn @?= [SurgeRecomputedAtEnd],
      testCase "both -> both, toll first" $
        fareChangeReasons surgeOn {tollPendingConfirmation = True} @?= [TollPendingConfirmation, SurgeRecomputedAtEnd],
      testCase "surge on but the fare is not recomputed (estimate billed) -> no surge reason" $
        fareChangeReasons surgeOn {fareRecomputed = False} @?= [],
      testCase "surge on but zero chargeable distance (end ride skips the congestion charge) -> no surge reason" $
        fareChangeReasons surgeOn {chargeableDistance = 0} @?= [],
      testCase "surge on and fare adjustment policy (end ride still recomputes it) -> SurgeRecomputedAtEnd" $
        fareChangeReasons surgeOn {pricedByFareAdjustment = True} @?= [SurgeRecomputedAtEnd],
      testCase "surge on, fare adjustment policy, zero distance (end ride does not skip it) -> SurgeRecomputedAtEnd" $
        fareChangeReasons surgeOn {pricedByFareAdjustment = True, chargeableDistance = 0} @?= [SurgeRecomputedAtEnd],
      testCase "reasons serialise as their constructor names for the driver app" $
        encode [TollPendingConfirmation, SurgeRecomputedAtEnd] @?= "[\"TollPendingConfirmation\",\"SurgeRecomputedAtEnd\"]"
    ]
