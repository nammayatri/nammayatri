-- | What the rider pays and the driver collects on collect payment: the fare minus the offer discount, plus the tip.
module CollectPaymentTests (tests) where

import BecknV2.OnDemand.FareBreakup.Core (collectPaymentPayable)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "collect payment amount to collect"
    [ testCase "no discount and no tip: the fare" $
        collectPaymentPayable 250 Nothing Nothing @?= 250,
      testCase "a discount comes off the fare" $
        collectPaymentPayable 250 (Just 40) Nothing @?= 210,
      testCase "a tip is added" $
        collectPaymentPayable 250 Nothing (Just 20) @?= 270,
      testCase "discount and tip together" $
        collectPaymentPayable 250 (Just 40) (Just 20) @?= 230,
      testCase "a discount bigger than the fare floors at 0" $
        collectPaymentPayable 30 (Just 40) Nothing @?= 0,
      testCase "a discount bigger than the fare floors at 0, the tip is still added" $
        collectPaymentPayable 30 (Just 40) (Just 20) @?= 20
    ]
