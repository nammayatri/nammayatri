{-# LANGUAGE PackageImports #-}

-- | What the rider owes for a collect-payment snapshot: the fare minus the offer discount, plus the tip.
module CollectedFarePayableTests (tests) where

import Kernel.Types.Common (Currency (INR), HighPrecMoney, Price, mkPrice)
import "rider-app" SharedLogic.FareBreakdown (collectedFarePayable)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "collected fare payable"
    [ testCase "no discount and no tip: the fare" $
        payable 250 Nothing Nothing @?= inr 250,
      testCase "a discount comes off the fare" $
        payable 250 (Just 40) Nothing @?= inr 210,
      testCase "a tip is added" $
        payable 250 Nothing (Just 20) @?= inr 270,
      testCase "discount and tip together" $
        payable 250 (Just 40) (Just 20) @?= inr 230,
      testCase "a discount bigger than the fare floors at 0, the tip is still added" $
        payable 30 (Just 40) (Just 20) @?= inr 20
    ]
  where
    inr :: HighPrecMoney -> Price
    inr = mkPrice (Just INR)
    payable :: HighPrecMoney -> Maybe HighPrecMoney -> Maybe HighPrecMoney -> Price
    payable fare mbDiscount mbTip = collectedFarePayable (inr fare) mbDiscount (inr <$> mbTip)
