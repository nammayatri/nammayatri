{-# LANGUAGE PackageImports #-}

module CashbackRedeemWindowTests (tests) where

import "rider-app" SharedLogic.Finance.CashbackExpiry (cashbackRedeemWindowErrors)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "Payout config cashback redeem window"
    [ testCase "no window is valid" $
        errorCount 86400 Nothing @?= 0,
      testCase "a window under 1 hour is refused" $
        map (errorCount 0 . Just) [0, -5, 1] @?= [1, 1, 0],
      testCase "the window must be longer than the cashback payout delay" $
        map (errorCount 86400 . Just) [23, 24, 25] @?= [1, 1, 0]
    ]
  where
    errorCount delay window = length (cashbackRedeemWindowErrors delay window)
