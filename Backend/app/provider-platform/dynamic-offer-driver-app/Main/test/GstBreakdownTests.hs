{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

module GstBreakdownTests (tests) where

import "dynamic-offer-driver-app" Domain.Types.TransporterConfig (GstBreakup (..))
import "finance-kernel" Lib.Finance.Invoice.Interface (GstAmountBreakdown (..))
import "dynamic-offer-driver-app" SharedLogic.Finance.GstBreakdown (computeGstBreakdownByState, computeGstBreakdownGSTIN, equalSplitGstRates)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

configured :: GstBreakup
configured = GstBreakup {cgstPercentage = Just 0.09, sgstPercentage = Just 0.09, igstPercentage = Just 0.18}

unset :: GstBreakup
unset = GstBreakup {cgstPercentage = Nothing, sgstPercentage = Nothing, igstPercentage = Nothing}

withinState :: Maybe GstAmountBreakdown
withinState = Just GstAmountBreakdown {cgstAmount = Just 90, sgstAmount = Just 90, igstAmount = Nothing}

acrossStates :: Maybe GstAmountBreakdown
acrossStates = Just GstAmountBreakdown {cgstAmount = Nothing, sgstAmount = Nothing, igstAmount = Just 180}

tests :: TestTree
tests =
  testGroup
    "subscription GST split"
    [ testCase "configured rates, same state" $
        computeGstBreakdownByState configured (Just "Telangana") (Just "Telangana") 180 @?= withinState,
      testCase "configured rates, other state" $
        computeGstBreakdownByState configured (Just "Telangana") (Just "Karnataka") 180 @?= acrossStates,
      testCase "no rates configured leaves nothing to split" $
        computeGstBreakdownByState unset (Just "Telangana") (Just "Karnataka") 180 @?= Nothing,
      testCase "equal split, same state" $
        computeGstBreakdownByState equalSplitGstRates (Just "Telangana") (Just "Telangana") 180 @?= withinState,
      testCase "equal split, other state" $
        computeGstBreakdownByState equalSplitGstRates (Just "Telangana") (Just "Karnataka") 180 @?= acrossStates,
      testCase "equal split, unknown state is treated as the same state" $
        computeGstBreakdownByState equalSplitGstRates (Just "Telangana") Nothing 180 @?= withinState,
      testCase "equal split by GSTIN, other state" $
        computeGstBreakdownGSTIN equalSplitGstRates (Just "36AAACM0829Q1Z5") (Just "29AACCJ9163G1Z9") 180 @?= acrossStates,
      testCase "equal split by GSTIN, same state" $
        computeGstBreakdownGSTIN equalSplitGstRates (Just "36AAACM0829Q1Z5") (Just "36AAACM0829Q1Z5") 180 @?= withinState,
      testCase "no GST, nothing to split" $
        computeGstBreakdownByState equalSplitGstRates (Just "Telangana") (Just "Karnataka") 0 @?= Nothing
    ]
