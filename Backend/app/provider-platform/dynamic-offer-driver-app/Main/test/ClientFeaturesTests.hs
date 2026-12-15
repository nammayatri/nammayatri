{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | The features a driver's app declares in x-client-features: how the header is read, and how a saved
-- list answers a feature check.
module ClientFeaturesTests (tests) where

import "dynamic-offer-driver-app" SharedLogic.ClientFeatures (ClientFeature (..), hasClientFeature, parseClientFeatures)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "client features"
    [ testCase "one feature" $
        parseClientFeatures "STOP_EDITS" @?= ["STOP_EDITS"],
      testCase "several, trimmed, in the order sent" $
        parseClientFeatures " STOP_EDITS , FUTURE_FEATURE" @?= ["STOP_EDITS", "FUTURE_FEATURE"],
      testCase "empty names and repeats are dropped" $
        parseClientFeatures "STOP_EDITS,, ,STOP_EDITS" @?= ["STOP_EDITS"],
      testCase "an empty header gives an empty list (it clears the saved one)" $
        parseClientFeatures "" @?= [],
      testCase "names this backend doesn't know are kept" $
        parseClientFeatures "NOT_YET_KNOWN" @?= ["NOT_YET_KNOWN"],
      testCase "a saved list with the feature supports it" $
        hasClientFeature STOP_EDITS (Just ["OTHER", "STOP_EDITS"]) @?= True,
      testCase "a saved list without the feature doesn't" $
        hasClientFeature STOP_EDITS (Just ["OTHER"]) @?= False,
      testCase "no saved list (an old app) supports nothing" $
        hasClientFeature STOP_EDITS Nothing @?= False,
      testCase "names are matched exactly, case included" $
        hasClientFeature STOP_EDITS (Just ["stop_edits"]) @?= False,
      testCase "an app with the bulk go-online handler is told apart from one without" $
        map (hasClientFeature BACKEND_SET_ONLINE) [Just ["STOP_EDITS", "BACKEND_SET_ONLINE"], Just ["STOP_EDITS"]] @?= [True, False]
    ]
