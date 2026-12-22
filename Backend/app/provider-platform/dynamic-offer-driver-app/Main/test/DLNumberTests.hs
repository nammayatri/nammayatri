{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | A license registered without its number is stored under a stand-in that is never shown.
module DLNumberTests (tests) where

import "dynamic-offer-driver-app" SharedLogic.DriverOnboarding.DocumentIdentifier (shownDLNumber, standInDLNumber)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "license number"
    [ testCase "a number the driver gave is shown as it is" $
        shownDLNumber "12/3456/2020" @?= "12/3456/2020",
      testCase "the stand-in is shown empty" $
        shownDLNumber (standInDLNumber "driver-1") @?= "",
      testCase "each driver has their own stand-in" $
        assertBool "same stand-in" (standInDLNumber "driver-1" /= standInDLNumber "driver-2")
    ]
