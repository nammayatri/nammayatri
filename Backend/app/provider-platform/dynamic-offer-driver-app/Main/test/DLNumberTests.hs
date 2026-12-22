{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | A license registered without its number is stored under a stand-in that is never shown; a typed expiry is kept only where
--   the city keeps typed details.
module DLNumberTests (tests) where

import Data.Time (UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import "dynamic-offer-driver-app" SharedLogic.DriverOnboarding.DocumentIdentifier (documentExpiryToKeep, shownDLNumber, standInDLNumber)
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
        assertBool "same stand-in" (standInDLNumber "driver-1" /= standInDLNumber "driver-2"),
      testCase "a city that doesn't keep typed details keeps no expiry" $ do
        documentExpiryToKeep Nothing now (Just nextYear) @?= Right Nothing
        documentExpiryToKeep (Just False) now (Just lastYear) @?= Right Nothing,
      testCase "a city that keeps typed details keeps a future expiry, or none" $ do
        documentExpiryToKeep (Just True) now (Just nextYear) @?= Right (Just nextYear)
        documentExpiryToKeep (Just True) now Nothing @?= Right Nothing,
      testCase "a past expiry is refused where it is kept" $
        assertBool "past expiry kept" (isLeft' $ documentExpiryToKeep (Just True) now (Just lastYear))
    ]
  where
    now :: UTCTime
    now = posixSecondsToUTCTime 1800000000
    nextYear = addUTCTime (365 * 86400) now
    lastYear = addUTCTime (-(365 * 86400)) now
    isLeft' = either (const True) (const False)
