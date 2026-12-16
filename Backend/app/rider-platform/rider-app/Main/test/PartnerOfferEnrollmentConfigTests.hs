{-# LANGUAGE PackageImports #-}

module PartnerOfferEnrollmentConfigTests (tests) where

import qualified Data.Text as T
import "rider-app" Domain.Types.Extra.PartnerOrgConfig (OfferEnrollmentConfig (..), offerEnrollmentConfigErrors)
import qualified Kernel.Types.Beckn.Context as Context
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "Partner offer enrollment config"
    [ testCase "a config with one offer code and all cities is valid" $
        errorCount valid @?= 0,
      testCase "a config with no offer code is refused" $
        errorCount valid {allowedOfferCodes = []} @?= 1,
      testCase "more than 50 offer codes are refused" $
        map errorCount [valid {allowedOfferCodes = codes 51}, valid {allowedOfferCodes = codes 50}]
          @?= [1, 0],
      testCase "an empty offer code is refused" $
        errorCount valid {allowedOfferCodes = ["TEST25", "  "]} @?= 1,
      testCase "a config without all cities needs at least one city" $
        map errorCount [valid {allCities = Nothing}, valid {allCities = Just False, allowedCities = Just []}, valid {allCities = Nothing, allowedCities = Just [Context.City "Bangalore"]}]
          @?= [1, 1, 0],
      testCase "country codes must be a plus sign and digits" $
        map errorCount [valid {allowedCountryCodes = Just ["91"]}, valid {allowedCountryCodes = Just ["+91a"]}, valid {allowedCountryCodes = Just []}, valid {allowedCountryCodes = Just ["+91", "+1"]}]
          @?= [1, 1, 1, 0],
      testCase "the tag name must not be empty or have a # or a space" $
        map errorCount [valid {tagName = Just ""}, valid {tagName = Just "partner#Offer"}, valid {tagName = Just "partner Offer"}, valid {tagName = Just "btOffer"}]
          @?= [1, 1, 1, 0],
      testCase "the default validity must not be more than the max validity" $
        map errorCount [valid {defaultValidityHours = Just 3000}, valid {defaultValidityHours = Just 48, maxValidityHours = Just 24}, valid {defaultValidityHours = Just 24, maxValidityHours = Just 24}]
          @?= [1, 1, 0],
      testCase "validity hours must be 1 or more" $
        map errorCount [valid {defaultValidityHours = Just 0}, valid {maxValidityHours = Just 0}]
          @?= [1, 2],
      testCase "the batch size must be between 1 and 500" $
        map errorCount [valid {maxBatchSize = Just 0}, valid {maxBatchSize = Just 501}, valid {maxBatchSize = Just 500}]
          @?= [1, 1, 0]
    ]
  where
    errorCount = length . offerEnrollmentConfigErrors
    codes n = [T.pack ("CODE" <> show i) | i <- [1 .. n :: Int]]
    valid =
      OfferEnrollmentConfig
        { enabled = True,
          allCities = Just True,
          allowedCities = Nothing,
          allowedOfferCodes = ["TEST25"],
          allowedCountryCodes = Nothing,
          tagName = Nothing,
          defaultValidityHours = Nothing,
          maxValidityHours = Nothing,
          maxBatchSize = Nothing,
          allowAutoApply = Nothing,
          allowCreate = Nothing
        }
