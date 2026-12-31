{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | A served-tiers lock can hide a tier from the driver's tier screen: the stored format stays readable, only the tiers the
-- lock really sets are hidden, and a hidden tier has to be on.
module HiddenServedTiersTests (tests) where

import qualified "aeson" Data.Aeson as A
import Data.Maybe (isJust, isNothing)
import "dynamic-offer-driver-app" Domain.Types.Common (ServiceTierType (..))
import "dynamic-offer-driver-app" Domain.Types.DriverPreferencePolicy (DriverPreference (..), PreferenceRule (..), PreferenceValue (..), RuleMode (..), TierSetting (..))
import "dynamic-offer-driver-app" SharedLogic.DriverPreferenceLocks (hiddenServedTiers, servedTierSettings)
import "dynamic-offer-driver-app" SharedLogic.DriverPreferencePolicy (servedTiersError)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

servedTiers :: Maybe Bool -> [TierSetting] -> PreferenceValue
servedTiers turnedOn settings = ServedTiers {allOn = turnedOn, allAutoAssign = False, perTier = settings}

servedRule :: RuleMode -> [TierSetting] -> PreferenceRule
servedRule ruleMode settings =
  PreferenceRule {preference = ServiceTier, mode = ruleMode, value = Just (servedTiers (Just True) settings), message = Nothing, showToDriver = False}

tests :: TestTree
tests =
  testGroup
    "hiding a tier with a served-tiers lock"
    [ testCase "a rule stored before tiers could be hidden is not hidden" $
        A.eitherDecode "{\"tier\":\"TAXI\",\"isOn\":true,\"autoAssign\":false}" @?= Right (TierSetting TAXI True False False),
      testCase "a hidden tier is read as hidden" $
        A.eitherDecode "{\"tier\":\"TAXI\",\"isOn\":true,\"autoAssign\":false,\"hidden\":true}" @?= Right (TierSetting TAXI True False True),
      testCase "a tier setting reads back as it was written" $
        A.decode (A.encode (TierSetting SEDAN True True True)) @?= Just (TierSetting SEDAN True True True),
      testCase "a tier set only by allOn is not hidden" $
        map (.hidden) (servedTierSettings (servedTiers (Just True) []) [TAXI, SEDAN] [SEDAN]) @?= [False, False],
      testCase "the tier whose entry says hidden is hidden, the others are not" $
        hiddenServedTiers (servedTiers (Just True) [TierSetting TAXI True False True]) [TAXI, SEDAN] [SEDAN, TAXI] @?= [TAXI],
      testCase "a tier the wallet check kept off is not on after the locks, so it is not hidden" $
        hiddenServedTiers (servedTiers (Just True) [TierSetting TAXI True True True]) [SEDAN, TAXI] [SEDAN] @?= [],
      testCase "a tier the vehicle cannot take is not hidden" $
        hiddenServedTiers (servedTiers (Just True) [TierSetting TAXI True False True]) [SEDAN] [SEDAN] @?= [],
      testCase "a lock that would leave the driver no tier on sets nothing, so it hides nothing" $
        hiddenServedTiers (servedTiers Nothing [TierSetting SEDAN False False True]) [SEDAN] [SEDAN] @?= [],
      testCase "a lock that is not a served-tiers lock hides nothing" $
        hiddenServedTiers AutoAssignTiers [TAXI] [TAXI] @?= [],
      testCase "a hidden tier that is on is accepted" $
        isNothing (servedTiersError (servedRule Locked [TierSetting TAXI True False True])) @?= True,
      testCase "a hidden tier that is off is refused" $
        isJust (servedTiersError (servedRule Locked [TierSetting TAXI False False True, TierSetting SEDAN True False False])) @?= True,
      testCase "hiding still needs the rule to be a lock" $
        servedTiersError (servedRule DefaultOnJoin [TierSetting TAXI True False True]) @?= Just "ServedTiers must be Locked"
    ]
