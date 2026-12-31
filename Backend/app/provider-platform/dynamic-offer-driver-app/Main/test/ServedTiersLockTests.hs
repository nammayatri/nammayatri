{-# LANGUAGE PackageImports #-}

-- | A campaign's ServedTiers lock on a sedan that serves SEDAN, HATCHBACK and TAXI, whose driver has HATCHBACK off.
module ServedTiersLockTests (tests) where

import "dynamic-offer-driver-app" Domain.Types.Common (ServiceTierType (..))
import "dynamic-offer-driver-app" Domain.Types.DriverPreferencePolicy (PreferenceValue (..), TierSetting (..))
import "dynamic-offer-driver-app" SharedLogic.DriverPreferenceLocks (servedTierSettings, withTierSettings)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "served tiers lock"
    [ testCase "all on and auto-assigned: HATCHBACK turns on and every tier auto-accepts" $
        apply (ServedTiers (Just True) True []) @?= ([SEDAN, TAXI, HATCHBACK], [SEDAN, HATCHBACK, TAXI]),
      testCase "all on, auto-assign off: HATCHBACK turns on, auto-accept stays the driver's" $
        apply (ServedTiers (Just True) False []) @?= ([SEDAN, TAXI, HATCHBACK], []),
      testCase "all on and auto-assigned, HATCHBACK off: it stays off and doesn't auto-accept" $
        apply (ServedTiers (Just True) True [TierSetting HATCHBACK False False False]) @?= ([SEDAN, TAXI], [SEDAN, TAXI]),
      testCase "perTier only: TAXI off, the rest stays the driver's" $
        apply (ServedTiers Nothing False [TierSetting TAXI False False False]) @?= ([SEDAN], []),
      testCase "a tier set off leaves auto-accept too" $
        withTierSettings [TierSetting TAXI False False False] [SEDAN, TAXI] [TAXI] @?= ([SEDAN], []),
      testCase "a tier the vehicle doesn't serve is not set" $
        map settingTier (servedTierSettings (ServedTiers Nothing True [TierSetting SUV True True False]) served [SEDAN]) @?= [],
      testCase "a usage-restricted tier (left out of served) is not turned on" $
        map settingTier (servedTierSettings (ServedTiers (Just True) True []) [SEDAN, TAXI] [SEDAN]) @?= [SEDAN, TAXI],
      testCase "a lock that would leave no tier on sets nothing: the driver keeps their own" $
        servedTierSettings (ServedTiers (Just False) False [TierSetting SUV True False False]) served [SEDAN] @?= [],
      testCase "other values set no tier" $
        servedTierSettings AutoAssignTiers served [SEDAN] @?= []
    ]
  where
    served = [SEDAN, HATCHBACK, TAXI]
    settingTier (TierSetting tier _ _ _) = tier
    apply value = withTierSettings (servedTierSettings value served [SEDAN, TAXI]) [SEDAN, TAXI] []
