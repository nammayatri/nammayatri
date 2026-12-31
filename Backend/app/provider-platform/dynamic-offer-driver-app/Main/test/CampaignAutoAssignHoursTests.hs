{-# LANGUAGE OverloadedStrings #-}

-- | A campaign's auto-assign locks (the auto-accept switch, its CampaignAutoAssign row and its ServedTiers rule's
-- auto-assign part) hold only inside its auto-assign hours, as silent assign does; its other locks keep the
-- preference hours.
module CampaignAutoAssignHoursTests (tests) where

import Data.Time (Day, TimeOfDay (..), UTCTime (..), addDays, fromGregorian, timeOfDayToTime)
import Domain.Types.Common (ServiceTierType (..))
import qualified Domain.Types.DriverPreferenceLock as DPL
import Domain.Types.DriverPreferencePolicy
import qualified Domain.Types.FleetConfig as DFC
import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import qualified Kernel.Types.TimeBound as TB
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as DIJ
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import SharedLogic.DriverPreferenceLocks (DriverPreferenceLocks (..), campaignOnlyLocks, inHoursAutoAssignConfig)
import SharedLogic.DriverPreferencePolicy (splitCampaignPolicy)
import SharedLogic.IncentiveJourney.CampaignControlsCache (CampaignControls (..))
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "campaign auto-assign hours"
    [ testGroup
        "tier lock follows the auto-assign hours"
        [ testCase "preferences all day, inside auto-assign hours: AC and tiers locked, recheck at hours end" $ do
            let locks = locksAt 9 Mg.AllDay Mg.TimeBound
            lockedPrefs locks @?= [AirConditioned, ServiceTier]
            locks.recheckAt @?= Just (atHour 10),
          testCase "preferences all day, before auto-assign hours: only AC locked, recheck when they open" $ do
            let locks = locksAt 7 Mg.AllDay Mg.TimeBound
            lockedPrefs locks @?= [AirConditioned]
            locks.recheckAt @?= Just (atHour 8),
          testCase "preferences all day, after auto-assign hours: only AC locked" $
            lockedPrefs (locksAt 12 Mg.AllDay Mg.TimeBound) @?= [AirConditioned],
          testCase "preference hours closed, auto-assign all day: only tiers locked" $
            lockedPrefs (locksAt 12 Mg.TimeBound Mg.AllDay) @?= [ServiceTier],
          testCase "both in hours (TimeBound): both locked" $
            lockedPrefs (locksAt 9 Mg.TimeBound Mg.TimeBound) @?= [AirConditioned, ServiceTier],
          testCase "both out of hours (TimeBound): nothing locked" $
            lockedPrefs (locksAt 12 Mg.TimeBound Mg.TimeBound) @?= [],
          testCase "the hidden list keeps the preference hours" $ do
            let rows = campaignRows (PreferencePolicy [AreaPreference] campaignPolicy.rules)
                hiddenAt h = (.policy.hidden) (campaignOnlyLocks (atHour h) (atHour h) [controls Mg.TimeBound Mg.AllDay] rows)
            (hiddenAt 9, hiddenAt 12) @?= ([AreaPreference], []),
          testCase "the auto-assign row's tier lock counts as the campaign's" $
            (locksAt 12 Mg.TimeBound Mg.AllDay).campaignLocked @?= [ServiceTier]
        ],
      testGroup
        "served tiers' auto-assign follows the auto-assign hours"
        [ testCase "inside auto-assign hours: tiers on and auto-assigned, recheck at hours end" $ do
            let locks = servedAt 9
            tierLock locks @?= Just servedTiers
            locks.recheckAt @?= Just (atHour 10),
          testCase "before auto-assign hours: tiers on, auto-assign off, recheck when they open" $ do
            let locks = servedAt 7
            tierLock locks @?= Just (ServedTiers (Just True) False [TierSetting SEDAN True False False, TierSetting TAXI False False False])
            locks.recheckAt @?= Just (atHour 8),
          testCase "after auto-assign hours: tiers on, auto-assign off, recheck when the preference day ends" $ do
            let locks = servedAt 12
            tierLock locks @?= Just (ServedTiers (Just True) False [TierSetting SEDAN True False False, TierSetting TAXI False False False])
            locks.recheckAt @?= Just (UTCTime (addDays 1 day) 0),
          testCase "preference hours closed: no tier lock, even inside auto-assign hours" $
            tierLock (campaignOnlyLocks (atHour 12) (atHour 12) [controls Mg.TimeBound Mg.AllDay] (campaignRows servedPolicy)) @?= Nothing
        ],
      testGroup
        "save splits a campaign's policy into its two rows"
        [ testCase "the AutoAssignTiers rule goes to the auto-assign row; the rest and hidden stay" $
            splitCampaignPolicy (PreferencePolicy [AreaPreference] campaignPolicy.rules)
              @?= (PreferencePolicy [AreaPreference] [acRule], Just (PreferencePolicy [] [autoAssignRule])),
          testCase "no AutoAssignTiers rule: no auto-assign row, a ServedTiers rule stays" $
            splitCampaignPolicy servedPolicy @?= (servedPolicy, Nothing)
        ],
      testGroup
        "a Campaign row cached from before migration 0036"
        [ testCase "with its CampaignAutoAssign row: the tier lock holds only in auto-assign hours" $ do
            let rows = [lockRow DPL.Campaign campaignPolicy, autoAssignRow]
                lockedAt h = lockedPrefs (campaignOnlyLocks (atHour h) (atHour h) [controls Mg.AllDay Mg.TimeBound] rows)
            (lockedAt 9, lockedAt 12) @?= ([AirConditioned, ServiceTier], [AirConditioned]),
          testCase "without one (not migrated yet): its tier lock keeps the preference hours" $
            let rows = [lockRow DPL.Campaign campaignPolicy]
             in lockedPrefs (campaignOnlyLocks (atHour 12) (atHour 12) [controls Mg.AllDay Mg.TimeBound] rows)
                  @?= [AirConditioned, ServiceTier]
        ],
      testGroup
        "auto-accept switch lock"
        [ testCase "campaign inside auto-assign hours, toggle not allowed: locked" $
            switchLockedAt 9 [aaCampaign "cjm-1" Mg.TimeBound] @?= True,
          testCase "campaign outside auto-assign hours: unlocked" $
            switchLockedAt 12 [aaCampaign "cjm-1" Mg.TimeBound] @?= False,
          testCase "campaign not started yet: unlocked" $
            switchLockedAt 9 [(aaCampaign "cjm-1" Mg.AllDay) {campaignStartDate = atHour 10}] @?= False,
          testCase "another campaign in its hours without a config doesn't bring in one out of its hours" $
            let noConfig = (controls Mg.AllDay Mg.AllDay) {cjmId = "cjm-2"}
             in switchLockedAt 12 [aaCampaign "cjm-1" Mg.TimeBound, noConfig] @?= False,
          testCase "the first campaign in its hours with a config locks it" $
            switchLockedAt 12 [aaCampaign "cjm-1" Mg.TimeBound, aaCampaign "cjm-2" Mg.AllDay] @?= True,
          testCase "the switch and the CampaignAutoAssign row agree on the hours" $
            forM_ [7, 8, 9, 10, 12] $ \h -> do
              let campaigns = [aaCampaign "cjm-1" Mg.TimeBound]
                  rowLocks = ServiceTier `elem` lockedPrefs (campaignOnlyLocks (atHour h) (atHour h) campaigns [autoAssignRow])
              (h, switchLockedAt h campaigns) @?= (h, rowLocks)
        ]
    ]

day :: Day
day = fromGregorian 2026 12 22

atHour :: Int -> UTCTime
atHour h = UTCTime day (timeOfDayToTime (TimeOfDay h 0 0))

hours :: Maybe TB.TimeBound
hours = Just (TB.BoundedByDay [(day, [(TimeOfDay 8 0 0, TimeOfDay 10 0 0)])])

campaignPolicy :: PreferencePolicy
campaignPolicy = PreferencePolicy {hidden = [], rules = [acRule, autoAssignRule]}

acRule, autoAssignRule :: PreferenceRule
acRule = rule AirConditioned (ToggleValue True)
autoAssignRule = rule ServiceTier AutoAssignTiers

servedTiers :: PreferenceValue
servedTiers = ServedTiers (Just True) True [TierSetting SEDAN True True False, TierSetting TAXI False False False]

servedPolicy :: PreferencePolicy
servedPolicy = PreferencePolicy {hidden = [], rules = [rule ServiceTier servedTiers]}

rule :: DriverPreference -> PreferenceValue -> PreferenceRule
rule p v = PreferenceRule {preference = p, mode = Locked, value = Just v, message = Nothing, showToDriver = False}

-- | The campaign's lock rows as the save writes them.
campaignRows :: PreferencePolicy -> [DPL.DriverPreferenceLock]
campaignRows policy = lockRow DPL.Campaign campaignPart : maybe [] (pure . lockRow DPL.CampaignAutoAssign) autoAssignPart
  where
    (campaignPart, autoAssignPart) = splitCampaignPolicy policy

autoAssignRow :: DPL.DriverPreferenceLock
autoAssignRow = lockRow DPL.CampaignAutoAssign (PreferencePolicy [] [autoAssignRule])

lockRow :: DPL.LockerType -> PreferencePolicy -> DPL.DriverPreferenceLock
lockRow lockerType policy =
  DPL.DriverPreferenceLock
    { id = Id ("lock-" <> show lockerType),
      lockerId = "cjm-1",
      lockerType,
      merchantId = Id "m",
      merchantOperatingCityId = Id "c",
      policy,
      priority = 0,
      createdAt = atHour 0,
      updatedAt = atHour 0
    }

controls :: Mg.ControlFeatureEnableIn -> Mg.ControlFeatureEnableIn -> CampaignControls
controls preferencesIn autoAssignIn =
  CampaignControls
    { cjmId = "cjm-1",
      enabled = True,
      campaignUserLinkType = Nothing,
      controlFeatures = Nothing,
      timeBounds = hours,
      trackBehaviorMetrics = False,
      journeyType = DIJ.Daily,
      campaignStartDate = UTCTime (fromGregorian 2026 12 1) 0,
      campaignEndDate = UTCTime (fromGregorian 2027 1 1) 0,
      allowCancellationByDriver = True,
      cancelEnableIn = Mg.AllDay,
      autoAssign = Nothing,
      autoAssignEnableIn = autoAssignIn,
      poolingPriority = Nothing,
      poolingEnableIn = Mg.AllDay,
      preferencePolicy = Nothing,
      preferencePolicyEnableIn = preferencesIn,
      showAssuredLabel = False
    }

-- | City time = UTC, so local and UTC instants match.
locksAt :: Int -> Mg.ControlFeatureEnableIn -> Mg.ControlFeatureEnableIn -> DriverPreferenceLocks
locksAt h preferencesIn autoAssignIn = campaignOnlyLocks (atHour h) (atHour h) [controls preferencesIn autoAssignIn] (campaignRows campaignPolicy)

-- | A ServedTiers campaign with preferences all day and auto-assign in its hours.
servedAt :: Int -> DriverPreferenceLocks
servedAt h = campaignOnlyLocks (atHour h) (atHour h) [controls Mg.AllDay Mg.TimeBound] (campaignRows servedPolicy)

tierLock :: DriverPreferenceLocks -> Maybe PreferenceValue
tierLock locks = listToMaybe [v | r <- locks.policy.rules, r.preference == ServiceTier, Just v <- [r.value]]

lockedPrefs :: DriverPreferenceLocks -> [DriverPreference]
lockedPrefs locks = [rule.preference | rule <- locks.policy.rules, rule.mode == Locked]

-- | The handlers' switch-lock rule over the config a campaign member's 'autoAssignConfigInHours' returns.
switchLockedAt :: Int -> [CampaignControls] -> Bool
switchLockedAt h = maybe False (not . (.allowDriverToToggle)) . inHoursAutoAssignConfig (atHour h)

-- | A campaign with an auto-assign config that locks the switch, preferences all day.
aaCampaign :: Text -> Mg.ControlFeatureEnableIn -> CampaignControls
aaCampaign cjmId autoAssignIn = (controls Mg.AllDay autoAssignIn) {cjmId, autoAssign = Just (toJSON lockingConfig)}
  where
    lockingConfig = DFC.AutoAssignConfig {allowDriverToToggle = False, defaultOn = True, disableDriverAreaAndDistancePreference = False}
