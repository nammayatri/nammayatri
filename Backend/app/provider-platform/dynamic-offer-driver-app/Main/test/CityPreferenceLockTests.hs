{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | A city's preference rules: which drivers they cover (only those who joined after the city's row was created), how
-- they rank against a fleet's and a campaign's rules, why a fleet driver's cash ride is never the city's, what a new
-- driver starts with, and the message a blocked driver gets.
module CityPreferenceLockTests (tests) where

import Data.List (nub)
import Data.Maybe (isJust, isNothing)
import "time" Data.Time (UTCTime (..), fromGregorian)
import qualified "dynamic-offer-driver-app" Domain.Types.DriverPreferenceLock as DPL
import "dynamic-offer-driver-app" Domain.Types.DriverPreferencePolicy (DriverPreference (..), PreferencePolicy (..), PreferenceRule (..), PreferenceValue (..), RuleMode (..))
import "dynamic-offer-driver-app" Domain.Types.TranslationKeys (PreferenceLockMessage (..), preferenceLockMessageText)
import "mobility-core" Kernel.Types.Id (Id (..))
import "dynamic-offer-driver-app" SharedLogic.DriverPreferenceLocks
import "dynamic-offer-driver-app" SharedLogic.DriverPreferencePolicy (cityMarkSinceFor, cityPolicyErrors)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

-- | The n-th of January 2027, at midnight.
day :: Int -> UTCTime
day n = UTCTime (fromGregorian 2027 1 n) 0

rule :: DriverPreference -> RuleMode -> Maybe Bool -> PreferenceRule
rule p m v = PreferenceRule {preference = p, mode = m, value = ToggleValue <$> v, message = Nothing, showToDriver = False}

-- | A lock row of this owner type and priority, created on the given day.
lockRow :: DPL.LockerType -> Int -> Int -> [PreferenceRule] -> DPL.DriverPreferenceLock
lockRow lockerType priority created rules =
  DPL.DriverPreferenceLock
    { DPL.id = Id "row",
      DPL.lockerId = "owner",
      DPL.lockerType = lockerType,
      DPL.merchantId = Id "merchant",
      DPL.merchantOperatingCityId = Id "city",
      DPL.policy = PreferencePolicy {hidden = [], rules = rules},
      DPL.priority = priority,
      DPL.createdAt = day created,
      DPL.updatedAt = day created
    }

cityPolicyRow :: Int -> [PreferenceRule] -> DPL.DriverPreferenceLock
cityPolicyRow = lockRow DPL.City 0

-- | A city row that only hides preferences.
cityHidingRow :: Int -> [DriverPreference] -> DPL.DriverPreferenceLock
cityHidingRow created hiddenPreferences =
  (cityPolicyRow created []) {DPL.policy = PreferencePolicy {hidden = hiddenPreferences, rules = []}}

fleetRow :: [PreferenceRule] -> DPL.DriverPreferenceLock
fleetRow = lockRow DPL.Fleet 10 1

campaignRow :: [PreferenceRule] -> DPL.DriverPreferenceLock
campaignRow = lockRow DPL.Campaign 100 1

-- | The locks of a driver with no fleet and no campaign, in a city with this row (already filtered by who it covers).
locksOf :: Maybe DPL.DriverPreferenceLock -> DriverPreferenceLocks
locksOf mbCityRow =
  resolveLocks
    LockInputs {driverInfo = Nothing, association = Nothing, activeFleetLink = False, campaigns = noCampaignLocks, rows = mempty, cityRow = mbCityRow}

cashRideOff, cashRideOn, startOff, startOn :: PreferenceRule
cashRideOff = rule CashRide Locked (Just False)
cashRideOn = rule CashRide Locked (Just True)
startOff = rule CashRide DefaultOnJoin (Just False)
startOn = rule CashRide DefaultOnJoin (Just True)

tests :: TestTree
tests =
  testGroup
    "city preference rules"
    [ coveringTests,
      priorityTests,
      everyPreferenceTests,
      fleetTrapTests,
      cashRideTests,
      signUpTests,
      markingTests,
      messageTests,
      afterTheServedTiersMergeTests,
      unlabelledFleetLinkTests,
      reviewTests
    ]

-- | The preferences a city can lock as an on/off value: all of them except trip distance (the save checks refuse that).
-- Service tier is locked with its own values, see 'afterTheServedTiersMergeTests'.
lockablePreferences :: [DriverPreference]
lockablePreferences = [AirConditioned, Rental, InterCity, IntraCity, AreaPreference, CashRide]

everyPreferenceTests :: TestTree
everyPreferenceTests =
  testGroup
    "a city's rules for every preference it can lock"
    ( concat
        [ [ testCase (show p <> ": a city lock applies when nobody else has a rule") $
              lockedToggleIn (mergeLocksByPriority False [cityPolicyRow 1 [lockOff p]]) p @?= Just False,
            testCase (show p <> ": a fleet's lock beats the city's") $
              lockedToggleIn (mergeLocksByPriority False [cityPolicyRow 1 [lockOff p], fleetRow [rule p Locked (Just True)]]) p @?= Just True,
            testCase (show p <> ": a covered driver gets the city's lock") $
              lockedToggle (locksOf (cityRowCovering (Just (day 9)) (Just (cityPolicyRow 5 [lockOff p])))) p @?= Just False,
            testCase (show p <> ": a driver who joined before the row does not") $
              lockedToggle (locksOf (cityRowCovering (Just (day 2)) (Just (cityPolicyRow 5 [lockOff p])))) p @?= Nothing,
            testCase (show p <> ": the city is named as the one who decided") $
              (locksOf (Just (cityPolicyRow 1 [lockOff p]))).cityLocked @?= [p],
            testCase (show p <> ": a starting value is not a lock") $
              lockedToggle (locksOf (Just (cityPolicyRow 1 [rule p DefaultOnJoin (Just False)]))) p @?= Nothing
          ]
          | p <- lockablePreferences
        ]
        <> [ testCase "a campaign's lock beats the city's for each preference a campaign can set" $
               [lockedToggleIn (mergeLocksByPriority False [cityPolicyRow 1 [lockOff p], campaignRow [rule p Locked (Just True)]]) p | p <- lockablePreferences, p /= CashRide]
                 @?= [Just True | _ <- filter (/= CashRide) lockablePreferences],
             testCase "a city can hide area preference" $
               (mergeLocksByPriority False [cityHidingRow 1 [AreaPreference]]).hidden @?= [AreaPreference]
           ]
    )
  where
    lockOff p = rule p Locked (Just False)

coveringTests :: TestTree
coveringTests =
  testGroup
    "which drivers a city's rules cover"
    [ testCase "a driver who joined after the row was created is covered" $
        isJust (cityRowCovering (Just (day 10)) (Just (cityPolicyRow 5 []))) @?= True,
      testCase "a driver who joined at the moment the row was created is covered" $
        isJust (cityRowCovering (Just (day 5)) (Just (cityPolicyRow 5 []))) @?= True,
      testCase "a driver who was already there is not covered" $
        isJust (cityRowCovering (Just (day 2)) (Just (cityPolicyRow 5 []))) @?= False,
      testCase "a driver whose join time is unknown is not covered" $
        isJust (cityRowCovering Nothing (Just (cityPolicyRow 5 []))) @?= False,
      testCase "a city with no row covers nobody" $
        isJust (cityRowCovering (Just (day 10)) Nothing) @?= False
    ]

priorityTests :: TestTree
priorityTests =
  testGroup
    "campaign beats fleet beats city"
    [ testCase "a city's rule applies when nobody else has one" $
        lockedToggleIn (mergeLocksByPriority False [cityPolicyRow 1 [rule AirConditioned Locked (Just False)]]) AirConditioned @?= Just False,
      testCase "all three rank: campaign over fleet over city" $
        lockedToggleIn (mergeLocksByPriority False [city, fleet, campaign]) AirConditioned @?= Just False,
      testCase "without the campaign the fleet wins" $
        lockedToggleIn (mergeLocksByPriority False [city, fleet]) AirConditioned @?= Just True,
      testCase "without the fleet too the city applies" $
        lockedToggleIn (mergeLocksByPriority False [city]) AirConditioned @?= Just False,
      testCase "the order the rows are given in does not matter" $
        lockedToggleIn (mergeLocksByPriority False [campaign, fleet, city]) AirConditioned @?= Just False,
      testCase "a city's rule for one preference does not touch another" $
        lockedToggleIn (mergeLocksByPriority False [city]) Rental @?= Nothing
    ]
  where
    city = cityPolicyRow 1 [rule AirConditioned Locked (Just False)]
    fleet = fleetRow [rule AirConditioned Locked (Just True)]
    campaign = campaignRow [rule AirConditioned Locked (Just False)]

fleetTrapTests :: TestTree
fleetTrapTests =
  testGroup
    "a fleet driver's cash ride is never the city's"
    [ testCase "with no fleet, the city's cash ride lock applies" $
        lockedToggleIn (mergeLocksByPriority False [cityPolicyRow 1 [cashRideOff]]) CashRide @?= Just False,
      testCase "in a fleet, the city's cash ride rule is dropped" $
        lockedToggleIn (mergeLocksByPriority True [cityPolicyRow 1 [cashRideOff]]) CashRide @?= Nothing,
      testCase "in a fleet, the fleet's automatic cash ride lock is still there" $
        length [() | r <- (mergeLocksByPriority True [cityPolicyRow 1 [cashRideOff]]).rules, r.preference == CashRide, r.mode == Locked, isNothing r.value] @?= 1,
      testCase "in a fleet, the fleet's own cash ride rule wins over the city's" $
        lockedToggleIn (mergeLocksByPriority True [cityPolicyRow 1 [cashRideOff], fleetRow [cashRideOn]]) CashRide @?= Just True,
      testCase "in a fleet, the city's rules for other preferences still apply" $
        lockedToggleIn (mergeLocksByPriority True [cityPolicyRow 1 [rule AirConditioned Locked (Just False)]]) AirConditioned @?= Just False
    ]

cashRideTests :: TestTree
cashRideTests =
  testGroup
    "cash ride for a driver with no fleet"
    [ testCase "no city rule: the driver's own value is kept" $
        lockedCashRideFlag (locksOf Nothing) (Just True) @?= Just True,
      testCase "no city rule and no own value: nothing is forced" $
        lockedCashRideFlag (locksOf Nothing) Nothing @?= Nothing,
      testCase "a city lock off wins over the driver's own on" $
        lockedCashRideFlag (locksOf (Just (cityPolicyRow 1 [cashRideOff]))) (Just True) @?= Just False,
      testCase "a city lock off applies when the driver never chose" $
        lockedCashRideFlag (locksOf (Just (cityPolicyRow 1 [cashRideOff]))) Nothing @?= Just False,
      testCase "a city lock on wins over the driver's own off" $
        lockedCashRideFlag (locksOf (Just (cityPolicyRow 1 [cashRideOn]))) (Just False) @?= Just True,
      testCase "a starting-value rule is not a lock: the driver's own value stays" $
        lockedCashRideFlag (locksOf (Just (cityPolicyRow 1 [startOff]))) (Just True) @?= Just True,
      testCase "the city is named as the one who decided" $
        (locksOf (Just (cityPolicyRow 1 [cashRideOff]))).cityLocked @?= [CashRide],
      testCase "a driver who joined before the row is not locked" $
        lockedCashRideFlag (locksOf (cityRowCovering (Just (day 2)) (Just (cityPolicyRow 5 [cashRideOff])))) (Just True) @?= Just True,
      testCase "the locked value for a covered driver" $
        cityCashRideLockFor (Just (day 9)) (Just (cityPolicyRow 5 [cashRideOff])) @?= Just False,
      testCase "no locked value for a driver who joined before the row" $
        cityCashRideLockFor (Just (day 2)) (Just (cityPolicyRow 5 [cashRideOff])) @?= Nothing,
      testCase "a starting-value rule gives no locked value" $
        cityCashRideLockFor (Just (day 9)) (Just (cityPolicyRow 5 [startOff])) @?= Nothing
    ]

signUpTests :: TestTree
signUpTests =
  testGroup
    "what a new driver starts with"
    [ testCase "no city row: on, as before" $
        cashRideStartFrom (day 2) Nothing @?= True,
      testCase "a starting value of off" $
        cashRideStartFrom (day 2) (Just (cityPolicyRow 1 [startOff])) @?= False,
      testCase "a starting value of on" $
        cashRideStartFrom (day 2) (Just (cityPolicyRow 1 [startOn])) @?= True,
      testCase "a lock is not written at sign-up: on" $
        cashRideStartFrom (day 2) (Just (cityPolicyRow 1 [cashRideOff])) @?= True,
      testCase "a starting-value rule with no value: on" $
        cashRideStartFrom (day 2) (Just (cityPolicyRow 1 [rule CashRide DefaultOnJoin Nothing])) @?= True,
      testCase "a row created after the driver joined does not give them its starting value" $
        cashRideStartFrom (day 2) (Just (cityPolicyRow 5 [startOff])) @?= True,
      testCase "a starting value for another preference: on" $
        cashRideStartFrom (day 2) (Just (cityPolicyRow 1 [rule AirConditioned DefaultOnJoin (Just False)])) @?= True
    ]

markingTests :: TestTree
markingTests =
  testGroup
    "which saves need the drivers' stored summaries rebuilt"
    [ testCase "an empty policy has nothing applied when a driver is read" $
        appliesWhenRead (PreferencePolicy {hidden = [], rules = []}) @?= False,
      testCase "starting values only are written at sign-up, not applied when read" $
        appliesWhenRead (PreferencePolicy {hidden = [], rules = [startOff, rule Rental DefaultOnJoin (Just True)]}) @?= False,
      testCase "a lock is applied when a driver is read" $
        appliesWhenRead (PreferencePolicy {hidden = [], rules = [cashRideOff]}) @?= True,
      testCase "a hidden preference is applied when a driver is read" $
        appliesWhenRead (PreferencePolicy {hidden = [AreaPreference], rules = []}) @?= True,
      testCase "one lock among starting values is enough" $
        appliesWhenRead (PreferencePolicy {hidden = [], rules = [startOff, cashRideOn]}) @?= True
    ]

messageTests :: TestTree
messageTests =
  testGroup
    "the message a blocked driver gets"
    [ testCase "a city lock says the city manages the setting" $
        preferenceLockMessageText ManagedByCity @?= "Your city manages this setting",
      testCase "the fleet and campaign messages are kept" $
        (preferenceLockMessageText ManagedByFleet, preferenceLockMessageText ManagedByCampaign) @?= ("Your fleet manages this setting", "Your campaign manages this setting"),
      testCase "the three messages are different" $
        length (nub (map preferenceLockMessageText [ManagedByFleet, ManagedByCampaign, ManagedByCity])) @?= 3
    ]

servedTiersRule :: PreferenceRule
servedTiersRule =
  PreferenceRule
    { preference = ServiceTier,
      mode = Locked,
      value = Just ServedTiers {allOn = Just True, allAutoAssign = False, perTier = []},
      message = Nothing,
      showToDriver = False
    }

-- | The cases the campaign tier lock (ServedTiers) and CodeRabbit's review of the city lock raised.
afterTheServedTiersMergeTests :: TestTree
afterTheServedTiersMergeTests =
  testGroup
    "a city next to the campaign tier lock, and its edge cases"
    [ testCase "a city's service tier rule is kept, and is the city's" $ do
        let locks = locksOf (Just (cityPolicyRow 1 [servedTiersRule]))
        map (.preference) locks.policy.rules @?= [ServiceTier]
        locks.cityLocked @?= [ServiceTier],
      testCase "a newer city row does not beat an older campaign whose priority is also 0" $
        lockedToggleIn (mergeLocksByPriority False [cityPolicyRow 2 [rule Rental Locked (Just True)], lockRow DPL.Campaign 0 1 [rule Rental Locked (Just False)]]) Rental
          @?= Just False,
      testCase "nor does an older city row beat a newer campaign with priority 0" $
        lockedToggleIn (mergeLocksByPriority False [cityPolicyRow 1 [rule Rental Locked (Just True)], lockRow DPL.Campaign 0 2 [rule Rental Locked (Just False)]]) Rental
          @?= Just False,
      testCase "a fleet's priority is still above a city's" $
        lockedToggleIn (mergeLocksByPriority False [cityPolicyRow 2 [rule Rental Locked (Just True)], fleetRow [rule Rental Locked (Just False)]]) Rental
          @?= Just False,
      testCase "a preference only the city hides is the city's, for the blocked message" $
        (locksOf (Just (cityHidingRow 1 [AreaPreference]))).cityLocked @?= [AreaPreference],
      testCase "a direct tier check looks up a driver's locks when a city row covers them" $
        cityMayLock (day 2) (Just (cityPolicyRow 1 [servedTiersRule])) @?= True,
      testCase "...not when the row was created after they joined" $
        cityMayLock (day 2) (Just (cityPolicyRow 5 [servedTiersRule])) @?= False,
      testCase "...not when the city has no row" $
        cityMayLock (day 2) Nothing @?= False,
      testCase "...not for starting values only, which are not applied when read" $
        cityMayLock (day 2) (Just (cityPolicyRow 1 [startOff])) @?= False,
      testCase "...but a hidden preference is applied when read" $
        cityMayLock (day 2) (Just (cityHidingRow 1 [AreaPreference])) @?= True,
      testCase "a brand-new city row with a lock marks the drivers who joined from its creation" $
        cityMarkSinceFor DPL.City (day 9) Nothing (Just (PreferencePolicy {hidden = [], rules = [cashRideOff]})) @?= Just (day 9),
      testCase "a brand-new city row with starting values only marks nobody" $
        cityMarkSinceFor DPL.City (day 9) Nothing (Just (PreferencePolicy {hidden = [], rules = [startOff]})) @?= Nothing,
      testCase "an existing city row marks from its first creation, not from this save" $
        cityMarkSinceFor DPL.City (day 9) (Just (cityPolicyRow 3 [cashRideOff])) (Just (PreferencePolicy {hidden = [], rules = [cashRideOn]})) @?= Just (day 3),
      testCase "emptying a city's lock marks the drivers it covered" $
        cityMarkSinceFor DPL.City (day 9) (Just (cityPolicyRow 3 [cashRideOff])) (Just (PreferencePolicy {hidden = [], rules = []})) @?= Just (day 3),
      testCase "a fleet's save is not a city mark" $
        cityMarkSinceFor DPL.Fleet (day 9) Nothing (Just (PreferencePolicy {hidden = [], rules = [cashRideOff]})) @?= Nothing
    ]

-- | The locks of a driver who has an active fleet link but is not labelled a fleet driver yet (the label is set a moment
-- after the link is made).
locksWithUnlabelledLink :: Maybe DPL.DriverPreferenceLock -> DriverPreferenceLocks
locksWithUnlabelledLink mbCityRow =
  resolveLocks
    LockInputs {driverInfo = Nothing, association = Nothing, activeFleetLink = True, campaigns = noCampaignLocks, rows = mempty, cityRow = mbCityRow}

unlabelledFleetLinkTests :: TestTree
unlabelledFleetLinkTests =
  testGroup
    "a driver with an active fleet link whose label is not set yet"
    [ testCase "the city's cash ride lock is not applied: the fleet's cash ride is" $
        lockedCashRideFlag (locksWithUnlabelledLink (Just (cityPolicyRow 1 [cashRideOff]))) (Just True) @?= Just True,
      testCase "the city's cash ride rule is not in their locks" $
        map (.preference) (locksWithUnlabelledLink (Just (cityPolicyRow 1 [cashRideOff]))).policy.rules @?= [],
      testCase "nor is it the city's, for the blocked message" $
        (locksWithUnlabelledLink (Just (cityPolicyRow 1 [cashRideOff]))).cityLocked @?= [],
      testCase "the city's other rules still apply to them" $
        (locksWithUnlabelledLink (Just (cityPolicyRow 1 [cashRideOff, rule Rental Locked (Just False)]))).cityLocked @?= [Rental],
      testCase "without a link the same city lock applies" $
        lockedCashRideFlag (locksOf (Just (cityPolicyRow 1 [cashRideOff]))) (Just True) @?= Just False
    ]

-- | The senior review of the city lock: a city's locks only, a lock before a starting value, no AC-on lock, and marking only
-- when the locks change.
reviewTests :: TestTree
reviewTests =
  testGroup
    "review: a city's rules are locks only where locks are resolved"
    [ testCase "a city's starting values are left out of its locks" $
        fmap (.policy.rules) (cityLocksCovering (Just (day 2)) (Just (cityPolicyRow 1 [startOff, cashRideOn, rule Rental DefaultOnJoin (Just False)])))
          @?= Just [cashRideOn],
      testCase "a row with starting values only has nothing to lock" $
        isNothing (cityLocksCovering (Just (day 2)) (Just (cityPolicyRow 1 [startOff, rule Rental DefaultOnJoin (Just False)]))) @?= True,
      testCase "a hidden preference is kept" $
        fmap (.policy.hidden) (cityLocksCovering (Just (day 2)) (Just (cityHidingRow 1 [AreaPreference]))) @?= Just [AreaPreference],
      testCase "the row still only covers drivers who joined after it was created" $
        isNothing (cityLocksCovering (Just (day 2)) (Just (cityPolicyRow 5 [cashRideOn]))) @?= True,
      testCase "a fleet's starting value does not hide the city's lock for the same preference" $
        lockedToggleIn (mergeLocksByPriority False [cityPolicyRow 1 [rule Rental Locked (Just False)], fleetRow [rule Rental DefaultOnJoin (Just True)]]) Rental
          @?= Just False,
      testCase "a campaign's starting value does not hide the fleet's lock either" $
        lockedToggleIn (mergeLocksByPriority False [fleetRow [rule Rental Locked (Just False)], campaignRow [rule Rental DefaultOnJoin (Just True)]]) Rental
          @?= Just False,
      testCase "between two locks the fleet's still beats the city's" $
        lockedToggleIn (mergeLocksByPriority False [cityPolicyRow 1 [rule Rental Locked (Just False)], fleetRow [rule Rental Locked (Just True)]]) Rental
          @?= Just True,
      testCase "a city can't lock AC on" $
        length (cityPolicyErrors (PreferencePolicy {hidden = [], rules = [rule AirConditioned Locked (Just True)]})) @?= 1,
      testCase "a city can lock AC off" $
        cityPolicyErrors (PreferencePolicy {hidden = [], rules = [rule AirConditioned Locked (Just False)]}) @?= [],
      testCase "a city can start drivers with AC on" $
        cityPolicyErrors (PreferencePolicy {hidden = [], rules = [rule AirConditioned DefaultOnJoin (Just True)]}) @?= [],
      testCase "a city can lock another preference on" $
        cityPolicyErrors (PreferencePolicy {hidden = [], rules = [rule Rental Locked (Just True)]}) @?= [],
      testCase "saving the same locks again marks nobody" $
        cityMarkSinceFor DPL.City (day 9) (Just (cityPolicyRow 3 [cashRideOff])) (Just (PreferencePolicy {hidden = [], rules = [cashRideOff]})) @?= Nothing,
      testCase "changing a starting value marks nobody" $
        cityMarkSinceFor DPL.City (day 9) (Just (cityPolicyRow 3 [cashRideOff, startOn])) (Just (PreferencePolicy {hidden = [], rules = [cashRideOff, startOff]})) @?= Nothing,
      testCase "changing a hidden preference marks nobody: dispatch does not use it" $
        cityMarkSinceFor DPL.City (day 9) (Just (cityHidingRow 3 [AreaPreference])) (Just (PreferencePolicy {hidden = [], rules = []})) @?= Nothing,
      testCase "changing a lock's value marks the drivers" $
        cityMarkSinceFor DPL.City (day 9) (Just (cityPolicyRow 3 [cashRideOff])) (Just (PreferencePolicy {hidden = [], rules = [cashRideOn]})) @?= Just (day 3),
      testCase "adding a lock marks the drivers" $
        cityMarkSinceFor DPL.City (day 9) (Just (cityPolicyRow 3 [cashRideOff])) (Just (PreferencePolicy {hidden = [], rules = [cashRideOff, rule Rental Locked (Just False)]})) @?= Just (day 3)
    ]
