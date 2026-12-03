{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

module DriverPreferencePolicyTests (tests) where

import Data.Aeson (Value, decode, encode, object, (.=))
import Data.Maybe (isJust, isNothing)
import qualified "dynamic-offer-driver-app" Domain.Types.DriverInformation as DI
import "dynamic-offer-driver-app" Domain.Types.DriverPreferencePolicy
import qualified "dynamic-offer-driver-app" Domain.Types.FleetConfig as DFC
import qualified "beckn-spec" Domain.Types.ServiceTierType as STT
import qualified "dynamic-offer-driver-app" Domain.Types.Vehicle as DV
import qualified "beckn-spec" Domain.Types.VehicleCategory as DVC
import qualified "dynamic-offer-driver-app" Domain.Types.VehicleServiceTier as DVST
import Fixtures (driverInformation, vehicle, vehicleServiceTier)
import qualified "yudhishthira" Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified "yudhishthira" Lib.Yudhishthira.Types as LYT
import qualified "dynamic-offer-driver-app" SharedLogic.DriverPreferencePolicy as DPP
import qualified "dynamic-offer-driver-app" SharedLogic.FleetDriverSettings as FDS
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

lockRule, onJoin :: DriverPreference -> Maybe PreferenceValue -> PreferenceRule
lockRule preference value = PreferenceRule {preference, mode = Locked, value}
onJoin preference value = PreferenceRule {preference, mode = DefaultOnJoin, value}

on, off :: Maybe PreferenceValue
on = Just (ToggleValue True)
off = Just (ToggleValue False)

policy :: [DriverPreference] -> [PreferenceRule] -> PreferencePolicy
policy hidden rules = PreferencePolicy {hidden, rules}

-- | A driver in a fleet with this stored policy.
inFleet :: PreferencePolicy -> DPP.DriverFleetContext
inFleet stored = DPP.noDriverFleetContext {DPP.fleetPolicy = Just (DPP.withImplicitRules (Just stored))}

-- | A campaign member, with the campaign's active perk, in a fleet that locks AC off and intracity on.
inCampaign :: Maybe PreferencePolicy -> DPP.DriverFleetContext
inCampaign perk = (inFleet (policy [] [lockRule AirConditioned off, lockRule IntraCity on])) {DPP.campaignMember = True, DPP.campaignPolicy = perk}

state :: DPP.DriverSnapshot
state = DPP.DriverSnapshot {driverInfo = Just driverInformation, vehicle = Just vehicle, driverTiers = [], driverTags = [], cashRide = True}

violation :: DPP.DriverFleetContext -> DPP.PreferenceChange -> DPP.DriverSnapshot -> Maybe DriverPreference
violation context change snapshot = DPP.checkPreferenceChange context snapshot change

toggle :: DriverPreference -> Bool -> DPP.PreferenceChange
toggle preference v = DPP.noChange {DPP.toggles = [(preference, Just v)]}

-- | Sedan on the driver's AutoAssign tag, selected with auto-accept.
protectedState :: DPP.DriverSnapshot
protectedState =
  state
    { DPP.vehicle = Just vehicle {DV.selectedServiceTiers = [STT.SEDAN], DV.selectedAutoAcceptTiers = Just [STT.SEDAN]},
      DPP.driverTiers = [(vehicleServiceTier, False)],
      DPP.driverTags = [Yudhishthira.mkTagNameValueExpiryAt (LYT.TagName "AutoAssign") (LYT.ArrayValue ["SEDAN"]) Nothing]
    }

tierChange :: Bool -> Maybe Bool -> DPP.PreferenceChange
tierChange isSelected autoAccept = DPP.noChange {DPP.tierChanges = [DPP.TierChange {tier = STT.SEDAN, isSelected, autoAccept}]}

switches :: Bool -> Bool -> Bool -> DI.DriverInformation
switches rental interCity intraCity = driverInformation {DI.canSwitchToRental = rental, DI.canSwitchToInterCity = interCity, DI.canSwitchToIntraCity = intraCity}

carTier :: DVST.VehicleServiceTier
carTier = vehicleServiceTier {DVST.vehicleCategory = Just DVC.CAR, DVST.isIntercityEnabled = Just True, DVST.isRentalsEnabled = Just True}

autoAssignConfig :: Bool -> Bool -> DFC.AutoAssignConfig
autoAssignConfig defaultOn ignorePreferences = DFC.AutoAssignConfig {defaultOn, allowDriverToToggle = True, disableDriverAreaAndDistancePreference = ignorePreferences}

tests :: TestTree
tests =
  testGroup
    "DriverPreferencePolicy"
    [ testGroup
        "registry"
        [ testCase "each preference's lock, hide, ownership and value kind" $ do
            map (\p -> ((DPP.specFor p).lockable, (DPP.specFor p).hideable, (DPP.specFor p).fleetOwned)) [minBound .. maxBound]
              @?= [ (True, False, False), -- ServiceTier
                    (True, False, False), -- AirConditioned
                    (True, False, False), -- IntraCity
                    (True, False, False), -- InterCity
                    (True, False, False), -- Rental
                    (False, False, False), -- TripDistance
                    (False, True, False), -- AreaPreference
                    (True, False, True) -- CashRide
                  ]
            (DPP.specFor ServiceTier).valueKind @?= DPP.AutoAssignTiersKind
            [p | p <- [minBound .. maxBound], (DPP.specFor p).valueKind == DPP.ToggleKind] @?= filter (/= ServiceTier) [minBound .. maxBound],
          testCase "apply steps: AC first, one trip-type step for all three, none for tags-only preferences" $ do
            map (\p -> (DPP.specFor p).applyStep) [minBound .. maxBound]
              @?= [Just DPP.ServiceTierStep, Just DPP.AirConditionedStep, Just DPP.TripTypesStep, Just DPP.TripTypesStep, Just DPP.TripTypesStep, Nothing, Nothing, Just DPP.CashRideStep]
            minimum [DPP.AirConditionedStep, DPP.ServiceTierStep, DPP.TripTypesStep, DPP.CashRideStep] @?= DPP.AirConditionedStep
        ],
      testGroup
        "policy save (1)"
        [ testCase "a valid policy passes" $
            DPP.policyError (policy [AreaPreference] [lockRule ServiceTier (Just AutoAssignTiers), lockRule IntraCity Nothing, onJoin TripDistance off, onJoin CashRide Nothing]) @?= Nothing,
          testCase "duplicates are rejected" $ isJust (DPP.policyError (policy [] [lockRule AirConditioned on, onJoin AirConditioned off])) @?= True,
          testCase "only AreaPreference can be hidden" $ isJust (DPP.policyError (policy [AirConditioned] [])) @?= True,
          testCase "TripDistance and AreaPreference can't be locked" $ do
            isJust (DPP.policyError (policy [] [lockRule TripDistance off])) @?= True
            isJust (DPP.policyError (policy [] [lockRule AreaPreference off])) @?= True,
          testCase "the value kind must match the preference" $ do
            isJust (DPP.policyError (policy [] [lockRule ServiceTier on])) @?= True
            isJust (DPP.policyError (policy [] [lockRule IntraCity (Just AutoAssignTiers)])) @?= True,
          testCase "DefaultOnJoin needs a value, except CashRide" $ do
            isJust (DPP.policyError (policy [] [onJoin IntraCity Nothing])) @?= True
            DPP.policyError (policy [] [onJoin CashRide Nothing]) @?= Nothing,
          testCase "the GET's policy sent back unchanged is not a change" $
            DPP.withImplicitRules (Just (policy [] [lockRule IntraCity on, lockRule CashRide Nothing])) @?= DPP.withImplicitRules (Just (policy [] [lockRule IntraCity on])),
          testCase "requests decode strictly: mode required, unknown entries fail" $ do
            decode "{\"rules\":[{\"preference\":\"IntraCity\",\"value\":null}]}" @?= (Nothing :: Maybe PreferencePolicy)
            decode "{\"rules\":[{\"preference\":\"PetMode\",\"mode\":\"Locked\"}]}" @?= (Nothing :: Maybe PreferencePolicy)
            decode "{\"rules\":[{\"preference\":\"IntraCity\",\"mode\":\"Locked\"}]}" @?= Just (policy [] [lockRule IntraCity Nothing]),
          testCase "the stored column skips entries this build can't read" $
            DPP.withImplicitRules (decodeStoredPolicy storedWithUnknown) @?= DPP.withImplicitRules (Just (policy [AreaPreference] [lockRule AirConditioned on])),
          testCase "the JSON shape is stable" $
            decode (encode (lockRule ServiceTier (Just AutoAssignTiers))) @?= Just (object ["preference" .= ("ServiceTier" :: String), "mode" .= ("Locked" :: String), "value" .= object ["tag" .= ("AutoAssignTiers" :: String)]])
        ],
      testGroup
        "implicit cash ride lock (2)"
        [ testCase "a fleet without a CashRide rule locks it frozen" $
            DPP.withImplicitRules Nothing @?= policy [] [lockRule CashRide Nothing],
          testCase "an explicit CashRide rule replaces it" $
            DPP.withImplicitRules (Just (policy [] [onJoin CashRide Nothing])) @?= policy [] [onJoin CashRide Nothing]
        ],
      testGroup
        "who governs (3)"
        [ testCase "a campaign member's fleet governs only CashRide" $ do
            let context = (inFleet (policy [] [lockRule AirConditioned on])) {DPP.campaignMember = True}
            isNothing (DPP.lockFor AirConditioned context) @?= True
            isJust (DPP.lockFor CashRide context) @?= True
            DPP.rulesInCharge context [lockRule AirConditioned on, lockRule CashRide off] @?= [lockRule CashRide off],
          testCase "no fleet: nothing is locked" $
            violation DPP.noDriverFleetContext (toggle CashRide False) state @?= Nothing
        ],
      testGroup
        "campaign policy"
        [ testCase "a campaign perk only locks, and never cash ride" $ do
            DPP.campaignPolicyError (policy [AreaPreference] [lockRule AirConditioned on, lockRule ServiceTier (Just AutoAssignTiers)]) @?= Nothing
            isJust (DPP.campaignPolicyError (policy [] [onJoin AirConditioned on])) @?= True
            isJust (DPP.campaignPolicyError (policy [] [lockRule CashRide off])) @?= True
            isJust (DPP.campaignPolicyError (policy [] [lockRule TripDistance on])) @?= True
            isJust (DPP.campaignPolicyError (policy [] [])) @?= True,
          testCase "the campaign wins over the fleet, never merged; cash ride stays the fleet's" $ do
            let context = inCampaign (Just (policy [AreaPreference] [lockRule AirConditioned on]))
            DPP.lockFor AirConditioned context @?= Just (lockRule AirConditioned on)
            DPP.lockFor IntraCity context @?= Nothing
            DPP.lockFor CashRide context @?= Just (lockRule CashRide Nothing)
            DPP.isHidden AreaPreference context @?= True
            violation context (toggle AirConditioned False) state @?= Just AirConditioned
            (FDS.resolveFleetDefaults FDS.Resync context).rules @?= [lockRule CashRide Nothing, lockRule AirConditioned on],
          testCase "perk not active (outside its window): no campaign lock, and no fleet lock but cash ride" $ do
            let context = inCampaign Nothing
            violation context (toggle AirConditioned False) state @?= Nothing
            violation context (toggle CashRide False) state @?= Just CashRide
        ],
      testGroup
        "driver change check (4)"
        [ testCase "nothing sent touches nothing" $ DPP.touchedPreferences DPP.noChange {DPP.tagWrite = Just "Other"} @?= [],
          testCase "a hidden preference rejects any write" $
            violation (inFleet (policy [AreaPreference] [])) (toggle AreaPreference False) state @?= Just AreaPreference,
          testCase "Locked with a value: only a change toward it" $ do
            let context = inFleet (policy [] [lockRule IntraCity on])
            violation context (toggle IntraCity False) state {DPP.driverInfo = Just (switches False False True)} @?= Just IntraCity
            violation context (toggle IntraCity True) state {DPP.driverInfo = Just (switches False False False)} @?= Nothing,
          testCase "Locked without a value: no change, the same value passes" $ do
            let context = inFleet (policy [] [lockRule Rental Nothing])
            violation context (toggle Rental True) state {DPP.driverInfo = Just (switches False False True)} @?= Just Rental
            violation context (toggle Rental False) state {DPP.driverInfo = Just (switches False False True)} @?= Nothing,
          testCase "service-tier update: a sent switch is judged on the value it would write" $ do
            let context = inFleet (policy [] [lockRule IntraCity Nothing])
                autoTier = vehicleServiceTier {DVST.vehicleCategory = Just DVC.AUTO_CATEGORY}
                tierUpdate info tiers rental interCity intraCity = (DPP.noChange {DPP.toggles = DPP.tripTypeToggles info tiers rental interCity intraCity}, state {DPP.driverInfo = Just info, DPP.driverTiers = tiers})
                judge = uncurry (violation context)
            -- An auto's intracity is forced on, so sending false changes nothing.
            judge (tierUpdate (switches False False True) [(autoTier, False)] Nothing Nothing (Just False)) @?= Nothing
            judge (tierUpdate (switches False True True) [(carTier, False)] Nothing Nothing (Just False)) @?= Just IntraCity
            -- A car turning intercity and rental off forces intracity on: judged though intracity wasn't sent.
            judge (tierUpdate (switches True True False) [(carTier, False)] (Just False) (Just False) Nothing) @?= Just IntraCity
            DPP.tripTypeToggles (switches True True False) [(carTier, False)] Nothing Nothing Nothing @?= []
            -- The legacy profile update judges the value as sent.
            violation context (toggle IntraCity False) state {DPP.driverInfo = Just (switches False False True), DPP.driverTiers = [(autoTier, False)]} @?= Just IntraCity,
          testCase "trip types are judged only on the switches sent" $
            violation (inFleet (policy [] [lockRule IntraCity Nothing])) (toggle InterCity True) state @?= Nothing,
          testCase "AC: off is allowed while AC-restricted; no vehicle passes" $ do
            let context = inFleet (policy [] [lockRule AirConditioned on])
                acOn = state {DPP.vehicle = Just vehicle {DV.airConditioned = Just True}}
            violation context (toggle AirConditioned False) acOn @?= Just AirConditioned
            violation context (toggle AirConditioned False) acOn {DPP.driverInfo = Just driverInformation {DI.acUsageRestrictionType = DI.ToggleNotAllowed}} @?= Nothing
            violation context (toggle AirConditioned False) state {DPP.vehicle = Nothing} @?= Nothing,
          testCase "AC on is never forced on a driver the platform restricts" $ do
            let acTier threshold = vehicleServiceTier {DVST.airConditionedThreshold = Just threshold, DVST.allowedVehicleVariant = [vehicle.variant]}
                scored score = driverInformation {DI.airConditionScore = Just score}
            DPP.acOnRestricted driverInformation vehicle [] @?= False
            DPP.acOnRestricted driverInformation {DI.acUsageRestrictionType = DI.ToggleNotAllowed} vehicle [] @?= True
            DPP.acOnRestricted (scored 3) vehicle [acTier 2] @?= True
            DPP.acOnRestricted (scored 1) vehicle [acTier 2] @?= False
            DPP.acOnRestricted (scored 3) vehicle [(acTier 2) {DVST.allowedVehicleVariant = []}] @?= False,
          testCase "CashRide is checked against the effective value" $ do
            let context = inFleet (policy [] [])
            violation context (toggle CashRide False) state @?= Just CashRide
            violation context (toggle CashRide False) state {DPP.cashRide = False} @?= Nothing,
          testCase "AutoAssignTiers: a protected tier can't be deselected or lose auto-accept" $ do
            let context = inFleet (policy [] [lockRule ServiceTier (Just AutoAssignTiers)])
            violation context (tierChange False Nothing) protectedState @?= Just ServiceTier
            violation context (tierChange True (Just False)) protectedState @?= Just ServiceTier
            violation context (tierChange True (Just True)) protectedState @?= Nothing,
          testCase "ServiceTier frozen: no change to a protected tier" $ do
            let context = inFleet (policy [] [lockRule ServiceTier Nothing])
                notSelected = protectedState {DPP.vehicle = Just vehicle}
            violation context (tierChange True Nothing) notSelected @?= Just ServiceTier
            violation context (tierChange False Nothing) notSelected @?= Nothing,
          testCase "a usage-restricted tier is not protected" $
            violation (inFleet (policy [] [lockRule ServiceTier (Just AutoAssignTiers)])) (tierChange False Nothing) protectedState {DPP.driverTiers = [(vehicleServiceTier, True)]} @?= Nothing,
          testCase "legacy tier rebuild and AutoAssign tag writes are rejected under a ServiceTier lock" $ do
            let context = inFleet (policy [] [lockRule ServiceTier (Just AutoAssignTiers)])
            violation context DPP.noChange {DPP.legacyTierRebuild = True} protectedState @?= Just ServiceTier
            violation context DPP.noChange {DPP.legacyTierRebuild = True} state @?= Nothing
            violation context DPP.noChange {DPP.tagWrite = Just "AutoAssign"} state @?= Just ServiceTier
        ],
      testGroup
        "GET controls (6)"
        [ testCase "one entry per preference; lockedTiers only on ServiceTier" $ do
            let controls = DPP.preferenceControls (inFleet (policy [AreaPreference] [lockRule ServiceTier (Just AutoAssignTiers)])) protectedState.driverTags protectedState.driverTiers
            map (.preference) controls @?= [minBound .. maxBound]
            [(c.preference, c.locked, c.hidden, c.lockedValue, c.lockedTiers) | c <- controls, c.locked || c.hidden || isJust c.lockedTiers]
              @?= [ (ServiceTier, True, False, Just AutoAssignTiers, Just [STT.SEDAN]),
                    (AreaPreference, False, True, Nothing, Nothing),
                    (CashRide, True, False, Nothing, Nothing)
                  ]
        ],
      testGroup
        "apply trip types (7)"
        [ testCase "a valued switch is written as the service-tier update would" $
            DPP.tripTypeSwitches [lockRule InterCity on] (switches False False True) [(carTier, False)] @?= Just (False, True, True),
          testCase "a frozen switch keeps its stored value" $
            DPP.tripTypeSwitches [lockRule InterCity on, lockRule IntraCity Nothing] (switches False False True) [(carTier, False)] @?= Just (False, True, True),
          testCase "all three off is never written" $
            DPP.tripTypeSwitches [lockRule IntraCity off, lockRule Rental Nothing] (switches False False True) [(carTier, False)] @?= Nothing,
          testCase "nothing moves: no write" $
            DPP.tripTypeSwitches [lockRule IntraCity on] (switches False False True) [(carTier, False)] @?= Nothing
        ],
      testGroup
        "fleet triggers (8)"
        [ testCase "Join applies DefaultOnJoin and Locked values; Resync only Locked" $ do
            let context = inFleet (policy [] [onJoin AirConditioned on, lockRule IntraCity off])
            (FDS.resolveFleetDefaults FDS.Join context).rules @?= [onJoin AirConditioned on, lockRule IntraCity off, lockRule CashRide Nothing]
            (FDS.resolveFleetDefaults FDS.Resync context).rules @?= [lockRule IntraCity off, lockRule CashRide Nothing],
          testCase "auto-assign: the policy value, else the config's defaultOn" $ do
            let withConfig stored = (inFleet stored) {DPP.autoAssignConfig = Just (autoAssignConfig True False)}
            (FDS.resolveFleetDefaults FDS.Join (withConfig (policy [] []))).installAutoAssign @?= True
            (FDS.resolveFleetDefaults FDS.Join (inFleet (policy [] [onJoin ServiceTier (Just AutoAssignTiers)]))).installAutoAssign @?= True
            (FDS.resolveFleetDefaults FDS.Resync (inFleet (policy [] [onJoin ServiceTier (Just AutoAssignTiers)]))).installAutoAssign @?= False,
          testCase "the fleet's switch forces auto-assign, but not over a campaign" $ do
            (FDS.resolveFleetDefaults FDS.AutoAssignOn (inFleet (policy [] []))).installAutoAssign @?= True
            (FDS.resolveFleetDefaults FDS.AutoAssignOn (inFleet (policy [] [])) {DPP.campaignMember = True}).installAutoAssign @?= False,
          testCase "area and trip distance: the rule's value, else off when the config ignores them" $ do
            let context = (inFleet (policy [] [onJoin AreaPreference on])) {DPP.autoAssignConfig = Just (autoAssignConfig False True)}
                defaults = FDS.resolveFleetDefaults FDS.Join context
            (defaults.areaPreferenceEnabled, defaults.tripDistanceEnabled) @?= (Just True, Just False)
            (FDS.resolveFleetDefaults FDS.Join (inFleet (policy [] []))).areaPreferenceEnabled @?= Nothing
        ]
    ]
  where
    storedWithUnknown :: Value
    storedWithUnknown =
      object
        [ "hidden" .= ["AreaPreference" :: String, "PetMode"],
          "rules" .= [object ["preference" .= ("AirConditioned" :: String), "mode" .= ("Locked" :: String), "value" .= object ["tag" .= ("ToggleValue" :: String), "contents" .= True]], object ["preference" .= ("PetMode" :: String), "mode" .= ("Locked" :: String)]]
        ]
