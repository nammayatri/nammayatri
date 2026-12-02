-- | A fleet's auto-assign and preference settings, applied to one of its drivers in a single place: when a vehicle is
-- assigned to the driver, and when a driver who already has a vehicle becomes active in the fleet.
--
-- Only the tiers that driver's vehicle serves get auto-assign, and nothing is removed when the driver leaves the fleet.
module SharedLogic.FleetDriverSettings
  ( autoAssignTagName,
    vehicleAutoAcceptTiers,
    autoAssignedTiers,
    FleetTrigger (..),
    FleetDefaults (..),
    resolveFleetDefaults,
    applyFleetPolicy,
    applyFleetSettings,
    applyFleetSettingsToDriver,
    removeAutoAssign,
    clearAllAutoAssign,
    reconcileAutoAssignAfterMgSync,
    onCampaignMembershipCleared,
  )
where

import Control.Applicative ((<|>))
import qualified Dashboard.Common as Fields
import qualified Data.Aeson as A
import qualified Data.List as DL
import qualified Data.Vector as V
import Domain.Types.Common (ServiceTierType)
import qualified Domain.Types.DriverPreferencePolicy as DDPP
import qualified Domain.Types.FleetConfig as DFC
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import Domain.Types.Person (Person)
import qualified Domain.Types.Vehicle as DV
import qualified Domain.Types.VehicleServiceTier as DVST
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.Common as IJCommon
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.DriverPool.AreaPreference as AreaPref
import SharedLogic.DriverPreferencePolicy (autoAssignTagName, setTag)
import qualified SharedLogic.DriverPreferencePolicy as DPP
import qualified SharedLogic.VehicleServiceTier as SVST
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Vehicle as QVehicle
import Tools.Error
import qualified Tools.Fields as Fields

-- | The city's auto-accept tiers this vehicle serves.
vehicleAutoAcceptTiers :: [DVST.VehicleServiceTier] -> DV.Vehicle -> [ServiceTierType]
vehicleAutoAcceptTiers cityTiers vehicle =
  [ tier.serviceTierType
    | tier <- cityTiers,
      maybe False (.enabled) tier.autoAcceptanceConfig,
      tier.serviceTierType `elem` vehicle.selectedServiceTiers
  ]

-- | Tiers on the driver's AutoAssign tag.
autoAssignedTiers :: [LYT.TagNameValueExpiry] -> [Text]
autoAssignedTiers tags = case Yudhishthira.accessTagKey (LYT.TagName autoAssignTagName) (Yudhishthira.convertTags tags) of
  Just (A.String value) -> [value]
  Just (A.Array values) -> [value | A.String value <- V.toList values]
  _ -> []

type SettingsFlow m r = (DPP.ContextFlow m r, DPP.ApplyFlow m r)

-- | What triggered an apply. Only a Join applies DefaultOnJoin values, so a default never overwrites a later choice.
-- AutoAssignOn: the fleet's per-driver switch. Resync: a campaign membership changed, so auto-assign is cleared and
-- rebuilt; Restore does so only when the fleet has auto-assign to give back. PolicyRun: the policy job for one save.
data FleetTrigger = Join | AutoAssignOn | Resync | Restore | PolicyRun {fleetOwnerId :: Text, generation :: Integer}
  deriving (Eq, Show)

data FleetDefaults = FleetDefaults
  { installAutoAssign :: Bool,
    areaPreferenceEnabled :: Maybe Bool,
    tripDistanceEnabled :: Maybe Bool,
    rules :: [DDPP.PreferenceRule]
  }
  deriving (Eq, Show)

-- | Per preference: the fleet policy's value, else main's auto-assign config, else unchanged (Nothing). The policy job
-- applies only the saved Locked values, not that config.
resolveFleetDefaults :: FleetTrigger -> DPP.DriverFleetContext -> FleetDefaults
resolveFleetDefaults trigger context =
  FleetDefaults
    { installAutoAssign = forced || maybe configDefaultOn (== DDPP.AutoAssignTiers) (valueOf DDPP.ServiceTier),
      -- The policy's own AreaPreference value is written by its apply step ('DPP.applyRules', run last).
      areaPreferenceEnabled = configIgnores,
      tripDistanceEnabled = DPP.toggleValue DDPP.TripDistance rules <|> configIgnores,
      rules
    }
  where
    rules = [rule | rule <- context.fleetRules, rule.mode == DDPP.Locked || trigger == Join]
    valueOf preference = find ((== preference) . (.preference)) rules >>= (.value)
    -- A campaign member's auto-assign belongs to the campaign, so the fleet's switch doesn't force it.
    forced = trigger == AutoAssignOn && not context.campaignMember
    policyRun = case trigger of PolicyRun {} -> True; _ -> False
    configDefaultOn = not policyRun && maybe False (.defaultOn) context.autoAssignConfig
    ignores = not policyRun && maybe False (.disableDriverAreaAndDistancePreference) context.autoAssignConfig
    configIgnores = if ignores then Just False else Nothing

-- | The one place a fleet's settings reach a driver, for every trigger: reads who governs the driver once, puts the
-- auto-assign and preference tags on the vehicle's tiers, then writes the policy's values. Without a vehicle only the
-- values that need none are written (cash ride). Returns whether a policy value changed.
applyFleetPolicy ::
  SettingsFlow m r => FleetTrigger -> Person -> Maybe ([DVST.VehicleServiceTier], DV.Vehicle) -> m Bool
applyFleetPolicy trigger driver given = do
  context <- DPP.readDriverFleetContext driver.id driver.merchantOperatingCityId
  let defaults = resolveFleetDefaults trigger context
      skip = case trigger of
        PolicyRun {fleetOwnerId} -> fmap (.fleetOwnerId) context.association /= Just fleetOwnerId -- left the fleet
        Restore -> isNothing context.autoAssignConfig && not defaults.installAutoAssign
        _ -> False
  if skip
    then pure False
    else do
      when (trigger `elem` [Resync, Restore]) $ clearAllAutoAssign driver.id
      target <- maybe vehicleAndTiers (pure . Just) given
      whenJust target $ \(cityTiers, vehicle) -> installTags stillCurrent defaults cityTiers driver vehicle
      DPP.applyRules stillCurrent driver defaults.rules
  where
    stillCurrent = case trigger of
      PolicyRun {fleetOwnerId, generation} -> not <$> DPP.policyRunSuperseded fleetOwnerId generation
      _ -> pure True
    vehicleAndTiers =
      QVehicle.findById driver.id
        >>= mapM (\vehicle -> (,vehicle) <$> CQVST.findAllByMerchantOpCityId driver.merchantOperatingCityId Nothing)

-- | Main's entry for a vehicle assigned to the driver; kept so its callers don't change.
applyFleetSettings :: SettingsFlow m r => Bool -> [DVST.VehicleServiceTier] -> Person -> DV.Vehicle -> m ()
applyFleetSettings forceAutoAssign cityTiers driver vehicle =
  void $ applyFleetPolicy (if forceAutoAssign then AutoAssignOn else Join) driver (Just (cityTiers, vehicle))

-- | Main's entry for a driver who becomes active in a fleet; kept so its callers don't change.
applyFleetSettingsToDriver :: SettingsFlow m r => Id Person -> Id MerchantOperatingCity -> m ()
applyFleetSettingsToDriver driverId _ = do
  driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  void $ applyFleetPolicy Join driver Nothing

-- | A fleet that chose auto-assign gets it on every tier the vehicle can serve, not just the ones selected now, so
-- turning a tier off before the lock is no way out. Usage-restricted tiers are never forced.
lockedAutoAcceptTiers :: SettingsFlow m r => [DVST.VehicleServiceTier] -> Person -> DV.Vehicle -> m [ServiceTierType]
lockedAutoAcceptTiers cityTiers driver vehicle = do
  driverInfo <- QDI.findById driver.id
  let city = driver.merchantOperatingCityId
  served <-
    SVST.fetchVehicleTierForDriverWithUsageRestriction SVST.AllowedVariants driverInfo (Just vehicle) Nothing (Just cityTiers) driver.id city
  pure [t.serviceTierType | (t, restricted) <- served, not restricted, maybe False (.enabled) t.autoAcceptanceConfig]

installTags :: SettingsFlow m r => m Bool -> FleetDefaults -> [DVST.VehicleServiceTier] -> Person -> DV.Vehicle -> m ()
installTags stillCurrent defaults cityTiers givenDriver givenVehicle =
  when (defaults.installAutoAssign || isJust defaults.areaPreferenceEnabled || isJust defaults.tripDistanceEnabled) $
    DPP.withDriverLock givenDriver.id $
      whenM stillCurrent $ do
        driver <- fromMaybe givenDriver <$> QPerson.findById givenDriver.id
        vehicle <- fromMaybe givenVehicle <$> QVehicle.findById givenDriver.id
        tiers <-
          if
              | not defaults.installAutoAssign -> pure []
              | policyDrivesTiers -> lockedAutoAcceptTiers cityTiers driver vehicle
              | otherwise -> pure (vehicleAutoAcceptTiers cityTiers vehicle)
        let oldTags = fromMaybe [] driver.driverTag
            newTags =
              oldTags
                & addAutoAssign tiers
                & setPreference AreaPref.areaPreferenceEnabledTagName defaults.areaPreferenceEnabled
                & setPreference AreaPref.distancePreferenceEnabledTagName defaults.tripDistanceEnabled
        when (newTags /= oldTags) $ QPerson.updateDriverTag (Just newTags) driver.id
        -- A policy-driven auto-assign gets its tiers from the wallet-gated ServiceTier step, run after this.
        unless policyDrivesTiers $
          updateAutoAcceptTiers vehicle (DL.nub (fromMaybe [] vehicle.selectedAutoAcceptTiers <> tiers))
  where
    policyDrivesTiers = any (\r -> r.preference == DDPP.ServiceTier && r.value == Just DDPP.AutoAssignTiers) defaults.rules
    addAutoAssign [] tags = tags
    addAutoAssign tiers tags =
      setTag autoAssignTagName (LYT.ArrayValue (DL.nub (autoAssignedTiers tags <> map show tiers))) tags
    setPreference name mbEnabled tags =
      maybe tags (\enabled -> setTag name (LYT.TextValue (AreaPref.mkEnabledTagValue enabled)) tags) mbEnabled

-- | Strip AutoAssign tag + selectedAutoAcceptTiers so leftover fleet/MG tiers cannot silent-assign.
clearAllAutoAssign ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  Id Person ->
  m ()
clearAllAutoAssign driverId = do
  mbVehicle <- QVehicle.findById driverId
  mbDriver <- QPerson.findById driverId
  case (mbVehicle, mbDriver) of
    (Just vehicle, Just driver) -> removeAutoAssign (fromMaybe [] vehicle.selectedAutoAcceptTiers) driver vehicle
    _ -> pure ()

-- | After IJCampaign tag sync, from *all* current memberships: an opt-in rebuilds, invite-only keeps the driver's own
-- selections, and with no campaign left the fleet's auto-assign returns. Dispatch still gates on perksActive.
reconcileAutoAssignAfterMgSync :: SettingsFlow m r => Id IJCommon.Person -> Maybe Mg.MgCampaignSnapshot -> m ()
reconcileAutoAssignAfterMgSync personId = \case
  Just snap | not snap.optedIn -> pure ()
  mbSnap -> resync (if isJust mbSnap then Resync else Restore) (cast personId)

-- | After one CJM membership is removed from tags: fleet (or remaining campaign) settings return.
onCampaignMembershipCleared :: SettingsFlow m r => Id Person -> Id DCJM.CohortJourneyMapping -> m ()
onCampaignMembershipCleared driverId _cjmId = resync Resync driverId

resync :: SettingsFlow m r => FleetTrigger -> Id Person -> m ()
resync trigger driverId = QPerson.findById driverId >>= mapM_ (\driver -> applyFleetPolicy trigger driver Nothing)

-- | The fleet's per-driver switch turned off: these tiers come off the AutoAssign tag and the vehicle's auto-accept tiers.
removeAutoAssign ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  [ServiceTierType] ->
  Person ->
  DV.Vehicle ->
  m ()
removeAutoAssign tiers driver vehicle = do
  let oldTags = fromMaybe [] driver.driverTag
      remaining = filter (`notElem` map show tiers) (autoAssignedTiers oldTags)
      newTags =
        if null remaining
          then Yudhishthira.removeTagName (Just oldTags) (LYT.TagNameValue autoAssignTagName)
          else setTag autoAssignTagName (LYT.ArrayValue remaining) oldTags
  when (newTags /= oldTags) $ QPerson.updateDriverTag (Just newTags) driver.id
  updateAutoAcceptTiers vehicle (filter (`notElem` tiers) (fromMaybe [] vehicle.selectedAutoAcceptTiers))

updateAutoAcceptTiers ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  DV.Vehicle ->
  [ServiceTierType] ->
  m ()
updateAutoAcceptTiers vehicle autoAcceptTiers =
  -- Only this column: the vehicle may be an older read than a concurrent service-tier update.
  when (autoAcceptTiers /= fromMaybe [] vehicle.selectedAutoAcceptTiers) $
    QVehicle.updateSelectedAutoAcceptTiers autoAcceptTiers vehicle.driverId
