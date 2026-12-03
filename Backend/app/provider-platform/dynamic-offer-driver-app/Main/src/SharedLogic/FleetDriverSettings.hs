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
import SharedLogic.DriverPreferencePolicy (autoAssignTagName)
import qualified SharedLogic.DriverPreferencePolicy as DPP
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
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

-- | Only a Join applies DefaultOnJoin values, so a default never overwrites a choice the driver made since.
-- AutoAssignOn: the fleet's per-driver auto-assign switch. Resync: a campaign membership changed.
data FleetTrigger = Join | AutoAssignOn | Resync
  deriving (Eq, Show)

data FleetDefaults = FleetDefaults
  { installAutoAssign :: Bool,
    areaPreferenceEnabled :: Maybe Bool,
    tripDistanceEnabled :: Maybe Bool,
    rules :: [DDPP.PreferenceRule]
  }
  deriving (Eq, Show)

-- | Per preference: the value of the policy in charge (the fleet's, or a campaign member's campaign), else the
-- auto-assign config, else unchanged (Nothing).
resolveFleetDefaults :: FleetTrigger -> DPP.DriverFleetContext -> FleetDefaults
resolveFleetDefaults trigger context =
  FleetDefaults
    { installAutoAssign = forced || maybe (maybe False (.defaultOn) context.autoAssignConfig) (== DDPP.AutoAssignTiers) (valueOf DDPP.ServiceTier),
      areaPreferenceEnabled = DPP.toggleValue DDPP.AreaPreference rules <|> configIgnoresPreferences,
      tripDistanceEnabled = DPP.toggleValue DDPP.TripDistance rules <|> configIgnoresPreferences,
      rules
    }
  where
    policyRules = DPP.rulesInCharge context (maybe [] (.rules) context.fleetPolicy) <> maybe [] (.rules) context.campaignPolicy
    rules = [rule | rule <- policyRules, rule.mode == DDPP.Locked || trigger == Join]
    valueOf preference = find ((== preference) . (.preference)) rules >>= (.value)
    -- A campaign member's auto-assign belongs to the campaign, so the fleet's switch doesn't force it.
    forced = trigger == AutoAssignOn && not context.campaignMember
    configIgnoresPreferences = if maybe False (.disableDriverAreaAndDistancePreference) context.autoAssignConfig then Just False else Nothing

-- | Applies the driver's fleet settings to the driver and this vehicle: auto-assign on the vehicle's auto-accept tiers
-- and the area and trip-distance preference tags, then the fleet policy's values. @forceAutoAssign@: the fleet's
-- per-driver switch.
applyFleetSettings :: SettingsFlow m r => Bool -> [DVST.VehicleServiceTier] -> Person -> DV.Vehicle -> m ()
applyFleetSettings forceAutoAssign cityTiers driver vehicle = do
  context <- DPP.readDriverFleetContext driver.id driver.merchantOperatingCityId
  installFleetSettings (resolveFleetDefaults (if forceAutoAssign then AutoAssignOn else Join) context) cityTiers driver vehicle

installFleetSettings :: SettingsFlow m r => FleetDefaults -> [DVST.VehicleServiceTier] -> Person -> DV.Vehicle -> m ()
installFleetSettings defaults cityTiers givenDriver givenVehicle = do
  when (defaults.installAutoAssign || isJust defaults.areaPreferenceEnabled || isJust defaults.tripDistanceEnabled) $
    DPP.withDriverLock givenDriver.id $ do
      driver <- fromMaybe givenDriver <$> QPerson.findById givenDriver.id
      vehicle <- fromMaybe givenVehicle <$> QVehicle.findById givenDriver.id
      let tiers = if defaults.installAutoAssign then vehicleAutoAcceptTiers cityTiers vehicle else []
          oldTags = fromMaybe [] driver.driverTag
          newTags =
            oldTags
              & addAutoAssign tiers
              & setPreference AreaPref.areaPreferenceEnabledTagName defaults.areaPreferenceEnabled
              & setPreference AreaPref.distancePreferenceEnabledTagName defaults.tripDistanceEnabled
      when (newTags /= oldTags) $ QPerson.updateDriverTag (Just newTags) driver.id
      -- A policy-driven auto-assign gets its tiers from the wallet-gated ServiceTier step below, as in the policy job.
      unless policyDrivesTiers $
        updateAutoAcceptTiers vehicle (DL.nub (fromMaybe [] vehicle.selectedAutoAcceptTiers <> tiers))
  void $ DPP.applyRules (pure True) givenDriver defaults.rules
  where
    policyDrivesTiers = any (\rule -> rule.preference == DDPP.ServiceTier && rule.value == Just DDPP.AutoAssignTiers) defaults.rules
    addAutoAssign [] tags = tags
    addAutoAssign tiers tags = setTag autoAssignTagName (LYT.ArrayValue (DL.nub (autoAssignedTiers tags <> map show tiers))) tags
    setPreference name mbEnabled tags = maybe tags (\enabled -> setTag name (LYT.TextValue (AreaPref.mkEnabledTagValue enabled)) tags) mbEnabled

-- | For a driver who becomes active in a fleet: the fleet's settings on the vehicle they already have; without one,
-- only the policy values that need no vehicle (cash ride).
applyFleetSettingsToDriver :: SettingsFlow m r => Id Person -> Id MerchantOperatingCity -> m ()
applyFleetSettingsToDriver = applyFleetSettingsOn Join

applyFleetSettingsOn :: SettingsFlow m r => FleetTrigger -> Id Person -> Id MerchantOperatingCity -> m ()
applyFleetSettingsOn trigger driverId merchantOpCityId = do
  driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  defaults <- resolveFleetDefaults trigger <$> DPP.readDriverFleetContext driverId merchantOpCityId
  QVehicle.findById driverId >>= \case
    Just vehicle -> do
      cityTiers <- CQVST.findAllByMerchantOpCityId merchantOpCityId Nothing
      installFleetSettings defaults cityTiers driver vehicle
    Nothing -> void $ DPP.applyRules (pure True) driver defaults.rules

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

-- | After IJCampaign tag sync.
-- Recompute from *all* current memberships (the driver's fleet context), not the single campaign just synced. A
-- behaviour-only opt-in must not wipe AutoAssign that another controls membership
-- still supplies. rewrite = clear then apply effective config: campaign AA ->
-- reinstall; behaviour-only / controls without AA -> clear only (fleet suppressed
-- until unassign). Invite-only keeps driver-owned selections. Silent-assign at
-- dispatch still requires perksActive via 'mgAutoAssignConfig'.
reconcileAutoAssignAfterMgSync ::
  SettingsFlow m r =>
  Id IJCommon.Person ->
  Maybe Mg.MgCampaignSnapshot ->
  m ()
reconcileAutoAssignAfterMgSync personId mbSnap = do
  let driverId = cast personId
  case mbSnap of
    Just snap
      | snap.optedIn -> rewriteAutoAssignFromCurrentConfig driverId
      | otherwise -> pure () -- invite only (not opted in): no campaign locks, driver-owned selections kept
    Nothing -> restoreFleetAutoAssignOrKeep driverId

-- | After one CJM membership is removed from tags: strip leftover AA, then re-apply
-- fleet (or remaining campaign) settings so fleet perks return after unassign.
onCampaignMembershipCleared ::
  SettingsFlow m r =>
  Id Person ->
  Id DCJM.CohortJourneyMapping ->
  m ()
onCampaignMembershipCleared driverId _cjmId = do
  clearAllAutoAssign driverId
  QPerson.findById driverId >>= mapM_ \driver -> applyFleetSettingsOn Resync driver.id driver.merchantOperatingCityId

-- | clear + re-apply the current MG/fleet settings.
rewriteAutoAssignFromCurrentConfig ::
  SettingsFlow m r =>
  Id Person ->
  m ()
rewriteAutoAssignFromCurrentConfig driverId = do
  clearAllAutoAssign driverId
  QPerson.findById driverId >>= mapM_ \driver -> applyFleetSettingsOn Resync driver.id driver.merchantOperatingCityId

-- | After all IJCampaign tags cleared: restore fleet AA (config or policy) if any; never wipe independent
-- driver self-selections when there is no fleet AutoAssign to reinstall.
restoreFleetAutoAssignOrKeep ::
  SettingsFlow m r =>
  Id Person ->
  m ()
restoreFleetAutoAssignOrKeep driverId =
  QPerson.findById driverId >>= mapM_ \driver -> do
    context <- DPP.readDriverFleetContext driverId driver.merchantOperatingCityId
    if isJust context.autoAssignConfig || (resolveFleetDefaults Resync context).installAutoAssign
      then rewriteAutoAssignFromCurrentConfig driverId
      else -- Only the Locked values of the policy in charge, leaving auto-assign as it is.
        void $ DPP.applyRules (pure True) driver (resolveFleetDefaults Resync context).rules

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

setTag :: Text -> LYT.TagValue -> [LYT.TagNameValueExpiry] -> [LYT.TagNameValueExpiry]
setTag name value tags =
  Yudhishthira.removeTagName (Just tags) (LYT.TagNameValue name) <> [Yudhishthira.mkTagNameValueExpiryAt (LYT.TagName name) value Nothing]

updateAutoAcceptTiers ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  DV.Vehicle ->
  [ServiceTierType] ->
  m ()
updateAutoAcceptTiers vehicle autoAcceptTiers =
  -- Only this column: the vehicle may be an older read than a concurrent service-tier update.
  when (autoAcceptTiers /= fromMaybe [] vehicle.selectedAutoAcceptTiers) $
    QVehicle.updateSelectedAutoAcceptTiers autoAcceptTiers vehicle.driverId
