-- | Driver preference policy (a fleet's, or a campaign's perk): who governs a driver, the check on driver changes, the
-- GET controls, and the system writes (join, fleet auto-assign, campaign sync, policy job).
module SharedLogic.DriverPreferencePolicy where

import Control.Applicative ((<|>))
import qualified Dashboard.Common as DC
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.List as DL
import Domain.Types.Common (ServiceTierType)
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverPreferencePolicy as DDPP
import qualified Domain.Types.FleetConfig as DFC
import qualified Domain.Types.FleetDriverAssociation as DFDA
import qualified Domain.Types.FleetOwnerInformation as Fields
import qualified Domain.Types.Merchant as DM
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import Domain.Types.Person (Person)
import qualified Domain.Types.Person as Fields
import Domain.Types.TranslationKey (TranslatedText)
import Domain.Types.TranslationKeys (PreferenceLockSource (..), TranslationKey (PreferenceLock_Message))
import qualified Domain.Types.TransporterConfig as Fields
import qualified Domain.Types.Vehicle as DV
import qualified Domain.Types.VehicleRegistrationCertificate as Fields
import qualified Domain.Types.VehicleServiceTier as DVST
import Kernel.External.Types (Language (ENGLISH), SchedulerFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance (CounterpartyType (..))
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import qualified Lib.IncentiveJourney.Storage.Queries.CohortJourneyMappingExtra as QCJMExtra
import qualified Lib.IncentiveJourney.Streak as Streak
import qualified Lib.IncentiveJourney.Window as Window
import qualified Lib.Scheduler.JobStorageType.SchedulerType as JC
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.Allocator (AllocatorJobType (..), ApplyPreferencePolicyJobData (..), PolicySource (..))
import qualified SharedLogic.DriverOnboarding as SDO
import SharedLogic.Finance.WalletAccount (getWalletBalanceByOwner)
import qualified SharedLogic.IncentiveJourney.CampaignControlsCache as CampaignControlsCache
import qualified SharedLogic.IncentiveJourney.MgCampaign as MgCampaign
import qualified SharedLogic.VehicleServiceTier as SVST
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.FleetConfig as QFC
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VehicleRegistrationCertificate as QRC
import Tools.Error

type ContextFlow m r = (MonadFlow m, IJBeamFlow.BeamFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, CacheFlow m r)

type ApplyFlow m r = (MonadFlow m, EsqDBFlow m r, CacheFlow m r, FinanceBeamFlow.BeamFlow m r, EncFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r)

autoAssignTagName :: Text
autoAssignTagName = "AutoAssign"

data DriverFleetContext = DriverFleetContext
  { association :: Maybe DFDA.FleetDriverAssociation,
    fleetPolicy :: Maybe DDPP.PreferencePolicy,
    campaignMember :: Bool,
    -- | The campaign's PreferencePolicy perk while it is active.
    campaignPolicy :: Maybe DDPP.PreferencePolicy,
    autoAssignConfig :: Maybe DFC.AutoAssignConfig
  }

noDriverFleetContext :: DriverFleetContext
noDriverFleetContext = DriverFleetContext {association = Nothing, fleetPolicy = Nothing, campaignMember = False, campaignPolicy = Nothing, autoAssignConfig = Nothing}

-- | Fleet drivers have never been able to change cash ride; a fleet lifts that with its own CashRide rule.
withImplicitRules :: Maybe DDPP.PreferencePolicy -> DDPP.PreferencePolicy
withImplicitRules mbPolicy = policy {DDPP.rules = policy.rules <> [rule | rule <- implicitRules, rule.preference `notElem` map (.preference) policy.rules]}
  where
    policy = fromMaybe DDPP.PreferencePolicy {hidden = [], rules = []} mbPolicy

implicitRules :: [DDPP.PreferenceRule]
implicitRules = [DDPP.PreferenceRule {preference = DDPP.CashRide, mode = DDPP.Locked, value = Nothing}]

-- | Throws on a read error. A campaign member gets the campaign's auto-assign config. fleet_config is read from the DB,
-- not the city cache, so a just-saved lock holds at once.
readDriverFleetContext :: ContextFlow m r => Id Person -> Id MerchantOperatingCity -> m DriverFleetContext
readDriverFleetContext driverId merchantOpCityId = do
  perkSource <- MgCampaign.resolveMgPerkSource merchantOpCityId =<< QDI.findById driverId
  mbAssociation <- QFDA.findByDriverId driverId True
  mbFleetConfig <- fmap join . forM mbAssociation $ \association ->
    mfilter ((== Just merchantOpCityId) . (.merchantOperatingCityId)) <$> QFC.findByPrimaryKey (Id association.fleetOwnerId)
  pure
    DriverFleetContext
      { association = mbAssociation,
        fleetPolicy = withImplicitRules (mbFleetConfig >>= (.preferencePolicy)) <$ mbAssociation,
        campaignMember = case perkSource of
          MgCampaign.CampaignMember {} -> True
          MgCampaign.UseNoCampaign -> False,
        campaignPolicy = MgCampaign.mgPreferencePolicyValue perkSource >>= DDPP.decodeStoredPolicy,
        autoAssignConfig = case perkSource of
          MgCampaign.CampaignMember {snapshot} -> MgCampaign.mgAutoAssignConfigFromSnapshot snapshot
          MgCampaign.UseNoCampaign -> mbFleetConfig >>= (.autoAssign)
      }

-- | Fails open: a read error is logged and treated as no fleet, so an outage never blocks drivers.
getDriverFleetContext :: ContextFlow m r => Id Person -> Id MerchantOperatingCity -> m DriverFleetContext
getDriverFleetContext driverId merchantOpCityId =
  withTryCatch "getDriverFleetContext" (readDriverFleetContext driverId merchantOpCityId) >>= \case
    Right context -> pure context
    Left err -> do
      logError $ "Fleet context read failed for driver " <> driverId.getId <> ", treating it as no fleet: " <> show err
      pure noDriverFleetContext

-- | Fails open, and reads nothing for a change no fleet can lock or hide.
fleetContextFor :: ContextFlow m r => Id Person -> Id MerchantOperatingCity -> PreferenceChange -> m DriverFleetContext
fleetContextFor driverId merchantOpCityId change
  | null (touchedPreferences change) = pure noDriverFleetContext
  | otherwise = getDriverFleetContext driverId merchantOpCityId

data ValueKind = ToggleKind | AutoAssignTiersKind
  deriving (Eq, Show)

-- | The writers, in the order they run: AC first, as it changes the tiers the later steps read.
data ApplyStep = AirConditionedStep | ServiceTierStep | TripTypesStep | CashRideStep
  deriving (Eq, Ord, Show)

-- | Everything that differs per preference.
data PreferenceSpec = PreferenceSpec
  { lockable :: Bool,
    hideable :: Bool,
    -- | Stays the fleet's while a campaign is in charge of the driver.
    fleetOwned :: Bool,
    valueKind :: ValueKind,
    touchedBy :: PreferenceChange -> Bool,
    -- | The request moves the preference away from its Locked rule.
    violates :: DDPP.PreferenceRule -> PreferenceChange -> DriverSnapshot -> Bool,
    applyStep :: Maybe ApplyStep
  }

-- | The registry. A new preference is a 'DDPP.DriverPreference' constructor and its entry here (the case is
-- exhaustive, so a missing entry doesn't compile); validation, the driver check, the GET controls and the apply follow it.
specFor :: DDPP.DriverPreference -> PreferenceSpec
specFor preference = case preference of
  DDPP.ServiceTier -> toggle {valueKind = AutoAssignTiersKind, touchedBy = \change -> not (null change.tierChanges) || change.legacyTierRebuild || change.tagWrite == Just autoAssignTagName, violates = serviceTierViolates, applyStep = Just ServiceTierStep}
  DDPP.AirConditioned -> toggle {violates = airConditionedViolates, applyStep = Just AirConditionedStep}
  DDPP.Rental -> tripType (.canSwitchToRental)
  DDPP.InterCity -> tripType (.canSwitchToInterCity)
  DDPP.IntraCity -> tripType (.canSwitchToIntraCity)
  DDPP.TripDistance -> toggle {lockable = False}
  DDPP.AreaPreference -> toggle {lockable = False, hideable = True}
  DDPP.CashRide -> toggle {fleetOwned = True, violates = movedFrom (Just . (.cashRide)), applyStep = Just CashRideStep}
  where
    toggle = PreferenceSpec {lockable = True, hideable = False, fleetOwned = False, valueKind = ToggleKind, touchedBy = isJust . sentToggle preference, violates = \_ _ _ -> False, applyStep = Nothing}
    movedFrom stored rule change = maybe False (toggleMoved rule (sentToggle preference change)) . stored
    tripType stored = toggle {violates = movedFrom (fmap stored . (.driverInfo)), applyStep = Just TripTypesStep}

sentToggle :: DDPP.DriverPreference -> PreferenceChange -> Maybe Bool
sentToggle preference change = join (lookup preference change.toggles)

-- | A campaign member's campaign wins over the fleet, except for fleet-owned preferences (cash ride, which dispatch
-- reads from the fleet association).
policyFor :: DDPP.DriverPreference -> DriverFleetContext -> Maybe DDPP.PreferencePolicy
policyFor preference context = if context.campaignMember && not (specFor preference).fleetOwned then context.campaignPolicy else context.fleetPolicy

lockFor :: DDPP.DriverPreference -> DriverFleetContext -> Maybe DDPP.PreferenceRule
lockFor preference context = find (\rule -> rule.preference == preference && rule.mode == DDPP.Locked) (maybe [] (.rules) (policyFor preference context))

isHidden :: DDPP.DriverPreference -> DriverFleetContext -> Bool
isHidden preference context = maybe False (elem preference . (.hidden)) (policyFor preference context)

-- | The fleet's rules that govern the driver.
rulesInCharge :: DriverFleetContext -> [DDPP.PreferenceRule] -> [DDPP.PreferenceRule]
rulesInCharge context = filter (\rule -> not context.campaignMember || (specFor rule.preference).fleetOwned)

toggleValue :: DDPP.DriverPreference -> [DDPP.PreferenceRule] -> Maybe Bool
toggleValue preference rules = case find ((== preference) . (.preference)) rules >>= (.value) of
  Just (DDPP.ToggleValue v) -> Just v
  _ -> Nothing

policyError :: DDPP.PreferencePolicy -> Maybe Text
policyError policy =
  listToMaybe $
    ["Duplicate rule for " <> show preference | preference <- DL.nub (preferences DL.\\ DL.nub preferences)]
      <> [show preference <> " can't be hidden" | preference <- policy.hidden, not (specFor preference).hideable]
      <> mapMaybe ruleError policy.rules
  where
    preferences = map (.preference) policy.rules
    ruleError rule
      | rule.mode == DDPP.Locked && not spec.lockable = Just (show rule.preference <> " can't be locked")
      -- Without a value a DefaultOnJoin rule only lifts an implicit lock (cash ride).
      | rule.mode == DDPP.DefaultOnJoin && isNothing rule.value && rule.preference `notElem` map (.preference) implicitRules = Just (show rule.preference <> ": a DefaultOnJoin rule needs a value")
      | maybe False ((/= spec.valueKind) . kindOf) rule.value = Just (show rule.preference <> " takes a " <> show spec.valueKind <> " value")
      | otherwise = Nothing
      where
        spec = specFor rule.preference
    kindOf = \case
      DDPP.ToggleValue _ -> ToggleKind
      DDPP.AutoAssignTiers -> AutoAssignTiersKind

policyGenerationKey :: PolicySource -> Text
policyGenerationKey = \case
  Fleet fleetOwnerId -> "PreferencePolicy:Generation:FleetOwnerId-" <> fleetOwnerId
  Campaign cjmId -> "PreferencePolicy:Generation:CohortJourneyMappingId-" <> cjmId

hasLockedValue :: DDPP.PreferencePolicy -> Bool
hasLockedValue policy = any (\rule -> rule.mode == DDPP.Locked && isJust rule.value) policy.rules

-- | A changed policy bumps the fleet's generation, which stops its older job runs, and queues a run when it has a Locked
-- value. Compared with the implicit rules, because the GET returns them and clients send them back.
onFleetPolicySaved ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, SchedulerFlow r, HasField "blackListedJobs" r [Text]) =>
  Id DM.Merchant ->
  Id MerchantOperatingCity ->
  Id Person ->
  Maybe DDPP.PreferencePolicy ->
  DDPP.PreferencePolicy ->
  m ()
onFleetPolicySaved merchantId merchantOpCityId fleetOwnerId mbStored policy =
  when (withImplicitRules mbStored /= withImplicitRules (Just policy)) $ do
    generation <- Redis.incr (policyGenerationKey (Fleet fleetOwnerId.getId))
    when (hasLockedValue policy) $
      JC.createJobIn @_ @'ApplyPreferencePolicy (Just merchantId) (Just merchantOpCityId) 0 $
        ApplyPreferencePolicyJobData {source = Fleet fleetOwnerId.getId, merchantId, merchantOperatingCityId = merchantOpCityId, afterDriverId = Nothing, attempt = 1, generation}

-- | A campaign perk only locks (it has no join), and cash ride stays the fleet's.
campaignPolicyError :: DDPP.PreferencePolicy -> Maybe Text
campaignPolicyError policy =
  listToMaybe $
    ["A campaign PreferencePolicy must lock or hide something" | null policy.rules && null policy.hidden]
      <> [show rule.preference <> ": a campaign rule must be Locked" | rule <- policy.rules, rule.mode /= DDPP.Locked]
      <> [show rule.preference <> " is managed by the driver's fleet" | rule <- policy.rules, (specFor rule.preference).fleetOwned]
      <> maybeToList (policyError policy)

-- | Campaign create / update / roll: stops the campaign's older runs and queues the next one.
onCampaignSaved ::
  (ContextFlow m r, Redis.HedisFlow m r, SchedulerFlow r, HasField "blackListedJobs" r [Text]) =>
  Id DCJM.CohortJourneyMapping ->
  m ()
onCampaignSaved cjmId = do
  CampaignControlsCache.refreshCampaignControls cjmId
  generation <- Redis.incr (policyGenerationKey (Campaign cjmId.getId))
  nextCampaignRun True cjmId >>= mapM_ \(cjm, delay) -> do
    let merchantId = cast cjm.merchantId
        merchantOperatingCityId = cast cjm.merchantOperatingCityId
    JC.createJobIn @_ @'ApplyPreferencePolicy (Just merchantId) (Just merchantOperatingCityId) delay $
      ApplyPreferencePolicyJobData {source = Campaign cjmId.getId, merchantId, merchantOperatingCityId, afterDriverId = Nothing, attempt = 1, generation}

-- | When the campaign's Locked values are applied to its members next: at once while its perk is active (@orNow@), else
-- just after the perk next opens (the campaign start, or its next TimeBound window). Nothing: no value, or off or over.
nextCampaignRun :: ContextFlow m r => Bool -> Id DCJM.CohortJourneyMapping -> m (Maybe (DCJM.CohortJourneyMapping, NominalDiffTime))
nextCampaignRun orNow cjmId = do
  mbCjm <- QCJMExtra.findCohortJourneyMappingById cjmId
  mbControls <- CampaignControlsCache.getCampaignControls cjmId
  case (mbCjm, mbControls) of
    (Just cjm, Just controls) | cjm.enabled && maybe False hasLockedValue (controls.preferencePolicy >>= DDPP.decodeStoredPolicy) -> do
      timeDiff <- maybe 0 (.timeDiffFromUtc) <$> getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = cjm.merchantOperatingCityId.getId}) Nothing
      now <- getLocalCurrentTime timeDiff
      let end = Streak.computeStreakEndDate cjm.startDate cjm.streakRange controls.journeyType
          enableIn = controls.preferencePolicyEnableIn
          activeNow = cjm.startDate <= now && now < end && Mg.isControlFeatureActive enableIn now controls.timeBounds
          -- From 1 s before the start, so a window opening at the start counts.
          nextWindow = guard (enableIn == Mg.TimeBound) >> controls.timeBounds >>= Window.nextPeakStart (max now (addUTCTime (-1) cjm.startDate))
          opensAt = mfilter (< end) (nextWindow <|> (cjm.startDate <$ guard (now < cjm.startDate)))
      -- 30 s after it opens: the window check is exclusive at the start.
      pure $ (cjm,) <$> if orNow && activeNow then Just 0 else (\t -> diffUTCTime t now + 30) <$> opensAt
    _ -> pure Nothing

data TierChange = TierChange {tier :: ServiceTierType, isSelected :: Bool, autoAccept :: Maybe Bool}

-- | What a driver request writes. A toggle the driver didn't send is Nothing.
data PreferenceChange = PreferenceChange
  { toggles :: [(DDPP.DriverPreference, Maybe Bool)],
    tierChanges :: [TierChange],
    -- | The legacy profile update rebuilds the selected tiers from the vehicle variant.
    legacyTierRebuild :: Bool,
    tagWrite :: Maybe Text
  }

noChange :: PreferenceChange
noChange = PreferenceChange {toggles = [], tierChanges = [], legacyTierRebuild = False, tagWrite = Nothing}

-- | What a change is judged against, from the caller's own reads. driverTags: the unexpired ones.
data DriverSnapshot = DriverSnapshot
  { driverInfo :: Maybe DI.DriverInformation,
    vehicle :: Maybe DV.Vehicle,
    driverTiers :: [(DVST.VehicleServiceTier, Bool)],
    driverTags :: [LYT.TagNameValueExpiry],
    cashRide :: Bool
  }

emptySnapshot :: DriverSnapshot
emptySnapshot = DriverSnapshot {driverInfo = Nothing, vehicle = Nothing, driverTiers = [], driverTags = [], cashRide = True}

touchedPreferences :: PreferenceChange -> [DDPP.DriverPreference]
touchedPreferences change = filter (\preference -> (specFor preference).touchedBy change) [minBound .. maxBound]

isLockedAndTouched :: DDPP.DriverPreference -> DriverFleetContext -> PreferenceChange -> Bool
isLockedAndTouched preference context change = (specFor preference).touchedBy change && isJust (lockFor preference context)

-- | The first touched preference that is hidden, or locked and moved.
checkPreferenceChange :: DriverFleetContext -> DriverSnapshot -> PreferenceChange -> Maybe DDPP.DriverPreference
checkPreferenceChange context snapshot change = find violates (touchedPreferences change)
  where
    violates preference =
      isHidden preference context || maybe False (\rule -> (specFor preference).violates rule change snapshot) (lockFor preference context)

-- | The one check per driver handler, before any write.
throwIfLocked :: MonadFlow m => DriverFleetContext -> DriverSnapshot -> PreferenceChange -> m ()
throwIfLocked context snapshot change =
  whenJust (checkPreferenceChange context snapshot change) $ \preference -> do
    logInfo $ "Rejected a driver change to fleet-locked preference " <> show preference
    let byCampaign = context.campaignMember && not (specFor preference).fleetOwned
    case preference of
      DDPP.ServiceTier -> throwError $ if byCampaign then ServiceTierLockedByCampaign else ServiceTierLockedByFleet
      DDPP.CashRide -> throwError $ InvalidRequest "Cash ride preference is managed by your fleet"
      DDPP.AreaPreference | not byCampaign -> throwError AreaPreferenceDisabledByFleet
      _ -> throwError $ if byCampaign then PreferenceLockedByCampaign else PreferenceLockedByFleet

-- | The cash ride flag dispatch reads: the fleet association's, off while the fleet owner's is off.
fleetCashRide :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DriverFleetContext -> m Bool
fleetCashRide context = maybe (pure True) (fmap fst . cashRideState) context.association

-- | The association's effective cash ride flag, and the fleet owner's own flag.
cashRideState :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DFDA.FleetDriverAssociation -> m (Bool, Maybe Bool)
cashRideState association = do
  ownerFlag <- (>>= (.enableCashRide)) <$> QFOI.findByPrimaryKey (Id association.fleetOwnerId)
  now <- getCurrentTime
  pure (QFDA.effectiveEnableCashRide now Nothing (Just association) ownerFlag, ownerFlag)

-- | The service-tier update's trip-type switches, as the values it writes: some vehicles force intracity on whatever is
-- sent, and turning intercity and rental off forces it on, so all three are judged when any is sent.
tripTypeToggles :: DI.DriverInformation -> [(DVST.VehicleServiceTier, Bool)] -> Maybe Bool -> Maybe Bool -> Maybe Bool -> [(DDPP.DriverPreference, Maybe Bool)]
tripTypeToggles driverInfo driverTiers mbRental mbInterCity mbIntraCity
  | all isNothing [mbRental, mbInterCity, mbIntraCity] = []
  | otherwise = [(DDPP.Rental, Just rental), (DDPP.InterCity, Just interCity), (DDPP.IntraCity, Just intraCity)]
  where
    (rental, interCity, intraCity) = SVST.resultingTripTypeSwitches driverInfo driverTiers mbRental mbInterCity mbIntraCity

-- | Locked with a value allows a change toward it; without one, no change. An unsent toggle is no change.
toggleMoved :: DDPP.PreferenceRule -> Maybe Bool -> Bool -> Bool
toggleMoved rule sent stored = maybe False (\requested -> requested /= stored && Just (DDPP.ToggleValue requested) /= rule.value) sent

-- | A driver restricted for AC complaints may always turn AC off. No vehicle: nothing to lock.
airConditionedViolates :: DDPP.PreferenceRule -> PreferenceChange -> DriverSnapshot -> Bool
airConditionedViolates rule change snapshot = case snapshot.vehicle of
  Nothing -> False
  Just vehicle -> not (sent == Just False && acRestricted) && toggleMoved rule sent (vehicle.airConditioned /= Just False)
  where
    sent = sentToggle DDPP.AirConditioned change
    acRestricted = maybe False ((/= DI.NoRestriction) . (.acUsageRestrictionType)) snapshot.driverInfo

-- | AutoAssignTiers: a protected tier can't be deselected or lose auto-accept. Without a value: no change to it at all.
serviceTierViolates :: DDPP.PreferenceRule -> PreferenceChange -> DriverSnapshot -> Bool
serviceTierViolates rule change snapshot =
  change.tagWrite == Just autoAssignTagName
    || (change.legacyTierRebuild && not (null protected))
    || maybe False (\vehicle -> any (tierViolates vehicle) [c | c <- change.tierChanges, c.tier `elem` protected]) snapshot.vehicle
  where
    protected = protectedTiers snapshot.driverTags snapshot.driverTiers
    tierViolates vehicle c =
      let selectedNow = c.tier `elem` vehicle.selectedServiceTiers
          autoAcceptNow = c.tier `elem` fromMaybe [] vehicle.selectedAutoAcceptTiers
          turnsOff = (selectedNow && not c.isSelected) || (autoAcceptNow && c.autoAccept == Just False)
          changes = c.isSelected /= selectedNow || maybe False (/= autoAcceptNow) c.autoAccept
       in turnsOff || (rule.value /= Just DDPP.AutoAssignTiers && changes)

-- | The tiers a ServiceTier lock protects: on the live AutoAssign tag, served by the vehicle, not usage-restricted.
protectedTiers :: [LYT.TagNameValueExpiry] -> [(DVST.VehicleServiceTier, Bool)] -> [ServiceTierType]
protectedTiers liveTags driverTiers =
  [ tier.serviceTierType
    | (tier, isUsageRestricted) <- driverTiers,
      not isUsageRestricted,
      Yudhishthira.elemTagValue (LYT.TagName autoAssignTagName) (show tier.serviceTierType) liveTags
  ]

preferenceControls :: DriverFleetContext -> [LYT.TagNameValueExpiry] -> [(DVST.VehicleServiceTier, Bool)] -> [DDPP.PreferenceControl]
preferenceControls context liveTags driverTiers =
  [ DDPP.PreferenceControl
      { preference,
        locked = isJust lock,
        hidden = isHidden preference context,
        lockedValue = lock >>= (.value),
        lockedTiers = if preference == DDPP.ServiceTier then Just (if isJust lock then protectedTiers liveTags driverTiers else []) else Nothing
      }
    | preference <- [minBound .. maxBound],
      let lock = lockFor preference context
  ]

-- | "Managed by your fleet / campaign" on the preference GETs, when something is locked.
lockMessage ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id MerchantOperatingCity ->
  Maybe Language ->
  DriverFleetContext ->
  Bool ->
  m (Maybe TranslatedText)
lockMessage merchantOpCityId language context anyLocked
  | not anyLocked = pure Nothing
  | context.campaignMember = message CampaignLock "Managed by your campaign"
  | otherwise = message FleetLock "Managed by your fleet"
  where
    message source = fmap Just . CQTranslations.findTranslatedText (Just merchantOpCityId) (fromMaybe ENGLISH language) (PreferenceLock_Message source)

-- | Runs the action under the selectedServiceTiers lock, and throws when the lock wait times out instead of skipping it.
withDriverLock :: (MonadFlow m, Redis.HedisFlow m r) => Id Person -> m a -> m a
withDriverLock driverId action = do
  result <- liftIO (newIORef Nothing)
  Redis.withWaitAndLockRedisWithTimeout (SVST.selectedServiceTiersLockKey driverId) 5 10 50000 (action >>= liftIO . writeIORef result . Just)
  liftIO (readIORef result) >>= fromMaybeM (InternalError $ "Driver lock busy: " <> driverId.getId)

-- | Writes the rules' values under the driver lock, in 'ApplyStep' order. A rule without a value only holds its
-- trip-type switch. Skips when @stillCurrent@ is False under the lock.
applyRules :: ApplyFlow m r => m Bool -> Person -> [DDPP.PreferenceRule] -> m Bool
applyRules stillCurrent driver rules
  | not (any (isJust . (.value)) rules) = pure False
  | otherwise = withDriverLock driver.id $ do
    current <- stillCurrent
    changed <- if current then runSteps steps =<< readSnapshot else pure False
    logInfo $ "Fleet preference policy for driver " <> driver.id.getId <> ": " <> (if not current then "superseded" else if changed then "applied" else "nothing to change")
    pure changed
  where
    steps = DL.sort (DL.nub [step | rule <- rules, isJust rule.value, Just step <- [(specFor rule.preference).applyStep]])
    runSteps [] _ = pure False
    runSteps (step : rest) snapshot = do
      changed <- case step of
        AirConditionedStep -> applyAirConditioned driver snapshot rules
        ServiceTierStep -> applyServiceTiers driver snapshot
        TripTypesStep -> case (snapshot.vehicle, snapshot.driverInfo) of
          (Just _, Just info)
            | Just (rental, interCity, intraCity) <- tripTypeSwitches rules info snapshot.driverTiers ->
              True <$ QDI.updateRentalInterCityAndIntraCitySwitch rental interCity intraCity driver.id
          _ -> pure False
        CashRideStep -> applyCashRide driver rules
      next <- if step == AirConditionedStep && changed then readVehicle snapshot else pure snapshot
      (changed ||) <$> runSteps rest next
    readSnapshot
      | all (== CashRideStep) steps = pure emptySnapshot
      | otherwise = do
        person <- QPerson.findById driver.id >>= fromMaybeM (PersonNotFound driver.id.getId)
        driverInfo <- QDI.findById driver.id >>= fromMaybeM DriverInfoNotFound
        driverTags <- Yudhishthira.filterExpiredTags (fromMaybe [] person.driverTag)
        readVehicle emptySnapshot {driverInfo = Just driverInfo, driverTags}
    readVehicle snapshot = do
      vehicle <- QVehicle.findById driver.id
      driverTiers <- case vehicle of
        Just v | any (`elem` steps) [ServiceTierStep, TripTypesStep] -> SVST.fetchVehicleTierForDriverWithUsageRestriction SVST.AllowedVariants snapshot.driverInfo (Just v) Nothing Nothing driver.id driver.merchantOperatingCityId
        _ -> pure []
      pure snapshot {vehicle, driverTiers}

-- | Writes AC like the driver's own toggle (last RC, tier recompute, vehicle). AC on is skipped for a driver the platform
-- restricts for rider AC complaints: only ops can lift that.
applyAirConditioned :: ApplyFlow m r => Person -> DriverSnapshot -> [DDPP.PreferenceRule] -> m Bool
applyAirConditioned driver snapshot rules = case (toggleValue DDPP.AirConditioned rules, snapshot.vehicle, snapshot.driverInfo) of
  (Just acOn, Just vehicle, Just driverInfo) | (vehicle.airConditioned /= Just False) /= acOn -> do
    cityTiers <- CQVST.findAllByMerchantOpCityId driver.merchantOperatingCityId Nothing
    if acOn && acOnRestricted driverInfo vehicle cityTiers
      then do
        logInfo $ "AC on skipped for driver " <> driver.id.getId <> ": AC usage restricted"
        pure False
      else do
        QRC.findLastVehicleRCWrapper vehicle.registrationNo >>= mapM_ (QRC.updateAirConditioned (Just acOn) . (.id))
        SVST.recomputeSelectedServiceTiers (Just driverInfo) (Just vehicle {DV.airConditioned = Just acOn}) Nothing (Just cityTiers) driver.id driver.merchantOperatingCityId
        -- Last, so a run that fails before it is redone in full on retry.
        QVehicle.updateAirConditioned (Just acOn) Nothing driver.id
        pure True
  _ -> pure False

-- | The driver's own AC-on request would be refused (restriction, or the AC score over every threshold of the vehicle's tiers).
acOnRestricted :: DI.DriverInformation -> DV.Vehicle -> [DVST.VehicleServiceTier] -> Bool
acOnRestricted driverInfo vehicle cityTiers =
  driverInfo.acUsageRestrictionType /= DI.NoRestriction || not (SDO.checkIfACAllowedForDriver driverInfo thresholds)
  where
    thresholds = [t | tier <- cityTiers, vehicle.variant `elem` tier.allowedVehicleVariant, Just t <- [tier.airConditionedThreshold]]

-- | Adds the protected tiers, wallet-gated as the driver's own service-tier update. Never removes.
applyServiceTiers :: ApplyFlow m r => Person -> DriverSnapshot -> m Bool
applyServiceTiers driver snapshot = case snapshot.vehicle of
  Just vehicle -> do
    transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = driver.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound driver.merchantOperatingCityId.getId)
    let protected = protectedTiers snapshot.driverTags snapshot.driverTiers
        walletGate = fromMaybe False transporterConfig.driverWalletConfig.enableWalletGatedTierCheck
    additions <- forM [tier | (tier, _) <- snapshot.driverTiers, tier.serviceTierType `elem` protected] $ \tier -> do
      let autoAccept = maybe False (.enabled) tier.autoAcceptanceConfig
          autoAcceptOnly = autoAccept && fmap (.mode) tier.autoAcceptanceConfig == Just DC.AutoAcceptOnly
      -- A missing wallet is not below the minimum, as in the platform's wallet strip, so a new fleet driver gets auto-assign.
      walletOk <- case tier.autoAcceptanceConfig >>= (.minWalletBalance) of
        Just minBalance | walletGate && autoAccept -> maybe True (>= minBalance) <$> getWalletBalanceByOwner DRIVER driver.id.getId
        _ -> pure True
      pure ([tier.serviceTierType | walletOk || not autoAcceptOnly], [tier.serviceTierType | walletOk && autoAccept])
    let currentAutoAccept = fromMaybe [] vehicle.selectedAutoAcceptTiers
        selected = DL.nub (vehicle.selectedServiceTiers <> concatMap fst additions)
        autoAcceptTiers = DL.nub (currentAutoAccept <> concatMap snd additions)
        changed = selected /= vehicle.selectedServiceTiers || autoAcceptTiers /= currentAutoAccept
    when changed $ QVehicle.updateSelectedServiceTiersAndAutoAcceptTiers selected autoAcceptTiers driver.id
    pure changed
  _ -> pure False

-- | The (rental, intercity, intracity) switches the driver's service-tier update would write for the rules' values;
-- Nothing when they don't change. A rule without a value keeps its stored switch, and all three off is never written.
tripTypeSwitches :: [DDPP.PreferenceRule] -> DI.DriverInformation -> [(DVST.VehicleServiceTier, Bool)] -> Maybe (Bool, Bool, Bool)
tripTypeSwitches rules driverInfo driverTiers =
  if result == stored || result == (False, False, False) then Nothing else Just result
  where
    stored = (driverInfo.canSwitchToRental, driverInfo.canSwitchToInterCity, driverInfo.canSwitchToIntraCity)
    (rental, interCity, intraCity) = SVST.resultingTripTypeSwitches driverInfo driverTiers (toggleValue DDPP.Rental rules) (toggleValue DDPP.InterCity rules) (toggleValue DDPP.IntraCity rules)
    hold preference storedValue new = if any (\rule -> rule.preference == preference && isNothing rule.value) rules then storedValue else new
    result = (hold DDPP.Rental driverInfo.canSwitchToRental rental, hold DDPP.InterCity driverInfo.canSwitchToInterCity interCity, hold DDPP.IntraCity driverInfo.canSwitchToIntraCity intraCity)

-- | On the active fleet association, the flag dispatch reads; "on" can't hold while the fleet owner has it off.
applyCashRide :: ApplyFlow m r => Person -> [DDPP.PreferenceRule] -> m Bool
applyCashRide driver rules = case toggleValue DDPP.CashRide rules of
  Nothing -> pure False
  Just enable ->
    QFDA.findByDriverId driver.id True >>= \case
      Nothing -> pure False
      Just association -> do
        (current, ownerFlag) <- cashRideState association
        let write = current /= enable && not (enable && ownerFlag == Just False)
        when write $ QFDA.updateEnableCashRideForAssociations (Just enable) 1 [association]
        pure write
