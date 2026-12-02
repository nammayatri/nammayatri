-- | Fleet driver preference locks: 'enforcePreferenceChange' before a driver write, 'readScreenLocks' for the screens,
-- 'saveFleetPolicy' for the fleet config, and 'applyRules' for system writes.
module SharedLogic.DriverPreferencePolicy
  ( -- * Driver APIs and screens
    enforcePreferenceChange,
    writeCashRide,
    readScreenLocks,
    ScreenLocks (..),
    DriverRequest (..),
    TierChange (..),

    -- * Fleet config: the save, and the GET's view (the stored policy plus the implicit cash-ride lock)
    withFleetPolicySave,
    withImplicitRules,

    -- * For FleetDriverSettings (main's apply module, whose 'applyFleetPolicy' is the one apply entry) and the job
    ContextFlow,
    ApplyFlow,
    DriverFleetContext (..),
    readDriverFleetContext,
    applyRules,
    policyRunSuperseded,
    toggleValue,
    withDriverLock,
    setTag,
    autoAssignTagName,

    -- * Pure logic, for the unit tests
    policyError,
    checkPreferenceChange,
    preferenceControls,
    specFor,
    tripTypeSwitches,
    DriverSnapshot (..),
    PreferenceSpec (..),
    ValueKind (..),
    ApplyStep (..),
  )
where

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
import qualified Domain.Types.TransporterConfig as Fields
import qualified Domain.Types.Vehicle as DV
import qualified Domain.Types.VehicleRegistrationCertificate as Fields
import qualified Domain.Types.VehicleServiceTier as DVST
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance (CounterpartyType (..))
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import qualified Lib.Scheduler.JobStorageType.SchedulerType as JC
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.Allocator (AllocatorJobType (..), ApplyPreferencePolicyJobData (..))
import qualified SharedLogic.DriverPool.AreaPreference as AreaPref
import SharedLogic.Finance.WalletAccount (getWalletBalanceByOwner)
import qualified SharedLogic.IncentiveJourney.MgCampaign as MgCampaign
import qualified SharedLogic.VehicleServiceTier as SVST
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.SchedulerJob ()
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

type ApplyFlow m r =
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    FinanceBeamFlow.BeamFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r
  )

autoAssignTagName :: Text
autoAssignTagName = "AutoAssign"

data DriverFleetContext = DriverFleetContext
  { association :: Maybe DFDA.FleetDriverAssociation,
    fleetPolicy :: Maybe DDPP.PreferencePolicy,
    campaignMember :: Bool,
    autoAssignConfig :: Maybe DFC.AutoAssignConfig,
    -- | The fleet's rules that govern the driver: a campaign member keeps only the fleet-owned ones.
    fleetRules :: [DDPP.PreferenceRule]
  }

type TripSwitches = (Maybe Bool, Maybe Bool, Maybe Bool)

-- | A driver request that can move a preference. tierRebuild: the profile update rebuilds the vehicle's tiers.
data DriverRequest
  = ProfileUpdate {enableCashRide :: Maybe Bool, tripDistanceSent :: Bool, tierRebuild :: Maybe TripSwitches}
  | AirConditionedUpdate Bool
  | ServiceTiersUpdate {airConditioned :: Maybe Bool, switches :: TripSwitches, tiers :: [TierChange]}
  | AreaPreferenceUpdate (Maybe Bool)
  | TagUpdate Text

data TierChange = TierChange {tier :: ServiceTierType, isSelected :: Bool, autoAccept :: Maybe Bool}

data PreferenceChange = PreferenceChange
  { toggles :: [(DDPP.DriverPreference, Maybe Bool)],
    tierChanges :: [TierChange],
    legacyTierRebuild :: Bool,
    tagWrite :: Maybe Text
  }

noChange :: PreferenceChange
noChange = PreferenceChange {toggles = [], tierChanges = [], legacyTierRebuild = False, tagWrite = Nothing}

-- | The driver's current values a change is judged against. driverTags: the unexpired ones.
data DriverSnapshot = DriverSnapshot
  { driverInfo :: Maybe DI.DriverInformation,
    vehicle :: Maybe DV.Vehicle,
    driverTiers :: [(DVST.VehicleServiceTier, Bool)],
    driverTags :: [LYT.TagNameValueExpiry],
    cashRide :: Bool
  }

emptySnapshot :: DriverSnapshot
emptySnapshot = DriverSnapshot Nothing Nothing [] [] True

data ValueKind = ToggleKind | AutoAssignTiersKind
  deriving (Eq, Show)

-- | The writers, in the order they run: AC first, as it changes the tiers the later steps read.
data ApplyStep = AirConditionedStep | ServiceTierStep | TripTypesStep | AreaPreferenceStep | CashRideStep
  deriving (Eq, Ord, Show)

data PreferenceSpec = PreferenceSpec
  { lockable :: Bool,
    hideable :: Bool,
    -- | Stays the fleet's while a campaign is in charge of the driver.
    fleetOwned :: Bool,
    valueKind :: ValueKind,
    touchedBy :: PreferenceChange -> Bool,
    -- | The change moves the preference away from its Locked rule.
    violates :: DDPP.PreferenceRule -> PreferenceChange -> DriverSnapshot -> Bool,
    applyStep :: Maybe ApplyStep
  }

-- | The registry: one exhaustive entry per preference; validation, the check, the GET controls and the apply follow it.
specFor :: DDPP.DriverPreference -> PreferenceSpec
specFor preference = case preference of
  DDPP.ServiceTier -> PreferenceSpec True False False AutoAssignTiersKind tiersSent tierViolates (Just ServiceTierStep)
  DDPP.AirConditioned -> toggle {violates = acViolates, applyStep = Just AirConditionedStep}
  DDPP.Rental -> tripType (.canSwitchToRental)
  DDPP.InterCity -> tripType (.canSwitchToInterCity)
  DDPP.IntraCity -> tripType (.canSwitchToIntraCity)
  DDPP.TripDistance -> toggle {lockable = False}
  DDPP.AreaPreference -> toggle {hideable = True, violates = movedFrom areaEnabled, applyStep = Just AreaPreferenceStep}
  DDPP.CashRide -> toggle {fleetOwned = True, violates = movedFrom (Just . (.cashRide)), applyStep = Just CashRideStep}
  where
    toggle = PreferenceSpec True False False ToggleKind (isJust . sent) (\_ _ _ -> False) Nothing
    sent change = join (lookup preference change.toggles)
    tiersSent c = not (null c.tierChanges) || c.legacyTierRebuild || c.tagWrite == Just autoAssignTagName
    areaEnabled = Just . AreaPref.isAreaPreferenceEnabled . (.driverTags)
    tripType stored = toggle {violates = movedFrom (fmap stored . (.driverInfo)), applyStep = Just TripTypesStep}
    movedFrom stored rule change = maybe False (moved rule (sent change)) . stored
    -- Locked with a value allows a change toward it; without one, no change.
    moved rule requested stored = maybe False (\v -> v /= stored && Just (DDPP.ToggleValue v) /= rule.value) requested
    -- A driver restricted for AC complaints may always turn AC off. No vehicle: nothing to lock.
    acViolates rule change snapshot = case snapshot.vehicle of
      Nothing -> False
      Just v ->
        not (sent change == Just False && restricted) && moved rule (sent change) (v.airConditioned /= Just False)
      where
        restricted = maybe False ((/= DI.NoRestriction) . (.acUsageRestrictionType)) snapshot.driverInfo
    -- AutoAssignTiers: a protected tier can't be deselected or lose auto-accept. Without a value: no change to it.
    tierViolates rule change snapshot =
      change.tagWrite == Just autoAssignTagName
        || (change.legacyTierRebuild && not (null protected))
        || maybe False (\v -> any (moves v) [c | c <- change.tierChanges, c.tier `elem` protected]) snapshot.vehicle
      where
        protected = protectedTiers snapshot.driverTags snapshot.driverTiers
        moves vehicle c =
          let selectedNow = c.tier `elem` vehicle.selectedServiceTiers
              autoAcceptNow = c.tier `elem` fromMaybe [] vehicle.selectedAutoAcceptTiers
              turnsOff = (selectedNow && not c.isSelected) || (autoAcceptNow && c.autoAccept == Just False)
              changes = c.isSelected /= selectedNow || maybe False (/= autoAcceptNow) c.autoAccept
           in turnsOff || (rule.value /= Just DDPP.AutoAssignTiers && changes)

-- | Fleet drivers have never been able to change cash ride; a fleet lifts that with its own CashRide rule.
withImplicitRules :: Maybe DDPP.PreferencePolicy -> DDPP.PreferencePolicy
withImplicitRules mbPolicy = policy {DDPP.rules = policy.rules <> [cashLock | DDPP.CashRide `notElem` stated]}
  where
    policy = fromMaybe DDPP.PreferencePolicy {hidden = [], rules = []} mbPolicy
    stated = map (.preference) policy.rules
    cashLock = DDPP.PreferenceRule {preference = DDPP.CashRide, mode = DDPP.Locked, value = Nothing}

-- | fleet_config from the DB, not the city cache, so a just-saved lock holds at once. Throws on a read error.
readDriverFleetContext :: ContextFlow m r => Id Person -> Id MerchantOperatingCity -> m DriverFleetContext
readDriverFleetContext driverId cityId = do
  perkSource <- MgCampaign.resolveMgPerkSource cityId =<< QDI.findById driverId
  mbAssociation <- QFDA.findByDriverId driverId True
  mbFleetConfig <- fmap join . forM mbAssociation $ \a ->
    mfilter ((== Just cityId) . (.merchantOperatingCityId)) <$> QFC.findByPrimaryKey (Id a.fleetOwnerId)
  let context =
        DriverFleetContext
          { association = mbAssociation,
            fleetPolicy = withImplicitRules (mbFleetConfig >>= (.preferencePolicy)) <$ mbAssociation,
            campaignMember = case perkSource of
              MgCampaign.CampaignMember {} -> True
              MgCampaign.UseNoCampaign -> False,
            autoAssignConfig = case perkSource of
              MgCampaign.CampaignMember {snapshot} -> MgCampaign.mgAutoAssignConfigFromSnapshot snapshot
              MgCampaign.UseNoCampaign -> mbFleetConfig >>= (.autoAssign),
            fleetRules = []
          }
  pure context {fleetRules = [r | r <- maybe [] (.rules) context.fleetPolicy, isJust (policyFor r.preference context)]}

-- | A campaign member's fleet governs only its fleet-owned preferences (cash ride, read by dispatch from the fleet).
policyFor :: DDPP.DriverPreference -> DriverFleetContext -> Maybe DDPP.PreferencePolicy
policyFor p ctx = if ctx.campaignMember && not (specFor p).fleetOwned then Nothing else ctx.fleetPolicy

lockFor :: DDPP.DriverPreference -> DriverFleetContext -> Maybe DDPP.PreferenceRule
lockFor p ctx = find (\rule -> rule.preference == p && rule.mode == DDPP.Locked) (maybe [] (.rules) (policyFor p ctx))

isHidden :: DDPP.DriverPreference -> DriverFleetContext -> Bool
isHidden p ctx = maybe False (elem p . (.hidden)) (policyFor p ctx)

-- | What the driver's screens show. autoAcceptLocked and areaIgnored come from main's auto-assign config; areaLocked
-- is the policy hiding or locking area preference, or that config ignoring it.
data ScreenLocks = ScreenLocks
  {controls :: [DDPP.PreferenceControl], autoAcceptLocked :: Bool, areaIgnored :: Bool, areaLocked :: Bool}

-- | The one call behind a screen: reads who governs the driver and returns its locks.
readScreenLocks ::
  ContextFlow m r =>
  Id Person ->
  Id MerchantOperatingCity ->
  [LYT.TagNameValueExpiry] ->
  [(DVST.VehicleServiceTier, Bool)] ->
  m ScreenLocks
readScreenLocks driverId cityId liveTags driverTiers = do
  ctx <- readDriverFleetContext driverId cityId
  let ignored = maybe False (.disableDriverAreaAndDistancePreference) ctx.autoAssignConfig
  pure
    ScreenLocks
      { controls = preferenceControls ctx liveTags driverTiers,
        autoAcceptLocked = maybe False (not . (.allowDriverToToggle)) ctx.autoAssignConfig,
        areaIgnored = ignored,
        areaLocked = ignored || isHidden DDPP.AreaPreference ctx || isJust (lockFor DDPP.AreaPreference ctx)
      }

-- | The one call before a driver write: throws when the request moves a locked or hidden preference. Reads the
-- driver's values only when a sent preference is locked.
enforcePreferenceChange ::
  ContextFlow m r =>
  Id Person ->
  Id MerchantOperatingCity ->
  DriverRequest ->
  m DriverFleetContext
enforcePreferenceChange driverId cityId request = do
  let sent = sentIn (requestChange request emptySnapshot)
      -- Nothing sent: no read. The tier update still reads it, as its write follows the fleet's auto-assign settings.
      skipRead = null sent && case request of ServiceTiersUpdate {} -> False; _ -> True
      noFleet = DriverFleetContext Nothing Nothing False Nothing []
  context <- if skipRead then pure noFleet else readDriverFleetContext driverId cityId
  let locked = filter (\p -> isJust (lockFor p context)) sent
      withTiers = any (`elem` locked) [DDPP.ServiceTier, DDPP.Rental, DDPP.InterCity, DDPP.IntraCity]
  snapshot <- if null locked then pure emptySnapshot else readSnapshot driverId cityId withTiers
  cashOn <- case context.association of
    Just association | DDPP.CashRide `elem` locked -> fst <$> cashRideState association
    _ -> pure True
  whenJust (checkPreferenceChange context snapshot {cashRide = cashOn} request) $ \preference -> do
    logInfo $ "Rejected a driver change to fleet-locked preference " <> show preference
    case preference of
      DDPP.ServiceTier -> throwError ServiceTierLockedByFleet
      DDPP.CashRide -> throwError $ InvalidRequest "Cash ride preference is managed by your fleet"
      DDPP.AreaPreference -> throwError AreaPreferenceDisabledByFleet
      _ -> throwError PreferenceLockedByFleet
  pure context

-- | The service-tier update writes all three trip-type switches when any is sent, as it resolves them (some vehicles
-- force intracity on); before the driver is read, all three count as sent.
requestChange :: DriverRequest -> DriverSnapshot -> PreferenceChange
requestChange request snapshot = case request of
  ProfileUpdate {enableCashRide, tripDistanceSent, tierRebuild} ->
    let sentToggles = [(DDPP.CashRide, enableCashRide), (DDPP.TripDistance, True <$ guard tripDistanceSent)]
     in noChange {toggles = sentToggles <> maybe [] trip tierRebuild, legacyTierRebuild = isJust tierRebuild}
  AirConditionedUpdate acOn -> noChange {toggles = [(DDPP.AirConditioned, Just acOn)]}
  ServiceTiersUpdate {airConditioned, switches, tiers} ->
    noChange {toggles = (DDPP.AirConditioned, airConditioned) : resolved switches, tierChanges = tiers}
  AreaPreferenceUpdate enabled -> noChange {toggles = [(DDPP.AreaPreference, enabled)]}
  TagUpdate name -> noChange {tagWrite = Just name}
  where
    trip (r, ic, ia) = [(DDPP.Rental, r), (DDPP.InterCity, ic), (DDPP.IntraCity, ia)]
    resolved (r, ic, ia)
      | all isNothing [r, ic, ia] = []
      | otherwise = case snapshot.driverInfo of
        Nothing -> trip (Just False, Just False, Just False)
        Just info -> trip (justAll (SVST.resultingTripTypeSwitches info snapshot.driverTiers r ic ia))
    justAll (a, b, c) = (Just a, Just b, Just c)

-- | The first sent preference that is hidden, or locked and moved.
checkPreferenceChange :: DriverFleetContext -> DriverSnapshot -> DriverRequest -> Maybe DDPP.DriverPreference
checkPreferenceChange context snapshot request = find violates (sentIn change)
  where
    change = requestChange request snapshot
    violates p =
      isHidden p context
        || maybe False (\rule -> (specFor p).violates rule change snapshot) (lockFor p context)

sentIn :: PreferenceChange -> [DDPP.DriverPreference]
sentIn change = filter (\p -> (specFor p).touchedBy change) [minBound .. maxBound]

readSnapshot ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id Person ->
  Id MerchantOperatingCity ->
  Bool ->
  m DriverSnapshot
readSnapshot driverId city withTiers = do
  person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  driverInfo <- QDI.findById driverId
  driverTags <- Yudhishthira.filterExpiredTags (fromMaybe [] person.driverTag)
  vehicle <- QVehicle.findById driverId
  let readTiers = SVST.fetchVehicleTierForDriverWithUsageRestriction SVST.AllowedVariants driverInfo vehicle Nothing
  driverTiers <- if withTiers && isJust vehicle then readTiers Nothing driverId city else pure []
  pure DriverSnapshot {driverInfo, vehicle, driverTiers, driverTags, cashRide = True}

-- | The driver's own cash ride: a fleet driver's is the association flag dispatch reads, kept while the fleet locks it.
writeCashRide ::
  (MonadFlow m, Forkable m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  DriverFleetContext ->
  Id Person ->
  Bool ->
  m ()
writeCashRide context driverId enable = case context.association of
  Nothing -> QFDA.updateEnableCashRideForDriversWithSync (Just enable) 1 [driverId]
  Just a ->
    unless (isJust (lockFor DDPP.CashRide context)) $
      QFDA.updateEnableCashRideForAssociations (Just enable) 1 [a]

preferenceControls ::
  DriverFleetContext -> [LYT.TagNameValueExpiry] -> [(DVST.VehicleServiceTier, Bool)] -> [DDPP.PreferenceControl]
preferenceControls ctx liveTags driverTiers =
  [ DDPP.PreferenceControl p (isJust lock) (isHidden p ctx) (lock >>= (.value)) lockedTiers
    | p <- [minBound .. maxBound],
      let lock = lockFor p ctx
          lockedTiers = [t | isJust lock, t <- protectedTiers liveTags driverTiers] <$ guard (p == DDPP.ServiceTier)
  ]

policyError :: DDPP.PreferencePolicy -> Maybe Text
policyError policy =
  listToMaybe $
    ["Duplicate rule for " <> show p | p <- DL.nub (preferences DL.\\ DL.nub preferences)]
      <> [show p <> " can't be hidden" | p <- policy.hidden, not (specFor p).hideable]
      <> mapMaybe ruleError policy.rules
  where
    preferences = map (.preference) policy.rules
    ruleError rule
      | rule.mode == DDPP.Locked && not spec.lockable = Just (name <> " can't be locked")
      -- Without a value a DefaultOnJoin rule only lifts the implicit cash ride lock.
      | rule.mode == DDPP.DefaultOnJoin && isNothing rule.value && rule.preference /= DDPP.CashRide =
        Just (name <> ": a DefaultOnJoin rule needs a value")
      | maybe False ((/= spec.valueKind) . kindOf) rule.value = Just (name <> " takes a " <> show spec.valueKind)
      | otherwise = Nothing
      where
        spec = specFor rule.preference
        name = show rule.preference
    kindOf v = if v == DDPP.AutoAssignTiers then AutoAssignTiersKind else ToggleKind

generationKey :: Text -> Text
generationKey fleetOwnerId = "PreferencePolicy:Generation:FleetOwnerId-" <> fleetOwnerId

policyRunSuperseded :: Redis.HedisFlow m r => Text -> Integer -> m Bool
policyRunSuperseded fleetOwnerId generation = maybe False (> generation) <$> Redis.get (generationKey fleetOwnerId)

-- | The fleet config save around the caller's writes (like main's 'SGuard.withOnboardingAction'): rejects a bad policy
-- before any write; a changed policy stops older job runs and queues one when it has a Locked value.
withFleetPolicySave ::
  (EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, SchedulerFlow r, HasField "blackListedJobs" r [Text]) =>
  Id DM.Merchant ->
  Id MerchantOperatingCity ->
  Id Person ->
  Maybe DDPP.PreferencePolicy ->
  Maybe DDPP.PreferencePolicy ->
  m a ->
  m a
withFleetPolicySave merchantId cityId fleetOwnerId mbStored mbPolicy writes = do
  whenJust (mbPolicy >>= policyError) $ throwError . InvalidPreferencePolicy
  result <- writes
  whenJust mbPolicy $ \policy -> do
    QFC.updatePreferencePolicy (Just policy) fleetOwnerId
    when (withImplicitRules mbStored /= withImplicitRules (Just policy)) $ do
      generation <- Redis.incr (generationKey fleetOwnerId.getId)
      when (any (\rule -> rule.mode == DDPP.Locked && isJust rule.value) policy.rules) $
        JC.createJobIn @_ @'ApplyPreferencePolicy (Just merchantId) (Just cityId) 0 $
          ApplyPreferencePolicyJobData fleetOwnerId.getId merchantId cityId Nothing 1 generation
  pure result

-- | Writes the rules' values under the driver lock, in 'ApplyStep' order. A rule without a value only holds its
-- trip-type switch. Skips when @stillCurrent@ is False under the lock.
applyRules :: ApplyFlow m r => m Bool -> Person -> [DDPP.PreferenceRule] -> m Bool
applyRules stillCurrent driver rules
  | not (any (isJust . (.value)) rules) = pure False
  | otherwise = withDriverLock driver.id $ do
    current <- stillCurrent
    changed <- if current then runSteps steps =<< readState else pure False
    let outcome = if not current then "superseded" else if changed then "applied" else "nothing to change"
    logInfo $ "Fleet preference policy for driver " <> driver.id.getId <> ": " <> outcome
    pure changed
  where
    steps = DL.sort (DL.nub [s | r <- rules, isJust r.value, Just s <- [(specFor r.preference).applyStep]])
    withTiers = any (`elem` steps) [ServiceTierStep, TripTypesStep]
    readState = if all (`elem` [AreaPreferenceStep, CashRideStep]) steps then pure emptySnapshot else readSnapshot driver.id cityId withTiers
    cityId = driver.merchantOperatingCityId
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
        -- The same tag the driver's own area switch writes.
        AreaPreferenceStep -> case toggleValue DDPP.AreaPreference rules of
          Just enabled -> do
            tags <- maybe [] (fromMaybe [] . (.driverTag)) <$> QPerson.findById driver.id
            let newTags = setTag AreaPref.areaPreferenceEnabledTagName (LYT.TextValue (AreaPref.mkEnabledTagValue enabled)) tags
            (newTags /= tags) <$ when (newTags /= tags) (QPerson.updateDriverTag (Just newTags) driver.id)
          Nothing -> pure False
        CashRideStep -> applyCashRide driver rules
      -- AC moves the vehicle's tiers, so the later steps read them again.
      next <- if step == AirConditionedStep && changed then readState else pure snapshot
      (changed ||) <$> runSteps rest next

-- | Only AC off is written: a fleet never marks a vehicle as AC, so an AC-on lock only stops the driver turning it off.
applyAirConditioned :: ApplyFlow m r => Person -> DriverSnapshot -> [DDPP.PreferenceRule] -> m Bool
applyAirConditioned driver snapshot rules = case (toggleValue DDPP.AirConditioned rules, snapshot.vehicle) of
  (Just False, Just vehicle) | vehicle.airConditioned /= Just False -> do
    let cityId = driver.merchantOperatingCityId
        acOff = vehicle {DV.airConditioned = Just False}
    cityTiers <- CQVST.findAllByMerchantOpCityId cityId Nothing
    QRC.findLastVehicleRCWrapper vehicle.registrationNo >>= mapM_ (QRC.updateAirConditioned (Just False) . (.id))
    SVST.recomputeSelectedServiceTiers snapshot.driverInfo (Just acOff) Nothing (Just cityTiers) driver.id cityId
    -- Last, so a run that fails before it is redone in full on retry.
    QVehicle.updateAirConditioned (Just False) Nothing driver.id
    pure True
  _ -> pure False

-- | Adds the protected tiers, wallet-gated as the driver's own service-tier update. Never removes.
applyServiceTiers :: ApplyFlow m r => Person -> DriverSnapshot -> m Bool
applyServiceTiers driver snapshot = case snapshot.vehicle of
  Just vehicle -> do
    let city = driver.merchantOperatingCityId.getId
    config <- getOneConfig (TransporterConfigDimensions city) Nothing >>= fromMaybeM (TransporterConfigNotFound city)
    let protected = protectedTiers snapshot.driverTags snapshot.driverTiers
        walletGate = fromMaybe False config.driverWalletConfig.enableWalletGatedTierCheck
    additions <- forM [tier | (tier, _) <- snapshot.driverTiers, tier.serviceTierType `elem` protected] $ \tier -> do
      let autoAccept = maybe False (.enabled) tier.autoAcceptanceConfig
          autoAcceptOnly = autoAccept && fmap (.mode) tier.autoAcceptanceConfig == Just DC.AutoAcceptOnly
      -- A system write, so main's wallet-strip rule: no wallet row yet is not below the minimum (new fleet drivers).
      walletOk <- case tier.autoAcceptanceConfig >>= (.minWalletBalance) of
        Just low | walletGate && autoAccept -> maybe True (>= low) <$> getWalletBalanceByOwner DRIVER driver.id.getId
        _ -> pure True
      pure ([tier.serviceTierType | walletOk || not autoAcceptOnly], [tier.serviceTierType | walletOk && autoAccept])
    let currentAutoAccept = fromMaybe [] vehicle.selectedAutoAcceptTiers
        selected = DL.nub (vehicle.selectedServiceTiers <> concatMap fst additions)
        autoAcceptTiers = DL.nub (currentAutoAccept <> concatMap snd additions)
        changed = selected /= vehicle.selectedServiceTiers || autoAcceptTiers /= currentAutoAccept
    when changed $ QVehicle.updateSelectedServiceTiersAndAutoAcceptTiers selected autoAcceptTiers driver.id
    pure changed
  _ -> pure False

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

-- | The (rental, intercity, intracity) switches the driver's service-tier update would write for the rules' values;
-- Nothing when they don't change. A rule without a value keeps its stored switch, and all three off is never written.
tripTypeSwitches ::
  [DDPP.PreferenceRule] -> DI.DriverInformation -> [(DVST.VehicleServiceTier, Bool)] -> Maybe (Bool, Bool, Bool)
tripTypeSwitches rules info tiers = if result == stored || result == (False, False, False) then Nothing else Just result
  where
    stored@(oldR, oldIc, oldIa) = (info.canSwitchToRental, info.canSwitchToInterCity, info.canSwitchToIntraCity)
    (r, ic, ia) = resolve (sent DDPP.Rental) (sent DDPP.InterCity) (sent DDPP.IntraCity)
    resolve = SVST.resultingTripTypeSwitches info tiers
    sent p = toggleValue p rules
    hold p old new = if any (\rule -> rule.preference == p && isNothing rule.value) rules then old else new
    result = (hold DDPP.Rental oldR r, hold DDPP.InterCity oldIc ic, hold DDPP.IntraCity oldIa ia)

-- | The tiers a ServiceTier lock protects: on the live AutoAssign tag, served by the vehicle, not usage-restricted.
protectedTiers :: [LYT.TagNameValueExpiry] -> [(DVST.VehicleServiceTier, Bool)] -> [ServiceTierType]
protectedTiers liveTags driverTiers =
  [ tier.serviceTierType
    | (tier, isUsageRestricted) <- driverTiers,
      not isUsageRestricted,
      Yudhishthira.elemTagValue (LYT.TagName autoAssignTagName) (show tier.serviceTierType) liveTags
  ]

toggleValue :: DDPP.DriverPreference -> [DDPP.PreferenceRule] -> Maybe Bool
toggleValue preference rules = case find ((== preference) . (.preference)) rules >>= (.value) of
  Just (DDPP.ToggleValue v) -> Just v
  _ -> Nothing

cashRideState :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DFDA.FleetDriverAssociation -> m (Bool, Maybe Bool)
cashRideState association = do
  ownerFlag <- (>>= (.enableCashRide)) <$> QFOI.findByPrimaryKey (Id association.fleetOwnerId)
  now <- getCurrentTime
  pure (QFDA.effectiveEnableCashRide now Nothing (Just association) ownerFlag, ownerFlag)

-- | The lock helper skips the action silently on a timeout, so the IORef records whether it ran, to throw instead.
withDriverLock :: (MonadFlow m, Redis.HedisFlow m r) => Id Person -> m a -> m a
withDriverLock driverId action = do
  result <- liftIO (newIORef Nothing)
  let run = action >>= liftIO . writeIORef result . Just
  Redis.withWaitAndLockRedisWithTimeout (SVST.selectedServiceTiersLockKey driverId) 5 10 50000 run
  liftIO (readIORef result) >>= fromMaybeM (InternalError $ "Driver lock busy: " <> driverId.getId)

-- | Replaces the driver tag @name@ with this value (no expiry).
setTag :: Text -> LYT.TagValue -> [LYT.TagNameValueExpiry] -> [LYT.TagNameValueExpiry]
setTag name value tags =
  Yudhishthira.removeTagName (Just tags) (LYT.TagNameValue name) <> [Yudhishthira.mkTagNameValueExpiryAt (LYT.TagName name) value Nothing]
