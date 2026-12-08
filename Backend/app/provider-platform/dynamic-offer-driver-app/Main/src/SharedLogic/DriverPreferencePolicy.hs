module SharedLogic.DriverPreferencePolicy
  ( PolicyFlow,
    FleetPolicyForDriver (..),
    DriverPreferenceUpdate (..),
    TierUpdate (..),
    noPreferenceUpdate,
    getFleetPolicyForDriver,
    enforceFleetPolicy,
    preferenceControls,
    isLockedOrHidden,
    addDefaultCashRideLock,
    saveFleetPolicy,
    validateCampaignPolicy,
    freshChainKey,
    withDriverTierLock,
    applyFleetPolicy,
  )
where

import qualified Dashboard.Common as DC
import qualified Data.Aeson as A
import qualified Data.List as DL
import qualified Data.Text as T
import qualified Data.Vector as V
import Domain.Types.Common (ServiceTierType)
import qualified Domain.Types.DriverInformation as DI
import Domain.Types.DriverPreferencePolicy
import qualified Domain.Types.FleetConfig as Fields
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
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import qualified Lib.Scheduler.JobStorageType.SchedulerType as JC
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.Allocator (AllocatorJobType (..), ApplyPreferencePolicyJobData (..), PolicySource (..))
import qualified SharedLogic.DriverOnboarding as SDO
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

type PolicyFlow m r =
  ( MonadFlow m,
    IJBeamFlow.BeamFlow m r,
    FinanceBeamFlow.BeamFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r
  )

data FleetPolicyForDriver = FleetPolicyForDriver
  { driverInfo :: Maybe DI.DriverInformation,
    fleetAssociation :: Maybe DFDA.FleetDriverAssociation,
    policy :: PreferencePolicy,
    campaignMember :: Bool
  }

data DriverPreferenceUpdate = DriverPreferenceUpdate
  { toggles :: [(DriverPreference, Maybe Bool)],
    tierUpdates :: [TierUpdate],
    rebuildsTiers :: Bool,
    resolvesTripTypes :: Bool,
    tagName :: Maybe Text
  }

data TierUpdate = TierUpdate {tier :: ServiceTierType, isSelected :: Bool, autoAccept :: Maybe Bool}

noPreferenceUpdate :: DriverPreferenceUpdate
noPreferenceUpdate =
  DriverPreferenceUpdate
    { toggles = [],
      tierUpdates = [],
      rebuildsTiers = False,
      resolvesTripTypes = False,
      tagName = Nothing
    }

getFleetPolicyForDriver ::
  (MonadFlow m, IJBeamFlow.BeamFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, CacheFlow m r) =>
  Person ->
  Id MerchantOperatingCity ->
  m FleetPolicyForDriver
getFleetPolicyForDriver driver cityId = do
  -- Individual drivers outside any campaign stop at this one read.
  mbDriverInfo <- QDI.findById driver.id
  let isFleetDriver = (mbDriverInfo >>= (.onboardingAs)) == Just DI.FLEET_DRIVER
      hasCampaignTag = maybe False (any MgCampaign.isIjCampaignTag) driver.driverTag
  mbAssociation <- if isFleetDriver then QFDA.findByDriverId driver.id True else pure Nothing
  if isNothing mbAssociation && not hasCampaignTag
    then pure $ FleetPolicyForDriver mbDriverInfo Nothing (PreferencePolicy [] []) False
    else do
      campaign <-
        if hasCampaignTag
          then MgCampaign.resolveMgPerkSourceForPerson cityId (Just driver)
          else pure MgCampaign.UseNoCampaign
      mbFleetConfig <- fmap join . forM mbAssociation $ \association ->
        mfilter ((== Just cityId) . (.merchantOperatingCityId)) <$> QFC.findByPrimaryKey (Id association.fleetOwnerId)
      let fleetPolicy = addDefaultCashRideLock (mbFleetConfig >>= (.preferencePolicy))
          campaignPolicy =
            fromMaybe (PreferencePolicy [] []) (MgCampaign.mgPreferencePolicyValue campaign >>= decodeStoredPolicy)
          campaignMember = case campaign of
            MgCampaign.CampaignMember {} -> True
            MgCampaign.UseNoCampaign -> False
      pure $
        FleetPolicyForDriver
          mbDriverInfo
          mbAssociation
          (campaignOverFleet (isJust mbAssociation) campaignMember fleetPolicy campaignPolicy)
          campaignMember

-- | Cash ride stays the fleet's even under a campaign, as dispatch reads it from the fleet.
campaignOverFleet :: Bool -> Bool -> PreferencePolicy -> PreferencePolicy -> PreferencePolicy
campaignOverFleet inFleet campaignMember fleet campaign =
  PreferencePolicy
    (filter fromFleet fleet.hidden <> filter fromCampaign campaign.hidden)
    (filter (fromFleet . (.preference)) fleet.rules <> filter (fromCampaign . (.preference)) campaign.rules)
  where
    fromFleet p = inFleet && (not campaignMember || p == CashRide)
    fromCampaign p = campaignMember && p /= CashRide

enforceFleetPolicy ::
  PolicyFlow m r =>
  Person ->
  Id MerchantOperatingCity ->
  DriverPreferenceUpdate ->
  m FleetPolicyForDriver
enforceFleetPolicy driver cityId update = do
  fleetPolicy <- getFleetPolicyForDriver driver cityId
  let mbDriverInfo = fleetPolicy.driverInfo
      lockOf p = find (\rule -> rule.preference == p && rule.mode == Locked) fleetPolicy.policy.rules
      tripTypes = [Rental, InterCity, IntraCity]
      sentTripType = any (isJust . sentValue) tripTypes
  -- Main's rule for active fleet drivers outside the policy gate (onboarding_as not FLEET_DRIVER).
  when (isJust (sentValue CashRide) && isNothing fleetPolicy.fleetAssociation) $
    QFDA.findByDriverId driverId True >>= mapM_ (\_ -> throwError cashRideManagedByFleet)
  toggles <-
    if update.resolvesTripTypes && sentTripType && any (isJust . lockOf) tripTypes
      then do
        served <- maybe (pure []) (servedTiers driverId cityId mbDriverInfo) =<< QVehicle.findById driverId
        let (rental, interCity, intraCity) = case mbDriverInfo of
              Just info ->
                SVST.resultingTripTypeSwitches info served (sentValue Rental) (sentValue InterCity) $ sentValue IntraCity
              Nothing -> (False, False, False)
            otherToggles = filter (\(preference, _) -> preference `notElem` tripTypes) update.toggles
        pure $ otherToggles <> [(Rental, Just rental), (InterCity, Just interCity), (IntraCity, Just intraCity)]
      else pure update.toggles
  let sent p = join (lookup p toggles)
      sendsTiers = not (null update.tierUpdates) || update.rebuildsTiers || update.tagName == Just "AutoAssign"
      sentPreferences = [p | (p, Just _) <- toggles] <> [ServiceTier | sendsTiers]
  blocked <- flip filterM sentPreferences $ \p -> case (p `elem` fleetPolicy.policy.hidden, lockOf p) of
    (True, _) -> pure True
    (_, Nothing) -> pure False
    (_, Just rule) -> case p of
      ServiceTier -> breaksAutoAssignLock mbDriverInfo rule
      CashRide -> pure True -- main rejects any cash-ride write by a fleet driver, even a no-change resend
      _ -> do
        current <- currentValue fleetPolicy p
        let restricted =
              p == AirConditioned && sent p == Just False
                && maybe False ((/= DI.NoRestriction) . (.acUsageRestrictionType)) mbDriverInfo
            towardLock = case rule.value of
              Just (ToggleValue lockedValue) -> sent p == Just lockedValue
              _ -> False
        pure $ maybe False (\c -> sent p /= Just c && not towardLock && not restricted) current
  whenJust (listToMaybe blocked) $ \preference -> do
    logInfo $ "Rejected a driver change to locked preference " <> show preference
    let byCampaign = fleetPolicy.campaignMember && preference /= CashRide
        manager = if byCampaign then "campaign" else "fleet"
    case preference of
      ServiceTier -> throwError $ ServiceTierLockedByFleet manager
      CashRide -> throwError cashRideManagedByFleet
      AreaPreference | not byCampaign -> throwError AreaPreferenceDisabledByFleet
      _ -> throwError $ PreferenceLockedByFleet manager
  pure fleetPolicy
  where
    driverId = driver.id
    sentValue p = join (lookup p update.toggles)
    cashRideManagedByFleet = InvalidRequest "Cash ride preference is managed by your fleet"
    currentValue fleetPolicy = \case
      AirConditioned -> fmap ((/= Just False) . (.airConditioned)) <$> QVehicle.findById driverId
      Rental -> pure $ (.canSwitchToRental) <$> fleetPolicy.driverInfo
      InterCity -> pure $ (.canSwitchToInterCity) <$> fleetPolicy.driverInfo
      IntraCity -> pure $ (.canSwitchToIntraCity) <$> fleetPolicy.driverInfo
      AreaPreference -> do
        person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
        Just . AreaPref.isAreaPreferenceEnabled <$> Yudhishthira.filterExpiredTags (fromMaybe [] person.driverTag)
      _ -> pure Nothing
    breaksAutoAssignLock mbInfo rule = do
      person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      liveTags <- Yudhishthira.filterExpiredTags (fromMaybe [] person.driverTag)
      mbVehicle <- QVehicle.findById driverId
      served <- maybe (pure []) (servedTiers driverId cityId mbInfo) mbVehicle
      let protected =
            [ tier.serviceTierType
              | (tier, isUsageRestricted) <- served,
                not isUsageRestricted,
                Yudhishthira.elemTagValue (LYT.TagName "AutoAssign") (show tier.serviceTierType) liveTags
            ]
          changesProtectedTier vehicle tierUpdate =
            let isSelectedNow = tierUpdate.tier `elem` vehicle.selectedServiceTiers
                isAutoAcceptNow = tierUpdate.tier `elem` fromMaybe [] vehicle.selectedAutoAcceptTiers
                turnsOffAutoAccept = isAutoAcceptNow && tierUpdate.autoAccept == Just False
                turnsOff = (isSelectedNow && not tierUpdate.isSelected) || turnsOffAutoAccept
                changesAutoAccept = maybe False (/= isAutoAcceptNow) tierUpdate.autoAccept
                changesAnything = tierUpdate.isSelected /= isSelectedNow || changesAutoAccept
                onlyAddsAllowed = rule.value == Just AutoAssignTiers
             in tierUpdate.tier `elem` protected && (turnsOff || (not onlyAddsAllowed && changesAnything))
      pure $
        update.tagName == Just "AutoAssign"
          || (update.rebuildsTiers && not (null protected))
          || maybe False (\vehicle -> any (changesProtectedTier vehicle) update.tierUpdates) mbVehicle

preferenceControls ::
  FleetPolicyForDriver ->
  [LYT.TagNameValueExpiry] ->
  [(DVST.VehicleServiceTier, Bool)] ->
  [PreferenceControl]
preferenceControls fleetPolicy liveTags driverTiers =
  [ PreferenceControl p (isJust lock) (p `elem` fleetPolicy.policy.hidden) (lock >>= (.value)) lockedTiers
    | p <- [minBound .. maxBound],
      let lock = find (\rule -> rule.preference == p && rule.mode == Locked) fleetPolicy.policy.rules
          lockedTiers =
            [ tier.serviceTierType
              | isJust lock,
                (tier, isUsageRestricted) <- driverTiers,
                not isUsageRestricted,
                Yudhishthira.elemTagValue (LYT.TagName "AutoAssign") (show tier.serviceTierType) liveTags
            ]
              <$ guard (p == ServiceTier)
  ]

isLockedOrHidden :: DriverPreference -> FleetPolicyForDriver -> Bool
isLockedOrHidden p fleetPolicy =
  p `elem` fleetPolicy.policy.hidden
    || any (\rule -> rule.preference == p && rule.mode == Locked) fleetPolicy.policy.rules

addDefaultCashRideLock :: Maybe PreferencePolicy -> PreferencePolicy
addDefaultCashRideLock mbPolicy =
  stored {rules = stored.rules <> [cashRideLock | CashRide `notElem` map (.preference) stored.rules]}
  where
    stored = fromMaybe (PreferencePolicy [] []) mbPolicy
    cashRideLock = PreferenceRule {preference = CashRide, mode = Locked, value = Nothing}

saveFleetPolicy ::
  (EsqDBFlow m r, CacheFlow m r, SchedulerFlow r, HasField "blackListedJobs" r [Text]) =>
  Id DM.Merchant ->
  Id MerchantOperatingCity ->
  (a -> PolicySource) ->
  Maybe PreferencePolicy ->
  m a ->
  m a
saveFleetPolicy merchantId cityId sourceOf mbNew otherWrites = do
  whenJust (mbNew >>= listToMaybe . policyErrors) $ throwError . InvalidPreferencePolicy
  result <- otherWrites
  let source = sourceOf result
      chainKey = freshChainKey source
  whenJust mbNew $ \new -> do
    case source of
      Fleet fleetOwnerId -> QFC.updatePreferencePolicy (Just new) (Id fleetOwnerId)
      -- A campaign's policy lives in its controlFeatures, which otherWrites saved.
      Campaign _ -> pure ()
    -- Queued on every save (not only on change) so resubmitting recovers a failed queue; the key keeps one fresh chain.
    when (any (\rule -> rule.mode == Locked && isJust rule.value) new.rules) $
      whenM (Redis.tryLockRedis chainKey 3600) $
        withTryCatch "saveFleetPolicy:createJob" (queueJob source) >>= either (queueFailed chainKey) pure
  pure result
  where
    queueFailed chainKey err = do
      Redis.unlockRedis chainKey
      throwError (InternalError $ "Could not queue the policy apply: " <> show err)
    queueJob source =
      JC.createJobIn @_ @'ApplyPreferencePolicy (Just merchantId) (Just cityId) 0 $
        ApplyPreferencePolicyJobData source merchantId cityId Nothing 1
    policyErrors new =
      ["Duplicate rule for " <> show p | let ps = map (.preference) new.rules, p <- DL.nub (ps DL.\\ DL.nub ps)]
        <> [show p <> " can't be hidden" | p <- new.hidden, p /= AreaPreference]
        <> ["TripDistance can't be locked" | rule <- new.rules, rule.preference == TripDistance, rule.mode == Locked]
        <> [ show rule.preference <> ": a DefaultOnJoin rule needs a value"
             | rule <- new.rules,
               rule.mode == DefaultOnJoin,
               isNothing rule.value,
               rule.preference /= CashRide
           ]
        <> [ show rule.preference <> " takes " <> bool "a ToggleValue" "AutoAssignTiers" isServiceTier
             | rule <- new.rules,
               Just v <- [rule.value],
               let isServiceTier = rule.preference == ServiceTier,
               (v == AutoAssignTiers) /= isServiceTier
           ]

-- | The policy a campaign's controls carry, with the rules only a campaign has.
validateCampaignPolicy :: MonadFlow m => Mg.ParsedControlFeatures -> m (Maybe PreferencePolicy)
validateCampaignPolicy controls = do
  -- The label shows only while one of these perks is active ('MgCampaign.isAssuredLabelActive').
  when (controls.showAssuredLabel && isNothing controls.autoAssign && isNothing controls.poolingPriority) $
    throwError $ InvalidRequest "ShowAssuredLabel needs a perk: AutoAssign or PoolingPriority"
  forM controls.preferencePolicy $ \config -> case A.fromJSON config of
    A.Error err -> throwError $ InvalidPreferencePolicy (T.pack err)
    A.Success policy -> do
      whenJust (listToMaybe (campaignErrors policy)) $ throwError . InvalidPreferencePolicy
      pure policy
  where
    -- Dispatch reads cash ride from the fleet, so a campaign can't govern it.
    campaignErrors policy =
      [ "A campaign can't lock or hide CashRide"
        | CashRide `elem` policy.hidden || any ((== CashRide) . (.preference)) policy.rules
      ]
        <> ["A campaign's rules must be Locked" | any ((/= Locked) . (.mode)) policy.rules]

freshChainKey :: PolicySource -> Text
freshChainKey = \case
  Fleet fleetOwnerId -> "PreferencePolicy:FreshChain:FleetOwnerId-" <> fleetOwnerId
  Campaign cjmId -> "PreferencePolicy:FreshChain:CohortJourneyMappingId-" <> cjmId

withDriverTierLock :: PolicyFlow m r => Id Person -> m a -> m a
withDriverTierLock driverId action = attempt (10 :: Int)
  where
    -- Wallet strip, tier POST and dispatch hold this lock briefly: wait for them instead of skipping the policy.
    attempt triesLeft =
      Redis.whenWithLockRedisAndReturnValue (SVST.selectedServiceTiersLockKey driverId) 10 action >>= \case
        Right result -> pure result
        Left _ | triesLeft > 1 -> liftIO (threadDelay 500000) >> attempt (triesLeft - 1)
        Left _ -> throwError (InternalError $ "Driver lock busy: " <> driverId.getId)

servedTiers ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id Person ->
  Id MerchantOperatingCity ->
  Maybe DI.DriverInformation ->
  DV.Vehicle ->
  m [(DVST.VehicleServiceTier, Bool)]
servedTiers driverId cityId mbInfo vehicle =
  SVST.fetchVehicleTierForDriverWithUsageRestriction SVST.AllowedVariants mbInfo (Just vehicle) Nothing Nothing driverId $
    cityId

applyFleetPolicy :: PolicyFlow m r => Bool -> FleetPolicyForDriver -> Person -> m Bool
applyFleetPolicy onJoin fleetPolicy driver = do
  let rules = [rule | rule <- fleetPolicy.policy.rules, rule.mode == Locked || onJoin]
      valueOf p = find ((== p) . (.preference)) rules >>= (.value)
      toggle p = case valueOf p of Just (ToggleValue v) -> Just v; _ -> Nothing
  -- Only a campaign's AC lock turns AC on; a fleet's only turns it off.
  acChanged <-
    maybe (pure False) writeAc (mfilter (\acOn -> not acOn || fleetPolicy.campaignMember) (toggle AirConditioned))
  tiersChanged <- if valueOf ServiceTier == Just AutoAssignTiers then addAutoAssignTiers else pure False
  tripTypesChanged <-
    if any (isJust . toggle) [Rental, InterCity, IntraCity]
      then writeTripTypes rules (toggle Rental) (toggle InterCity) (toggle IntraCity)
      else pure False
  areaChanged <- maybe (pure False) (writePreferenceTag AreaPref.areaPreferenceEnabledTagName) (toggle AreaPreference)
  tripDistanceChanged <-
    maybe (pure False) (writePreferenceTag AreaPref.distancePreferenceEnabledTagName) (toggle TripDistance)
  cashRideChanged <- maybe (pure False) (writeCashRide fleetPolicy.fleetAssociation) (toggle CashRide)
  let changed = or [acChanged, tiersChanged, tripTypesChanged, areaChanged, tripDistanceChanged, cashRideChanged]
  logInfo $ "Fleet preference policy for driver " <> driver.id.getId <> bool ": nothing to change" ": applied" changed
  pure changed
  where
    cityId = driver.merchantOperatingCityId
    driverId = driver.id
    writeAc acOn =
      QVehicle.findById driver.id >>= \case
        Just vehicle | (vehicle.airConditioned /= Just False) /= acOn -> do
          driverInfo <- QDI.findById driver.id
          cityTiers <- CQVST.findAllByMerchantOpCityId cityId Nothing
          let thresholds =
                [ t | tier <- cityTiers, vehicle.variant `elem` tier.allowedVehicleVariant, Just t <- [tier.airConditionedThreshold]
                ]
              -- No AC threshold for the variant means it has no AC tier (non-AC hatchback, auto): never turn AC on.
              restricted info =
                null thresholds || info.acUsageRestrictionType /= DI.NoRestriction
                  || not (SDO.checkIfACAllowedForDriver info thresholds)
          if acOn && maybe True restricted driverInfo
            then False <$ logInfo ("AC on skipped for driver " <> driver.id.getId <> ": no AC tier or AC restricted")
            else do
              QRC.findLastVehicleRCWrapper vehicle.registrationNo
                >>= mapM_ (QRC.updateAirConditioned (Just acOn) . (.id))
              let acVehicle = vehicle {DV.airConditioned = Just acOn}
              SVST.recomputeSelectedServiceTiers driverInfo (Just acVehicle) Nothing (Just cityTiers) driverId cityId
              True <$ QVehicle.updateAirConditioned (Just acOn) Nothing driver.id
        _ -> pure False
    addAutoAssignTiers = do
      driverInfo <- QDI.findById driver.id
      QVehicle.findById driver.id >>= \case
        Nothing -> pure False
        Just vehicle -> do
          served <- servedTiers driver.id cityId driverInfo vehicle
          let dimensions = TransporterConfigDimensions cityId.getId
              walletBalance = getWalletBalanceByOwner DRIVER driverId.getId
          config <- getOneConfig dimensions Nothing >>= fromMaybeM (TransporterConfigNotFound cityId.getId)
          let walletGated = fromMaybe False config.driverWalletConfig.enableWalletGatedTierCheck
              autoAcceptTiers = [tier | (tier, False) <- served, maybe False (.enabled) tier.autoAcceptanceConfig]
              autoAcceptTierTypes = map (.serviceTierType) autoAcceptTiers
          walletOk <- forM autoAcceptTiers $ \tier -> case tier.autoAcceptanceConfig >>= (.minWalletBalance) of
            Just minimumBalance | walletGated -> maybe True (>= minimumBalance) <$> walletBalance
            _ -> pure True
          let allowed = [tier.serviceTierType | (tier, True) <- zip autoAcceptTiers walletOk]
              isAutoAcceptOnly tier = fmap (.mode) tier.autoAcceptanceConfig == Just DC.AutoAcceptOnly
              autoAcceptOnly = [tier.serviceTierType | tier <- autoAcceptTiers, isAutoAcceptOnly tier]
              selectable = filter (\t -> t `elem` allowed || t `notElem` autoAcceptOnly) autoAcceptTierTypes
              selected = DL.nub (vehicle.selectedServiceTiers <> selectable)
              autoAcceptNow = fromMaybe [] vehicle.selectedAutoAcceptTiers
              withAutoAccept = DL.nub (autoAcceptNow <> allowed)
              tiersChanged = selected /= vehicle.selectedServiceTiers || withAutoAccept /= autoAcceptNow
          tags <- currentTags
          let isTagged t = Yudhishthira.elemTagValue (LYT.TagName "AutoAssign") (show t) tags
              onTag = filter (not . isTagged) autoAcceptTierTypes
              taggedValue = LYT.ArrayValue (DL.nub (taggedTiers tags <> map show onTag))
              newTags =
                if null onTag
                  then tags
                  else
                    Yudhishthira.removeTagName (Just tags) (LYT.TagNameValue "AutoAssign")
                      <> [Yudhishthira.mkTagNameValueExpiryAt (LYT.TagName "AutoAssign") taggedValue Nothing]
          when (newTags /= tags) $ QPerson.updateDriverTag (Just newTags) driver.id
          when tiersChanged $ QVehicle.updateSelectedServiceTiersAndAutoAcceptTiers selected withAutoAccept driver.id
          pure (tiersChanged || newTags /= tags)
    taggedTiers tags = case Yudhishthira.accessTagKey (LYT.TagName "AutoAssign") (Yudhishthira.convertTags tags) of
      Just (A.String v) -> [v]
      Just (A.Array vs) -> [v | A.String v <- V.toList vs]
      _ -> []
    writeTripTypes rules rental interCity intraCity = do
      mbDriverInfo <- QDI.findById driver.id
      mbVehicle <- QVehicle.findById driver.id
      case (mbDriverInfo, mbVehicle) of
        (Just info, Just vehicle) -> do
          served <- servedTiers driver.id cityId mbDriverInfo vehicle
          let (newRental, newInterCity, newIntraCity) =
                SVST.resultingTripTypeSwitches info served rental interCity intraCity
              isLockedWithoutValue p = any (\rule -> rule.preference == p && isNothing rule.value) rules
              finalRental = if isLockedWithoutValue Rental then info.canSwitchToRental else newRental
              finalInterCity = if isLockedWithoutValue InterCity then info.canSwitchToInterCity else newInterCity
              finalIntraCity = if isLockedWithoutValue IntraCity then info.canSwitchToIntraCity else newIntraCity
              current = (info.canSwitchToRental, info.canSwitchToInterCity, info.canSwitchToIntraCity)
              isChanged = (finalRental, finalInterCity, finalIntraCity) /= current
              isAllOff = not finalRental && not finalInterCity && not finalIntraCity
              shouldWrite = isChanged && not isAllOff
          when shouldWrite $
            QDI.updateRentalInterCityAndIntraCitySwitch finalRental finalInterCity finalIntraCity driverId
          pure shouldWrite
        _ -> pure False
    currentTags = maybe [] (fromMaybe [] . (.driverTag)) <$> QPerson.findById driver.id
    writePreferenceTag name enabled = do
      tags <- currentTags
      let value = LYT.TextValue (AreaPref.mkEnabledTagValue enabled)
          newTags =
            Yudhishthira.removeTagName (Just tags) (LYT.TagNameValue name)
              <> [Yudhishthira.mkTagNameValueExpiryAt (LYT.TagName name) value Nothing]
      when (newTags /= tags) $ QPerson.updateDriverTag (Just newTags) driver.id
      pure (newTags /= tags)
    writeCashRide mbAssociation enable = case mbAssociation of
      Nothing -> pure False
      Just association -> do
        ownerFlag <- (>>= (.enableCashRide)) <$> QFOI.findByPrimaryKey (Id association.fleetOwnerId)
        now <- getCurrentTime
        let effective = QFDA.effectiveEnableCashRide now Nothing (Just association) ownerFlag
            write = effective /= enable && not (enable && ownerFlag == Just False)
        when write $ QFDA.updateEnableCashRideForAssociations (Just enable) 1 [association]
        pure write
