module SharedLogic.DriverPreferencePolicy
  ( PolicyFlow,
    DriverPreferenceLocks (..),
    DriverPreferenceUpdate (..),
    TierUpdate (..),
    noPreferenceUpdate,
    DriverRecords (..),
    LockedDriver (..),
    getDriverPreferenceLocks,
    withPreferenceLocks,
    findWithPreferenceLocks,
    hasTierSelected,
    lockCashRide,
    valueToSave,
    enforcePreferenceLocks,
    preferenceControls,
    isLockedOrHidden,
    saveDriverPrefLock,
    validatePreferencePolicy,
    validateCampaignPolicy,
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
import qualified Domain.Types.DriverPreferenceLock as DPL
import Domain.Types.DriverPreferencePolicy
import qualified Domain.Types.FleetDriverAssociation as Fields
import qualified Domain.Types.FleetOwnerInformation as Fields
import Domain.Types.Lockable (lockable, ownValue)
import qualified Domain.Types.Merchant as DM
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import Domain.Types.Person (Person)
import qualified Domain.Types.Person as Fields
import qualified Domain.Types.TransporterConfig as Fields
import qualified Domain.Types.Vehicle as DV
import qualified Domain.Types.VehicleRegistrationCertificate as Fields
import qualified Domain.Types.VehicleServiceTier as DVST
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
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.DriverOnboarding as SDO
import qualified SharedLogic.DriverPool.AreaPreference as AreaPref
import SharedLogic.DriverPreferenceLocks
import SharedLogic.Finance.WalletAccount (getWalletBalanceByOwner)
import qualified SharedLogic.VehicleServiceTier as SVST
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverPreferenceLock as QDPL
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

enforcePreferenceLocks ::
  PolicyFlow m r =>
  Person ->
  Id MerchantOperatingCity ->
  DriverPreferenceUpdate ->
  m DriverPreferenceLocks
enforcePreferenceLocks driver cityId update = do
  fleetPolicy <- getDriverPreferenceLocks driver cityId
  let mbDriverInfo = fleetPolicy.driverInfo
      lockOf p = find (\rule -> rule.preference == p && rule.mode == Locked) fleetPolicy.policy.rules
      tripTypes = [Rental, InterCity, IntraCity]
      sentTripType = any (isJust . sentValue) tripTypes
      hasLocks = any ((/= CashRide) . (.preference)) fleetPolicy.policy.rules || not (null fleetPolicy.policy.hidden)
  -- Main's rule for active fleet drivers outside the policy gate (onboarding_as not FLEET_DRIVER).
  when (isJust (sentValue CashRide) && isNothing fleetPolicy.fleetAssociation) $
    QFDA.findByDriverId driverId True >>= mapM_ (\_ -> throwError cashRideManagedByFleet)
  -- A change is judged against what the driver has with the locks applied: their own rows may differ.
  mbVehicle <- if hasLocks then QVehicle.findById driverId else pure Nothing
  mbEffective <- forM (DriverRecords driver <$> mbDriverInfo <*> mbVehicle) (applyPreferenceLocks fleetPolicy)
  let mbEffectiveInfo = maybe mbDriverInfo (\locked -> Just locked.records.driverInfo) mbEffective
      mbEffectiveVehicle = (\locked -> locked.records.vehicle) <$> mbEffective
      effectiveDriver = maybe driver (\locked -> locked.records.person) mbEffective
  toggles <-
    if update.resolvesTripTypes && sentTripType && any (isJust . lockOf) tripTypes
      then do
        served <- maybe (pure []) (servedTiers driverId cityId mbEffectiveInfo) mbEffectiveVehicle
        let (rental, interCity, intraCity) = case mbEffectiveInfo of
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
      ServiceTier -> breaksAutoAssignLock effectiveDriver mbEffectiveInfo mbEffectiveVehicle rule
      CashRide -> pure True -- main rejects any cash-ride write by a fleet driver, even a no-change resend
      _ -> do
        current <- currentValue effectiveDriver mbEffectiveInfo mbEffectiveVehicle p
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
        -- The driver-facing reject text is data-driven: the lock rule's ops message when it opts to
        -- show it, else a default. One generic error code (DRIVER_PREFERENCE_LOCKED) for every
        -- preference, so neither this case nor the app needs a per-preference branch for a new one.
        mbRule = lockOf preference
        lockMsg = if maybe False (.showToDriver) mbRule then mbRule >>= (.message) else Nothing
        defaultMsg = "Your " <> manager <> " manages this setting"
    case preference of
      CashRide -> throwError cashRideManagedByFleet
      AreaPreference | not byCampaign -> throwError AreaPreferenceDisabledByFleet
      _ -> throwError $ DriverPreferenceLocked (fromMaybe defaultMsg lockMsg)
  pure fleetPolicy
  where
    driverId = driver.id
    sentValue p = join (lookup p update.toggles)
    cashRideManagedByFleet = InvalidRequest "Cash ride preference is managed by your fleet"
    currentValue (effectiveDriver :: Person) (mbInfo :: Maybe DI.DriverInformation) (mbVehicle :: Maybe DV.Vehicle) = \case
      AirConditioned -> pure $ (\vehicle -> ownValue vehicle.airConditioned /= Just False) <$> mbVehicle
      Rental -> pure $ ownValue . (.canSwitchToRental) <$> mbInfo
      InterCity -> pure $ ownValue . (.canSwitchToInterCity) <$> mbInfo
      IntraCity -> pure $ ownValue . (.canSwitchToIntraCity) <$> mbInfo
      AreaPreference -> Just . AreaPref.isAreaPreferenceEnabled <$> Yudhishthira.filterExpiredTags (fromMaybe [] effectiveDriver.driverTag)
      _ -> pure Nothing
    breaksAutoAssignLock (effectiveDriver :: Person) mbInfo (mbVehicle :: Maybe DV.Vehicle) (rule :: PreferenceRule) = do
      liveTags <- Yudhishthira.filterExpiredTags (fromMaybe [] effectiveDriver.driverTag)
      served <- maybe (pure []) (servedTiers driverId cityId mbInfo) mbVehicle
      let protected =
            [ tier.serviceTierType
              | (tier, isUsageRestricted) <- served,
                not isUsageRestricted,
                Yudhishthira.elemTagValue (LYT.TagName "AutoAssign") (show tier.serviceTierType) liveTags
            ]
          changesProtectedTier vehicle tierUpdate =
            let isSelectedNow = tierUpdate.tier `elem` ownValue vehicle.selectedServiceTiers
                isAutoAcceptNow = tierUpdate.tier `elem` fromMaybe [] (ownValue vehicle.selectedAutoAcceptTiers)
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
  DriverPreferenceLocks ->
  [LYT.TagNameValueExpiry] ->
  [(DVST.VehicleServiceTier, Bool)] ->
  [PreferenceControl]
preferenceControls fleetPolicy liveTags driverTiers =
  [ PreferenceControl p (isJust lock) (p `elem` fleetPolicy.policy.hidden) (lock >>= (.value)) lockedTiers (lock >>= (.message)) (maybe False (.showToDriver) lock)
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

isLockedOrHidden :: DriverPreference -> DriverPreferenceLocks -> Bool
isLockedOrHidden p fleetPolicy =
  p `elem` fleetPolicy.policy.hidden
    || any (\rule -> rule.preference == p && rule.mode == Locked) fleetPolicy.policy.rules

-- | What to save for a preference the driver sent. When a lock with a value governs it, the guard let through only
-- the lock's own value (the app sends the screen back as shown), so the driver's own value is kept: saving the lock's
-- value would make it the driver's choice and outlive the lock.
valueToSave :: DriverPreferenceLocks -> DriverPreference -> Maybe Bool -> Maybe Bool
valueToSave locks p sent = if isJust (lockedToggle locks p) then Nothing else sent

-- | Upsert the lock row of a fleet or campaign. Dispatch and the driver APIs read it from there, so no driver is written.
-- Higher priority wins when a driver is under several. Validate the policy before writing anything else of the caller's.
saveDriverPrefLock ::
  (EsqDBFlow m r, CacheFlow m r, MonadFlow m) =>
  Id DM.Merchant ->
  Id MerchantOperatingCity ->
  DPL.LockerType ->
  Text ->
  Int ->
  Maybe PreferencePolicy ->
  m ()
saveDriverPrefLock merchantId cityId lockerType lockerId priority mbNew = do
  mbExisting <- QDPL.findByLockerTypeAndLockerId lockerType lockerId
  -- Without a policy an existing row is emptied, not left as it was: the row is the only record of what the locker locks.
  whenJust (maybe (PreferencePolicy [] [] <$ mbExisting) Just mbNew) $ \new -> do
    now <- getCurrentTime
    rowId <- maybe generateGUID (pure . (.id)) mbExisting
    let row =
          DPL.DriverPreferenceLock
            { id = rowId,
              lockerType = lockerType,
              lockerId = lockerId,
              policy = new,
              priority = priority,
              merchantId = merchantId,
              merchantOperatingCityId = cityId,
              createdAt = maybe now (.createdAt) mbExisting,
              updatedAt = now
            }
    maybe (QDPL.create row) (const (QDPL.updateByPrimaryKey row)) mbExisting
  markLockerChanged lockerId

validatePreferencePolicy :: MonadFlow m => PreferencePolicy -> m ()
validatePreferencePolicy policy =
  whenJust (listToMaybe (policyErrors policy)) $ throwError . InvalidPreferencePolicy
  where
    policyErrors :: PreferencePolicy -> [Text]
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
        <> [ "Rental, InterCity and IntraCity can't all be locked off: a driver needs a trip type"
             | all (\p -> any (\rule -> rule.preference == p && rule.mode == Locked && rule.value == Just (ToggleValue False)) new.rules) [Rental, InterCity, IntraCity]
           ]
        <> [ show rule.preference <> ": showToDriver needs a non-empty message"
             | rule <- new.rules,
               rule.showToDriver,
               maybe True T.null rule.message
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
      validatePreferencePolicy policy
      pure policy
  where
    -- Dispatch reads cash ride from the fleet, so a campaign can't govern it.
    campaignErrors policy =
      [ "A campaign can't lock or hide CashRide"
        | CashRide `elem` policy.hidden || any ((== CashRide) . (.preference)) policy.rules
      ]
        <> ["A campaign's rules must be Locked" | any ((/= Locked) . (.mode)) policy.rules]

withDriverTierLock :: PolicyFlow m r => Id Person -> m a -> m a
withDriverTierLock driverId action = attempt (10 :: Int)
  where
    -- Wallet strip, tier POST and dispatch hold this lock briefly: wait for them instead of skipping the policy.
    attempt triesLeft =
      Redis.whenWithLockRedisAndReturnValue (SVST.selectedServiceTiersLockKey driverId) 10 action >>= \case
        Right result -> pure result
        Left _ | triesLeft > 1 -> liftIO (threadDelay 500000) >> attempt (triesLeft - 1)
        Left _ -> throwError (InternalError $ "Driver lock busy: " <> driverId.getId)

-- | Writes the fleet's join defaults to a driver who joins it.
applyFleetPolicy :: PolicyFlow m r => Bool -> DriverPreferenceLocks -> Person -> m Bool
applyFleetPolicy onJoin fleetPolicy driver = do
  -- Other locks are applied when read, not written. Cash ride is written: it lives on the fleet association, not on the driver.
  let rules = [rule | rule <- fleetPolicy.policy.rules, (onJoin && rule.mode == DefaultOnJoin) || (rule.mode == Locked && rule.preference == CashRide)]
      valueOf p = find ((== p) . (.preference)) rules >>= (.value)
      toggle p = case valueOf p of Just (ToggleValue v) -> Just v; _ -> Nothing
  -- Only a campaign's AC lock turns AC on; a fleet's only turns it off.
  acChanged <-
    maybe (pure False) writeAc (mfilter (\acOn -> not acOn || fleetPolicy.campaignMember) (toggle AirConditioned))
  tiersChanged <- if valueOf ServiceTier == Just AutoAssignTiers then addAutoAssignTiers else pure False
  tripTypesChanged <-
    if any (isJust . toggle) [Rental, InterCity, IntraCity]
      then writeTripTypes fleetPolicy.policy.rules (toggle Rental) (toggle InterCity) (toggle IntraCity)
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
        Just vehicle | (ownValue vehicle.airConditioned /= Just False) /= acOn -> do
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
              let acVehicle = vehicle {DV.airConditioned = lockable (Just acOn)}
              SVST.recomputeSelectedServiceTiers driverInfo (Just acVehicle) Nothing (Just cityTiers) driverId cityId
              True <$ QVehicle.updateAirConditioned (lockable (Just acOn)) Nothing driver.id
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
              selected = DL.nub (ownValue vehicle.selectedServiceTiers <> selectable)
              autoAcceptNow = fromMaybe [] (ownValue vehicle.selectedAutoAcceptTiers)
              withAutoAccept = DL.nub (autoAcceptNow <> allowed)
              tiersChanged = selected /= ownValue vehicle.selectedServiceTiers || withAutoAccept /= autoAcceptNow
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
              finalRental = if isLockedWithoutValue Rental then ownValue info.canSwitchToRental else newRental
              finalInterCity = if isLockedWithoutValue InterCity then ownValue info.canSwitchToInterCity else newInterCity
              finalIntraCity = if isLockedWithoutValue IntraCity then ownValue info.canSwitchToIntraCity else newIntraCity
              current = (ownValue info.canSwitchToRental, ownValue info.canSwitchToInterCity, ownValue info.canSwitchToIntraCity)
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
