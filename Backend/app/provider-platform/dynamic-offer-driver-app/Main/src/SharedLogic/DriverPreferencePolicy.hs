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
    isNewerPolicySaved,
    applyFleetPolicy,
  )
where

import qualified Dashboard.Common as DC
import qualified Data.Aeson as A
import qualified Data.List as DL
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
  { fleetAssociation :: Maybe DFDA.FleetDriverAssociation,
    policy :: PreferencePolicy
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
noPreferenceUpdate = DriverPreferenceUpdate {toggles = [], tierUpdates = [], rebuildsTiers = False, resolvesTripTypes = False, tagName = Nothing}

getFleetPolicyForDriver ::
  (MonadFlow m, IJBeamFlow.BeamFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, CacheFlow m r) =>
  Id Person ->
  Id MerchantOperatingCity ->
  m FleetPolicyForDriver
getFleetPolicyForDriver driverId cityId = do
  campaign <- MgCampaign.resolveMgPerkSource cityId =<< QDI.findById driverId
  mbAssociation <- QFDA.findByDriverId driverId True
  mbFleetConfig <- fmap join . forM mbAssociation $ \a ->
    mfilter ((== Just cityId) . (.merchantOperatingCityId)) <$> QFC.findByPrimaryKey (Id a.fleetOwnerId)
  let fleetPolicy = addDefaultCashRideLock (mbFleetConfig >>= (.preferencePolicy))
      governs p = case campaign of
        MgCampaign.CampaignMember {} -> p == CashRide
        MgCampaign.UseNoCampaign -> True
  pure
    FleetPolicyForDriver
      { fleetAssociation = mbAssociation,
        policy =
          if isNothing mbAssociation
            then PreferencePolicy [] []
            else PreferencePolicy (filter governs fleetPolicy.hidden) (filter (governs . (.preference)) fleetPolicy.rules)
      }

enforceFleetPolicy :: PolicyFlow m r => Id Person -> Id MerchantOperatingCity -> DriverPreferenceUpdate -> m FleetPolicyForDriver
enforceFleetPolicy driverId cityId update = do
  fleetPolicy <- getFleetPolicyForDriver driverId cityId
  let lockOf p = find (\rule -> rule.preference == p && rule.mode == Locked) fleetPolicy.policy.rules
      tripTypes = [Rental, InterCity, IntraCity]
      sentTripType = any (\p -> isJust (join (lookup p update.toggles))) tripTypes
  toggles <-
    if update.resolvesTripTypes && sentTripType && any (isJust . lockOf) tripTypes
      then do
        mbDriverInfo <- QDI.findById driverId
        mbVehicle <- QVehicle.findById driverId
        servedTiers <- maybe (pure []) (\vehicle -> SVST.fetchVehicleTierForDriverWithUsageRestriction SVST.AllowedVariants mbDriverInfo (Just vehicle) Nothing Nothing driverId cityId) mbVehicle
        let (resolvedRental, resolvedInterCity, resolvedIntraCity) = case mbDriverInfo of
              Just info -> SVST.resultingTripTypeSwitches info servedTiers (sentValue Rental) (sentValue InterCity) (sentValue IntraCity)
              Nothing -> (False, False, False)
            otherToggles = filter (\(preference, _) -> preference `notElem` tripTypes) update.toggles
        pure $ otherToggles <> [(Rental, Just resolvedRental), (InterCity, Just resolvedInterCity), (IntraCity, Just resolvedIntraCity)]
      else pure update.toggles
  let sent p = join (lookup p toggles)
      sendsTiers = not (null update.tierUpdates) || update.rebuildsTiers || update.tagName == Just "AutoAssign"
      sentPreferences = [p | (p, Just _) <- toggles] <> [ServiceTier | sendsTiers]
  blocked <- flip filterM sentPreferences $ \p -> case (p `elem` fleetPolicy.policy.hidden, lockOf p) of
    (True, _) -> pure True
    (_, Nothing) -> pure False
    (_, Just rule) -> case p of
      ServiceTier -> breaksAutoAssignLock rule
      _ -> do
        current <- currentValue fleetPolicy.fleetAssociation p
        restricted <- if p == AirConditioned && sent p == Just False then hasAcRestriction else pure False
        let towardLock = case rule.value of
              Just (ToggleValue lockedValue) -> sent p == Just lockedValue
              _ -> False
        pure $ maybe False (\c -> sent p /= Just c && not towardLock && not restricted) current
  whenJust (listToMaybe blocked) $ \preference -> do
    logInfo $ "Rejected a driver change to fleet-governed preference " <> show preference
    case preference of
      ServiceTier -> throwError ServiceTierLockedByFleet
      CashRide -> throwError $ InvalidRequest "Cash ride preference is managed by your fleet"
      AreaPreference -> throwError AreaPreferenceDisabledByFleet
      _ -> throwError PreferenceLockedByFleet
  pure fleetPolicy
  where
    sentValue p = join (lookup p update.toggles)
    hasAcRestriction = maybe False ((/= DI.NoRestriction) . (.acUsageRestrictionType)) <$> QDI.findById driverId
    currentValue mbAssociation = \case
      AirConditioned -> fmap ((/= Just False) . (.airConditioned)) <$> QVehicle.findById driverId
      Rental -> fmap (.canSwitchToRental) <$> QDI.findById driverId
      InterCity -> fmap (.canSwitchToInterCity) <$> QDI.findById driverId
      IntraCity -> fmap (.canSwitchToIntraCity) <$> QDI.findById driverId
      AreaPreference -> do
        person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
        Just . AreaPref.isAreaPreferenceEnabled <$> Yudhishthira.filterExpiredTags (fromMaybe [] person.driverTag)
      CashRide -> case mbAssociation of
        Nothing -> pure Nothing
        Just association -> do
          ownerFlag <- (>>= (.enableCashRide)) <$> QFOI.findByPrimaryKey (Id association.fleetOwnerId)
          now <- getCurrentTime
          pure (Just (QFDA.effectiveEnableCashRide now Nothing (Just association) ownerFlag))
      _ -> pure Nothing
    breaksAutoAssignLock rule = do
      person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      liveTags <- Yudhishthira.filterExpiredTags (fromMaybe [] person.driverTag)
      mbInfo <- QDI.findById driverId
      mbVehicle <- QVehicle.findById driverId
      served <- maybe (pure []) (\v -> SVST.fetchVehicleTierForDriverWithUsageRestriction SVST.AllowedVariants mbInfo (Just v) Nothing Nothing driverId cityId) mbVehicle
      let protected =
            [ tier.serviceTierType
              | (tier, isUsageRestricted) <- served,
                not isUsageRestricted,
                Yudhishthira.elemTagValue (LYT.TagName "AutoAssign") (show tier.serviceTierType) liveTags
            ]
          changesProtectedTier vehicle tierUpdate =
            let isSelectedNow = tierUpdate.tier `elem` vehicle.selectedServiceTiers
                isAutoAcceptNow = tierUpdate.tier `elem` fromMaybe [] vehicle.selectedAutoAcceptTiers
                turnsOff = (isSelectedNow && not tierUpdate.isSelected) || (isAutoAcceptNow && tierUpdate.autoAccept == Just False)
                changesAnything = tierUpdate.isSelected /= isSelectedNow || maybe False (/= isAutoAcceptNow) tierUpdate.autoAccept
             in tierUpdate.tier `elem` protected && (turnsOff || (rule.value /= Just AutoAssignTiers && changesAnything))
      pure $
        update.tagName == Just "AutoAssign"
          || (update.rebuildsTiers && not (null protected))
          || maybe False (\vehicle -> any (changesProtectedTier vehicle) update.tierUpdates) mbVehicle

preferenceControls :: FleetPolicyForDriver -> [LYT.TagNameValueExpiry] -> [(DVST.VehicleServiceTier, Bool)] -> [PreferenceControl]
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
  p `elem` fleetPolicy.policy.hidden || any (\rule -> rule.preference == p && rule.mode == Locked) fleetPolicy.policy.rules

addDefaultCashRideLock :: Maybe PreferencePolicy -> PreferencePolicy
addDefaultCashRideLock mbPolicy = stored {rules = stored.rules <> [cashRideLock | CashRide `notElem` map (.preference) stored.rules]}
  where
    stored = fromMaybe (PreferencePolicy [] []) mbPolicy
    cashRideLock = PreferenceRule {preference = CashRide, mode = Locked, value = Nothing}

isNewerPolicySaved :: Redis.HedisFlow m r => Text -> Integer -> m Bool
isNewerPolicySaved fleetOwnerId generation = maybe False (> generation) <$> Redis.get (policyGenerationKey fleetOwnerId)

policyGenerationKey :: Text -> Text
policyGenerationKey fleetOwnerId = "PreferencePolicy:Generation:FleetOwnerId-" <> fleetOwnerId

saveFleetPolicy ::
  (EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, SchedulerFlow r, HasField "blackListedJobs" r [Text]) =>
  Id DM.Merchant ->
  Id MerchantOperatingCity ->
  Id Person ->
  Maybe PreferencePolicy ->
  Maybe PreferencePolicy ->
  m a ->
  m a
saveFleetPolicy merchantId cityId fleetOwnerId mbStored mbNew otherWrites = do
  whenJust (mbNew >>= listToMaybe . policyErrors) $ throwError . InvalidPreferencePolicy
  result <- otherWrites
  whenJust mbNew $ \new -> do
    QFC.updatePreferencePolicy (Just new) fleetOwnerId
    when (addDefaultCashRideLock mbStored /= addDefaultCashRideLock (Just new)) $ do
      generation <- Redis.incr (policyGenerationKey fleetOwnerId.getId)
      when (any (\rule -> rule.mode == Locked && isJust rule.value) new.rules) $
        JC.createJobIn @_ @'ApplyPreferencePolicy (Just merchantId) (Just cityId) 0 $
          ApplyPreferencePolicyJobData fleetOwnerId.getId merchantId cityId Nothing 1 generation
  pure result
  where
    policyErrors new =
      ["Duplicate rule for " <> show p | let ps = map (.preference) new.rules, p <- DL.nub (ps DL.\\ DL.nub ps)]
        <> [show p <> " can't be hidden" | p <- new.hidden, p /= AreaPreference]
        <> ["TripDistance can't be locked" | rule <- new.rules, rule.preference == TripDistance, rule.mode == Locked]
        <> [show rule.preference <> ": a DefaultOnJoin rule needs a value" | rule <- new.rules, rule.mode == DefaultOnJoin, isNothing rule.value, rule.preference /= CashRide]
        <> [ show rule.preference <> " takes " <> (if rule.preference == ServiceTier then "AutoAssignTiers" else "a ToggleValue")
             | rule <- new.rules,
               Just v <- [rule.value],
               (v == AutoAssignTiers) /= (rule.preference == ServiceTier)
           ]

applyFleetPolicy :: PolicyFlow m r => Bool -> FleetPolicyForDriver -> Person -> m Bool
applyFleetPolicy onJoin fleetPolicy driver = do
  let rules = [rule | rule <- fleetPolicy.policy.rules, rule.mode == Locked || onJoin]
      valueOf p = find ((== p) . (.preference)) rules >>= (.value)
      toggle p = case valueOf p of Just (ToggleValue v) -> Just v; _ -> Nothing
  acChanged <- case toggle AirConditioned of
    Just False -> turnAcOff
    _ -> pure False
  tiersChanged <- if valueOf ServiceTier == Just AutoAssignTiers then addAutoAssignTiers else pure False
  tripTypesChanged <-
    if any (isJust . toggle) [Rental, InterCity, IntraCity] then writeTripTypes rules (toggle Rental) (toggle InterCity) (toggle IntraCity) else pure False
  areaChanged <- maybe (pure False) (writePreferenceTag AreaPref.areaPreferenceEnabledTagName) (toggle AreaPreference)
  tripDistanceChanged <- maybe (pure False) (writePreferenceTag AreaPref.distancePreferenceEnabledTagName) (toggle TripDistance)
  cashRideChanged <- maybe (pure False) (writeCashRide fleetPolicy.fleetAssociation) (toggle CashRide)
  let changed = or [acChanged, tiersChanged, tripTypesChanged, areaChanged, tripDistanceChanged, cashRideChanged]
  logInfo $ "Fleet preference policy for driver " <> driver.id.getId <> ": " <> if changed then "applied" else "nothing to change"
  pure changed
  where
    cityId = driver.merchantOperatingCityId
    turnAcOff =
      QVehicle.findById driver.id >>= \case
        Just vehicle | vehicle.airConditioned /= Just False -> do
          driverInfo <- QDI.findById driver.id
          cityTiers <- CQVST.findAllByMerchantOpCityId cityId Nothing
          QRC.findLastVehicleRCWrapper vehicle.registrationNo >>= mapM_ (QRC.updateAirConditioned (Just False) . (.id))
          SVST.recomputeSelectedServiceTiers driverInfo (Just vehicle {DV.airConditioned = Just False}) Nothing (Just cityTiers) driver.id cityId
          QVehicle.updateAirConditioned (Just False) Nothing driver.id
          pure True
        _ -> pure False
    addAutoAssignTiers = do
      driverInfo <- QDI.findById driver.id
      QVehicle.findById driver.id >>= \case
        Nothing -> pure False
        Just vehicle -> do
          served <- SVST.fetchVehicleTierForDriverWithUsageRestriction SVST.AllowedVariants driverInfo (Just vehicle) Nothing Nothing driver.id cityId
          config <- getOneConfig (TransporterConfigDimensions cityId.getId) Nothing >>= fromMaybeM (TransporterConfigNotFound cityId.getId)
          let walletGated = fromMaybe False config.driverWalletConfig.enableWalletGatedTierCheck
              autoAcceptTiers = [tier | (tier, isUsageRestricted) <- served, not isUsageRestricted, maybe False (.enabled) tier.autoAcceptanceConfig]
          walletOk <- forM autoAcceptTiers $ \tier -> case tier.autoAcceptanceConfig >>= (.minWalletBalance) of
            Just minimumBalance | walletGated -> maybe True (>= minimumBalance) <$> getWalletBalanceByOwner DRIVER driver.id.getId
            _ -> pure True
          let allowed = [tier.serviceTierType | (tier, True) <- zip autoAcceptTiers walletOk]
              autoAcceptOnly = [tier.serviceTierType | tier <- autoAcceptTiers, fmap (.mode) tier.autoAcceptanceConfig == Just DC.AutoAcceptOnly]
              selected = DL.nub (vehicle.selectedServiceTiers <> filter (\t -> t `elem` allowed || t `notElem` autoAcceptOnly) (map (.serviceTierType) autoAcceptTiers))
              autoAcceptNow = fromMaybe [] vehicle.selectedAutoAcceptTiers
              withAutoAccept = DL.nub (autoAcceptNow <> allowed)
          tags <- currentTags
          let onTag = [t | t <- map (.serviceTierType) autoAcceptTiers, not (Yudhishthira.elemTagValue (LYT.TagName "AutoAssign") (show t) tags)]
              newTags =
                if null onTag
                  then tags
                  else
                    Yudhishthira.removeTagName (Just tags) (LYT.TagNameValue "AutoAssign")
                      <> [Yudhishthira.mkTagNameValueExpiryAt (LYT.TagName "AutoAssign") (LYT.ArrayValue (DL.nub (taggedTiers tags <> map show onTag))) Nothing]
              changed = selected /= vehicle.selectedServiceTiers || withAutoAccept /= autoAcceptNow || newTags /= tags
          when (newTags /= tags) $ QPerson.updateDriverTag (Just newTags) driver.id
          when (selected /= vehicle.selectedServiceTiers || withAutoAccept /= autoAcceptNow) $
            QVehicle.updateSelectedServiceTiersAndAutoAcceptTiers selected withAutoAccept driver.id
          pure changed
    taggedTiers tags = case Yudhishthira.accessTagKey (LYT.TagName "AutoAssign") (Yudhishthira.convertTags tags) of
      Just (A.String v) -> [v]
      Just (A.Array vs) -> [v | A.String v <- V.toList vs]
      _ -> []
    writeTripTypes rules rental interCity intraCity = do
      mbDriverInfo <- QDI.findById driver.id
      mbVehicle <- QVehicle.findById driver.id
      case (mbDriverInfo, mbVehicle) of
        (Just info, Just vehicle) -> do
          servedTiers <- SVST.fetchVehicleTierForDriverWithUsageRestriction SVST.AllowedVariants mbDriverInfo (Just vehicle) Nothing Nothing driver.id cityId
          let (newRental, newInterCity, newIntraCity) = SVST.resultingTripTypeSwitches info servedTiers rental interCity intraCity
              isLockedWithoutValue preference = any (\rule -> rule.preference == preference && isNothing rule.value) rules
              finalRental = if isLockedWithoutValue Rental then info.canSwitchToRental else newRental
              finalInterCity = if isLockedWithoutValue InterCity then info.canSwitchToInterCity else newInterCity
              finalIntraCity = if isLockedWithoutValue IntraCity then info.canSwitchToIntraCity else newIntraCity
              isChanged = (finalRental, finalInterCity, finalIntraCity) /= (info.canSwitchToRental, info.canSwitchToInterCity, info.canSwitchToIntraCity)
              isAllOff = not finalRental && not finalInterCity && not finalIntraCity
              shouldWrite = isChanged && not isAllOff
          when shouldWrite $ QDI.updateRentalInterCityAndIntraCitySwitch finalRental finalInterCity finalIntraCity driver.id
          pure shouldWrite
        _ -> pure False
    currentTags = maybe [] (fromMaybe [] . (.driverTag)) <$> QPerson.findById driver.id
    writePreferenceTag name enabled = do
      tags <- currentTags
      let newTags =
            Yudhishthira.removeTagName (Just tags) (LYT.TagNameValue name)
              <> [Yudhishthira.mkTagNameValueExpiryAt (LYT.TagName name) (LYT.TextValue (AreaPref.mkEnabledTagValue enabled)) Nothing]
      when (newTags /= tags) $ QPerson.updateDriverTag (Just newTags) driver.id
      pure (newTags /= tags)
    writeCashRide mbAssociation enable = case mbAssociation of
      Nothing -> pure False
      Just association -> do
        ownerFlag <- (>>= (.enableCashRide)) <$> QFOI.findByPrimaryKey (Id association.fleetOwnerId)
        now <- getCurrentTime
        let write = QFDA.effectiveEnableCashRide now Nothing (Just association) ownerFlag /= enable && not (enable && ownerFlag == Just False)
        when write $ QFDA.updateEnableCashRideForAssociations (Just enable) 1 [association]
        pure write
