module SharedLogic.DriverPreferencePolicy
  ( PolicyFlow,
    DriverPreferenceLocks (..),
    DriverPreferenceUpdate (..),
    TierUpdate (..),
    noPreferenceUpdate,
    DriverRecords (..),
    LockedDriver (..),
    getDriverPreferenceLocks,
    resolveDriverLocks,
    applyPreferenceLocks,
    withPreferenceLocks,
    findWithPreferenceLocks,
    hasTierSelected,
    tierSelectedWith,
    lockCashRide,
    withLockedCashRide,
    lockedCashRideFlag,
    lockCashRideFlag,
    valueToSave,
    enforcePreferenceLocks,
    preferenceControls,
    isLockedOrHidden,
    managedByText,
    saveDriverPrefLock,
    saveCityPreferencePolicy,
    validateCityPolicy,
    cityPolicyErrors,
    cityLockPriority,
    cityMarkSinceFor,
    validatePreferencePolicy,
    validateCampaignPolicy,
    splitCampaignPolicy,
    defaultCampaignLockPriority,
    withDriverTierLock,
    applyFleetPolicy,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Types as AT
import qualified Data.List as DL
import qualified Data.Text as T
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
import Domain.Types.TranslationKey (storedText)
import qualified Domain.Types.TranslationKeys as TK
import qualified Domain.Types.Vehicle as DV
import qualified Domain.Types.VehicleRegistrationCertificate as Fields
import qualified Domain.Types.VehicleServiceTier as DVST
import Kernel.External.Types (Language (ENGLISH))
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.IncentiveJourney.Domain.Types.UserCohortMapping as DUCM
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import qualified Lib.IncentiveJourney.Storage.Queries.UserCohortMapping as QUCM
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.DriverPool.AreaPreference as AreaPref
import qualified SharedLogic.DriverPool.DriverPoolData as DPD
import qualified SharedLogic.DriverPool.LTSDataSync as LTSSync
import SharedLogic.DriverPreferenceLocks
import qualified SharedLogic.VehicleServiceTier as SVST
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverInformationExtra as QDIE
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

-- | What a served-tiers lock decides for a tier it covers, as the driver sees it. Nothing: the driver decides.
data LockedTier = LockedTier {selected :: Bool, autoAccept :: Maybe Bool}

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
      lockOf = lockedRule fleetPolicy.policy
      tripTypes = [Rental, InterCity, IntraCity]
      sentTripType = any (isJust . sentValue) tripTypes
      sendsTiers = not (null update.tierUpdates) || update.rebuildsTiers || update.tagName == Just "AutoAssign"
      resolvesTripTypes = update.resolvesTripTypes && sentTripType && any (isJust . lockOf) tripTypes
      checksAutoAssign = sendsTiers && isJust (lockOf ServiceTier) && ServiceTier `notElem` fleetPolicy.policy.hidden
      hasLocks = any ((/= CashRide) . (.preference)) fleetPolicy.policy.rules || not (null fleetPolicy.policy.hidden)
  -- Main's rule for active fleet drivers outside the policy gate (onboarding_as not FLEET_DRIVER).
  when (isJust (sentValue CashRide) && isNothing fleetPolicy.fleetAssociation) $
    QFDA.findByDriverId driverId True >>= mapM_ (\_ -> throwError cashRideManagedByFleet)
  -- A change is judged against what the driver has with the locks applied: their own rows may differ.
  mbVehicle <- if hasLocks then QVehicle.findById driverId else pure Nothing
  mbApplied <- forM (DriverRecords driver <$> mbDriverInfo <*> mbVehicle) (applyPreferenceLocksWith noPrefetch fleetPolicy)
  let mbEffective = fst <$> mbApplied
      mbEffectiveInfo = maybe mbDriverInfo (\locked -> Just locked.records.driverInfo) mbEffective
      mbEffectiveVehicle = (\locked -> locked.records.vehicle) <$> mbEffective
      effectiveDriver = maybe driver (\locked -> locked.records.person) mbEffective
  -- The tiers the vehicle serves, asked for once, and not at all when applying the locks already worked them out.
  served <- case mbEffectiveVehicle of
    Just vehicle
      | resolvesTripTypes || checksAutoAssign ->
        maybe (SVST.fetchVehicleTierForDriverWithUsageRestriction SVST.AllowedVariants mbEffectiveInfo (Just vehicle) Nothing Nothing driverId cityId) pure (mbApplied >>= snd)
    _ -> pure []
  toggles <-
    if resolvesTripTypes
      then do
        let (rental, interCity, intraCity) = case mbEffectiveInfo of
              Just info ->
                SVST.resultingTripTypeSwitches info served (sentValue Rental) (sentValue InterCity) $ sentValue IntraCity
              Nothing -> (False, False, False)
            otherToggles = filter (\(preference, _) -> preference `notElem` tripTypes) update.toggles
        pure $ otherToggles <> [(Rental, Just rental), (InterCity, Just interCity), (IntraCity, Just intraCity)]
      else pure update.toggles
  let sent p = join (lookup p toggles)
      sentPreferences = [p | (p, Just _) <- toggles] <> [ServiceTier | sendsTiers]
  blocked <- flip filterM sentPreferences $ \p -> case (p `elem` fleetPolicy.policy.hidden, lockOf p) of
    (True, _) -> pure True
    (_, Nothing) -> pure False
    (_, Just rule) -> case p of
      ServiceTier -> breaksTierLock effectiveDriver served mbEffectiveVehicle rule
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
    -- Whose rule this is, not whether the driver is in some campaign: that campaign may lock nothing now.
    let byCampaign = preference `elem` fleetPolicy.campaignLocked
        -- The driver-facing reject text is data-driven: the message ops typed on the lock rule when it opts to show
        -- it, else who manages the setting, from a translation key. One generic error code (DRIVER_PREFERENCE_LOCKED)
        -- for every preference, so neither this case nor the app needs a per-preference branch for a new one.
        mbRule = lockOf preference
        lockMsg = if maybe False (.showToDriver) mbRule then mbRule >>= (.message) else Nothing
        manager
          | byCampaign = TK.ManagedByCampaign
          | preference `elem` fleetPolicy.cityLocked = TK.ManagedByCity
          | otherwise = TK.ManagedByFleet
    -- Cash ride keeps main's code and text for a fleet driver. A driver with no fleet is held by their city.
    when (preference == CashRide && isJust fleetPolicy.fleetAssociation) $ throwError cashRideManagedByFleet
    managedBy <- managedByText cityId driver manager
    throwError $ DriverPreferenceLocked (fromMaybe managedBy lockMsg)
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
    breaksTierLock (effectiveDriver :: Person) served (mbVehicle :: Maybe DV.Vehicle) (rule :: PreferenceRule) = case rule.value of
      Just value@ServedTiers {} ->
        -- The vehicle has the locks applied: a lock application dropped leaves the driver's own tiers, and sets nothing here.
        pure . breaksServedTiersLock mbVehicle $
          servedTierSettings value [tier.serviceTierType | (tier, False) <- served] (maybe [] (ownValue . (.selectedServiceTiers)) mbVehicle)
      _ -> breaksTaggedTiersLock effectiveDriver served mbVehicle rule
    -- A field the lock owns must come back as the locked view shows it (the app sends the screen back as shown).
    breaksServedTiersLock (mbVehicle :: Maybe DV.Vehicle) settings =
      (update.tagName == Just "AutoAssign" && any (.autoAssign) settings)
        || (update.rebuildsTiers && not (null settings))
        || any changesLockedTier update.tierUpdates
      where
        shownOn tier = maybe False (\vehicle -> tier `elem` ownValue vehicle.selectedServiceTiers) mbVehicle
        shownAutoAccept tier = maybe False (\vehicle -> tier `elem` fromMaybe [] (ownValue vehicle.selectedAutoAcceptTiers)) mbVehicle
        lockedTier setting =
          LockedTier
            { selected = shownOn setting.tier,
              -- The lock owns auto-accept on a tier it auto-assigns, or keeps off.
              autoAccept = shownAutoAccept setting.tier <$ guard (setting.autoAssign || not (shownOn setting.tier))
            }
        locked = [(setting.tier, lockedTier setting) | setting <- settings]
        changesLockedTier tierUpdate = case lookup tierUpdate.tier locked of
          Nothing -> False -- not covered: the driver decides
          Just owned -> tierUpdate.isSelected /= owned.selected || differs owned.autoAccept tierUpdate.autoAccept
        differs owned sent = fromMaybe False ((/=) <$> owned <*> sent)
    breaksTaggedTiersLock (effectiveDriver :: Person) served (mbVehicle :: Maybe DV.Vehicle) (rule :: PreferenceRule) = do
      liveTags <- Yudhishthira.filterExpiredTags (fromMaybe [] effectiveDriver.driverTag)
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
  [ServiceTierType] ->
  [PreferenceControl]
preferenceControls fleetPolicy liveTags driverTiers selectedTiers =
  [ PreferenceControl p (isJust lock) (p `elem` fleetPolicy.policy.hidden) (lock >>= (.value)) lockedTiers (lock >>= (.message)) (maybe False (.showToDriver) lock)
    | p <- [minBound .. maxBound],
      let lock = lockedRule fleetPolicy.policy p
          servable = [tier.serviceTierType | (tier, False) <- driverTiers]
          lockedTiers =
            ( case lock >>= (.value) of
                Just value@ServedTiers {} -> map (.tier) (servedTierSettings value servable selectedTiers)
                _ ->
                  [ tier
                    | isJust lock,
                      tier <- servable,
                      Yudhishthira.elemTagValue (LYT.TagName "AutoAssign") (show tier) liveTags
                  ]
            )
              <$ guard (p == ServiceTier)
  ]

isLockedOrHidden :: DriverPreference -> DriverPreferenceLocks -> Bool
isLockedOrHidden p fleetPolicy =
  p `elem` fleetPolicy.policy.hidden
    || isJust (lockedRule fleetPolicy.policy p)

-- | What to save for a preference the driver sent. When a lock with a value governs it, the guard let through only
-- the lock's own value (the app sends the screen back as shown), so the driver's own value is kept: saving the lock's
-- value would make it the driver's choice and outlive the lock.
valueToSave :: DriverPreferenceLocks -> DriverPreference -> Maybe Bool -> Maybe Bool
valueToSave locks p sent = if isJust (lockedToggle locks p) then Nothing else sent

-- | Who manages a locked preference, in the driver's language (English when no translation row exists).
managedByText :: PolicyFlow m r => Id MerchantOperatingCity -> Person -> TK.PreferenceLockMessage -> m Text
managedByText cityId driver manager =
  fromMaybe (TK.preferenceLockMessageText manager) . storedText
    <$> CQTranslations.findTextByKey (Just cityId) (fromMaybe ENGLISH driver.language) (TK.PreferenceLock_Message manager)

-- | Upsert the lock row of a fleet or campaign. Dispatch and the driver APIs read it from there, so no driver is written.
-- Higher priority wins when a driver is under several. Validate the policy before writing anything else of the caller's.
saveDriverPrefLock ::
  PolicyFlow m r =>
  Id DM.Merchant ->
  Id MerchantOperatingCity ->
  DPL.LockerType ->
  Text ->
  Int ->
  Maybe PreferencePolicy ->
  m ()
saveDriverPrefLock merchantId cityId lockerType lockerId priority mbNew = do
  mbExisting <- QDPL.findByLockerTypeAndLockerId lockerType lockerId
  now <- getCurrentTime
  -- Without a policy an existing row is emptied, not left as it was: the row is the only record of what the locker locks.
  whenJust (maybe (PreferencePolicy [] [] <$ mbExisting) Just mbNew) $ \new -> do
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
    -- A city's rules cover the drivers who joined at or after the row was first created ('cityRowCovering'). And only a
    -- lock or a hidden preference is applied when a driver is read: starting values are written once at sign-up. So a
    -- city's drivers are marked when the row had or now has such a rule. A brand-new row covers nobody yet, but a pod that
    -- remembered "no row" can build the entry of a driver who joined just after it, so those are marked too.
    let cityMarkSince = cityMarkSinceFor lockerType now mbExisting (Just new)
    -- The locker's drivers have their pool data marked stale, so their next read works their locks out again. A
    -- campaign's or a city's are marked once more 90 s later: other pods cache a campaign's controls, and the city's row,
    -- for 60 s, so a read in between may still have used the old ones. Nothing written, nothing to mark.
    fork "saveDriverPrefLock:markDriversStale" $ do
      markDriversStale cityMarkSince
      when (lockerType `elem` [DPL.Campaign, DPL.City]) $ do
        liftIO $ threadDelay (90 * 1000000)
        markDriversStale cityMarkSince
  where
    campaignMembers =
      map (\(member :: DUCM.UserCohortMapping) -> cast member.userId) <$> QUCM.findAllByCohortMappingId (Id lockerId)
    markDriversStale cityMarkSince = do
      driverIds <- case lockerType of
        DPL.Fleet -> map cast <$> QFDA.getActiveDriverIdsByFleetOwnerId lockerId
        DPL.Campaign -> campaignMembers
        -- Written just before its Campaign row, whose write marks the members: once per campaign save.
        DPL.CampaignAutoAssign -> pure []
        -- A city's drivers are many: they are marked a batch at a time, below.
        DPL.City -> pure []
      forM_ driverIds markOutdated
      whenJust cityMarkSince markCityDriversStale
    markOutdated driverId =
      LTSSync.syncDriverPoolDataToLTS driverId LTSSync.emptyUpdate {LTSSync.locksOutdated = LTSSync.Set (Just True)}
    -- The city's drivers who joined at or after the given time, a batch at a time. Only those with a stored dispatch
    -- summary are marked: marking one without logs an error, and a driver who never went online has none.
    markCityDriversStale since = markFrom Nothing
      where
        markFrom mbLastId = do
          ids <- QDIE.findDriverIdsByCityJoinedSince cityId since mbLastId cityMarkBatchSize
          entries <- DPD.getDriverPoolDataBatch (map cast ids)
          forM_ entries $ \entry -> markOutdated entry.driverId
          when (length ids >= cityMarkBatchSize) $ whenJust (listToMaybe (reverse ids)) (markFrom . Just)

-- | From when a saved city policy must mark the drivers it covers, if it must: only when its locks change (a starting
-- value, a message or a hidden preference changes nothing in dispatch), and from the row's creation (this save's time, for
-- a brand-new row: a pod that remembered "no row" can build the entry of a driver who joined just after it). Saving the
-- same locks again marks nobody, so it does not retry a marking run that failed.
cityMarkSinceFor :: DPL.LockerType -> UTCTime -> Maybe DPL.DriverPreferenceLock -> Maybe PreferencePolicy -> Maybe UTCTime
cityMarkSinceFor lockerType now mbExisting savedPolicy = do
  guard (lockerType == DPL.City)
  guard (maybe [] (lockedRules . (.policy)) mbExisting /= maybe [] lockedRules savedPolicy)
  pure (maybe now (.createdAt) mbExisting)
  where
    lockedRules :: PreferencePolicy -> [(DriverPreference, Maybe PreferenceValue)]
    lockedRules policy = [(rule.preference, rule.value) | rule <- policy.rules, rule.mode == Locked]

-- | How many of a city's drivers are looked up and marked at a time.
cityMarkBatchSize :: Int
cityMarkBatchSize = 500

-- | Saves what a city sets for its drivers: one lock row per city, below every fleet's and campaign's rules. The policy
-- gets the same checks as a fleet's, and the pods forget their remembered row ('findCityLockRow') so the next read sees it.
-- Changing a city's lock or hidden rules also marks the dispatch summaries of the drivers it covers, as a fleet's or a
-- campaign's save does ('saveDriverPrefLock'); a starting value marks nobody.
saveCityPreferencePolicy ::
  PolicyFlow m r =>
  Id DM.Merchant ->
  Id MerchantOperatingCity ->
  PreferencePolicy ->
  m ()
saveCityPreferencePolicy merchantId cityId policy = do
  validateCityPolicy policy
  saveDriverPrefLock merchantId cityId DPL.City cityId.getId cityLockPriority (Just policy)
  IM.refreshInMem (cityLockCacheKey cityId)

-- | Below a fleet's (10) and a campaign's (100), so their rule wins for the same preference.
cityLockPriority :: Int
cityLockPriority = 0

-- | A city's policy gets a fleet's checks and one more: it can't lock AC on. Only a campaign's lock turns AC on (a driver's
-- AC stays as it is under a city's), so the rule would be saved and do nothing.
validateCityPolicy :: MonadFlow m => PreferencePolicy -> m ()
validateCityPolicy policy = do
  validatePreferencePolicy policy
  whenJust (listToMaybe (cityPolicyErrors policy)) $ throwError . InvalidPreferencePolicy

-- | What a city's policy may not have, beyond a fleet's checks.
cityPolicyErrors :: PreferencePolicy -> [Text]
cityPolicyErrors policy =
  [ "AirConditioned can't be locked on by a city: only a campaign's lock turns AC on"
    | rule <- policy.rules,
      rule.preference == AirConditioned,
      rule.mode == Locked,
      rule.value == Just (ToggleValue True)
  ]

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
        <> [ show rule.preference <> " takes " <> bool "a ToggleValue" "AutoAssignTiers or ServedTiers" isServiceTier
             | rule <- new.rules,
               Just v <- [rule.value],
               let isServiceTier = rule.preference == ServiceTier
                   isTierValue = case v of
                     ToggleValue _ -> False
                     AutoAssignTiers -> True
                     ServedTiers {} -> True,
               isTierValue /= isServiceTier
           ]
        <> mapMaybe servedTiersError new.rules
        <> [ "Rental, InterCity and IntraCity can't all be locked off: a driver needs a trip type"
             | all (\p -> any (\rule -> rule.preference == p && rule.mode == Locked && rule.value == Just (ToggleValue False)) new.rules) [Rental, InterCity, IntraCity]
           ]
        <> [ show rule.preference <> ": showToDriver needs a non-empty message"
             | rule <- new.rules,
               rule.showToDriver,
               maybe True T.null rule.message
           ]
    servedTiersError rule = case rule.value of
      Just ServedTiers {allOn, allAutoAssign, perTier}
        -- Applied only while locked: nothing writes served tiers to a driver on join.
        | rule.mode /= Locked -> Just "ServedTiers must be Locked"
        | isNothing allOn && null perTier -> Just "ServedTiers sets no tier: give allOn or perTier"
        | allOn == Just False && not (any (.isOn) perTier) -> Just "ServedTiers can't turn every tier off: a driver needs a tier"
        | allAutoAssign && allOn /= Just True -> Just "ServedTiers: allAutoAssign needs allOn = true"
        | Just setting <- find (\s -> s.autoAssign && not s.isOn) perTier -> Just (show setting.tier <> " can't be auto-assigned while off")
        | Just tier <- duplicateTier perTier -> Just ("Duplicate perTier entry for " <> show tier)
      _ -> Nothing
    duplicateTier settings = listToMaybe [tier | (tier : _ : _) <- DL.group (DL.sort (map (.tier) settings))]

-- | A campaign's policy as its two lock rows: the Campaign row (applied in its preference hours) and, when it has an
-- AutoAssignTiers rule, the CampaignAutoAssign row with it (applied in its auto-assign hours, as silent assign is).
splitCampaignPolicy :: PreferencePolicy -> (PreferencePolicy, Maybe PreferencePolicy)
splitCampaignPolicy policy =
  (PreferencePolicy policy.hidden rest, if null autoAssign then Nothing else Just (PreferencePolicy [] autoAssign))
  where
    (autoAssign, rest) = DL.partition ((== Just AutoAssignTiers) . (.value)) policy.rules

-- | The policy a campaign's controls carry, with the rules only a campaign has.
-- | The campaign's lock and its priority: an optional @priority@ next to the policy's rules, 100 when left out. Higher
-- wins against other campaigns and the fleet (10); campaigns with the same priority go to the newer one.
validateCampaignPolicy :: MonadFlow m => Mg.ParsedControlFeatures -> m (Maybe (PreferencePolicy, Int))
validateCampaignPolicy controls = do
  -- The label shows only while one of these perks is active ('MgCampaign.isAssuredLabelActive').
  when (controls.showAssuredLabel && isNothing controls.autoAssign && isNothing controls.poolingPriority) $
    throwError $ InvalidRequest "ShowAssuredLabel needs a perk: AutoAssign or PoolingPriority"
  forM controls.preferencePolicy $ \config -> case A.fromJSON config of
    A.Error err -> throwError $ InvalidPreferencePolicy (T.pack err)
    A.Success policy -> do
      whenJust (listToMaybe (campaignErrors policy)) $ throwError . InvalidPreferencePolicy
      validatePreferencePolicy policy
      priority <- case AT.parseEither (A.withObject "PreferencePolicy" (\o -> o A..:? "priority" A..!= defaultCampaignLockPriority)) config of
        Left err -> throwError $ InvalidPreferencePolicy ("priority: " <> T.pack err)
        Right p | p < 0 -> throwError $ InvalidPreferencePolicy "priority can't be negative"
        Right p -> pure p
      pure (policy, priority)
  where
    -- Dispatch reads cash ride from the fleet, so a campaign can't govern it.
    campaignErrors policy =
      [ "A campaign can't lock or hide CashRide"
        | CashRide `elem` policy.hidden || any ((== CashRide) . (.preference)) policy.rules
      ]
        <> ["A campaign's rules must be Locked" | any ((/= Locked) . (.mode)) policy.rules]

defaultCampaignLockPriority :: Int
defaultCampaignLockPriority = 100

withDriverTierLock :: PolicyFlow m r => Id Person -> m a -> m a
withDriverTierLock driverId action = attempt (10 :: Int)
  where
    -- Wallet strip, tier POST and dispatch hold this lock briefly: wait for them instead of skipping the policy.
    attempt triesLeft =
      Redis.whenWithLockRedisAndReturnValue (SVST.selectedServiceTiersLockKey driverId) 10 action >>= \case
        Right result -> pure result
        Left _ | triesLeft > 1 -> liftIO (threadDelay 500000) >> attempt (triesLeft - 1)
        Left _ -> throwError (InternalError $ "Driver lock busy: " <> driverId.getId)

-- | Writes the fleet's join defaults to a driver who joins it. Each row is read once; the tags, written by several steps,
-- are carried from one to the next.
applyFleetPolicy :: PolicyFlow m r => Bool -> DriverPreferenceLocks -> Person -> m Bool
applyFleetPolicy onJoin fleetPolicy driver = do
  -- Other locks are applied when read, not written. Cash ride is written: it lives on the fleet association, not on the driver.
  let rules = [rule | rule <- fleetPolicy.policy.rules, (onJoin && rule.mode == DefaultOnJoin) || (rule.mode == Locked && rule.preference == CashRide)]
      valueOf p = find ((== p) . (.preference)) rules >>= (.value)
      toggle p = case valueOf p of Just (ToggleValue v) -> Just v; _ -> Nothing
  mbDriverInfo <- QDI.findById driver.id
  mbVehicle <- QVehicle.findById driver.id
  -- Read here, under the caller's tier lock, so a tag written since the caller read the person is not lost.
  tags <- maybe [] (fromMaybe [] . (.driverTag)) <$> QPerson.findById driver.id
  cityTiers <- CQVST.findAllByMerchantOpCityId cityId Nothing
  -- Only a campaign's AC lock turns AC on; a fleet's only turns it off.
  (acChanged, vehicleAfterAc) <- case (mfilter (\acOn -> not acOn || AirConditioned `elem` fleetPolicy.campaignLocked) (toggle AirConditioned), mbVehicle) of
    (Just acOn, Just vehicle) -> writeAc mbDriverInfo cityTiers vehicle acOn
    _ -> pure (False, mbVehicle)
  (tiersChanged, tagsAfterTiers) <- case vehicleAfterAc of
    Just vehicle | valueOf ServiceTier == Just AutoAssignTiers -> addAutoAssignTiers vehicle tags
    _ -> pure (False, tags)
  tripTypesChanged <- case (mbDriverInfo, vehicleAfterAc) of
    (Just info, Just vehicle)
      | any (isJust . toggle) [Rental, InterCity, IntraCity] ->
        writeTripTypes info cityTiers vehicle (toggle Rental, toggle InterCity, toggle IntraCity)
    _ -> pure False
  (areaChanged, tagsAfterArea) <- maybe (pure (False, tagsAfterTiers)) (writePreferenceTag tagsAfterTiers AreaPref.areaPreferenceEnabledTagName) (toggle AreaPreference)
  (tripDistanceChanged, _) <-
    maybe (pure (False, tagsAfterArea)) (writePreferenceTag tagsAfterArea AreaPref.distancePreferenceEnabledTagName) (toggle TripDistance)
  cashRideChanged <- maybe (pure False) (writeCashRide fleetPolicy.fleetAssociation) (toggle CashRide)
  let changed = or [acChanged, tiersChanged, tripTypesChanged, areaChanged, tripDistanceChanged, cashRideChanged]
  logInfo $ "Fleet preference policy for driver " <> driver.id.getId <> bool ": nothing to change" ": applied" changed
  pure changed
  where
    cityId = driver.merchantOperatingCityId
    driverId = driver.id
    -- Returns the vehicle as it is after: re-read when AC changed, since that also saved recomputed tiers.
    writeAc mbDriverInfo cityTiers vehicle acOn
      | (ownValue vehicle.airConditioned /= Just False) == acOn = pure (False, Just vehicle)
      | acOn && not (maybe False (acOnAllowed cityTiers vehicle) mbDriverInfo) =
        (False, Just vehicle) <$ logInfo ("AC on skipped for driver " <> driver.id.getId <> ": no AC tier or AC restricted")
      | otherwise = do
        QRC.findLastVehicleRCWrapper vehicle.registrationNo
          >>= mapM_ (QRC.updateAirConditioned (Just acOn) . (.id))
        let acVehicle = vehicle {DV.airConditioned = lockable (Just acOn)}
        SVST.recomputeSelectedServiceTiers mbDriverInfo (Just acVehicle) Nothing (Just cityTiers) driverId cityId
        QVehicle.updateAirConditioned (lockable (Just acOn)) Nothing driver.id
        (True,) <$> QVehicle.findById driver.id
    addAutoAssignTiers vehicle tags = do
      let assigned = autoAssignedTiers vehicle tags
          tiersChanged = assigned.autoAcceptTiers /= fromMaybe [] (ownValue vehicle.selectedAutoAcceptTiers)
      when (assigned.tags /= tags) $ QPerson.updateDriverTag (Just assigned.tags) driver.id
      when tiersChanged $ QVehicle.updateSelectedServiceTiersAndAutoAcceptTiers (ownValue vehicle.selectedServiceTiers) assigned.autoAcceptTiers driver.id
      pure (tiersChanged || assigned.tags /= tags, assigned.tags)
    writeTripTypes info cityTiers vehicle sentTripTypes = do
      served <- SVST.fetchVehicleTierForDriverWithUsageRestriction SVST.AllowedVariants (Just info) (Just vehicle) Nothing (Just cityTiers) driverId cityId
      let current = (ownValue info.canSwitchToRental, ownValue info.canSwitchToInterCity, ownValue info.canSwitchToIntraCity)
      case tripTypesUnderLocks fleetPolicy.policy info served sentTripTypes of
        Just new@(rental, interCity, intraCity) | new /= current -> do
          QDI.updateRentalInterCityAndIntraCitySwitch rental interCity intraCity driverId
          pure True
        _ -> pure False
    writePreferenceTag tags name enabled = do
      let value = LYT.TextValue (AreaPref.mkEnabledTagValue enabled)
          newTags =
            Yudhishthira.removeTagName (Just tags) (LYT.TagNameValue name)
              <> [Yudhishthira.mkTagNameValueExpiryAt (LYT.TagName name) value Nothing]
      when (newTags /= tags) $ QPerson.updateDriverTag (Just newTags) driver.id
      pure (newTags /= tags, newTags)
    writeCashRide mbAssociation enable = case mbAssociation of
      Nothing -> pure False
      Just association -> do
        ownerFlag <- (>>= (.enableCashRide)) <$> QFOI.findByPrimaryKey (Id association.fleetOwnerId)
        now <- getCurrentTime
        let effective = QFDA.effectiveEnableCashRide now Nothing (Just association) ownerFlag
            write = effective /= enable && not (enable && ownerFlag == Just False)
        when write $ QFDA.updateEnableCashRideForAssociations (Just enable) 1 [association]
        pure write
