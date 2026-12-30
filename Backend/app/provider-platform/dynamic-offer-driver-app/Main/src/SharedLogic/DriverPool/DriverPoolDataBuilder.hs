module SharedLogic.DriverPool.DriverPoolDataBuilder
  ( getOrBuildDriverPoolDataBatch,
    buildDriverPoolDataFromDB,
    rebuildDriverPoolDataIfStale,
    refreshPreferenceLocks,
  )
where

import qualified Data.HashMap.Strict as HashMap
import qualified Data.List as DL
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Domain.Types.Common (DriverMode)
import qualified Domain.Types.DriverBankAccount as Fields
import qualified Domain.Types.DriverStats as DDriverStats
import qualified Domain.Types.FleetDriverAssociation as DFDA
import qualified Domain.Types.FleetOwnerInformation as Fields
import Domain.Types.Lockable (ownValue)
import Domain.Types.Person (Driver)
import qualified Domain.Types.Person as Person
import qualified Domain.Types.Vehicle as Fields
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import SharedLogic.DriverPool.DriverPoolData
import qualified SharedLogic.DriverPool.DriverPoolMigrations as Migrations
import qualified SharedLogic.DriverPool.LTSDataSync as LTSSync
import qualified SharedLogic.DriverPreferenceLocks as DPLocks
import qualified SharedLogic.DriverSupplyCounter as DSC
import qualified Storage.Queries.DriverBankAccount as QDBA
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.FleetDriverAssociation as QFDA
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Vehicle as QV
import qualified Tools.Fields as Fields

-- | Get pool data for drivers, lazily building from DB for any missing keys.
-- This handles cold start: first call after deploy fetches from DB and caches.
-- Subsequent calls hit Redis directly.
-- Writes are routed to the correct cloud based on each driver's cloudType.
-- The two Bool flags gate what the cold-start builder does with its fetches:
-- bankAccounts is only fetched/consumed when the merchant has online payment
-- enabled; fleet associations are always fetched for 'DriverPoolData.fleetOwnerId',
-- but only feed the fleet bank-account redirect and fleet-scoped cash-ride flag
-- when prepaid wallet flow or online payment is on.
getOrBuildDriverPoolDataBatch ::
  ( BeamFlow m r,
    MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Bool ->
  Bool ->
  [Id Driver] ->
  m [DriverPoolData]
getOrBuildDriverPoolDataBatch onlinePayment isPrepaidEnabled driverIds = do
  deploymentCloudType <- asks (.cloudType)
  found <- getDriverPoolDataBatch driverIds
  let foundIds = map (.driverId) found
      missing = filter (`notElem` foundIds) driverIds

  migratedFound <- Migrations.applyMigrations found
  let migratedEntries = map fst migratedFound
      toPersist = [e | (e, changed) <- migratedFound, changed]
  unless (null toPersist) $ do
    logInfo $ "DriverPoolData migrations: backfilled " <> show (length toPersist) <> " entries"
    mapM_ (setDriverPoolDataByCloud deploymentCloudType) toPersist

  builtFromDB <-
    if null missing
      then pure []
      else do
        logInfo $ "DriverPoolData cold start: building from DB for " <> show (length missing) <> " drivers"
        b <- buildDriverPoolDataFromDB onlinePayment isPrepaidEnabled missing
        mapM_ (setDriverPoolDataByCloud deploymentCloudType) b
        pure b
  upToDate <- refreshPreferenceLocks onlinePayment isPrepaidEnabled migratedEntries
  pure $ upToDate <> builtFromDB

-- | Cached entries, with the locks of the stale ones worked out again from the DB. No lookup is made for the rest:
-- a lock save marks its drivers stale, and an entry knows when its campaign lock window opens or closes.
refreshPreferenceLocks ::
  ( BeamFlow m r,
    MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Bool ->
  Bool ->
  [DriverPoolData] ->
  m [DriverPoolData]
refreshPreferenceLocks onlinePayment isPrepaidEnabled entries = do
  now <- getCurrentTime
  let isStale entry = entry.locksOutdated == Just True || maybe False (<= now) entry.lockedUntil
      staleEntries = filter isStale entries
  if null staleEntries
    then pure entries
    else do
      fresh <- buildDriverPoolDataFromDB onlinePayment isPrepaidEnabled (map (.driverId) staleEntries)
      let freshMap = HashMap.fromList [(dpd.driverId, dpd) | dpd <- fresh]
      -- Off the dispatch path: this read already has the fresh values, and a save that doesn't land is retried by the
      -- next read.
      fork "saveRefreshedLocks" $
        forM_ staleEntries $ \entry -> whenJust (HashMap.lookup entry.driverId freshMap) (saveRefreshedLocks entry)
      pure $ map (\entry -> maybe entry (`withLocksFrom` entry) (HashMap.lookup entry.driverId freshMap)) entries

-- | Skipped if the entry changed since it was read; the next read tries again.
saveRefreshedLocks ::
  (MonadFlow m, CacheFlow m r, Redis.HedisLTSFlowEnv r) =>
  DriverPoolData ->
  DriverPoolData ->
  m ()
saveRefreshedLocks entry fresh = do
  let key = driverPoolDataKey entry.driverId
  deploymentCloudType <- asks (.cloudType)
  result <- withTryCatch "saveRefreshedLocks" $
    Redis.withWaitAndLockRedisWithTimeout (LTSSync.driverPoolSyncLockKey entry.driverId) 3 10 50000 $ do
      primaryCopy <- Redis.withLTSRedis $ Redis.safeGet key
      peerCopies <- Redis.runOnAllPeerLTSRedis $ Redis.safeGet key
      let copies = catMaybes (primaryCopy : peerCopies) :: [DriverPoolData]
          latestUpdate = maximum (Nothing : map (.lastUpdatedAt) copies)
      when (not (null copies) && latestUpdate == entry.lastUpdatedAt) $ do
        nowMs <- getClockTimeInMs
        let refreshed = withLocksFrom fresh entry
        setDriverPoolDataByCloud deploymentCloudType refreshed {lastUpdatedAt = Just nowMs}
  case result of
    Left err -> logError $ "Preference locks not saved for driver " <> entry.driverId.getId <> ": " <> show err
    Right _ -> pure ()

-- | Only the fields locks govern: the rest of a cached entry is newer than the DB.
withLocksFrom :: DriverPoolData -> DriverPoolData -> DriverPoolData
withLocksFrom fresh entry =
  entry
    { selectedServiceTiers = fresh.selectedServiceTiers,
      selectedAutoAcceptTiers = fresh.selectedAutoAcceptTiers,
      canSwitchToRental = fresh.canSwitchToRental,
      canSwitchToInterCity = fresh.canSwitchToInterCity,
      canSwitchToIntraCity = fresh.canSwitchToIntraCity,
      airConditioned = fresh.airConditioned,
      driverTag = fresh.driverTag,
      enableCashRide = fresh.enableCashRide,
      lockedUntil = fresh.lockedUntil,
      locksCheckedAt = fresh.locksCheckedAt,
      locksOutdated = fresh.locksOutdated,
      locksFailed = fresh.locksFailed,
      -- The lockers come from it: left out of date, the entry would ask for a rebuild on every read.
      fleetOwnerId = fresh.fleetOwnerId
    }

-- | What working out a driver's locks gave, when the build tried: the locks applied, or a failure to retry later.
data LockOutcome
  = LocksApplied UTCTime DPLocks.DriverPreferenceLocks DPLocks.LockedDriver
  | LocksFailed UTCTime

lockedOf :: LockOutcome -> Maybe (DPLocks.DriverPreferenceLocks, DPLocks.LockedDriver)
lockedOf = \case
  LocksApplied _ locks locked -> Just (locks, locked)
  LocksFailed _ -> Nothing

-- | A failed lock read is tried again after this long, not on every read.
lockRetrySeconds :: NominalDiffTime
lockRetrySeconds = 60

-- | Called when a driver goes online: corrects an entry that differs from the DB, and builds the
-- entry when there is none, so the first search or pooling that finds the driver doesn't have to.
-- @previousMode@ is the driver's mode before this go-online.
rebuildDriverPoolDataIfStale ::
  ( BeamFlow m r,
    MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Bool ->
  Bool ->
  Maybe DriverMode ->
  Id Driver ->
  m ()
rebuildDriverPoolDataIfStale onlinePayment isPrepaidEnabled previousMode driverId = do
  let key = driverPoolDataKey driverId
  deploymentCloudType <- asks (.cloudType)
  Redis.withWaitAndLockRedisWithTimeout (LTSSync.driverPoolSyncLockKey driverId) 3 10 50000 $ do
    mbDriverInfo <- QDI.findById driverId
    primaryCopy <- Redis.withLTSRedis $ Redis.safeGet key
    peerCopies <- Redis.runOnAllPeerLTSRedis $ Redis.safeGet key
    let copies = catMaybes (primaryCopy : peerCopies)
        mbLatest :: Maybe DriverPoolData
        mbLatest = listToMaybe $ DL.sortOn (Down . (.lastUpdatedAt)) copies
    whenJust mbDriverInfo $ \driverInfo ->
      whenJust mbLatest $ \latest -> do
        -- Soft tiers compared as sets: search only checks membership, so order and duplicates don't
        -- matter, and Nothing and Just [] both mean no soft block (search reads fromMaybe []), so old
        -- Just [] rows don't log a false "differs" error.
        let softTiers = Set.fromList . fromMaybe []
            isStale :: DriverPoolData -> Bool
            isStale dpd = dpd.enabled /= driverInfo.enabled || dpd.blocked /= driverInfo.blocked || dpd.subscribed /= driverInfo.subscribed || softTiers dpd.softBlockStiers /= softTiers driverInfo.softBlockStiers
        when (any isStale copies) $ do
          logError $ "rebuildDriverPoolDataIfStale: LTS enabled/blocked/subscribed/softBlockStiers differs from DB, rebuilding for driver " <> driverId.getId
          now <- getClockTimeInMs
          Redis.withLTSRedis $ Redis.del key
          void $ Redis.runOnAllPeerLTSRedis $ Redis.del key
          setDriverPoolDataByCloud deploymentCloudType latest {enabled = driverInfo.enabled, blocked = driverInfo.blocked, subscribed = driverInfo.subscribed, softBlockStiers = driverInfo.softBlockStiers, lastUpdatedAt = Just now}
    when (null copies) $ do
      built <- buildDriverPoolDataFromDB onlinePayment isPrepaidEnabled [driverId]
      forM_ built $ \dpd -> do
        setDriverPoolDataByCloud deploymentCloudType dpd
        -- The mode update found no entry, so it didn't count this mode change.
        DSC.recordDriverModeChange dpd.merchantOperatingCityId previousMode dpd.mode

-- | Build DriverPoolData from DB tables for drivers that don't have a Redis key yet.
-- Always fetches: driver_information, vehicle, person, fleet_driver_association
-- (for @fleetOwnerId@, read by fleet pooling priority).
-- Conditionally (only when @isPrepaidEnabled || onlinePayment@) uses the fleet
-- association for the fleet-owner bank-account redirect and the fleet-scoped
-- cash-ride flag, fetching fleet_owner_information for the latter.
--   driver_bank_account — only when @onlinePayment@ is true.
--
-- The @isPrepaidEnabled || onlinePayment@ gate is the semantic boundary of the
-- cash-ride toggle: enabling/disabling cash rides is only meaningful when a
-- non-cash payment option exists. With neither flag every ride is a cash ride,
-- so @enableCashRide@ just falls back to driver_information.enableCashRide
-- (default True) and the fleet tables aren't needed.
buildDriverPoolDataFromDB ::
  (BeamFlow m r, MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Bool ->
  Bool ->
  [Id Driver] ->
  m [DriverPoolData]
buildDriverPoolDataFromDB onlinePayment isPrepaidEnabled driverIds = do
  let personIds = map cast driverIds :: [Id Person.Person]
      driverIdTexts = map (.getId) driverIds

  driverInfos <- QDI.findAllByDriverIds driverIdTexts
  let storedDiMap = HashMap.fromList $ map (\di -> (di.driverId, di)) driverInfos

  vehicles <- QV.findAllByDriverIds personIds
  let storedVMap = HashMap.fromList $ map (\v -> (cast v.driverId, v)) vehicles

  persons <- QP.getDriversByIdIn personIds
  let storedPMap = HashMap.fromList $ map (\p -> (cast p.id, p)) persons

  -- oldest first, so for a driver with several active links the newest one wins in the maps
  -- below (same rule as 'QFDA.findByDriverId')
  allFleetAssocs <- DL.sortOn (.createdAt) <$> QFDA.findAllByDriverIds personIds
  let fleetOwnerIdMap = HashMap.fromList $ map (\fa -> (cast fa.driverId, fa.fleetOwnerId)) allFleetAssocs
      fleetAssocs = if isPrepaidEnabled || onlinePayment then allFleetAssocs else []
      storedFaMap = HashMap.fromList $ map (\fa -> (cast fa.driverId, fa)) fleetAssocs
      fleetOwnerPersonIds = DL.nub $ map (\fa -> Id @Person.Person fa.fleetOwnerId) allFleetAssocs

  walletBalances <- Migrations.fetchWalletBalances personIds

  -- Where a lock governs a preference, the entry gets the locked value instead of the driver's own.
  lockedMap <- lockedDrivers storedPMap storedDiMap storedVMap allFleetAssocs
  let lockedRecords = HashMap.mapMaybe (fmap (\(_, locked) -> locked.records) . lockedOf) lockedMap
      pMap = HashMap.union (fmap (\records -> records.person) lockedRecords) storedPMap
      diMap = HashMap.union (fmap (\records -> records.driverInfo) lockedRecords) storedDiMap
      vMap = HashMap.union (fmap (\records -> records.vehicle) lockedRecords) storedVMap
      faMap = HashMap.mapWithKey (\did association -> maybe association (\(locks, _) -> DPLocks.withLockedCashRide locks association) (HashMap.lookup did lockedMap >>= lockedOf)) storedFaMap

  bankAccounts <-
    if onlinePayment
      then QDBA.getDriverBankAccounts (DL.nub (personIds <> fleetOwnerPersonIds))
      else pure []
  let baMap = HashMap.fromList $ map (\ba -> (ba.driverId, ba)) bankAccounts

  fleetOwnerInfos <- if null fleetOwnerPersonIds then pure [] else QFOI.findAllByPrimaryKeys fleetOwnerPersonIds
  let fleetOwnerFOIMap = HashMap.fromList $ map (\foi -> (foi.fleetOwnerPersonId, foi)) fleetOwnerInfos
      companyOwnershipMap = HashMap.fromList $ map (\fa -> (cast fa.driverId, QFDA.companyOwnershipOfFleet (HashMap.lookup (Id @Person.Person fa.fleetOwnerId) fleetOwnerFOIMap))) allFleetAssocs

  now <- getClockTimeInMs
  nowUtc <- getCurrentTime
  pure $ mapMaybe (buildOne now nowUtc lockedMap diMap vMap pMap baMap faMap fleetOwnerIdMap companyOwnershipMap fleetOwnerFOIMap walletBalances) driverIds
  where
    lockedDrivers pMap diMap vMap fleetLinks = do
      let candidates = [(did, DPLocks.DriverRecords p di v) | did <- driverIds, Just p <- [HashMap.lookup did pMap], Just di <- [HashMap.lookup did diMap], Just v <- [HashMap.lookup did vMap]]
      checkedAt <- getCurrentTime
      -- Drivers whose locks can't be worked out keep their own values: dispatch must not fail on it.
      -- A driver who may be locked but whose locks couldn't be read gets a retry time, so the next reads don't rebuild them.
      let linkMap = HashMap.fromList [(cast assoc.driverId, assoc.fleetOwnerId) | assoc <- fleetLinks]
          mayBeLocked (did, records :: DPLocks.DriverRecords) = not (null (DPLocks.driverLockers (HashMap.lookup did linkMap) records.person.driverTag))
      mbLocksByDriver <-
        withTryCatch "buildDriverPoolDataFromDB:locks" (DPLocks.findAllPreferenceLocks (Just fleetLinks) (map snd candidates)) >>= \case
          Right found -> pure (Just found)
          Left err -> Nothing <$ logError ("Preference locks not applied: " <> show err)
      let locksByDriver = fromMaybe HashMap.empty mbLocksByDriver
      -- The locked drivers' stats in one read, so applying the locks doesn't read them per driver.
      stats <- if HashMap.null locksByDriver then pure [] else QDriverStats.findAllByDriverIdList (map cast (HashMap.keys locksByDriver))
      let statsMap = HashMap.fromList [(stat.driverId.getId, stat) | (stat :: DDriverStats.DriverStats) <- stats]
          prefetchFor (records :: DPLocks.DriverRecords) =
            DPLocks.LockPrefetch {driverStats = Just (HashMap.lookup records.person.id.getId statsMap)}
      fmap (HashMap.fromList . catMaybes) . forM candidates $ \candidate@(did, records) ->
        case (mbLocksByDriver, HashMap.lookup records.person.id locksByDriver) of
          (Nothing, _) -> pure $ if mayBeLocked candidate then Just (did, LocksFailed checkedAt) else Nothing
          (Just _, Nothing) -> pure Nothing
          (Just _, Just locks) ->
            withTryCatch "buildDriverPoolDataFromDB:applyLocks" (fst <$> DPLocks.applyPreferenceLocksWith (prefetchFor records) locks records) >>= \case
              Right locked -> pure $ Just (did, LocksApplied checkedAt locks locked)
              Left err -> Just (did, LocksFailed checkedAt) <$ logError ("Preference locks not applied for driver " <> did.getId <> ": " <> show err)
    buildOne now nowUtc lockedMap diMap vMap pMap baMap faMap fleetOwnerIdMap companyOwnershipMap fleetOwnerFOIMap walletBalances did = do
      di <- HashMap.lookup did diMap
      v <- HashMap.lookup did vMap
      p <- HashMap.lookup did pMap
      let fa = HashMap.lookup did faMap
      let effectiveBa = case fa >>= \assoc -> QFDA.financeFleetOwnerIdFor (QFDA.companyOwnershipOfFleet (HashMap.lookup (Id @Person.Person assoc.fleetOwnerId) fleetOwnerFOIMap)) assoc.fleetOwnerId of
            Just fleetOwnerId -> HashMap.lookup (Id @Person.Person fleetOwnerId) baMap
            Nothing -> HashMap.lookup (cast did :: Id Person.Person) baMap
      let fleetOwnerEnableCashRide = fa >>= \assoc -> HashMap.lookup (Id @Person.Person assoc.fleetOwnerId) fleetOwnerFOIMap >>= (.enableCashRide)
          cashRideEnabled = QFDA.effectiveEnableCashRide nowUtc (ownValue di.enableCashRide) fa fleetOwnerEnableCashRide
      Just
        DriverPoolData
          { driverId = did,
            active = di.active,
            merchantOperatingCityId = di.merchantOperatingCityId,
            mode = di.mode,
            onRide = di.onRide,
            onRideTripCategory = show <$> di.onRideTripCategory,
            onNudgeRide = di.onNudgeRide,
            hasAdvanceBooking = Just di.hasAdvanceBooking,
            latestScheduledBooking = di.latestScheduledBooking,
            latestScheduledPickup = di.latestScheduledPickup,
            deviceToken = p.deviceToken,
            goHomeStatus = Nothing, -- populated by CachedQueries at runtime
            totalRides = Just 0, -- make nothing after first iteration
            variant = v.variant,
            selectedServiceTiers = ownValue v.selectedServiceTiers,
            selectedAutoAcceptTiers = ownValue v.selectedAutoAcceptTiers,
            enabled = di.enabled,
            blocked = di.blocked,
            isDisabledReasonFlag = Just (isJust di.disabledReasonFlag),
            subscribed = di.subscribed,
            rideBillingModel = di.rideBillingModel,
            canSwitchToRental = ownValue di.canSwitchToRental,
            canSwitchToInterCity = ownValue di.canSwitchToInterCity,
            canSwitchToIntraCity = ownValue di.canSwitchToIntraCity,
            enableForAirport = Just di.enableForAirport,
            forwardBatchingEnabled = di.forwardBatchingEnabled,
            isSpecialLocWarrior = di.isSpecialLocWarrior,
            tollRouteBlockedTill = di.tollRouteBlockedTill,
            softBlockStiers = di.softBlockStiers,
            acUsageRestrictionType = Just $ show di.acUsageRestrictionType,
            acRestrictionLiftCount = di.acRestrictionLiftCount,
            tripDistanceMinThreshold = di.tripDistanceMinThreshold,
            tripDistanceMaxThreshold = di.tripDistanceMaxThreshold,
            maxPickupRadius = di.maxPickupRadius,
            isPetModeEnabled = di.isPetModeEnabled,
            enableCashRide = Just cashRideEnabled,
            chargesEnabled = maybe False (.chargesEnabled) effectiveBa,
            bankAccountPaymentMode = (.paymentMode) =<< effectiveBa,
            language = p.language,
            gender = p.gender,
            driverTag = p.driverTag,
            clientDevice = p.clientDevice,
            clientSdkVersion = p.clientSdkVersion,
            clientBundleVersion = p.clientBundleVersion,
            clientConfigVersion = p.clientConfigVersion,
            vehicleTags = v.vehicleTags,
            mYManufacturing = v.mYManufacturing,
            safetyPlusEnabled = Just False,
            fleetOwnerId = HashMap.lookup did fleetOwnerIdMap,
            companyOwnership = HashMap.lookup did companyOwnershipMap,
            driverTripEndLocation = di.driverTripEndLocation,
            hasRideStarted = di.hasRideStarted,
            airConditionScore = di.airConditionScore,
            airConditioned = ownValue v.airConditioned,
            luggageCapacity = v.luggageCapacity,
            vehicleRating = v.vehicleRating,
            registrationNo = v.registrationNo,
            cloudType = p.cloudType,
            walletBalance = HashMap.lookup (cast did :: Id Person.Person) walletBalances,
            schemaVersion = Just Migrations.currentSchemaVersion,
            lastUpdatedAt = Just now,
            -- Redis-only field, no driver_information column to recover it from on a cold rebuild.
            lastRideEndedAt = Nothing,
            lockedUntil =
              HashMap.lookup did lockedMap >>= \case
                LocksApplied _ locks _ -> locks.recheckAt
                LocksFailed checkedAt -> Just (addUTCTime lockRetrySeconds checkedAt),
            locksCheckedAt =
              HashMap.lookup did lockedMap <&> \case
                LocksApplied checkedAt _ _ -> checkedAt
                LocksFailed checkedAt -> checkedAt,
            locksOutdated = Nothing,
            locksFailed =
              HashMap.lookup did lockedMap <&> \case
                LocksApplied {} -> False
                LocksFailed _ -> True
          }
