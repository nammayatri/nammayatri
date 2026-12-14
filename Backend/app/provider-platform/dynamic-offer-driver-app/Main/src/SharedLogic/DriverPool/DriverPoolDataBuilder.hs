module SharedLogic.DriverPool.DriverPoolDataBuilder
  ( getOrBuildDriverPoolDataBatch,
    buildDriverPoolDataFromDB,
    rebuildDriverPoolDataIfStale,
  )
where

import qualified Data.HashMap.Strict as HashMap
import qualified Data.List as DL
import Data.Ord (Down (..))
import qualified Data.Set as Set
import qualified Domain.Types.DriverBankAccount as Fields
import qualified Domain.Types.FleetDriverAssociation as Fields
import qualified Domain.Types.FleetOwnerInformation as Fields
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
import qualified Storage.Queries.DriverBankAccount as QDBA
import qualified Storage.Queries.DriverInformation as QDI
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
  pure $ migratedEntries <> builtFromDB

rebuildDriverPoolDataIfStale ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id Driver ->
  m ()
rebuildDriverPoolDataIfStale driverId = do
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
  let diMap = HashMap.fromList $ map (\di -> (di.driverId, di)) driverInfos

  vehicles <- QV.findAllByDriverIds personIds
  let vMap = HashMap.fromList $ map (\v -> (cast v.driverId, v)) vehicles

  persons <- QP.getDriversByIdIn personIds
  let pMap = HashMap.fromList $ map (\p -> (cast p.id, p)) persons

  -- oldest first, so for a driver with several active links the newest one wins in the maps
  -- below (same rule as 'QFDA.findByDriverId')
  allFleetAssocs <- DL.sortOn (.createdAt) <$> QFDA.findAllByDriverIds personIds
  let fleetOwnerIdMap = HashMap.fromList $ map (\fa -> (cast fa.driverId, fa.fleetOwnerId)) allFleetAssocs
      fleetAssocs = if isPrepaidEnabled || onlinePayment then allFleetAssocs else []
      faMap = HashMap.fromList $ map (\fa -> (cast fa.driverId, fa)) fleetAssocs
      fleetOwnerPersonIds = DL.nub $ map (\fa -> Id @Person.Person fa.fleetOwnerId) allFleetAssocs

  bankAccounts <-
    if onlinePayment
      then QDBA.getDriverBankAccounts (DL.nub (personIds <> fleetOwnerPersonIds))
      else pure []
  let baMap = HashMap.fromList $ map (\ba -> (ba.driverId, ba)) bankAccounts

  fleetOwnerInfos <- if null fleetOwnerPersonIds then pure [] else QFOI.findAllByPrimaryKeys fleetOwnerPersonIds
  let fleetOwnerFOIMap = HashMap.fromList $ map (\foi -> (foi.fleetOwnerPersonId, foi)) fleetOwnerInfos
      companyOwnershipMap = HashMap.fromList $ map (\fa -> (cast fa.driverId, QFDA.companyOwnershipOfFleet (HashMap.lookup (Id @Person.Person fa.fleetOwnerId) fleetOwnerFOIMap))) allFleetAssocs

  walletBalances <- Migrations.fetchWalletBalances personIds

  now <- getClockTimeInMs
  nowUtc <- getCurrentTime
  pure $ mapMaybe (buildOne now nowUtc diMap vMap pMap baMap faMap fleetOwnerIdMap companyOwnershipMap fleetOwnerFOIMap walletBalances) driverIds
  where
    buildOne now nowUtc diMap vMap pMap baMap faMap fleetOwnerIdMap companyOwnershipMap fleetOwnerFOIMap walletBalances did = do
      di <- HashMap.lookup did diMap
      v <- HashMap.lookup did vMap
      p <- HashMap.lookup did pMap
      let fa = HashMap.lookup did faMap
      let effectiveBa = case fa >>= \assoc -> QFDA.financeFleetOwnerIdFor (QFDA.companyOwnershipOfFleet (HashMap.lookup (Id @Person.Person assoc.fleetOwnerId) fleetOwnerFOIMap)) assoc.fleetOwnerId of
            Just fleetOwnerId -> HashMap.lookup (Id @Person.Person fleetOwnerId) baMap
            Nothing -> HashMap.lookup (cast did :: Id Person.Person) baMap
      let fleetOwnerEnableCashRide = fa >>= \assoc -> HashMap.lookup (Id @Person.Person assoc.fleetOwnerId) fleetOwnerFOIMap >>= (.enableCashRide)
          cashRideEnabled = QFDA.effectiveEnableCashRide nowUtc di.enableCashRide fa fleetOwnerEnableCashRide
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
            selectedServiceTiers = v.selectedServiceTiers,
            selectedAutoAcceptTiers = v.selectedAutoAcceptTiers,
            enabled = di.enabled,
            blocked = di.blocked,
            isDisabledReasonFlag = Just (isJust di.disabledReasonFlag),
            subscribed = di.subscribed,
            rideBillingModel = di.rideBillingModel,
            canSwitchToRental = di.canSwitchToRental,
            canSwitchToInterCity = di.canSwitchToInterCity,
            canSwitchToIntraCity = di.canSwitchToIntraCity,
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
            airConditioned = v.airConditioned,
            luggageCapacity = v.luggageCapacity,
            vehicleRating = v.vehicleRating,
            registrationNo = v.registrationNo,
            cloudType = p.cloudType,
            walletBalance = HashMap.lookup (cast did :: Id Person.Person) walletBalances,
            schemaVersion = Just Migrations.currentSchemaVersion,
            lastUpdatedAt = Just now,
            -- Redis-only field, no driver_information column to recover it from on a cold rebuild.
            lastRideEndedAt = Nothing
          }
