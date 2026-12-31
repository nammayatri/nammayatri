module Storage.Queries.DriverInformationExtra where

import qualified Control.Monad.Catch as Catch
import qualified Database.Beam as B
import qualified Database.Beam.Query ()
import qualified Domain.Types.Common as Common
import qualified Domain.Types.DriverBlockTransactions as DTDBT
import qualified Domain.Types.DriverFlowStatus as DFS
import Domain.Types.DriverInformation as DriverInfo
import Domain.Types.DriverLocation as DriverLocation
import qualified Domain.Types.FleetOwnership as DFO
import Domain.Types.Merchant (Merchant)
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.Person as Person
import Domain.Types.Plan as P
import qualified Domain.Types.ServiceTierType as DVST
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (find, foldl, foldl', id, map, null)
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Maps.Types as Maps
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator (withTimeRedis)
import qualified Lib.Types.SpecialLocation as SL
import qualified Sequelize as Se
import qualified SharedLogic.DriverPool.LTSDataSync as LTSSync
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Beam.Common as SBC
import qualified Storage.Beam.DriverInformation as BeamDI
import qualified Storage.Beam.FleetDriverAssociation as BeamFDA
import qualified Storage.Beam.Person as BeamP
import qualified Storage.Queries.DriverBlockTransactions as QDBT
import Storage.Queries.OrphanInstances.DriverInformation ()
import Storage.Queries.OrphanInstances.FleetDriverAssociation ()
import Storage.Queries.OrphanInstances.Person ()
import qualified Storage.Queries.Transformers.FleetOwnerInformation as Transformers
import Tools.Error
import qualified Tools.Fields as Fields

-- Extra code goes here --
findById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person.Driver -> m (Maybe DriverInformation)
findById (Id driverInformationId) = findOneWithKV [Se.Is BeamDI.driverId $ Se.Eq driverInformationId]

findByVerifiedAndApprovedAndEnabled ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Bool ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Int ->
  Int ->
  Maybe [Text] ->
  m [DriverInformation]
findByVerifiedAndApprovedAndEnabled merchantOpCityId isVerified mbApproved mbEnabled mbFrom mbTo limit offset finalPersonIds = do
  case finalPersonIds of
    Just [] -> pure []
    _ -> do
      let approvedClauses = case mbApproved of
            Nothing -> []
            Just True ->
              [ Se.Is BeamDI.approved (Se.Eq (Just True))
              ]
            Just False ->
              [ Se.Or
                  [ Se.Is BeamDI.approved (Se.Eq Nothing),
                    Se.Is BeamDI.approved (Se.Eq (Just False))
                  ]
              ]
      let enabledClauses = case mbEnabled of
            Nothing -> []
            Just True ->
              [ Se.Is BeamDI.enabled (Se.Eq True)
              ]
            Just False ->
              [ Se.Is BeamDI.enabled (Se.Not (Se.Eq True))
              ]
      let clauses =
            [ Se.Is BeamDI.merchantOperatingCityId (Se.Eq (Just $ getId merchantOpCityId)),
              Se.Is BeamDI.verified (Se.Eq isVerified)
            ]
              <> approvedClauses
              <> enabledClauses
              <> maybe [] (\from -> [Se.Is BeamDI.updatedAt (Se.GreaterThanOrEq from)]) mbFrom
              <> maybe [] (\to -> [Se.Is BeamDI.updatedAt (Se.LessThanOrEq to)]) mbTo
              <> maybe [] (\pIds -> [Se.Is BeamDI.driverId (Se.In pIds)]) finalPersonIds

      findAllWithOptionsKV [Se.And clauses] (Se.Desc BeamDI.updatedAt) (Just limit) (Just offset)

-- | Stamp `disabledReasonFlag = FleetDisabled` as part of a fleet-disable cascade.
--   `enabled` is not written here — the funnel derives it via the explicitlyDisabled
--   gate on the next recompute. Caller must trigger a refresh to converge state.
markDisabledForFleetCascade :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Id Person.Driver -> m ()
markDisabledForFleetCascade (Id driverId) = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.disabledReasonFlag (Just DriverInfo.FleetDisabled),
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId (Se.Eq driverId)]
  LTSSync.syncDriverPoolDataToLTS (Id driverId) $
    LTSSync.emptyUpdate {LTSSync.isDisabledReasonFlag = LTSSync.Set (Just True)}

-- | Inverse of 'markDisabledForFleetCascade'. Re-enables a driver and clears
--   the FleetDisabled flag only if that's the active disable reason — leaves
--   drivers disabled for other reasons (e.g. ByDashboard) untouched.
clearFleetCascadeAndEnable :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Id Person.Driver -> m ()
clearFleetCascadeAndEnable driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.enabled True,
      Se.Set BeamDI.disabledReasonFlag Nothing,
      Se.Set BeamDI.lastEnabledOn (Just now),
      Se.Set BeamDI.updatedAt now
    ]
    [ Se.And
        [ Se.Is BeamDI.driverId (Se.Eq driverId.getId),
          Se.Is BeamDI.disabledReasonFlag (Se.Eq (Just DriverInfo.FleetDisabled))
        ]
    ]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate {LTSSync.enabled = LTSSync.Set True, LTSSync.isDisabledReasonFlag = LTSSync.Set (Just False)}

updateVerifiedState :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person.Driver -> Bool -> m ()
updateVerifiedState driverId isVerified = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.verified isVerified,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId (Se.Eq driverId.getId)]

-- | Mirrors the stamp onto all the driver's fleet associations (pending ones too: they can be approved
--   later), which a fleet's driver list without other filters sorts by.
updateFleetDriverAssociationDocsVerificationStatusUpdatedAtByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person.Driver -> UTCTime -> m ()
updateFleetDriverAssociationDocsVerificationStatusUpdatedAtByDriverId driverId now =
  updateWithKV
    [Se.Set BeamFDA.docsVerificationStatusUpdatedAt (Just now)]
    [Se.Is BeamFDA.driverId (Se.Eq driverId.getId)]

-- | Set `verified` and `approved` in a single write (`approved` only when given). Leaves `enabled` untouched.
--   On transition to verified, stamps `firstVerifiedAt` once (race-free).
--   Stamps `docsVerificationStatusUpdatedAt` (the onboarding lists' sort key) like every onboarding-flag write.
updateVerifiedAndApprovedState :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person.Driver -> Bool -> Maybe Bool -> m ()
updateVerifiedAndApprovedState driverId isVerified isApproved = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.verified isVerified,
      Se.Set BeamDI.updatedAt now,
      Se.Set BeamDI.approved isApproved,
      Se.Set BeamDI.docsVerificationStatusUpdatedAt (Just now)
    ]
    [Se.Is BeamDI.driverId (Se.Eq driverId.getId)]
  updateFleetDriverAssociationDocsVerificationStatusUpdatedAtByDriverId driverId now
  when isVerified $ stampFirstVerifiedAtIfNull driverId

updateDisabledReasonFlag :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Maybe DriverInfo.DisabledReasonFlag -> Id Person.Driver -> m ()
updateDisabledReasonFlag mbReason driverId = do
  now <- getCurrentTime
  mbDriverInfo <- findById driverId
  updateOneWithKV
    [ Se.Set BeamDI.disabledReasonFlag mbReason,
      Se.Set BeamDI.updatedAt now,
      Se.Set BeamDI.docsVerificationStatusUpdatedAt (Just now)
    ]
    ([Se.Is BeamDI.driverId (Se.Eq driverId.getId)] <> [Se.Is BeamDI.enabled (Se.Eq True) | isJust mbReason])
  when (isNothing mbReason || maybe False (.enabled) mbDriverInfo) $ do
    updateFleetDriverAssociationDocsVerificationStatusUpdatedAtByDriverId driverId now
    LTSSync.syncDriverPoolDataToLTS (cast driverId) $
      LTSSync.emptyUpdate {LTSSync.isDisabledReasonFlag = LTSSync.Set (Just (isJust mbReason))}

updateEnabledReasonFlag :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe DriverInfo.EnabledReasonFlag -> Id Person.Driver -> m ()
updateEnabledReasonFlag mbReason driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.enabledReasonFlag mbReason,
      Se.Set BeamDI.updatedAt now
    ]
    ([Se.Is BeamDI.driverId (Se.Eq driverId.getId)] <> [Se.Is BeamDI.enabled (Se.Eq False) | isJust mbReason])

getEnabledAt :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person.Driver -> m (Maybe UTCTime)
getEnabledAt driverId = do
  dInfo <- findById driverId
  return (dInfo >>= (.enabledAt))

findAllDriverIdExceptProvided :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Merchant -> DMOC.MerchantOperatingCity -> [Id Driver] -> m [Id Driver]
findAllDriverIdExceptProvided merchant opCity driverIdsToBeExcluded = do
  dbConf <- getReplicaBeamConfig
  result <- L.runDB dbConf $
    L.findRows $
      B.select $
        B.filter_'
          ( \driverInfo ->
              driverInfo.merchantId B.==?. B.val_ (Just $ getId merchant.id)
                B.&&?. (driverInfo.merchantOperatingCityId B.==?. B.val_ (Just $ getId opCity.id) B.||?. (B.sqlBool_ (B.isNothing_ driverInfo.merchantOperatingCityId) B.&&?. B.sqlBool_ (B.val_ (merchant.city == opCity.city))))
                B.&&?. driverInfo.verified B.==?. B.val_ True
                B.&&?. driverInfo.enabled B.==?. B.val_ True
                B.&&?. driverInfo.blocked B.==?. B.val_ False
                B.&&?. B.sqlBool_ (B.not_ (driverInfo.driverId `B.in_` (B.val_ . getId <$> driverIdsToBeExcluded)))
          )
          do
            B.all_ (BeamCommon.driverInformation BeamCommon.atlasDB)
  case result of
    Right res' -> do
      driverInfos <- catMaybes <$> mapM fromTType' res'
      pure $ DriverInfo.driverId <$> driverInfos
    Left _ -> pure []

findAllByEnabledAtInWindow :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe UTCTime -> Maybe UTCTime -> m [DriverInformation]
findAllByEnabledAtInWindow merchantOpCityId from to = do
  findAllWithKV
    [ Se.And
        [ Se.Is BeamDI.enabledAt $ Se.GreaterThanOrEq from,
          Se.Is BeamDI.enabledAt $ Se.LessThanOrEq to,
          Se.Is BeamDI.merchantOperatingCityId $ Se.Eq (Just merchantOpCityId.getId)
        ]
    ]

updateEnabledVerifiedState :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Id Driver -> Bool -> Maybe Bool -> Maybe Bool -> m ()
updateEnabledVerifiedState (Id driverId) isEnabled isVerified isApproved = do
  now <- getCurrentTime
  enabledAt <- getEnabledAt (Id driverId)
  updateOneWithKV
    ( [ Se.Set BeamDI.enabled isEnabled,
        Se.Set BeamDI.updatedAt now,
        Se.Set BeamDI.docsVerificationStatusUpdatedAt (Just now)
      ]
        <> ([Se.Set BeamDI.verified (fromJust isVerified) | isJust isVerified])
        <> ([Se.Set BeamDI.approved isApproved | isJust isApproved])
        <> ([Se.Set BeamDI.lastEnabledOn (Just now) | isEnabled])
        <> ([Se.Set BeamDI.enabledAt (Just now) | isEnabled && isNothing enabledAt])
    )
    [Se.Is BeamDI.driverId (Se.Eq driverId)]
  updateFleetDriverAssociationDocsVerificationStatusUpdatedAtByDriverId (Id driverId) now
  LTSSync.syncDriverPoolDataToLTS (Id driverId) $
    LTSSync.emptyUpdate {LTSSync.enabled = LTSSync.Set isEnabled}

updateActivityWithDriverFlowStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  (Bool -> Maybe Common.DriverMode -> Maybe DFS.DriverFlowStatus -> Maybe Bool -> Maybe UTCTime -> Id Person.Driver -> m ())
updateActivityWithDriverFlowStatus active mode driverFlowStatus mbHasRideStarted lastOfflineTime driverId = do
  now <- getCurrentTime
  updateOneWithKV
    ( [ Se.Set BeamDI.active active,
        Se.Set BeamDI.updatedAt now
      ]
        <> [Se.Set BeamDI.mode mode | isJust mode]
        <> [Se.Set BeamDI.driverFlowStatus driverFlowStatus | isJust driverFlowStatus]
        <> [Se.Set BeamDI.hasRideStarted mbHasRideStarted | isJust mbHasRideStarted]
        <> [Se.Set BeamDI.lastOfflineTime lastOfflineTime | isJust lastOfflineTime]
    )
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate
      { LTSSync.active = LTSSync.Set active,
        LTSSync.mode = if isJust mode then LTSSync.Set mode else LTSSync.Unchanged,
        LTSSync.hasRideStarted = if isJust mbHasRideStarted then LTSSync.Set mbHasRideStarted else LTSSync.Unchanged
      }

-- | Result of a block or restriction write under "longest block wins".
-- 'Applied' carries the end time now in force (Nothing = no end time, never auto-lifted).
-- 'Dropped' means the current one ends at least as late, so nothing was written.
data BlockWriteResult = Applied (Maybe UTCTime) | Dropped
  deriving (Show, Eq)

-- | Does a new block ending at @new@ end strictly later than the current one? Nothing = no end time.
endsLater :: Maybe UTCTime -> Maybe UTCTime -> Bool
endsLater _ Nothing = False
endsLater Nothing (Just _) = True
endsLater (Just new) (Just current) = new > current

-- | Apply a new block ending at @new@? @current@: Nothing = nothing active, Just end = active
-- until end (Just Nothing = no end time). Ties and earlier ends are dropped.
shouldApplyBlock :: Maybe (Maybe UTCTime) -> Maybe UTCTime -> Bool
shouldApplyBlock current new = maybe True (endsLater new) current

-- | A soft block restricts something only when its tier list is non-empty (search removes exactly
-- these tiers); @Nothing@ and @Just []@ both mean no soft block.
hasSoftBlockTiers :: Maybe [a] -> Bool
hasSoftBlockTiers = maybe False (not . null)

-- | End time of a time-bound block or restriction, if it is still active at @now@.
activeUntil :: UTCTime -> Maybe UTCTime -> Maybe UTCTime
activeUntil now = mfilter (> now)

-- | End time of the driver's current hard block: Nothing = not blocked, Just Nothing = no end time.
currentBlockEnd :: Maybe DriverInformation -> Maybe (Maybe UTCTime)
currentBlockEnd mbDriverInfo = do
  driverInfo <- mbDriverInfo
  guard driverInfo.blocked
  pure driverInfo.blockExpiryTime

-- | One log line for every dropped block or restriction.
logDroppedBlock :: MonadFlow m => Text -> Id Person.Driver -> Maybe UTCTime -> Maybe Text -> Maybe UTCTime -> m ()
logDroppedBlock kind driverId droppedEnd droppedReason currentEnd =
  logInfo $
    "LongestBlockWins: dropped kind=" <> kind
      <> " driverId="
      <> driverId.getId
      <> " droppedEnd="
      <> showEnd droppedEnd
      <> " droppedReason="
      <> fromMaybe "-" droppedReason
      <> " currentEnd="
      <> showEnd currentEnd
  where
    showEnd = maybe "none" show

-- | Per-driver lock around a block or restriction's read-compare-write, so two writes for one
-- driver can't both read the old state (the last write would win even when it ends sooner).
-- One key per driver for hard, permanent, soft and toll. Cross-app (no app key prefix), so the
-- driver app, allocator and kafka-consumers share it; in the master cloud's Redis when
-- master-cell routing is on (a plain local lock otherwise). Waits up to 'driverBlockLockMaxWait';
-- if the lock can't be taken (Redis error, or still held after the wait) the work runs without
-- it, as before the lock existed. Either way the work runs exactly once. Not re-entrant: a
-- function that takes this lock never calls another one that does.
withDriverBlockLock :: (MonadFlow m, Redis.HedisFlow m r) => Id Person.Driver -> m a -> m a
withDriverBlockLock = withDriverBlockLockMaxWait driverBlockLockMaxWait

-- | 'withDriverBlockLock' with a caller-chosen max wait (go-online uses a shorter one, so it stays
-- inside its own activity lock).
withDriverBlockLockMaxWait :: (MonadFlow m, Redis.HedisFlow m r) => NominalDiffTime -> Id Person.Driver -> m a -> m a
withDriverBlockLockMaxWait maxWait driverId work = do
  acquired <- acquireDriverBlockLock maxWait driverId
  if acquired
    then do
      result <- work `Catch.onException` releaseDriverBlockLock driverId
      releaseDriverBlockLock driverId
      pure result
    else work

driverBlockLockKey :: Id Person.Driver -> Text
driverBlockLockKey driverId = "DriverBlock:Lock:" <> driverId.getId

-- | Longer than the locked work can take: the write waits up to 10 s for the driver-pool
-- copy's own lock, plus the history row and the KV update. If the work outlived it, a second
-- writer could get in and the first one's release would delete the second one's lock.
driverBlockLockTtl :: Redis.ExpirationTime
driverBlockLockTtl = 30

driverBlockLockMaxWait :: NominalDiffTime
driverBlockLockMaxWait = fromIntegral driverBlockLockTtl + 5

driverBlockLockRetryDelayMicros :: Int
driverBlockLockRetryDelayMicros = 50000

-- | Only the acquire is inside the try, so an error here can never make the work run twice.
acquireDriverBlockLock :: (MonadFlow m, Redis.HedisFlow m r) => NominalDiffTime -> Id Person.Driver -> m Bool
acquireDriverBlockLock maxWait driverId = do
  startedAt <- getCurrentTime
  result <-
    withTryCatch "driverBlockLock:acquire" $
      withTimeRedis "driverBlock" "waitForBlockLock" $
        Redis.runInMasterCloudRedisCellWithCrossAppRedis (tryUntil startedAt)
  case result of
    Right True -> pure True
    Right False -> do
      logWarning $ "DriverBlockLock: writing without the lock for driver " <> driverId.getId <> ": still held after " <> show maxWait <> ", or Redis returned an error on every try"
      pure False
    Left err -> do
      logError $ "DriverBlockLock: writing without the lock for driver " <> driverId.getId <> ": the Redis call to take it failed: " <> show err
      pure False
  where
    tryUntil startedAt = do
      locked <- Redis.tryLockRedis (driverBlockLockKey driverId) driverBlockLockTtl
      if locked
        then pure True
        else do
          now <- getCurrentTime
          if diffUTCTime now startedAt >= maxWait
            then pure False
            else Kernel.Prelude.threadDelay driverBlockLockRetryDelayMicros >> tryUntil startedAt

-- | Never throws: a failed release only leaves the lock to expire after its TTL.
releaseDriverBlockLock :: (MonadFlow m, Redis.HedisFlow m r) => Id Person.Driver -> m ()
releaseDriverBlockLock driverId = do
  result <-
    withTryCatch "driverBlockLock:release" $
      Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.unlockRedis (driverBlockLockKey driverId)
  whenLeft result $ \err ->
    logError $ "DriverBlockLock: release failed for driver " <> driverId.getId <> " because the Redis delete failed; the lock expires on its own after " <> show driverBlockLockTtl <> " s: " <> show err

-- | Hard block (timed or indefinite). Applied only if the driver isn't blocked or the new
-- block ends strictly later; otherwise nothing is written (no history row, no field).
-- A block reads, compares and writes under the driver's block lock.
updateDynamicBlockedStateWithActivity :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Id Person.Driver -> Maybe Text -> Maybe Int -> Text -> Id Merchant -> Text -> Id DMOC.MerchantOperatingCity -> DTDBT.BlockedBy -> Bool -> Maybe Bool -> Maybe Common.DriverMode -> BlockReasonFlag -> m BlockWriteResult
updateDynamicBlockedStateWithActivity driverId blockedReason blockedExpiryTime dashboardUserName merchantId reasonCode merchantOperatingCityId blockedBy isBlocked mbActive mbMode blockReasonFlag = (if isBlocked then withDriverBlockLock driverId else identity) $ do
  now <- getCurrentTime
  driverInfo <- findById driverId
  let expiryTime = (\hrs -> addUTCTime (fromIntegral hrs * 3600) now) <$> blockedExpiryTime
  let current = currentBlockEnd driverInfo
  if isBlocked && not (shouldApplyBlock current expiryTime)
    then do
      logDroppedBlock "BLOCK" driverId expiryTime blockedReason (join current)
      pure Dropped
    else do
      uid <- generateGUID
      let driverBlockDetails =
            DTDBT.DriverBlockTransactions
              { blockLiftTime = expiryTime,
                blockReason = blockedReason,
                blockTimeInHours = blockedExpiryTime,
                driverId = driverId,
                id = uid,
                reasonCode = Just reasonCode,
                reportedAt = now,
                merchantId = Just merchantId,
                createdAt = now,
                updatedAt = now,
                merchantOperatingCityId = Just merchantOperatingCityId,
                blockedBy = blockedBy,
                requestorId = Just dashboardUserName,
                actionType = Just $ if isBlocked then DTDBT.BLOCK else DTDBT.UNBLOCK,
                blockReasonFlag = Just blockReasonFlag,
                specialZoneId = Nothing
              }

      QDBT.create driverBlockDetails
      let numOfLocks' = case driverInfo of
            Just driverInfoResult -> driverInfoResult.numOfLocks
            Nothing -> 0
      let activeState = (.active) <$> driverInfo
      let modeState = driverInfo >>= mode
      updateOneWithKV
        ( [ Se.Set BeamDI.blocked isBlocked,
            Se.Set BeamDI.blockedReason blockedReason,
            Se.Set BeamDI.blockExpiryTime expiryTime,
            Se.Set BeamDI.blockStateModifier (Just dashboardUserName),
            Se.Set BeamDI.active $ fromMaybe True (mbActive <|> activeState),
            Se.Set BeamDI.mode $ mbMode <|> modeState,
            Se.Set BeamDI.blockReasonFlag (Just blockReasonFlag),
            Se.Set BeamDI.updatedAt now,
            Se.Set BeamDI.docsVerificationStatusUpdatedAt (Just now)
          ]
            <> ([Se.Set BeamDI.numOfLocks (numOfLocks' + 1) | isBlocked])
        )
        [Se.Is BeamDI.driverId (Se.Eq (getId driverId))]
      -- A failed fleet timestamp update must not skip the pool sync below: the pool would keep the
      -- driver's old blocked state (a blocked driver would still get ride requests).
      fleetResult <- withTryCatch "blockWrite:fleetDocsTimestamp" $ updateFleetDriverAssociationDocsVerificationStatusUpdatedAtByDriverId driverId now
      whenLeft fleetResult $ \err ->
        logError $ "Block write for driver " <> driverId.getId <> ": the driver row was written, but the fleet association timestamp update failed: " <> show err
      LTSSync.syncDriverPoolDataToLTS (cast driverId) $
        LTSSync.emptyUpdate
          { LTSSync.blocked = LTSSync.Set isBlocked,
            LTSSync.active = LTSSync.Set $ fromMaybe True (mbActive <|> activeState),
            LTSSync.mode = LTSSync.Set $ mbMode <|> modeState
          }
      pure $ Applied expiryTime

-- | Permanent block (isBlocked = True: no end time) or unblock (isBlocked = False).
-- A permanent block is dropped only if the driver is already blocked with no end time.
-- Unblock is never compared and always returns @Applied Nothing@.
-- Only the block takes the driver's block lock: the unblock jobs and setActivity call the unblock
-- while already holding it (the lock isn't re-entrant).
updateBlockedState :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Id Person.Driver -> Bool -> Maybe Text -> Id Merchant -> Id DMOC.MerchantOperatingCity -> DTDBT.BlockedBy -> m BlockWriteResult
updateBlockedState driverId isBlocked blockStateModifier merchantId merchantOperatingCityId blockedBy = (if isBlocked then withDriverBlockLock driverId else identity) $ do
  now <- getCurrentTime
  driverInfo <- findById driverId
  let current = currentBlockEnd driverInfo
  if isBlocked && not (shouldApplyBlock current Nothing)
    then do
      logDroppedBlock "PERMANENT_BLOCK" driverId Nothing blockStateModifier (join current)
      pure Dropped
    else do
      uid <- generateGUID

      let driverBlockDetails =
            DTDBT.DriverBlockTransactions
              { blockLiftTime = Nothing,
                blockReason = Nothing,
                blockTimeInHours = Nothing,
                driverId = driverId,
                id = uid,
                reasonCode = Nothing,
                blockReasonFlag = Nothing,
                reportedAt = now,
                merchantId = Just merchantId,
                createdAt = now,
                updatedAt = now,
                merchantOperatingCityId = Just merchantOperatingCityId,
                blockedBy = blockedBy,
                actionType = Just $ if isBlocked then DTDBT.BLOCK else DTDBT.UNBLOCK,
                requestorId = blockStateModifier,
                specialZoneId = Nothing
              }

      QDBT.create driverBlockDetails
      let numOfLocks' = case driverInfo of
            Just driverInfoResult -> driverInfoResult.numOfLocks
            Nothing -> 0
      updateOneWithKV
        ( [ Se.Set BeamDI.blocked isBlocked,
            Se.Set BeamDI.blockStateModifier blockStateModifier,
            Se.Set BeamDI.blockExpiryTime Nothing, --this prevents wrong date to be in this column because same is passed in error to frontend
            Se.Set BeamDI.updatedAt now,
            Se.Set BeamDI.docsVerificationStatusUpdatedAt (Just now)
          ]
            <> ([Se.Set BeamDI.numOfLocks (numOfLocks' + 1) | isBlocked])
        )
        [Se.Is BeamDI.driverId (Se.Eq (getId driverId))]
      -- A failed fleet timestamp update must not skip the pool sync below: the pool would keep the
      -- driver's old blocked state (a blocked driver would still get ride requests).
      fleetResult <- withTryCatch "blockWrite:fleetDocsTimestamp" $ updateFleetDriverAssociationDocsVerificationStatusUpdatedAtByDriverId driverId now
      whenLeft fleetResult $ \err ->
        logError $ "Block write for driver " <> driverId.getId <> ": the driver row was written, but the fleet association timestamp update failed: " <> show err
      LTSSync.syncDriverPoolDataToLTS (cast driverId) $
        LTSSync.emptyUpdate {LTSSync.blocked = LTSSync.Set isBlocked}
      pure $ Applied Nothing

findByDriverIdActiveRide :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person.Driver -> m (Maybe DriverInformation)
findByDriverIdActiveRide (Id driverId) = findOneWithKV [Se.And [Se.Is BeamDI.driverId $ Se.Eq driverId, Se.Is BeamDI.onRide $ Se.Eq True]]

updateNotOnRideMultiple :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => [Id Person.Driver] -> m ()
updateNotOnRideMultiple driverIds = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamDI.onRide False,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId (Se.In (getId <$> driverIds))]
  Kernel.Prelude.mapM_ (\did -> LTSSync.syncDriverPoolDataToLTS (cast did) $ LTSSync.emptyUpdate {LTSSync.onRide = LTSSync.Set False}) driverIds

updateEnableCashRideForDrivers :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe Bool -> [Id Person.Driver] -> m ()
updateEnableCashRideForDrivers _ [] = pure ()
updateEnableCashRideForDrivers enableCashRide driverIds = do
  now <- getCurrentTime
  updateWithKV
    [Se.Set BeamDI.enableCashRide enableCashRide, Se.Set BeamDI.updatedAt now]
    [Se.Is BeamDI.driverId (Se.In (getId <$> driverIds))]

deleteById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person.Driver -> m ()
deleteById (Id driverId) = deleteWithKV [Se.Is BeamDI.driverId (Se.Eq driverId)]

getDrivers ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  [DriverInformation] ->
  m [Person]
getDrivers driverInfos = findAllWithKV [Se.Is BeamP.id $ Se.In personKeys]
  where
    personKeys = getId <$> fetchDriverIDsFromInfo driverInfos

getDriverInfos ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  [DriverLocation] ->
  m [DriverInformation]
getDriverInfos driverLocations = findAllWithKV [Se.And [Se.Is BeamDI.driverId $ Se.In personsKeys, Se.Is BeamDI.active $ Se.Eq True]]
  where
    personsKeys = getId <$> fetchDriverIDsFromLocations driverLocations

fetchDriverIDsFromLocations :: [DriverLocation] -> [Id Person]
fetchDriverIDsFromLocations = map DriverLocation.driverId

fetchDriverIDsFromInfo :: [DriverInformation] -> [Id Person]
fetchDriverIDsFromInfo = map DriverInfo.driverId

updatPayerVpa :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe Text -> Id Person.Driver -> m ()
updatPayerVpa payerVpa (Id driverId) = do
  now <- getCurrentTime
  updateOneWithKV
    ( [ Se.Set BeamDI.updatedAt now
      ]
        <> [Se.Set BeamDI.payerVpa payerVpa | isJust payerVpa]
    )
    [Se.Is BeamDI.driverId (Se.Eq driverId)]

updateHasAdvancedRide :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisLTSFlowEnv r) => Id Person.Driver -> Bool -> m ()
updateHasAdvancedRide (Id driverId) isOnAdvancedRide = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.hasAdvanceBooking (Just isOnAdvancedRide),
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId (Se.Eq driverId)]
  LTSSync.syncDriverPoolDataToLTS (Id driverId) $
    LTSSync.emptyUpdate {LTSSync.hasAdvanceBooking = LTSSync.Set (Just isOnAdvancedRide)}

updatePayoutVpaAndStatusByDriverIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe Text -> Maybe PayoutVpaStatus -> [Id Person.Driver] -> m ()
updatePayoutVpaAndStatusByDriverIds payoutVpa payoutVpaStatus driverIds = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamDI.payoutVpaStatus payoutVpaStatus,
      Se.Set BeamDI.payoutVpa payoutVpa,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId (Se.In (getId <$> driverIds))]

updateTripCategoryAndTripEndLocationByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisLTSFlowEnv r) => Id Person.Driver -> Maybe Common.TripCategory -> Maybe Maps.LatLong -> m ()
updateTripCategoryAndTripEndLocationByDriverId driverId tripCategory tripEndLocation = do
  now <- getCurrentTime
  updateOneWithKV
    ( [Se.Set BeamDI.onRideTripCategory tripCategory | isJust tripCategory]
        <> [ Se.Set BeamDI.driverTripEndLocationLat (fmap (.lat) tripEndLocation),
             Se.Set BeamDI.driverTripEndLocationLon (fmap (.lon) tripEndLocation),
             Se.Set BeamDI.updatedAt now
           ]
    )
    [Se.Is BeamDI.driverId (Se.Eq (getId driverId))]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate
      { LTSSync.onRideTripCategory = if isJust tripCategory then LTSSync.Set (show <$> tripCategory) else LTSSync.Unchanged,
        LTSSync.driverTripEndLocation = LTSSync.Set tripEndLocation
      }

updateOnRideAndTripEndLocationByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisLTSFlowEnv r) => Id Person.Driver -> Bool -> Maybe Maps.LatLong -> m ()
updateOnRideAndTripEndLocationByDriverId driverId onRide tripEndLocation = do
  now <- getCurrentTime
  updateOneWithKV
    ( [Se.Set BeamDI.onRide onRide]
        <> [ Se.Set BeamDI.driverTripEndLocationLat (fmap (.lat) tripEndLocation),
             Se.Set BeamDI.driverTripEndLocationLon (fmap (.lon) tripEndLocation),
             Se.Set BeamDI.updatedAt now
           ]
    )
    [Se.Is BeamDI.driverId (Se.Eq (getId driverId))]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate
      { LTSSync.onRide = LTSSync.Set onRide,
        LTSSync.driverTripEndLocation = LTSSync.Set tripEndLocation,
        LTSSync.lastRideEndedAt = if not onRide then LTSSync.Set (Just now) else LTSSync.Unchanged
      }

updateServicesEnabled :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> [P.ServiceNames] -> m ()
updateServicesEnabled driverIds services = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamDI.servicesEnabledForSubscription (Just services),
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId (Se.In driverIds)]

updateAadhaarNumber :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe (EncryptedHashed Text) -> Id Person.Driver -> m ()
updateAadhaarNumber aadhaarNumber driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.aadhaarNumberEncrypted (Transformers.mkFieldEncrypted aadhaarNumber),
      Se.Set BeamDI.aadhaarNumberHash (Transformers.mkFieldHash aadhaarNumber),
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]

updatePanNumber :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe (EncryptedHashed Text) -> Id Person.Driver -> m ()
updatePanNumber panNumber driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.panNumberEncrypted (Transformers.mkFieldEncrypted panNumber),
      Se.Set BeamDI.panNumberHash (Transformers.mkFieldHash panNumber),
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]

updateApproved :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe Bool -> Id Person.Driver -> m ()
updateApproved approved driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.approved approved,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]

updateOnboardingAs :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe DriverInfo.OnboardingAs -> Bool -> Id Person.Driver -> m ()
updateOnboardingAs onboardingAs fleetSeeker driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.onboardingAs onboardingAs,
      Se.Set BeamDI.fleetSeeker (Just fleetSeeker),
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]

updateOnboardingType :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe DFO.OnboardingType -> Id Person.Driver -> m ()
updateOnboardingType onboardingType driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.onboardingType onboardingType,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]

-- | Stamp `firstVerifiedAt = now` only if it is currently NULL — atomic, so concurrent status
--   polls cannot double-stamp / overwrite the first-verification timestamp.
stampFirstVerifiedAtIfNull :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person.Driver -> m ()
stampFirstVerifiedAtIfNull driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.firstVerifiedAt (Just now),
      Se.Set BeamDI.updatedAt now
    ]
    [ Se.And
        [ Se.Is BeamDI.driverId $ Se.Eq (getId driverId),
          Se.Is BeamDI.firstVerifiedAt $ Se.Eq Nothing
        ]
    ]

updateDlNumber :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe (EncryptedHashed Text) -> Id Person.Driver -> m ()
updateDlNumber dlNumber driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.dlNumberEncrypted (Transformers.mkFieldEncrypted dlNumber),
      Se.Set BeamDI.dlNumberHash (Transformers.mkFieldHash dlNumber),
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]

updateOnlineDurationRefreshedAt :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person.Driver -> UTCTime -> m ()
updateOnlineDurationRefreshedAt (Id driverId) onlineDurationRefreshedAt = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.onlineDurationRefreshedAt $ Just onlineDurationRefreshedAt,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId (Se.Eq driverId)]

-- | Redis first: Postgres is read only for the drivers with no row in Redis. driverId is the primary key.
findAllByDriverIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> m [DriverInformation]
findAllByDriverIds [] = pure []
findAllByDriverIds driverIds = findAllWithKVInBatch (clauseFor driverIds) BeamDI.driverId driverIds clauseFor
  where
    clauseFor idTexts = [Se.Is BeamDI.driverId $ Se.In idTexts]

countEnabledByDriverIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> m Int
countEnabledByDriverIds driverIds = fromMaybe 0 <$> mbCountEnabledByDriverIds driverIds

-- Nothing only when the replica read fails. An empty driver list and a real zero are Just 0.
mbCountEnabledByDriverIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> m (Maybe Int)
mbCountEnabledByDriverIds driverIds =
  if null driverIds
    then pure (Just 0)
    else do
      dbConf <- getReplicaBeamConfig
      res <-
        L.runDB dbConf $
          L.findRows $
            B.select $
              B.aggregate_ (\_ -> B.as_ @Int B.countAll_) $
                B.filter_'
                  ( \driverInfo ->
                      B.sqlBool_ (driverInfo.driverId `B.in_` (B.val_ <$> driverIds))
                        B.&&?. driverInfo.enabled B.==?. B.val_ True
                  )
                  $ B.all_ (SBC.driverInformation SBC.atlasDB)
      case res of
        Right (n : _) -> pure (Just n)
        Right [] -> pure (Just 0)
        Left err -> do
          logTagError "countEnabledByDriverIds" $ "enabled count failed err=" <> show err
          pure Nothing

-- Nothing only when the replica read fails. An empty driver list is Just [].
mbEnabledDriverIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> m (Maybe [Text])
mbEnabledDriverIds driverIds =
  if null driverIds
    then pure (Just [])
    else do
      dbConf <- getReplicaBeamConfig
      res <-
        L.runDB dbConf $
          L.findRows $
            B.select $
              B.aggregate_ (\driverInfo -> B.group_ driverInfo.driverId) $
                B.filter_'
                  ( \driverInfo ->
                      B.sqlBool_ (driverInfo.driverId `B.in_` (B.val_ <$> driverIds))
                        B.&&?. driverInfo.enabled B.==?. B.val_ True
                  )
                  $ B.all_ (SBC.driverInformation SBC.atlasDB)
      case res of
        Right ids -> pure (Just ids)
        Left err -> do
          logTagError "mbEnabledDriverIds" $ "enabled drivers failed err=" <> show err
          pure Nothing

updateMerchantIdAndCityIdByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person.Person -> Id Merchant -> Id DMOC.MerchantOperatingCity -> m ()
updateMerchantIdAndCityIdByDriverId driverId merchantId merchantOperatingCityId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.merchantId (Just $ getId merchantId),
      Se.Set BeamDI.merchantOperatingCityId (Just $ getId merchantOperatingCityId),
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId (Se.Eq $ getId driverId)]

findEligibleForScheduledPayout ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Int ->
  Maybe (Id Person.Driver) ->
  Bool ->
  m [DriverInformation]
findEligibleForScheduledPayout merchantOpCityId batchSize mbLastDriverId isPayoutVpaRequired = do
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is BeamDI.merchantOperatingCityId $ Se.Eq (Just merchantOpCityId.getId),
          Se.Is BeamDI.enabled $ Se.Eq True,
          Se.Is BeamDI.blocked $ Se.Eq False,
          -- NULL-safe: a plain `Se.Not (Se.Eq (Just True))` renders as `<> true`, which silently
          -- drops rows where is_blocked_for_scheduled_payout IS NULL (the default) via SQL 3-valued logic.
          Se.Or
            [ Se.Is BeamDI.isBlockedForScheduledPayout $ Se.Eq Nothing,
              Se.Is BeamDI.isBlockedForScheduledPayout $ Se.Eq (Just False)
            ]
        ]
          <> (if isPayoutVpaRequired then [Se.Is BeamDI.payoutVpa $ Se.Not (Se.Eq Nothing)] else [])
          <> maybe [] (\lastId -> [Se.Is BeamDI.driverId $ Se.GreaterThan (getId lastId)]) mbLastDriverId
    ]
    (Se.Asc BeamDI.driverId)
    (Just batchSize)
    Nothing

-- | Fetch drivers who are currently on a ride with ride started, belonging to any of the given cities.
-- Uses limit/offset for pagination.
findOnRideDriversWithRideStartedByMerchantOpCityIds ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  [Id DMOC.MerchantOperatingCity] ->
  Int ->
  Int ->
  m [DriverInformation]
findOnRideDriversWithRideStartedByMerchantOpCityIds merchantOpCityIds limitVal offsetVal =
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is BeamDI.onRide $ Se.Eq True,
          Se.Is BeamDI.hasRideStarted $ Se.Eq (Just True),
          Se.Is BeamDI.merchantOperatingCityId $ Se.In (Just . getId <$> merchantOpCityIds)
        ]
    ]
    (Se.Asc BeamDI.driverId)
    (Just limitVal)
    (Just offsetVal)

-- | The ids of a city's drivers who joined at or after the given time, a batch at a time: the next ones after the given last
-- id, in id order. For marking the drivers a city's rules cover.
findDriverIdsByCityJoinedSince ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  Maybe (Id Person.Person) ->
  Int ->
  m [Id Person.Person]
findDriverIdsByCityJoinedSince cityId since mbLastId batchSize =
  map (.driverId)
    <$> findAllWithOptionsKV
      [ Se.And
          ( [ Se.Is BeamDI.merchantOperatingCityId $ Se.Eq (Just (getId cityId)),
              Se.Is BeamDI.createdAt $ Se.GreaterThanOrEq since
            ]
              <> maybe [] (\lastId -> [Se.Is BeamDI.driverId $ Se.GreaterThan (getId lastId)]) mbLastId
          )
      ]
      (Se.Asc BeamDI.driverId)
      (Just batchSize)
      Nothing

-- | Moves a driver's information to another operating city, and marks their dispatch summary so their locks are worked out
-- again for the new city (a city's rules cover its drivers, and 'findDriverIdsByCityJoinedSince' reads this city).
updateMerchantOperatingCityId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Id DMOC.MerchantOperatingCity -> Id Person.Person -> m ()
updateMerchantOperatingCityId cityId driverId = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set BeamDI.merchantOperatingCityId (Just (getId cityId)), Se.Set BeamDI.updatedAt now] [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate {LTSSync.locksOutdated = LTSSync.Set (Just True)}

updateOnRide :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Bool -> Id Person.Person -> m ()
updateOnRide onRide driverId = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set BeamDI.onRide onRide, Se.Set BeamDI.updatedAt now] [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate {LTSSync.onRide = LTSSync.Set onRide}

updateOnNudgeRide :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Maybe Bool -> Id Person.Person -> m ()
updateOnNudgeRide onNudgeRide driverId = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set BeamDI.onNudgeRide onNudgeRide, Se.Set BeamDI.updatedAt now] [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate {LTSSync.onNudgeRide = LTSSync.Set onNudgeRide}

updateOnRideAndLatestScheduledBookingAndPickup ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  Bool ->
  Maybe UTCTime ->
  Maybe Maps.LatLong ->
  Id Person.Person ->
  m ()
updateOnRideAndLatestScheduledBookingAndPickup onRide latestScheduledBooking latestScheduledPickup driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.onRide onRide,
      Se.Set BeamDI.latestScheduledBooking latestScheduledBooking,
      Se.Set BeamDI.latestScheduledPickupLat (fmap (.lat) latestScheduledPickup),
      Se.Set BeamDI.latestScheduledPickupLon (fmap (.lon) latestScheduledPickup),
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate
      { LTSSync.onRide = LTSSync.Set onRide,
        LTSSync.latestScheduledBooking = LTSSync.Set latestScheduledBooking,
        LTSSync.latestScheduledPickup = LTSSync.Set latestScheduledPickup
      }

-- Class 1 wrappers for src-read-only functions with LTS sync

-- | Hand-written rather than generated: the scheduled-hold gate is read from LTS pool data
-- during driver pooling, so the write must sync there too or the filter keeps seeing no hold.
updateLatestScheduledBookingAndPickup ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  Maybe UTCTime ->
  Maybe Maps.LatLong ->
  Id Person.Person ->
  m ()
updateLatestScheduledBookingAndPickup latestScheduledBooking latestScheduledPickup driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.latestScheduledBooking latestScheduledBooking,
      Se.Set BeamDI.latestScheduledPickupLat (fmap (.lat) latestScheduledPickup),
      Se.Set BeamDI.latestScheduledPickupLon (fmap (.lon) latestScheduledPickup),
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate
      { LTSSync.latestScheduledBooking = LTSSync.Set latestScheduledBooking,
        LTSSync.latestScheduledPickup = LTSSync.Set latestScheduledPickup
      }

updateDriverInformation ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  Bool ->
  Bool ->
  Bool ->
  Bool ->
  Bool ->
  Bool ->
  Maybe Text ->
  Bool ->
  Maybe Meters ->
  Maybe Meters ->
  Maybe Meters ->
  Maybe Bool ->
  Maybe Int ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe DriverInfo.OnboardingAs ->
  Maybe Text ->
  Maybe DriverInfo.AddressDocumentType ->
  Maybe Text ->
  Maybe Text ->
  Maybe DriverInfo.MapProvider ->
  Id Person.Person ->
  m ()
updateDriverInformation canDowngradeToSedan canDowngradeToHatchback canDowngradeToTaxi canSwitchToRental canSwitchToInterCity canSwitchToIntraCity availableUpiApps isPetModeEnabled tripDistanceMaxThreshold tripDistanceMinThreshold maxPickupRadius isSilentModeEnabled rideRequestVolume isTTSEnabled isHighAccuracyLocationEnabled rideRequestVolumeEnabled onboardingAs address addressDocumentType nomineeName nomineeRelationship preferredMapProvider driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.canDowngradeToSedan canDowngradeToSedan,
      Se.Set BeamDI.canDowngradeToHatchback canDowngradeToHatchback,
      Se.Set BeamDI.canDowngradeToTaxi canDowngradeToTaxi,
      Se.Set BeamDI.canSwitchToRental (Just canSwitchToRental),
      Se.Set BeamDI.canSwitchToInterCity (Just canSwitchToInterCity),
      Se.Set BeamDI.canSwitchToIntraCity (Just canSwitchToIntraCity),
      Se.Set BeamDI.availableUpiApps availableUpiApps,
      Se.Set BeamDI.isPetModeEnabled (Just isPetModeEnabled),
      Se.Set BeamDI.tripDistanceMaxThreshold tripDistanceMaxThreshold,
      Se.Set BeamDI.tripDistanceMinThreshold tripDistanceMinThreshold,
      Se.Set BeamDI.maxPickupRadius maxPickupRadius,
      Se.Set BeamDI.isSilentModeEnabled isSilentModeEnabled,
      Se.Set BeamDI.rideRequestVolume rideRequestVolume,
      Se.Set BeamDI.isTTSEnabled isTTSEnabled,
      Se.Set BeamDI.isHighAccuracyLocationEnabled isHighAccuracyLocationEnabled,
      Se.Set BeamDI.rideRequestVolumeEnabled rideRequestVolumeEnabled,
      Se.Set BeamDI.onboardingAs onboardingAs,
      Se.Set BeamDI.address address,
      Se.Set BeamDI.addressDocumentType addressDocumentType,
      Se.Set BeamDI.nomineeName nomineeName,
      Se.Set BeamDI.nomineeRelationship nomineeRelationship,
      Se.Set BeamDI.preferredMapProvider preferredMapProvider,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate
      { LTSSync.canSwitchToRental = LTSSync.Set canSwitchToRental,
        LTSSync.canSwitchToInterCity = LTSSync.Set canSwitchToInterCity,
        LTSSync.canSwitchToIntraCity = LTSSync.Set canSwitchToIntraCity,
        LTSSync.isPetModeEnabled = LTSSync.Set isPetModeEnabled,
        LTSSync.tripDistanceMaxThreshold = LTSSync.Set tripDistanceMaxThreshold,
        LTSSync.tripDistanceMinThreshold = LTSSync.Set tripDistanceMinThreshold,
        LTSSync.maxPickupRadius = LTSSync.Set maxPickupRadius
      }

updateSubscription :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Bool -> Id Person.Person -> m ()
updateSubscription subscribed driverId = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set BeamDI.subscribed subscribed, Se.Set BeamDI.updatedAt now] [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate {LTSSync.subscribed = LTSSync.Set subscribed}

-- | Sole writer for `ride_billing_model`. Every write must come through here, never a
-- raw `updateOneWithKV`: dispatch reads the denormalised copy in the LTS
-- `driver-pool-data:<driverId>` Redis key, so a write that skips the sync leaves the
-- driver gated on a stale model until the key's (1 year) TTL lapses.
-- (`updateServicesEnabled` needs no such sync: DriverPoolData carries
-- rideBillingModel but not servicesEnabledForSubscription, and the pooling guard
-- reads only the former.)
updateRideBillingModel :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Maybe P.ServiceNames -> Id Person.Person -> m ()
updateRideBillingModel rideBillingModel driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.rideBillingModel rideBillingModel,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate {LTSSync.rideBillingModel = LTSSync.Set rideBillingModel}

-- | Set the billing model only when the driver does not already have one.
setRideBillingModelIfUnset :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => P.ServiceNames -> Id Person.Person -> m ()
setRideBillingModelIfUnset model driverId = do
  mbDriverInfo <- findById (cast driverId)
  when (maybe False (isNothing . (.rideBillingModel)) mbDriverInfo) $
    updateRideBillingModel (Just model) driverId

-- | Soft block (tiers until an end time). Applied only if no soft block is active
-- (tiers set and end time in the future) or the new one ends strictly later; the winner's
-- tiers and reason replace the old ones. Reads, compares and writes under the driver's block lock.
setSoftBlock :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Maybe [DVST.ServiceTierType] -> UTCTime -> Maybe Text -> Id Person.Person -> m BlockWriteResult
setSoftBlock softBlockStiers softBlockExpiryTime softBlockReasonFlag driverId = withDriverBlockLock (cast driverId) $ do
  now <- getCurrentTime
  mbDriverInfo <- findById (cast driverId)
  -- Active = a non-empty tier list and the end time still ahead.
  let current = do
        driverInfo <- mbDriverInfo
        guard (hasSoftBlockTiers driverInfo.softBlockStiers)
        activeUntil now driverInfo.softBlockExpiryTime
  if not (shouldApplyBlock (Just <$> current) (Just softBlockExpiryTime))
    then do
      logDroppedBlock "SOFT_BLOCK" (cast driverId) (Just softBlockExpiryTime) softBlockReasonFlag current
      pure Dropped
    else do
      writeSoftBlock softBlockStiers (Just softBlockExpiryTime) softBlockReasonFlag driverId
      pure $ Applied (Just softBlockExpiryTime)

-- | Clear a soft block right away (dashboard unblock, soft-block unblock job). Never compared.
-- Takes no lock: the soft-block job and setActivity call it while holding the driver's block lock.
clearSoftBlock :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Id Person.Person -> m ()
clearSoftBlock = writeSoftBlock Nothing Nothing Nothing

writeSoftBlock :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Maybe [DVST.ServiceTierType] -> Maybe UTCTime -> Maybe Text -> Id Person.Person -> m ()
writeSoftBlock softBlockStiers softBlockExpiryTime softBlockReasonFlag driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.softBlockStiers softBlockStiers,
      Se.Set BeamDI.softBlockExpiryTime softBlockExpiryTime,
      Se.Set BeamDI.softBlockReasonFlag softBlockReasonFlag,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate {LTSSync.softBlockStiers = LTSSync.Set softBlockStiers}

updateSpecialLocWarriorInfo :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Bool -> Maybe (Id SL.SpecialLocation) -> [Id SL.SpecialLocation] -> Maybe UTCTime -> Id Person.Person -> m ()
updateSpecialLocWarriorInfo isSpecialLocWarrior preferredPrimarySpecialLocId preferredSecondarySpecialLocIds specialLocWarriorEnabledAt driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.isSpecialLocWarrior (Just isSpecialLocWarrior),
      Se.Set BeamDI.preferredPrimarySpecialLocId (getId <$> preferredPrimarySpecialLocId),
      Se.Set BeamDI.preferredSecondarySpecialLocIds (Just (map getId preferredSecondarySpecialLocIds)),
      Se.Set BeamDI.specialLocWarriorEnabledAt specialLocWarriorEnabledAt,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate {LTSSync.isSpecialLocWarrior = LTSSync.Set isSpecialLocWarrior}

-- | Toll-route restriction until a time. Keeps the later time: a new one that doesn't end
-- strictly after an active one is dropped. Reads, compares and writes under the driver's block lock.
updateTollRouteBlockedTill :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => UTCTime -> Id Person.Person -> m BlockWriteResult
updateTollRouteBlockedTill tollRouteBlockedTill driverId = withDriverBlockLock (cast driverId) $ do
  now <- getCurrentTime
  mbDriverInfo <- findById (cast driverId)
  let current = activeUntil now (mbDriverInfo >>= (.tollRouteBlockedTill))
  if not (shouldApplyBlock (Just <$> current) (Just tollRouteBlockedTill))
    then do
      logDroppedBlock "TOLL_ROUTE_BLOCK" (cast driverId) (Just tollRouteBlockedTill) Nothing current
      pure Dropped
    else do
      updateOneWithKV [Se.Set BeamDI.tollRouteBlockedTill (Just tollRouteBlockedTill), Se.Set BeamDI.updatedAt now] [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
      LTSSync.syncDriverPoolDataToLTS (cast driverId) $
        LTSSync.emptyUpdate {LTSSync.tollRouteBlockedTill = LTSSync.Set (Just tollRouteBlockedTill)}
      pure $ Applied (Just tollRouteBlockedTill)

removeAcUsageRestriction :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Maybe Double -> DriverInfo.AirConditionedRestrictionType -> Int -> Id Person.Person -> m ()
removeAcUsageRestriction airConditionScore acUsageRestrictionType acRestrictionLiftCount driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.airConditionScore airConditionScore,
      Se.Set BeamDI.acUsageRestrictionType (Just acUsageRestrictionType),
      Se.Set BeamDI.acRestrictionLiftCount acRestrictionLiftCount,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate
      { LTSSync.acUsageRestrictionType = LTSSync.Set (Just $ show acUsageRestrictionType),
        LTSSync.acRestrictionLiftCount = LTSSync.Set acRestrictionLiftCount,
        LTSSync.airConditionScore = LTSSync.Set airConditionScore
      }

updateAcUsageRestrictionAndScore :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => DriverInfo.AirConditionedRestrictionType -> Maybe Double -> Id Person.Person -> m ()
updateAcUsageRestrictionAndScore acUsageRestrictionType airConditionScore driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.acUsageRestrictionType (Just acUsageRestrictionType),
      Se.Set BeamDI.airConditionScore airConditionScore,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate
      { LTSSync.acUsageRestrictionType = LTSSync.Set (Just $ show acUsageRestrictionType),
        LTSSync.airConditionScore = LTSSync.Set airConditionScore
      }

updateRentalInterCityAndIntraCitySwitch :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisLTSFlowEnv r) => Bool -> Bool -> Bool -> Id Person.Person -> m ()
updateRentalInterCityAndIntraCitySwitch canSwitchToRental canSwitchToInterCity canSwitchToIntraCity driverId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamDI.canSwitchToRental (Just canSwitchToRental),
      Se.Set BeamDI.canSwitchToInterCity (Just canSwitchToInterCity),
      Se.Set BeamDI.canSwitchToIntraCity (Just canSwitchToIntraCity),
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate
      { LTSSync.canSwitchToRental = LTSSync.Set canSwitchToRental,
        LTSSync.canSwitchToInterCity = LTSSync.Set canSwitchToInterCity,
        LTSSync.canSwitchToIntraCity = LTSSync.Set canSwitchToIntraCity
      }

data AirportBlockLogInfo = AirportBlockLogInfo
  { blockedBy :: DTDBT.BlockedBy,
    reason :: Maybe Text,
    specialZoneId :: Maybe Text,
    requestorId :: Maybe Text,
    merchantId :: Id Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity
  }

updateAirportSwitch :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisLTSFlowEnv r) => DriverInfo.AirportRestrictionType -> Maybe UTCTime -> Maybe AirportBlockLogInfo -> Id Person.Person -> m ()
updateAirportSwitch enableForAirport mbBlockExpiryTime mbLogInfo driverId = do
  now <- getCurrentTime
  let blockExpiryTime = case enableForAirport of
        DriverInfo.BLOCKED -> mbBlockExpiryTime
        _ -> Nothing
  updateOneWithKV
    [ Se.Set BeamDI.enableForAirport (Just enableForAirport),
      Se.Set BeamDI.airportBlockExpiryTime blockExpiryTime,
      Se.Set BeamDI.updatedAt now
    ]
    [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate {LTSSync.enableForAirport = LTSSync.Set (Just enableForAirport)}
  Kernel.Prelude.whenJust mbLogInfo $ \logCtx -> do
    let mbAction = case enableForAirport of
          DriverInfo.BLOCKED -> Just (DTDBT.BLOCK, logCtx.reason, blockExpiryTime)
          DriverInfo.ENABLED -> Just (DTDBT.UNBLOCK, logCtx.reason, Nothing)
          DriverInfo.DISABLED -> Nothing
    Kernel.Prelude.whenJust mbAction $ \(actionType, logReason, logLiftTime) ->
      logAirportBlockTransaction driverId actionType logReason logLiftTime logCtx.specialZoneId logCtx.blockedBy logCtx.requestorId logCtx.merchantId logCtx.merchantOperatingCityId

logAirportBlockTransaction ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id Person.Person ->
  DTDBT.ActionType ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Text ->
  DTDBT.BlockedBy ->
  Maybe Text ->
  Id Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m ()
logAirportBlockTransaction driverId actionType mbReason mbBlockLiftTime mbSpecialZoneId blockedBy mbRequestorId merchantId merchantOperatingCityId = do
  now <- getCurrentTime
  uid <- generateGUID
  let blockTimeInHours = mbBlockLiftTime <&> \liftTime -> max 0 (floor (diffUTCTime liftTime now / 3600))
  QDBT.create $
    DTDBT.DriverBlockTransactions
      { blockLiftTime = mbBlockLiftTime,
        blockReason = mbReason,
        blockTimeInHours = blockTimeInHours,
        driverId = driverId,
        id = uid,
        reasonCode = Nothing,
        reportedAt = now,
        merchantId = Just merchantId,
        createdAt = now,
        updatedAt = now,
        merchantOperatingCityId = Just merchantOperatingCityId,
        blockedBy = blockedBy,
        requestorId = mbRequestorId,
        actionType = Just actionType,
        blockReasonFlag = Nothing,
        specialZoneId = mbSpecialZoneId
      }

isAirportEligible :: UTCTime -> DriverInfo.DriverInformation -> Bool
isAirportEligible now di = case di.enableForAirport of
  DriverInfo.ENABLED -> True
  DriverInfo.DISABLED -> False
  DriverInfo.BLOCKED -> maybe False (now >=) di.airportBlockExpiryTime

resolveAirportRestriction :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisLTSFlowEnv r) => UTCTime -> DriverInfo.DriverInformation -> m DriverInfo.AirportRestrictionType
resolveAirportRestriction now di =
  if di.enableForAirport == DriverInfo.BLOCKED && isAirportEligible now di
    then do
      updateAirportSwitch DriverInfo.ENABLED Nothing Nothing di.driverId
      pure DriverInfo.ENABLED
    else pure di.enableForAirport

updateForwardBatchingEnabled :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Bool -> Id Person.Person -> m ()
updateForwardBatchingEnabled forwardBatchingEnabled driverId = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set BeamDI.forwardBatchingEnabled (Just forwardBatchingEnabled), Se.Set BeamDI.updatedAt now] [Se.Is BeamDI.driverId $ Se.Eq (getId driverId)]
  LTSSync.syncDriverPoolDataToLTS (cast driverId) $
    LTSSync.emptyUpdate {LTSSync.forwardBatchingEnabled = LTSSync.Set forwardBatchingEnabled}
