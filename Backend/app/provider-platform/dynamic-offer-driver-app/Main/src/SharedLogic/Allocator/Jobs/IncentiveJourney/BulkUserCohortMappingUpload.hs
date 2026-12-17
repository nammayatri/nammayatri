{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

module SharedLogic.Allocator.Jobs.IncentiveJourney.BulkUserCohortMappingUpload
  ( runBulkUserCohortMappingUploadJob,
    defaultBatchSize,
    defaultRescheduleDelaySeconds,
    clampBatchSize,
    maxAttempts,
  )
where

import qualified AWS.S3 as S3
import qualified Data.ByteString.Lazy as LBS
import Data.Csv (FromNamedRecord (..), Header, decodeByName, (.:))
import qualified Data.List as List
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (defaultTimeLocale, parseTimeM)
import qualified Data.Vector as V
import qualified Domain.Action.UI.DriverAreaPreference as DAreaPref
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Beam.Lib.UtilsTH (HasSchemaName)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.IncentiveJourney as IJ
import qualified Lib.IncentiveJourney.CampaignSync as CampaignSync
import qualified Lib.IncentiveJourney.Domain.Types.AutoApplyCohortMapping as DAuto
import qualified Lib.IncentiveJourney.Domain.Types.BulkUserCohortMappingRun as DBulkRun
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.Common as Common
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as DIJ
import qualified Lib.IncentiveJourney.Domain.Types.UserCohortMapping as DUCM
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import Lib.IncentiveJourney.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.IncentiveJourney.Storage.CachedQueries.Assignment as CQAssignment
import qualified Lib.IncentiveJourney.Storage.CachedQueries.AutoApplyCohortMapping as CQAuto
import qualified Lib.IncentiveJourney.Storage.CachedQueries.IncentiveJourney as CQJourney
import qualified Lib.IncentiveJourney.Storage.CachedQueries.IncentiveJourneyMilestone as CQMilestone
import qualified Lib.IncentiveJourney.Storage.Queries.BulkUserCohortMappingRunExtra as QBulkRunExtra
import qualified Lib.IncentiveJourney.Storage.Queries.CohortJourneyMappingExtra as QCJMExtra
import qualified Lib.IncentiveJourney.Storage.Queries.UserCohortMappingExtra as QUCMExtra
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.DB.Table (SchedulerJobT)
import qualified Lib.Scheduler.JobStorageType.SchedulerType as JC
import SharedLogic.Allocator
  ( AllocatorJobType (..),
    BulkUserCohortMappingUploadJobData (..),
  )
import qualified SharedLogic.IncentiveJourney as SLJourney
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.SchedulerJob ()

defaultBatchSize :: Int
defaultBatchSize = 500

maxBatchSize :: Int
maxBatchSize = 2000

defaultRescheduleDelaySeconds :: Int
defaultRescheduleDelaySeconds = 2

-- | App-level retry budget (Pattern B, same idea as FleetEngineRetry). Scheduler
-- jobRetryOnExceptionMap must stay off for this type on RedisBased.
maxAttempts :: Int
maxAttempts = 5

maxErrorMessageLen :: Int
maxErrorMessageLen = 2000

data BulkOperation = OpAssign | OpUnassign
  deriving (Show, Eq)

-- | Assign CSV: userId,cohortMappingId,validTill,enabled
data AssignCSVRow = AssignCSVRow
  { userId :: Text,
    cohortMappingId :: Text,
    validTill :: Text,
    enabled :: Text
  }
  deriving (Show, Eq, Generic)

instance FromNamedRecord AssignCSVRow where
  parseNamedRecord r =
    AssignCSVRow
      <$> r .: "userId"
      <*> r .: "cohortMappingId"
      <*> r .: "validTill"
      <*> r .: "enabled"

-- | Unassign CSV: userId,cohortMappingId only.
data UnassignCSVRow = UnassignCSVRow
  { userId :: Text,
    cohortMappingId :: Text
  }
  deriving (Show, Eq, Generic)

instance FromNamedRecord UnassignCSVRow where
  parseNamedRecord r =
    UnassignCSVRow
      <$> r .: "userId"
      <*> r .: "cohortMappingId"

type BulkUploadJobConstraints m r =
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    MonadFlow m,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "blackListedJobs" r [Text],
    JobCreatorEnv r,
    HasSchemaName SchedulerJobT,
    HasField "s3Env" r (S3.S3Env m)
  )

runBulkUserCohortMappingUploadJob ::
  (BulkUploadJobConstraints m r) =>
  Job 'BulkUserCohortMappingUpload ->
  m ExecutionResult
runBulkUserCohortMappingUploadJob Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId <> " RunId-" <> jobInfo.jobData.runId) $ do
  let jobData = jobInfo.jobData
      attempt = fromMaybe 1 jobData.attemptCount
      runId = Id jobData.runId
  -- Pattern B (FleetEngineRetry): catch locally, always Complete; never rely on
  -- jobRetryOnExceptionMap (broken for lasting maxErrors on RedisBased).
  result <- try @_ @SomeException $ processChunk id jobData
  case result of
    Right execResult -> pure execResult
    Left err -> do
      let errMsg =
            truncateErrorMessage $
              "attempt="
                <> show attempt
                <> "/"
                <> show maxAttempts
                <> ": "
                <> T.pack (displayException err)
          permanent = isNonRetryableFailure err
      logError $ "BulkUserCohortMappingUpload failed: " <> errMsg
      if permanent || attempt >= maxAttempts
        then do
          safeUpdateProgress runId DBulkRun.Failed (max 0 jobData.offset) Nothing 0 0 (Just id.getId) (Just errMsg)
          logError $
            if permanent
              then
                "BulkUserCohortMappingUpload: non-retryable failure runId="
                  <> jobData.runId
              else
                "BulkUserCohortMappingUpload: exhausted after "
                  <> show attempt
                  <> " attempts runId="
                  <> jobData.runId
          pure Complete
        else do
          let nextAttempt = attempt + 1
              delaySecs = max defaultRescheduleDelaySeconds jobData.rescheduleDelaySeconds
              retryJobData = jobData {attemptCount = Just nextAttempt}
          -- Schedule first: if enqueue fails, do not leave the run stuck in Running.
          scheduled <-
            try @_ @SomeException $
              void $
                JC.createJobIn @_ @'BulkUserCohortMappingUpload
                  (Just jobData.merchantId)
                  (Just jobData.merchantOperatingCityId)
                  (fromIntegral delaySecs)
                  retryJobData
          case scheduled of
            Right _ -> do
              -- Surface last error while still retrying so the dashboard Error column is not empty.
              safeUpdateProgress runId DBulkRun.Running (max 0 jobData.offset) Nothing 0 0 (Just id.getId) (Just errMsg)
              logError $
                "BulkUserCohortMappingUpload: scheduling retry attempt="
                  <> show nextAttempt
                  <> "/"
                  <> show maxAttempts
                  <> " in "
                  <> show delaySecs
                  <> "s"
            Left schedErr -> do
              let failMsg =
                    truncateErrorMessage $
                      errMsg
                        <> "; retry scheduling failed: "
                        <> T.pack (displayException schedErr)
              logError $ "BulkUserCohortMappingUpload: retry scheduling failed: " <> failMsg
              safeUpdateProgress runId DBulkRun.Failed (max 0 jobData.offset) Nothing 0 0 (Just id.getId) (Just failMsg)
          pure Complete

processChunk ::
  (BulkUploadJobConstraints m r) =>
  Id AnyJob ->
  BulkUserCohortMappingUploadJobData ->
  m ExecutionResult
processChunk jobId jobData = do
  let batchSize = clampBatchSize jobData.batchSize
      offset = max 0 jobData.offset
      delaySecs = max 0 jobData.rescheduleDelaySeconds
      runId = Id jobData.runId
      attempt = fromMaybe 1 jobData.attemptCount
      operation = parseOperation jobData.operationType

  logInfo $
    "BulkUserCohortMappingUpload: op="
      <> showOperation operation
      <> " s3="
      <> jobData.s3FilePath
      <> " offset="
      <> show offset
      <> " batchSize="
      <> show batchSize
      <> " attempt="
      <> show attempt

  csvText <- S3.get (T.unpack jobData.s3FilePath)

  (total, processedCount, skipped, distinctUserIds) <-
    case operation of
      OpAssign -> do
        rows <- parseCsvOrThrow csvText
        let total = length rows
            chunk = take batchSize $ drop offset rows
        when (null chunk) $
          logInfo $ "BulkUserCohortMappingUpload: no rows left at offset=" <> show offset <> " total=" <> show total
        safeUpdateProgress runId DBulkRun.Running offset (Just total) 0 0 (Just jobId.getId) Nothing
        (processedCount, skipped, distinctUserIds) <- processAssignRows (cast jobData.merchantId) jobData.merchantOperatingCityId chunk
        pure (total, processedCount, skipped, distinctUserIds)
      OpUnassign -> do
        rows <- parseUnassignCsvOrThrow csvText
        let total = length rows
            chunk = take batchSize $ drop offset rows
        when (null chunk) $
          logInfo $ "BulkUserCohortMappingUpload: no rows left at offset=" <> show offset <> " total=" <> show total
        safeUpdateProgress runId DBulkRun.Running offset (Just total) 0 0 (Just jobId.getId) Nothing
        (processedCount, skipped, distinctUserIds) <- processUnassignRows chunk
        pure (total, processedCount, skipped, distinctUserIds)

  forM_ distinctUserIds $ \uid ->
    CQAssignment.clearCacheByPersonId IJ.DriverActor uid

  let nextOffset = offset + processedCount + skipped
      hasMore = nextOffset < total
  if hasMore
    then do
      let nextJobData =
            jobData
              { offset = nextOffset,
                batchSize = batchSize,
                rescheduleDelaySeconds = delaySecs,
                attemptCount = Just 1
              }
      void $
        JC.createJobIn @_ @'BulkUserCohortMappingUpload
          (Just jobData.merchantId)
          (Just jobData.merchantOperatingCityId)
          (fromIntegral delaySecs)
          nextJobData
      safeUpdateProgress runId DBulkRun.Running nextOffset (Just total) processedCount skipped (Just jobId.getId) Nothing
      logInfo $
        "BulkUserCohortMappingUpload: chunk done processed="
          <> show processedCount
          <> " skippedRows="
          <> show skipped
          <> " nextOffset="
          <> show nextOffset
          <> "/"
          <> show total
      pure Complete
    else do
      safeUpdateProgress runId DBulkRun.Succeeded nextOffset (Just total) processedCount skipped (Just jobId.getId) Nothing
      logInfo $
        "BulkUserCohortMappingUpload: finished totalRows="
          <> show total
          <> " lastOffset="
          <> show nextOffset
          <> " lastChunkProcessed="
          <> show processedCount
          <> " lastChunkSkipped="
          <> show skipped
      pure Complete

-- | A well-formed assign CSV row.
data ParsedAssign = ParsedAssign
  { pUser :: Id Common.Person,
    pCjmId :: Id DCJM.CohortJourneyMapping,
    pEnabled :: Bool,
    pValidTill :: UTCTime
  }

parseAssignRow :: AssignCSVRow -> Maybe ParsedAssign
parseAssignRow row = do
  userIdText <- parseId row.userId
  cohortMappingIdText <- parseId row.cohortMappingId
  validTill <- parseValidTill row.validTill
  enabled <- parseBool row.enabled
  pure
    ParsedAssign
      { pUser = Id userIdText,
        pCjmId = Id cohortMappingIdText,
        pEnabled = enabled,
        pValidTill = validTill
      }

-- | A target campaign that needs the one-live-MG-campaign check (controlFeatures and/or NetOff).
data MgTarget = MgTarget
  { cjm :: DCJM.CohortJourneyMapping,
    netOff :: Bool
  }

processAssignRows ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  Id Common.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  [AssignCSVRow] ->
  m (Int, Int, [Id Common.Person])
processAssignRows merchantId merchantOpCityId chunk = do
  let parsedRows = mapMaybe parseAssignRow chunk
  -- Read once, before any insert of this chunk (Nothing when no row needs the MG check).
  mbCheck <- prepareMgSlotCheck merchantId merchantOpCityId parsedRows
  let insertAll acc [] = pure acc
      insertAll (insertedAcc, droppedAcc, occupants) (row : rest) = do
        let mbChecked = do
              check <- mbCheck
              target <- checkedTarget check row
              pure (check, target)
            mbConflict = do
              (check, target) <- mbChecked
              CampaignSync.findMgSlotConflict check.mscLocalNow target.cjm target.netOff (M.findWithDefault [] row.pUser occupants)
        case mbConflict of
          Just conflict -> insertAll (insertedAcc, (row, conflict) : droppedAcc, occupants) rest
          Nothing -> do
            mbInsertedUser <-
              QUCMExtra.insertUserCohortMappingIgnoringConflict
                row.pUser
                row.pCjmId
                row.pEnabled
                row.pValidTill
            -- A row takes the driver's MG slot only when it really creates a new (driver, campaign) row. With KV
            -- the insert call returns normally even for a duplicate, so the pairs that already exist (read
            -- before the inserts) are checked here: an existing, e.g. disabled, row makes the insert a no-op
            -- and must not block the driver's later rows.
            let occupants' = case (mbInsertedUser, mbChecked) of
                  (Just _, Just (check, target))
                    | not (M.member (row.pUser, row.pCjmId) check.mscExistingPairs) ->
                      M.insertWith (<>) row.pUser [mgSlotOccupantFor check target] occupants
                  _ -> occupants
                insertedAcc' = maybe insertedAcc (\u -> (row.pCjmId, row.pEnabled, u) : insertedAcc) mbInsertedUser
            insertAll (insertedAcc', droppedAcc, occupants') rest
  (insertedRev, droppedRev, _) <- insertAll ([], [], maybe M.empty (.mscOccupants) mbCheck) parsedRows
  let inserted = reverse insertedRev
      dropped = reverse droppedRev
      parsedUserIds = map (.pUser) parsedRows
      insertedCount = length inserted
      skipped = length chunk - insertedCount
      distinctUserIds = List.nub parsedUserIds
      -- A CSV can mix campaigns: each campaign is loaded once for its newly joined drivers.
      joinedByCampaign = M.fromListWith (<>) [(cjmId, [cast userId]) | (cjmId, True, userId) <- inserted]
  unless (null dropped) $
    logWarning $
      "BulkUserCohortMappingUpload: skipped "
        <> show (length dropped)
        <> " row(s) already in a live MG campaign; first: "
        <> T.intercalate
          "; "
          [ row.pUser.getId <> " -> " <> row.pCjmId.getId <> " (" <> CampaignSync.slotConflictMessage conflict <> ")"
            | (row, conflict) <- take 20 dropped
          ]
  forM_ (M.toList joinedByCampaign) $ uncurry (DAreaPref.applyCampaignAreaPreference DCJM.Assigned)
  pure (insertedCount, skipped, distinctUserIds)

-- | Everything the one-live-MG-campaign check needs for a chunk, read once before the chunk's inserts.
data MgSlotCheck = MgSlotCheck
  { mscLocalNow :: UTCTime,
    mscTargets :: M.Map (Id DCJM.CohortJourneyMapping) MgTarget,
    mscJourneyTypeOf :: DCJM.CohortJourneyMapping -> DIJ.IncentiveJourneyType,
    -- | Campaigns each driver is already in (active UCMs, plus city-wide auto-apply campaigns).
    mscOccupants :: M.Map (Id Common.Person) [CampaignSync.SlotOccupant],
    -- | (driver, campaign) pairs that already have a UCM row in any state. Inserting such a pair is a no-op.
    mscExistingPairs :: M.Map (Id Common.Person, Id DCJM.CohortJourneyMapping) ()
  }

-- | The MG target of a row that has to be checked: an enabled, unexpired row for a controlFeatures / NetOff
-- campaign. Other rows (not MG, disabled, already expired) are never restricted.
checkedTarget :: MgSlotCheck -> ParsedAssign -> Maybe MgTarget
checkedTarget check row =
  case M.lookup row.pCjmId check.mscTargets of
    Just target | row.pEnabled && row.pValidTill >= check.mscLocalNow -> Just target
    _ -> Nothing

-- | A row that was inserted for this target occupies the driver's slot for the rest of the chunk.
-- The row is not read back; it is enabled and unexpired (see 'checkedTarget'), so it is live.
mgSlotOccupantFor :: MgSlotCheck -> MgTarget -> CampaignSync.SlotOccupant
mgSlotOccupantFor check target =
  CampaignSync.SlotOccupant
    { cohortJourneyMapping = target.cjm,
      userCohortMapping = Nothing,
      journeyType = check.mscJourneyTypeOf target.cjm,
      netOff = target.netOff
    }

-- | Same rule as single assign (CampaignSync.findMgSlotConflict): a driver can be in only one live
-- controlFeatures campaign and one live NetOff campaign. Rows that would break it are skipped. Non-MG
-- campaigns are never restricted.
--
-- Set-based so bulk stays cheap: campaigns are resolved once per distinct id (cached), and for the whole
-- chunk there is one UCM `IN` query and one CJM `IN` query (plus cached journey / milestone / auto-apply
-- reads) — only when the chunk actually targets an MG campaign. Occupants are read here, before any insert.
-- City-wide auto-apply campaigns (no vehicle category) count as occupants like single assign counts them;
-- category-specific auto-apply rows would need each driver's vehicle, so they are not covered.
prepareMgSlotCheck ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  Id Common.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  [ParsedAssign] ->
  m (Maybe MgSlotCheck)
prepareMgSlotCheck merchantId merchantOpCityId rows = do
  targetEntries <- forM (List.nub (map (.pCjmId) rows)) $ \cjmId ->
    CQAssignment.findCohortJourneyMappingById IJ.DriverActor cjmId >>= \case
      Nothing -> pure Nothing
      Just cjm -> do
        milestones <- CQMilestone.findByJourneyId IJ.DriverActor cjm.journeyId
        let netOff = CampaignSync.isNetOffCampaign cjm milestones
        pure $
          if Mg.cjmHasControlFeatures cjm || netOff
            then Just (cjmId, MgTarget {cjm = cjm, netOff = netOff})
            else Nothing
  let targets = M.fromList (catMaybes targetEntries)
      wantsCheck row = row.pEnabled && M.member row.pCjmId targets
  if not (any wantsCheck rows)
    then pure Nothing
    else do
      localNow <- SLJourney.localNowForPersonCity merchantOpCityId
      let candidates = filter (\row -> wantsCheck row && row.pValidTill >= localNow) rows
          candidateUsers = List.nub (map (.pUser) candidates)
      if null candidates
        then pure Nothing
        else do
          (ucms :: [DUCM.UserCohortMapping]) <- QUCMExtra.findActiveByUserIds candidateUsers localNow
          otherCjms <- QCJMExtra.findByIds (List.nub (map (.cohortMappingId) ucms))
          (existingRows :: [DUCM.UserCohortMapping]) <-
            QUCMExtra.findByUserIdsAndCohortMappingIds candidateUsers (List.nub (map (.pCjmId) candidates))
          (autoRows :: [DAuto.AutoApplyCohortMapping]) <-
            CQAuto.findApplicableByMerchantAndCity IJ.DriverActor merchantId (cast merchantOpCityId) Nothing
          -- (allowIfNoMapping, campaign, isNetOff) of the live city-wide Assigned auto-apply MG campaigns.
          autoEntries <-
            fmap catMaybes . forM autoRows $ \autoRow ->
              CQAssignment.findCohortJourneyMappingById IJ.DriverActor autoRow.cohortJourneyMappingId >>= \case
                Just autoCjm
                  | autoCjm.enabled
                      && autoCjm.merchantId == merchantId
                      && autoCjm.merchantOperatingCityId == cast merchantOpCityId
                      && fromMaybe DCJM.Assigned autoCjm.campaignUserLinkType /= DCJM.OptIn -> do
                    autoMilestones <- CQMilestone.findByJourneyId IJ.DriverActor autoCjm.journeyId
                    let autoNetOff = CampaignSync.isNetOffCampaign autoCjm autoMilestones
                    pure $
                      if Mg.cjmHasControlFeatures autoCjm || autoNetOff
                        then Just (autoRow.allowIfNoMapping, autoCjm, autoNetOff)
                        else Nothing
                _ -> pure Nothing
          journeys <-
            CQJourney.findByIds IJ.DriverActor $
              List.nub (map (.journeyId) (otherCjms <> map (.cjm) (M.elems targets) <> [c | (_, c, _) <- autoEntries]))
          let journeyTypeById = M.fromList [(j.id, j.journeyType) | j <- journeys]
              journeyTypeOf cjm = fromMaybe DIJ.Daily (M.lookup cjm.journeyId journeyTypeById)
              anyNetOffTarget = any (\row -> maybe False (.netOff) (M.lookup row.pCjmId targets)) candidates
          -- Occupant NetOff-ness is only read when a NetOff campaign is being assigned.
          occupantNetOff <-
            if anyNetOffTarget
              then fmap M.fromList . forM otherCjms $ \cjm ->
                (cjm.id,) . CampaignSync.isNetOffCampaign cjm <$> CQMilestone.findByJourneyId IJ.DriverActor cjm.journeyId
              else pure M.empty
          let otherCjmById = M.fromList [(cjm.id, cjm) | cjm <- otherCjms]
              ucmOccupants =
                M.fromListWith
                  (<>)
                  [ ( ucm.userId,
                      [ CampaignSync.SlotOccupant
                          { cohortJourneyMapping = cjm,
                            userCohortMapping = Just ucm,
                            journeyType = journeyTypeOf cjm,
                            netOff = M.findWithDefault False cjm.id occupantNetOff
                          }
                      ]
                    )
                    | ucm <- ucms,
                      Just cjm <- [M.lookup ucm.cohortMappingId otherCjmById]
                  ]
              -- allowIfNoMapping auto rows apply only while the driver has no active UCM (same as the membership read).
              ucmCjmPairs = [(ucm, cjm) | ucm <- ucms, Just cjm <- [M.lookup ucm.cohortMappingId otherCjmById]]
              driversWithActiveUcm =
                M.fromList [(activeUcm.userId, ()) | (activeUcm, _) <- CQAssignment.filterOptInActive localNow ucmCjmPairs]
              autoOccupantsFor user =
                [ CampaignSync.SlotOccupant
                    { cohortJourneyMapping = autoCjm,
                      userCohortMapping = Nothing,
                      journeyType = journeyTypeOf autoCjm,
                      netOff = autoNetOff
                    }
                  | (allowIfNoMapping, autoCjm, autoNetOff) <- autoEntries,
                    not allowIfNoMapping || not (M.member user driversWithActiveUcm)
                ]
              occupants =
                if null autoEntries
                  then ucmOccupants
                  else List.foldl' (\m user -> M.insertWith (<>) user (autoOccupantsFor user) m) ucmOccupants candidateUsers
          pure $
            Just
              MgSlotCheck
                { mscLocalNow = localNow,
                  mscTargets = targets,
                  mscJourneyTypeOf = journeyTypeOf,
                  mscOccupants = occupants,
                  mscExistingPairs = M.fromList [((existing.userId, existing.cohortMappingId), ()) | existing <- existingRows]
                }

processUnassignRows ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    MonadFlow m,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  [UnassignCSVRow] ->
  m (Int, Int, [Id Common.Person])
processUnassignRows chunk = do
  -- Same efficiency as bulk assign: no person/merchant lookup; no per-row cache del.
  -- Assignment cache cleared once per distinct userId after the chunk (shared loop below).
  rowResults <- forM chunk $ \row ->
    case (parseId row.userId, parseId row.cohortMappingId) of
      (Just userIdText, Just cohortMappingIdText) -> do
        let userId = Id userIdText
            cjmId = Id cohortMappingIdText :: Id DCJM.CohortJourneyMapping
        SLJourney.unassignDriverCohortMembership userId cjmId
        pure (Just userId)
      _ -> pure Nothing
  let processedUserIds = catMaybes rowResults
      processedCount = length processedUserIds
      skipped = length chunk - processedCount
      distinctUserIds = List.nub processedUserIds
  pure (processedCount, skipped, distinctUserIds)

-- | Never lets progress-table failures abort CSV processing / scheduler chaining.
safeUpdateProgress ::
  (BeamFlow m r) =>
  Id DBulkRun.BulkUserCohortMappingRun ->
  DBulkRun.BulkUserCohortMappingRunStatus ->
  Int ->
  Maybe Int ->
  Int ->
  Int ->
  Maybe Text ->
  Maybe Text ->
  m ()
safeUpdateProgress runId status offset totalRows insertedDelta skippedDelta mbSchedulerJobId mbErrorMessage = do
  result <-
    try @_ @SomeException $
      QBulkRunExtra.updateProgress runId status offset totalRows insertedDelta skippedDelta mbSchedulerJobId mbErrorMessage
  case result of
    Right _ -> pure ()
    Left err ->
      logWarning $
        "BulkUserCohortMappingUpload: progress update failed runId="
          <> getId runId
          <> " err="
          <> T.pack (displayException err)

truncateErrorMessage :: Text -> Text
truncateErrorMessage msg
  | T.length msg <= maxErrorMessageLen = msg
  | otherwise = T.take maxErrorMessageLen msg <> "...(truncated)"

-- | Fail immediately for deterministic errors. Do not treat all S3/IO failures as
-- permanent — only CSV parse (prefix we throw) and explicit object-not-found.
isNonRetryableFailure :: SomeException -> Bool
isNonRetryableFailure err =
  let msg = displayException err
   in "CSV parse failed:" `List.isInfixOf` msg
        || isS3ObjectNotFound msg

isS3ObjectNotFound :: String -> Bool
isS3ObjectNotFound msg =
  "NoSuchKey" `List.isInfixOf` msg
    || ("get-object" `List.isInfixOf` msg && "404" `List.isInfixOf` msg)

clampBatchSize :: Int -> Int
clampBatchSize n
  | n <= 0 = defaultBatchSize
  | n > maxBatchSize = maxBatchSize
  | otherwise = n

parseOperation :: Maybe Text -> BulkOperation
parseOperation = \case
  Just t | T.toLower (T.strip t) == "unassign" -> OpUnassign
  _ -> OpAssign

showOperation :: BulkOperation -> Text
showOperation = \case
  OpAssign -> "Assign"
  OpUnassign -> "Unassign"

parseCsvOrThrow :: (MonadThrow m, Log m) => Text -> m [AssignCSVRow]
parseCsvOrThrow csvText =
  case decodeByName (LBS.fromStrict $ TE.encodeUtf8 csvText) :: Either String (Header, V.Vector AssignCSVRow) of
    Left err -> do
      logError $ "BulkUserCohortMappingUpload: CSV parse error: " <> T.pack err
      throwIO $ userError $ "CSV parse failed: " <> err
    Right (_, v) -> pure (V.toList v)

parseUnassignCsvOrThrow :: (MonadThrow m, Log m) => Text -> m [UnassignCSVRow]
parseUnassignCsvOrThrow csvText =
  case decodeByName (LBS.fromStrict $ TE.encodeUtf8 csvText) :: Either String (Header, V.Vector UnassignCSVRow) of
    Left err -> do
      logError $ "BulkUserCohortMappingUpload: Unassign CSV parse error: " <> T.pack err
      throwIO $ userError $ "CSV parse failed: " <> err
    Right (_, v) -> pure (V.toList v)

-- | Row-level parsers return Maybe so bad cells skip the row without failing the job.
parseId :: Text -> Maybe Text
parseId raw =
  let cleaned = T.strip raw
   in if T.null cleaned then Nothing else Just cleaned

parseValidTill :: Text -> Maybe UTCTime
parseValidTill raw =
  let s = T.unpack (T.strip raw)
      parsers =
        [ parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q%Z" s,
          parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q" s,
          parseTimeM True defaultTimeLocale "%Y-%m-%d %H:%M:%S%Q" s,
          parseTimeM True defaultTimeLocale "%Y-%m-%d" s
        ]
   in asum parsers

parseBool :: Text -> Maybe Bool
parseBool raw =
  case T.toLower (T.strip raw) of
    "true" -> Just True
    "1" -> Just True
    "yes" -> Just True
    "false" -> Just False
    "0" -> Just False
    "no" -> Just False
    _ -> Nothing
