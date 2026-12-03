module Lib.Finance.Settlement.Pipeline
  ( runSettlementPipeline,
    PipelineResult (..),
  )
where

import Control.Applicative ((<|>))
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as BSL8
import qualified EulerHS.Language as L
import Kernel.External.Encryption (EncFlow)
import Kernel.External.Settlement.Interface (parseAndEnrichPaymentSettlementCsv)
import qualified Kernel.External.Settlement.Interface.Types as Ext
import Kernel.External.Settlement.Types (JuspayOrderStatusConfig, SettlementServiceConfig (..), SplitSettlementCustomerType)
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common (fromMaybeM, generateGUID, getCurrentTime, logError, logInfo, logWarning)
import Kernel.Utils.Servant.Client (HasRequestId)
import Lib.Finance.Core.Types (HasActorInfo)
import Lib.Finance.Domain.Types.PgPaymentSettlementReport (OrderType)
import Lib.Finance.Domain.Types.SettlementFileInfo (SettlementFileInfo (..), SettlementFileStatus (..))
import Lib.Finance.Settlement.Fetch (settlementServiceToPaymentGatewayName)
import Lib.Finance.Settlement.S3Handle (SettlementS3Handle (..))
import Lib.Finance.Settlement.Store (IngestionResult (..), emptyIngestionResult, storeParseResult)
import Lib.Finance.Settlement.Strategy (FetchResult (..), resolveAndFetch)
import Lib.Finance.Settlement.Types (PgSettlementPipelineConfig (..))
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Queries.SettlementFileInfo as QSFI

data PipelineResult
  = PipelineSuccess IngestionResult
  | PipelineSkipped Text
  | PipelineFailed Text
  | PipelineTransientFailed Text
  deriving (Show)

runSettlementPipeline ::
  ( BeamFlow.BeamFlow m r,
    EncFlow m r,
    MonadIO m,
    Metrics.CoreMetrics m,
    L.MonadFlow m,
    HasRequestId r,
    MonadReader r m,
    HasActorInfo m r
  ) =>
  Maybe (SettlementS3Handle m) ->
  PgSettlementPipelineConfig ->
  SettlementServiceConfig ->
  Maybe JuspayOrderStatusConfig ->
  Text ->
  Text ->
  UTCTime ->
  UTCTime ->
  (Text -> m (Maybe OrderType, Maybe Bool, Maybe Text)) ->
  m PipelineResult
runSettlementPipeline mbS3Handle pipelineCfg cfg mbJuspayCfg merchantId mocId startTime endTime resolveOrderType = do
  let pgName = settlementServiceToPaymentGatewayName cfg.settlementService
  logInfo $ "Settlement pipeline: service=" <> pgName <> " merchant=" <> merchantId

  fetchResult <- try @_ @SomeException $ resolveAndFetch mbS3Handle cfg mbJuspayCfg merchantId mocId startTime endTime pipelineCfg.maxRetryCount
  case fetchResult of
    Left ex -> do
      logError $ "Pipeline [STEP:FETCH] exception: " <> show ex
      handleTransientFailure pipelineCfg.maxRetryCount Nothing (show ex)
    Right (Left err) -> do
      logWarning $ "Pipeline [STEP:FETCH] failed: " <> err
      handleTransientFailure pipelineCfg.maxRetryCount Nothing err
    Right (Right fr) -> case fr of
      NothingToProcess reason -> do
        logInfo $ "Pipeline [STEP:FETCH] nothing to process: " <> reason
        pure $ PipelineSkipped reason
      FetchErrorOnTracker trackerId err -> do
        logWarning $ "Pipeline [STEP:FETCH] tracker=" <> trackerId.getId <> " failed: " <> err
        handleTransientFailure pipelineCfg.maxRetryCount (Just trackerId) err
      ParsedFetchResult {..} -> do
        processParsedResult pipelineCfg mbS3Handle pgName merchantId mocId dedupKey bankCode_ parseResult finalize_ resolveOrderType
      CsvFetchResult {..} -> do
        processCsvResult pipelineCfg merchantId mocId mbS3Handle cfg mbJuspayCfg s3Key trackerId bankCode splitCustomerType finalize resolveOrderType

-- | Handle BillDesk API path — already-parsed reports, dedup via dedupKey
processParsedResult ::
  ( BeamFlow.BeamFlow m r,
    HasActorInfo m r
  ) =>
  PgSettlementPipelineConfig ->
  Maybe (SettlementS3Handle m) ->
  Text ->
  Text ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Ext.ParsePaymentSettlementResult ->
  (IngestionResult -> m ()) ->
  (Text -> m (Maybe OrderType, Maybe Bool, Maybe Text)) ->
  m PipelineResult
processParsedResult pipelineCfg mbS3Handle pgName merchantId mocId mbDedupKey bCode pResult finalizeF resolveOrderType = do
  mbDedupResult <- case mbDedupKey of
    Just key -> do
      Just <$> checkDedup pgName merchantId mocId key
    Nothing -> do
      pure Nothing
  case mbDedupResult of
    Just (AlreadyCompleted reason) -> do
      pure $ PipelineSkipped reason
    Just (AlreadyFailed reason) -> do
      pure $ PipelineSkipped reason
    _ -> do
      let mbTrackerId = case mbDedupResult of
            Just (ProceedWith tid) -> tid
            _ -> Nothing
      processResult <- try @_ @SomeException $ do
        let fileIdForIds = mbDedupKey <|> fmap (.getId) mbTrackerId
        result <- storeParseResult fileIdForIds 0 merchantId mocId bCode resolveOrderType pResult
        finalizeF result
        finalizeTracker mbS3Handle mbTrackerId
        logInfo $ "Pipeline complete (parsed path): " <> show result
        pure $ PipelineSuccess result
      case processResult of
        Left ex -> do
          logError $ "Pipeline [STEP:INGEST] exception: " <> show ex
          handleTransientFailure pipelineCfg.maxRetryCount mbTrackerId (show ex)
        Right r -> do
          pure r

-- | Handle CSV sources — slice from S3, parse slice, store, checkpoint
processCsvResult ::
  ( BeamFlow.BeamFlow m r,
    EncFlow m r,
    MonadIO m,
    Metrics.CoreMetrics m,
    L.MonadFlow m,
    HasRequestId r,
    MonadReader r m,
    HasActorInfo m r
  ) =>
  PgSettlementPipelineConfig ->
  Text ->
  Text ->
  Maybe (SettlementS3Handle m) ->
  SettlementServiceConfig ->
  Maybe JuspayOrderStatusConfig ->
  Maybe Text ->
  Id SettlementFileInfo ->
  Maybe Text ->
  Maybe SplitSettlementCustomerType ->
  (IngestionResult -> m ()) ->
  (Text -> m (Maybe OrderType, Maybe Bool, Maybe Text)) ->
  m PipelineResult
processCsvResult pipelineCfg merchantId mocId mbS3Handle cfg mbJuspayCfg mbS3Key tid bCode mbSplitTy finalizeF resolveOrderType = do
  trackerRow <- QSFI.findById tid >>= fromMaybeM (InternalError $ "processCsvResult: tracker row missing for tid=" <> tid.getId)
  let startCursor = trackerRow.lastProcessedIndex + 1

  case (mbS3Handle, mbS3Key) of
    (Just s3h, Just key) -> do
      downloadResult <- try @_ @SomeException $ s3h.downloadCsv key
      case downloadResult of
        Left ex -> do
          logError $ "Pipeline [CSV:DOWNLOAD] exception for tracker=" <> tid.getId <> ": " <> show ex
          handleTransientFailure pipelineCfg.maxRetryCount (Just tid) (show ex)
        Right fullCsvBytes -> ingestCsvInSlices fullCsvBytes startCursor
    (Nothing, _) -> do
      logError $ "Pipeline [CSV] S3 handle required for chunked ingestion but not configured, tracker=" <> tid.getId
      handleTransientFailure pipelineCfg.maxRetryCount (Just tid) "S3 handle not configured"
    (Just _, Nothing) -> do
      logError $
        "Pipeline [CSV] S3 key missing on tracker=" <> tid.getId <> " at cursor=" <> show startCursor
          <> " (fetch may have failed to upload)"
      handleTransientFailure pipelineCfg.maxRetryCount (Just tid) "S3 key missing on tracker; upload may have failed"
  where
    ingestCsvInSlices bytes startCursor' =
      case splitCsvIntoHeaderAndRows bytes of
        Left err -> do
          logError $ "Pipeline [CSV:SPLIT] failed: " <> err
          handleTransientFailure pipelineCfg.maxRetryCount (Just tid) err
        Right (hdr, allRows) -> do
          let startRows = drop (max 0 startCursor') allRows
          processSliceLoop hdr startRows startCursor' emptyIngestionResult

    processSliceLoop hdr remaining cursor accResult = do
      let sliceSize = max 1 pipelineCfg.csvSliceSize
          (chunk, rest') = splitAt sliceSize remaining
          nRows = length chunk
      if nRows == 0
        then do
          logInfo "Pipeline [CSV:SLICE] no more rows to process"
          finalizeF accResult
          QSFI.updateStatus COMPLETED tid
          tryArchiveS3File mbS3Handle tid
          logInfo $ "Pipeline complete (csv path): " <> show accResult
          pure $ PipelineSuccess accResult
        else do
          let slicedBytes = LBS.intercalate (BSL8.singleton '\n') (hdr : chunk)

          sliceResult <- try @_ @SomeException $ do
            parseResult <- parseAndEnrichPaymentSettlementCsv cfg mbJuspayCfg mbSplitTy slicedBytes
            result <- storeParseResult (Just tid.getId) cursor merchantId mocId bCode resolveOrderType parseResult
            let newCursor = cursor + nRows
            QSFI.updateProgress IN_PROGRESS (newCursor - 1) (Just 0) tid
            pure (result, newCursor, nRows)

          case sliceResult of
            Left ex -> do
              logError $ "Pipeline [CSV:INGEST] exception at cursor=" <> show cursor <> ": " <> show ex
              handleTransientFailure pipelineCfg.maxRetryCount (Just tid) (show ex)
            Right (result, newCursor, rowsInSlice) -> do
              let merged = mergeIngestionResults accResult result
              if rowsInSlice < sliceSize
                then do
                  finalizeF merged
                  QSFI.updateStatus COMPLETED tid
                  archiveS3File mbS3Handle tid
                  logInfo $ "Pipeline complete (csv path): " <> show merged
                  pure $ PipelineSuccess merged
                else do
                  processSliceLoop hdr rest' newCursor merged

splitCsvIntoHeaderAndRows :: LBS.ByteString -> Either Text (LBS.ByteString, [LBS.ByteString])
splitCsvIntoHeaderAndRows bytes =
  case map stripTrailingCR (BSL8.split '\n' bytes) of
    [] -> Left "empty CSV payload"
    (hdr : rest) -> Right (hdr, rest)
  where
    stripTrailingCR line = fromMaybe line (BSL8.stripSuffix "\r" line)

mergeIngestionResults :: IngestionResult -> IngestionResult -> IngestionResult
mergeIngestionResults a b =
  IngestionResult
    { totalParsed = a.totalParsed + b.totalParsed,
      totalStored = a.totalStored + b.totalStored,
      totalDuplicates = a.totalDuplicates + b.totalDuplicates,
      totalFailed = a.totalFailed + b.totalFailed,
      parseErrors = a.parseErrors <> b.parseErrors,
      storeErrors = a.storeErrors <> b.storeErrors,
      totalPaidAmount = a.totalPaidAmount + b.totalPaidAmount,
      totalRefundAmount = a.totalRefundAmount + b.totalRefundAmount,
      totalChargebackAmount = a.totalChargebackAmount + b.totalChargebackAmount
    }

data DedupResult
  = AlreadyCompleted Text
  | AlreadyFailed Text
  | ProceedWith (Maybe (Id SettlementFileInfo))

checkDedup ::
  (BeamFlow.BeamFlow m r) =>
  Text ->
  Text ->
  Text ->
  Text ->
  m DedupResult
checkDedup pgName merchantId mocId dedupKey = do
  mbExisting <- QSFI.findByMerchantCityGatewayAndFileName merchantId mocId pgName dedupKey
  case mbExisting of
    Just row
      | row.status == COMPLETED -> do
        logInfo $ "Dedup: already COMPLETED key=" <> dedupKey
        pure $ AlreadyCompleted ("Already completed: " <> dedupKey)
    Just row
      | row.status == FAILED -> do
        logInfo $ "Dedup: already FAILED (terminal) key=" <> dedupKey
        pure $ AlreadyFailed ("Terminal failure: " <> dedupKey)
    Just row -> do
      logInfo $
        "Dedup: reusing tracker id=" <> row.id.getId
          <> " status="
          <> show row.status
          <> " retryCount="
          <> show row.retryCount
      pure $ ProceedWith (Just row.id)
    Nothing -> do
      newId <- Id <$> generateGUID
      now <- getCurrentTime
      QSFI.create
        SettlementFileInfo
          { id = newId,
            paymentGatewayName = pgName,
            fileName = dedupKey,
            s3Key = Nothing,
            status = LANDED,
            lastProcessedIndex = -1,
            retryCount = Just 0,
            merchantId = merchantId,
            merchantOperatingCityId = mocId,
            createdAt = now,
            updatedAt = now
          }
      logInfo $ "Dedup: created LANDED tracker id=" <> newId.getId
      pure $ ProceedWith (Just newId)

handleTransientFailure ::
  (BeamFlow.BeamFlow m r) =>
  Int ->
  Maybe (Id SettlementFileInfo) ->
  Text ->
  m PipelineResult
handleTransientFailure maxRetries mbTrackerId errMsg = do
  case mbTrackerId of
    Just trackerId -> do
      mbRow <- QSFI.findById trackerId
      let currentRetries = fromMaybe 0 (mbRow >>= (.retryCount))
      if currentRetries >= maxRetries
        then do
          QSFI.updateStatusAndRetryCount FAILED (Just currentRetries) trackerId
          logError $
            "Absolute max retries (" <> show maxRetries <> ") exceeded, marking FAILED permanently: "
              <> trackerId.getId
          pure $ PipelineFailed ("Max retries exceeded: " <> errMsg)
        else do
          QSFI.updateStatusAndRetryCount TRANSIENT_FAILED (Just $ currentRetries + 1) trackerId
          logWarning $
            "Transient failure (retry " <> show (currentRetries + 1) <> "/" <> show maxRetries
              <> "), marking TRANSIENT_FAILED: "
              <> trackerId.getId
          pure $ PipelineTransientFailed errMsg
    Nothing -> do
      logWarning $ "Transient failure without tracker, returning PipelineTransientFailed: " <> errMsg
      pure $ PipelineTransientFailed errMsg

finalizeTracker ::
  (BeamFlow.BeamFlow m r) =>
  Maybe (SettlementS3Handle m) ->
  Maybe (Id SettlementFileInfo) ->
  m ()
finalizeTracker mbS3Handle (Just trackerId) = do
  QSFI.updateStatus COMPLETED trackerId
  tryArchiveS3File mbS3Handle trackerId
  logInfo $ "Tracker finalized: COMPLETED id=" <> trackerId.getId
finalizeTracker _ Nothing = do
  pure ()

tryArchiveS3File ::
  (BeamFlow.BeamFlow m r) =>
  Maybe (SettlementS3Handle m) ->
  Id SettlementFileInfo ->
  m ()
tryArchiveS3File mbS3Handle trackerId = do
  archiveResult <- try @_ @SomeException $ archiveS3File mbS3Handle trackerId
  case archiveResult of
    Right _ -> pure ()
    Left ex ->
      logWarning $
        "Pipeline: archive failed for tracker=" <> trackerId.getId
          <> " (data stored; S3 active file not moved to archive): "
          <> show ex

archiveS3File ::
  (BeamFlow.BeamFlow m r) =>
  Maybe (SettlementS3Handle m) ->
  Id SettlementFileInfo ->
  m ()
archiveS3File mbS3Handle trackerId = do
  mbRow <- QSFI.findById trackerId
  case (mbS3Handle, mbRow) of
    (Just s3h, Just row) | Just srcKey <- row.s3Key -> do
      let archiveKey = "settlement/archive/" <> row.merchantId <> "/" <> row.merchantOperatingCityId <> "/" <> row.paymentGatewayName <> "/" <> row.fileName
      logInfo $
        "Archiving settlement file: " <> srcKey
          <> " -> "
          <> archiveKey
      s3h.archiveFile srcKey archiveKey
    _ -> pure ()
