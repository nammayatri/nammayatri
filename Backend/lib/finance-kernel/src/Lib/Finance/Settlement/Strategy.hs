module Lib.Finance.Settlement.Strategy
  ( resolveAndFetch,
    fetchViaApi,
    FetchResult (..),
  )
where

import qualified EulerHS.Language as L
import Kernel.External.Encryption (EncFlow)
import Kernel.External.Settlement.Interface.Types (ParsePaymentSettlementResult)
import Kernel.External.Settlement.Types (JuspayOrderStatusConfig, SettlementServiceConfig (..), SettlementSourceConfig (..), SplitSettlementCustomerType)
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common (logInfo)
import Kernel.Utils.Servant.Client (HasRequestId)
import qualified Lib.Finance.Domain.Types.PgSettlementBatch as PSB
import Lib.Finance.Domain.Types.SettlementFileInfo (SettlementFileInfo (..), SettlementFileStatus (..))
import Lib.Finance.Settlement.Fetch (FetchError (..), SftpFetchMeta (..), fetchSettlementCsv)
import Lib.Finance.Settlement.Helpers (dayLevelDedupKey)
import Lib.Finance.Settlement.S3Handle (SettlementS3Handle)
import Lib.Finance.Settlement.Sources.BillDeskApi (fetchBillDeskSettlementData)
import Lib.Finance.Settlement.Store (IngestionResult (..))
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Queries.PgSettlementBatch as QPgSB
import qualified Lib.Finance.Storage.Queries.SettlementFileInfo as QSFI

data FetchResult m
  = CsvFetchResult
      { s3Key :: Maybe Text,
        trackerId :: Id SettlementFileInfo,
        bankCode :: Maybe Text,
        splitCustomerType :: Maybe SplitSettlementCustomerType,
        finalize :: IngestionResult -> m ()
      }
  | ParsedFetchResult
      { parseResult :: ParsePaymentSettlementResult,
        bankCode_ :: Maybe Text,
        dedupKey :: Maybe Text,
        finalize_ :: IngestionResult -> m ()
      }
  | NothingToProcess Text
  | FetchErrorOnTracker (Id SettlementFileInfo) Text

resolveAndFetch ::
  ( BeamFlow.BeamFlow m r,
    EncFlow m r,
    MonadIO m,
    Metrics.CoreMetrics m,
    L.MonadFlow m,
    HasRequestId r,
    MonadReader r m
  ) =>
  Maybe (SettlementS3Handle m) ->
  SettlementServiceConfig ->
  Maybe JuspayOrderStatusConfig ->
  Text ->
  Text ->
  UTCTime ->
  UTCTime ->
  Int -> -- absolute max retry count (from merchant's TransporterConfig)
  m (Either Text (FetchResult m))
resolveAndFetch mbS3Handle cfg mbJuspayCfg merchantId mocId startTime endTime absoluteMax =
  case cfg.sourceConfig of
    BillDeskApiSourceConfig apiCfg ->
      fetchViaApi
        "BillDeskApi"
        cfg.bankCode
        endTime
        (fetchBillDeskSettlementData apiCfg merchantId mocId startTime endTime)
        (\batchIds result -> when (null result.storeErrors) $ markBatchesCompleted batchIds)
    _csvSource ->
      fetchViaCsv mbS3Handle cfg mbJuspayCfg merchantId mocId startTime endTime absoluteMax

fetchViaApi ::
  (BeamFlow.BeamFlow m r, MonadIO m) =>
  Text ->
  Maybe Text ->
  UTCTime ->
  m (ParsePaymentSettlementResult, a) ->
  (a -> IngestionResult -> m ()) ->
  m (Either Text (FetchResult m))
fetchViaApi prefix bankCode dedupTime fetchAction mkFinalize = do
  let key = dayLevelDedupKey prefix dedupTime
  logInfo $ "API strategy: fetching with dedupKey=" <> key
  apiResult <- try @_ @SomeException fetchAction
  case apiResult of
    Left err -> pure $ Left $ "API fetch failed: " <> show err
    Right (parseResult, metadata) ->
      pure $
        Right
          ParsedFetchResult
            { parseResult = parseResult,
              bankCode_ = bankCode,
              dedupKey = Just key,
              finalize_ = mkFinalize metadata
            }

fetchViaCsv ::
  ( BeamFlow.BeamFlow m r,
    EncFlow m r,
    MonadIO m,
    Metrics.CoreMetrics m,
    L.MonadFlow m,
    HasRequestId r,
    MonadReader r m
  ) =>
  Maybe (SettlementS3Handle m) ->
  SettlementServiceConfig ->
  Maybe JuspayOrderStatusConfig ->
  Text ->
  Text ->
  UTCTime ->
  UTCTime ->
  Int -> -- absolute max retry count (from merchant's TransporterConfig)
  m (Either Text (FetchResult m))
fetchViaCsv mbS3Handle cfg _mbJuspayCfg merchantId mocId startTime endTime absoluteMax = do
  csvResult <- fetchSettlementCsv mbS3Handle cfg merchantId mocId (Just startTime) (Just endTime) absoluteMax
  case csvResult of
    Left (FetchNothingAvailable reason) -> pure $ Right $ NothingToProcess reason
    Left (FetchFailed err) -> pure $ Left err
    Left (FetchFailedOnTracker trackerId err) -> pure $ Right $ FetchErrorOnTracker trackerId err
    Right (_csvBytes, mbSftpMeta, mbSplitCustomerType) -> do
      let mbTrackerId = case mbSftpMeta of
            Just meta -> Just meta.trackedFileId
            Nothing -> Nothing
      case mbTrackerId of
        Nothing -> do
          pure $ Right $ NothingToProcess "No tracker available — source already completed or failed"
        Just tid -> do
          mbTrackerRow <- QSFI.findById tid
          pure $
            Right
              CsvFetchResult
                { s3Key = mbTrackerRow >>= (.s3Key),
                  trackerId = tid,
                  bankCode = cfg.bankCode,
                  splitCustomerType = mbSplitCustomerType,
                  finalize = \result -> finalizeCsvTracking True mbSftpMeta (result.totalParsed == 0)
                }

markBatchesCompleted ::
  (BeamFlow.BeamFlow m r) =>
  [Id PSB.PgSettlementBatch] ->
  m ()
markBatchesCompleted batchIds = do
  forM_ batchIds $ \bId -> do
    QPgSB.updateIngestionStatus PSB.INGESTED bId
    logInfo $ "Marked batch as INGESTED: " <> bId.getId

finalizeCsvTracking ::
  (BeamFlow.BeamFlow m r) =>
  Bool ->
  Maybe SftpFetchMeta ->
  Bool ->
  m ()
finalizeCsvTracking _ Nothing _ = logInfo "finalizeCsvTracking: no meta → no-op"
finalizeCsvTracking suppressTerminalStatus (Just SftpFetchMeta {..}) hadNoReports
  | suppressTerminalStatus = do
    logInfo $ "finalizeCsvTracking: suppressed (pipeline owns cursor/status), trackedFileId=" <> show trackedFileId
  | not atomicPull && not hadNoReports && dataRowsDelivered > 0 = do
    let newIndex = firstDataRowIndex + dataRowsDelivered - 1
    logInfo $
      "finalizeCsvTracking: updateProgress(IN_PROGRESS) trackedFileId="
        <> show trackedFileId
        <> " newIndex="
        <> show newIndex
    QSFI.updateProgress IN_PROGRESS newIndex (Just 0) trackedFileId
  | otherwise = do
    logInfo $
      "finalizeCsvTracking: updateStatus(COMPLETED) trackedFileId="
        <> show trackedFileId
    QSFI.updateStatus COMPLETED trackedFileId
