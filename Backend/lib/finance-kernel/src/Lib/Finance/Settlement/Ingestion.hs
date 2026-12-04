module Lib.Finance.Settlement.Ingestion
  ( ingestPaymentSettlementReport,
    IngestionResult (..),
  )
where

import qualified Data.Aeson as Aeson
import qualified Data.Char as Char
import qualified Data.List as List
import qualified Data.Text as T
import qualified EulerHS.Language as L
import Kernel.Beam.Functions (ToTType' (..))
import Kernel.External.Encryption (EncFlow)
import Kernel.External.Settlement.Interface (parseAndEnrichPaymentSettlementCsv)
import Kernel.External.Settlement.Interface.Types (ParsePaymentSettlementResult, ParseResult (..))
import qualified Kernel.External.Settlement.Interface.Types as Fields
import Kernel.External.Settlement.Types (JuspayOrderStatusConfig, SettlementServiceConfig (..))
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics as Metrics
import qualified Kernel.Types.ActorInfo as Fields
import Kernel.Types.Common (HighPrecMoney)
import qualified Kernel.Types.Id as Fields
import Kernel.Utils.Common (logInfo, logWarning)
import Kernel.Utils.Logging (logDebug)
import Kernel.Utils.Servant.Client (HasRequestId)
import Lib.Finance.Audit.Interface (AuditInput (..))
import qualified Lib.Finance.Audit.Service as Audit
import Lib.Finance.Core.Types (ActorInfo, HasActorInfo)
import Lib.Finance.Domain.Types.AuditEntry (AuditAction (..))
import qualified Lib.Finance.Domain.Types.AuditEntry as AuditDomain
import Lib.Finance.Domain.Types.PgPaymentSettlementReport (PgPaymentSettlementReport (..))
import qualified Lib.Finance.Domain.Types.PgPaymentSettlementReport as Dom
import Lib.Finance.Domain.Types.SettlementFileInfo (SettlementFileStatus (..))
import Lib.Finance.Settlement.Fetch (FetchError (..), SftpFetchMeta (..), fetchSettlementCsv)
import Lib.Finance.Settlement.S3Handle (SettlementS3Handle)
import qualified Lib.Finance.Settlement.Transformer as Transformer
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Beam.PgPaymentSettlementReport as BeamPgReport
import qualified Lib.Finance.Storage.Queries.PgPaymentSettlementReport as QPgReport
import qualified Lib.Finance.Storage.Queries.SettlementFileInfo as QSFI
import qualified Lib.Finance.Utils.SensitiveData as SD

pgPaymentSettlementReportToAuditValue :: PgPaymentSettlementReport -> Aeson.Value
pgPaymentSettlementReportToAuditValue =
  Aeson.toJSON . toTType' @BeamPgReport.PgPaymentSettlementReport . hidePgPaymentSettlementReportSensitiveFields
  where
    hidePgPaymentSettlementReportSensitiveFields :: PgPaymentSettlementReport -> PgPaymentSettlementReport
    hidePgPaymentSettlementReportSensitiveFields PgPaymentSettlementReport {..} =
      PgPaymentSettlementReport
        { cardNumber = SD.maskCardNumber <$> cardNumber,
          rawData = Nothing,
          ..
        }

auditPgPaymentSettlementReportCreate ::
  BeamFlow.BeamFlow m r =>
  ActorInfo ->
  PgPaymentSettlementReport ->
  m ()
auditPgPaymentSettlementReportCreate actorInfo report = do
  auditResult <-
    Audit.logAudit
      AuditInput
        { entityType = AuditDomain.PgPaymentSettlementReport,
          entityId = report.id.getId,
          action = Created,
          actorType = actorInfo.actorType,
          actorId = actorInfo.actorId,
          beforeState = Nothing,
          afterState = Just $ pgPaymentSettlementReportToAuditValue report,
          merchantId = report.merchantId,
          merchantOperatingCityId = report.merchantOperatingCityId
        }
  case auditResult of
    Left err ->
      logWarning $
        "Failed to audit PgPaymentSettlementReport (Created): " <> show err
    Right _ -> pure ()

data IngestionResult = IngestionResult
  { totalParsed :: Int,
    totalStored :: Int,
    totalDuplicates :: Int,
    totalFailed :: Int,
    parseErrors :: [Text],
    storeErrors :: [Text],
    totalPaidAmount :: HighPrecMoney,
    totalRefundAmount :: HighPrecMoney,
    totalChargebackAmount :: HighPrecMoney
  }
  deriving (Show, Generic, ToJSON)

ingestPaymentSettlementReport ::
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
  SettlementServiceConfig ->
  Maybe JuspayOrderStatusConfig ->
  Text ->
  Text ->
  (Text -> m (Maybe Dom.OrderType, Maybe Bool, Maybe Text)) ->
  m IngestionResult
ingestPaymentSettlementReport mbS3Handle cfg mbJuspayCfg merchantId merchantOperatingCityId resolveOrderType = do
  logInfo $ "Starting settlement report ingestion for merchant: " <> merchantId
  fetchResult <- fetchSettlementCsv mbS3Handle cfg merchantId merchantOperatingCityId Nothing Nothing
  case fetchResult of
    Left (FetchNothingAvailable reason) -> do
      logInfo $ "Nothing to fetch: " <> reason
      pure
        IngestionResult
          { totalParsed = 0,
            totalStored = 0,
            totalDuplicates = 0,
            totalFailed = 0,
            parseErrors = [],
            storeErrors = [],
            totalPaidAmount = 0,
            totalRefundAmount = 0,
            totalChargebackAmount = 0
          }
    Left (FetchFailed err) -> do
      logWarning $ "Failed to fetch settlement CSV: " <> err
      pure
        IngestionResult
          { totalParsed = 0,
            totalStored = 0,
            totalDuplicates = 0,
            totalFailed = 1,
            parseErrors = [err],
            storeErrors = [],
            totalPaidAmount = 0,
            totalRefundAmount = 0,
            totalChargebackAmount = 0
          }
    Right (csvBytes, mbSftpMeta, mbSplitCustomerTy) -> do
      logDebug $ "ingestPaymentSettlementReport: csvBytes=" <> show csvBytes
      logDebug $ "ingestPaymentSettlementReport: mbSftpMeta=" <> show mbSftpMeta
      logDebug $ "ingestPaymentSettlementReport: mbSplitCustomerTy=" <> show mbSplitCustomerTy
      -- Only applies to SFTP chunk resumption: a zero-row chunk means \"past
      -- end of file\", so we can skip parsing. Atomic-pull sources (e.g. Juspay
      -- portal API) always carry the full dataset and must parse regardless.
      let sftpDeliveredZeroRows = case mbSftpMeta of
            Just meta -> not meta.atomicPull && meta.dataRowsDelivered == 0
            Nothing -> False
      parseResult <-
        if sftpDeliveredZeroRows
          then do
            logInfo "SFTP delivered 0 data rows past cursor; skipping parse and treating file as complete"
            pure $ ParseResult {reports = [], totalRows = 0, failedRows = 0, errors = []}
          else parseAndEnrichPaymentSettlementCsv cfg mbJuspayCfg mbSplitCustomerTy csvBytes
      let parseHadNoReports = null (reports parseResult)
          parseHadErrors = not (null (errors parseResult)) || failedRows parseResult > 0
      result <-
        if parseHadNoReports
          then
            if parseHadErrors
              then do
                logWarning $
                  "Failed to parse settlement CSV (no rows to ingest). parseErrors="
                    <> show (errors parseResult)
                    <> ", totalRows="
                    <> show (totalRows parseResult)
                    <> ", failedRows="
                    <> show (failedRows parseResult)
                pure
                  IngestionResult
                    { totalParsed = totalRows parseResult,
                      totalStored = 0,
                      totalDuplicates = 0,
                      totalFailed = max 1 (failedRows parseResult + length (errors parseResult)),
                      parseErrors = errors parseResult,
                      storeErrors = [],
                      totalPaidAmount = 0,
                      totalRefundAmount = 0,
                      totalChargebackAmount = 0
                    }
              else do
                -- Empty payload from fetch (or CSV with header only). Treat as success: nothing to ingest.
                logInfo "Settlement CSV had no rows to ingest; marking file as complete"
                pure
                  IngestionResult
                    { totalParsed = 0,
                      totalStored = 0,
                      totalDuplicates = 0,
                      totalFailed = 0,
                      parseErrors = [],
                      storeErrors = [],
                      totalPaidAmount = 0,
                      totalRefundAmount = 0,
                      totalChargebackAmount = 0
                    }
          else storeParseResult merchantId merchantOperatingCityId cfg.bankCode resolveOrderType parseResult
      finalizeSftpFileCursor mbSftpMeta parseHadNoReports parseHadErrors
      pure result

finalizeSftpFileCursor ::
  (BeamFlow.BeamFlow m r) =>
  Maybe SftpFetchMeta ->
  Bool ->
  Bool ->
  m ()
finalizeSftpFileCursor mbMeta parseHadNoReports parseHadErrors = do
  logInfo $
    "finalizeSftpFileCursor: mbMeta=" <> show mbMeta
      <> " parseHadNoReports="
      <> show parseHadNoReports
      <> " parseHadErrors="
      <> show parseHadErrors
  maybe (logInfo "finalizeSftpFileCursor: mbMeta=Nothing → no-op") finalize mbMeta
  where
    finalize meta@SftpFetchMeta {..}
      | not atomicPull && not parseHadNoReports && dataRowsDelivered > 0 = do
        let newIndex = firstDataRowIndex + dataRowsDelivered - 1
        logInfo $
          "finalizeSftpFileCursor: branch=updateProgress(IN_PROGRESS)"
            <> " trackedFileId="
            <> show trackedFileId
            <> " firstDataRowIndex="
            <> show firstDataRowIndex
            <> " dataRowsDelivered="
            <> show dataRowsDelivered
            <> " newLastProcessedIndex="
            <> show newIndex
        QSFI.updateProgress IN_PROGRESS newIndex (Just 0) trackedFileId
        logInfo $ "finalizeSftpFileCursor: updateProgress done meta=" <> show meta
      | parseHadErrors = do
        logWarning $
          "finalizeSftpFileCursor: parse had errors, marking TRANSIENT_FAILED for retry, trackedFileId="
            <> show trackedFileId
        QSFI.updateStatus TRANSIENT_FAILED trackedFileId
      | otherwise = do
        logInfo $
          "finalizeSftpFileCursor: branch=updateStatus(COMPLETED)"
            <> " trackedFileId="
            <> show trackedFileId
        QSFI.updateStatus COMPLETED trackedFileId
        logInfo $ "finalizeSftpFileCursor: updateStatus done meta=" <> show meta

storeParseResult ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  Text ->
  Text ->
  Maybe Text ->
  (Text -> m (Maybe Dom.OrderType, Maybe Bool, Maybe Text)) ->
  ParsePaymentSettlementResult ->
  m IngestionResult
storeParseResult merchantId merchantOperatingCityId mbBankCode resolveOrderType parseResult = do
  actorInfo <- asks (.actorInfo)
  logInfo $
    "Parse complete. Total rows: " <> show (totalRows parseResult)
      <> ", Failed: "
      <> show (failedRows parseResult)
      <> ", Errors: "
      <> show (length $ errors parseResult)

  when (not $ null $ errors parseResult) $
    logWarning $ "Parse errors: " <> show (errors parseResult)

  results <- forM (reports parseResult) $ \report -> do
    pgReport <- Transformer.toPgPaymentSettlementReport merchantId merchantOperatingCityId Nothing Nothing mbBankCode resolveOrderType report
    result <- try @_ @SomeException $ QPgReport.create pgReport
    case result of
      Right _ -> do
        auditPgPaymentSettlementReportCreate actorInfo pgReport
        pure (True, Nothing, False)
      Left err ->
        let errMsg = show err
         in if isUniqueViolation errMsg
              then pure (False, Nothing, True)
              else pure (False, Just $ "Store error for orderId " <> report.orderId <> ": " <> T.pack errMsg, False)

  let stored = length [() | (True, _, _) <- results]
      duplicates = length [() | (_, _, True) <- results]
      storeErrs = [e | (_, Just e, _) <- results]

  logInfo $
    "Ingestion complete. Stored: " <> show stored
      <> ", Duplicates: "
      <> show duplicates
      <> ", Store errors: "
      <> show (length storeErrs)

  pure
    IngestionResult
      { totalParsed = totalRows parseResult,
        totalStored = stored,
        totalDuplicates = duplicates,
        totalFailed = failedRows parseResult + length storeErrs,
        parseErrors = errors parseResult,
        storeErrors = storeErrs,
        totalPaidAmount = 0,
        totalRefundAmount = 0,
        totalChargebackAmount = 0
      }

isUniqueViolation :: String -> Bool
isUniqueViolation msg =
  let lower = map Char.toLower msg
   in "unique" `List.isInfixOf` lower
        || "duplicate key" `List.isInfixOf` lower
