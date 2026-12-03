module Lib.Finance.Settlement.Fetch
  ( fetchSettlementCsv,
    settlementServiceToPaymentGatewayName,
    SftpFetchMeta (..),
    module Lib.Finance.Settlement.Types,
  )
where

import qualified Data.ByteString.Lazy as LBS
import Data.List (sortOn)
import qualified Data.Text as T
import Data.Time (defaultTimeLocale, formatTime)
import qualified EulerHS.Language as L
import Kernel.External.Encryption
import Kernel.External.Settlement.Types (SettlementService (..), SettlementServiceConfig (..), SettlementSourceConfig (..), SplitSettlementCustomerType)
import qualified Kernel.External.Settlement.Types as Fields
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common (generateGUID, getCurrentTime, logInfo)
import Kernel.Utils.Servant.Client (HasRequestId)
import Lib.Finance.Domain.Types.SettlementFileInfo (SettlementFileInfo (..), SettlementFileStatus (..))
import Lib.Finance.Settlement.ParserTypeMap (resolveSplitCustomerType)
import Lib.Finance.Settlement.S3Handle (SettlementS3Handle (..))
import qualified Lib.Finance.Settlement.Sources.Email as EmailSource
import qualified Lib.Finance.Settlement.Sources.JuspayApi as JuspayApiSource
import Lib.Finance.Settlement.Sources.SFTP (FetchPayload (..), SftpFetchMeta (..))
import qualified Lib.Finance.Settlement.Sources.SFTP as SFTPSource
import Lib.Finance.Settlement.Types (FetchError (..))
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.SettlementFileInfo as QSFI

settlementServiceToPaymentGatewayName :: SettlementService -> Text
settlementServiceToPaymentGatewayName = T.pack . show

fetchSettlementCsv ::
  ( BeamFlow m r,
    EncFlow m r,
    MonadIO m,
    CoreMetrics m,
    L.MonadFlow m,
    HasRequestId r,
    MonadReader r m
  ) =>
  Maybe (SettlementS3Handle m) ->
  SettlementServiceConfig ->
  Text ->
  Text ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Int -> -- absolute max retry count (from merchant's TransporterConfig)
  m (Either FetchError (LBS.ByteString, Maybe SftpFetchMeta, Maybe SplitSettlementCustomerType))
fetchSettlementCsv mbS3Handle SettlementServiceConfig {..} merchantId merchantOperatingCityId mbStartTime mbEndTime absoluteMax = do
  let pgName = settlementServiceToPaymentGatewayName settlementService
  case sourceConfig of
    EmailSourceConfig emailCfg -> do
      let ty = resolveSplitCustomerType parserTypeMap (fromMaybe "" emailCfg.subjectFilter)
      resumable <-
        QSFI.findAllByPaymentGatewayMerchantCityAndStatuses
          pgName
          merchantId
          merchantOperatingCityId
          [LANDED, IN_PROGRESS, TRANSIENT_FAILED, PENDING]
      let mbResumable = listToMaybe $ sortOn (.createdAt) resumable
      case mbResumable of
        Just row | isJust row.s3Key && isJust mbS3Handle -> do
          logInfo $
            "Email: resuming existing tracker id=" <> row.id.getId
              <> " status="
              <> show row.status
              <> " s3Key="
              <> show row.s3Key
          pure $ Right (LBS.empty, Just $ SftpFetchMeta row.id 0 0 True, Just ty)
        Just row | isJust row.s3Key -> do
          logInfo $
            "Email: resumable S3-backed tracker id=" <> row.id.getId
              <> " requires S3 handle; leaving for S3-capable caller"
          pure $ Left $ FetchNothingAvailable "resumable email tracker requires S3 access"
        Just row -> do
          eCsv <- EmailSource.fetchSettlementFile emailCfg
          case eCsv of
            Left err -> pure $ Left $ FetchFailed err
            Right Nothing -> pure $ Left $ FetchNothingAvailable "No unread settlement emails found"
            Right (Just bs) -> do
              now <- getCurrentTime
              let dayLabel = T.pack $ formatTime defaultTimeLocale "%Y-%m-%d" now
              eS3Key <- uploadToS3 mbS3Handle pgName merchantId merchantOperatingCityId dayLabel row.id.getId bs
              case eS3Key of
                Left err -> pure $ Left $ FetchFailedOnTracker row.id err
                Right s3Key -> do
                  when (isJust s3Key) $ QSFI.updateS3Key s3Key row.id
                  logInfo $
                    "Email: attached CSV to existing tracker id=" <> row.id.getId
                      <> " s3Key="
                      <> show s3Key
                  pure $ Right (bs, Just $ SftpFetchMeta row.id 0 0 True, Just ty)
        Nothing -> do
          eCsv <- EmailSource.fetchSettlementFile emailCfg
          case eCsv of
            Left err -> pure $ Left $ FetchFailed err
            Right Nothing -> pure $ Left $ FetchNothingAvailable "No unread settlement emails found"
            Right (Just bs) -> do
              now <- getCurrentTime
              newId <- Id <$> generateGUID
              let dayLabel = T.pack $ formatTime defaultTimeLocale "%Y-%m-%d" now
                  -- Include newId so concurrent/sequential emails on the same (merchant, city, gateway, day)
                  -- don't collide on fileName; overwritten files remain traceable in logs and QSFI.
                  trackerFileName = "email_" <> pgName <> "_" <> dayLabel <> "_" <> newId.getId <> ".csv"
                  row =
                    SettlementFileInfo
                      { id = newId,
                        paymentGatewayName = pgName,
                        fileName = trackerFileName,
                        s3Key = Nothing,
                        status = LANDED,
                        lastProcessedIndex = -1,
                        retryCount = Just 0,
                        merchantId,
                        merchantOperatingCityId,
                        createdAt = now,
                        updatedAt = now
                      }
              QSFI.create row
              eS3Key <- uploadToS3 mbS3Handle pgName merchantId merchantOperatingCityId dayLabel newId.getId bs
              case eS3Key of
                Left err -> pure $ Left $ FetchFailedOnTracker newId err
                Right s3Key -> do
                  when (isJust s3Key) $ QSFI.updateS3Key s3Key newId
                  logInfo $ "Email: created LANDED tracker id=" <> newId.getId <> " fileName=" <> trackerFileName <> " s3Key=" <> show s3Key
                  pure $ Right (bs, Just $ SftpFetchMeta newId 0 0 True, Just ty)
    SFTPSourceConfig sftpCfg _unusedFragmentFromKernel -> do
      eCsv <-
        SFTPSource.fetchSettlementFile
          mbS3Handle
          merchantId
          merchantOperatingCityId
          (settlementServiceToPaymentGatewayName settlementService)
          parserTypeMap
          sftpCfg
          absoluteMax
      pure $ case eCsv of
        Left fetchErr -> Left fetchErr
        Right (bs, meta, splitTy) -> Right (bs, Just meta, Just splitTy)
    JuspayApiSourceConfig apiCfg -> do
      eCsv <-
        JuspayApiSource.fetchSettlementFile
          merchantId
          merchantOperatingCityId
          (settlementServiceToPaymentGatewayName settlementService)
          apiCfg
          mbStartTime
          mbEndTime
      case eCsv of
        Left fetchErr -> pure $ Left fetchErr
        Right Nothing ->
          pure $ Right (LBS.empty, Nothing, Nothing)
        Right (Just (ResumeFromS3 meta)) ->
          pure $ Right (LBS.empty, Just meta, Nothing)
        Right (Just (FreshBytes bs meta)) -> do
          now <- getCurrentTime
          let dayLabel = T.pack $ formatTime defaultTimeLocale "%Y-%m-%d" now
          eS3Key <- uploadToS3 mbS3Handle pgName merchantId merchantOperatingCityId dayLabel meta.trackedFileId.getId bs
          case eS3Key of
            Left err -> pure $ Left $ FetchFailedOnTracker meta.trackedFileId err
            Right s3Key -> do
              when (isJust s3Key) $
                QSFI.updateS3Key s3Key meta.trackedFileId
              pure $ Right (bs, Just meta, Nothing)
    BillDeskApiSourceConfig _ ->
      pure $ Left $ FetchFailed "BillDeskApiSourceConfig is handled by Settlement-API-Strategy, not fetchSettlementCsv"

uploadToS3 ::
  (MonadCatch m, MonadThrow m) =>
  Maybe (SettlementS3Handle m) ->
  Text ->
  Text ->
  Text ->
  Text ->
  Text ->
  LBS.ByteString ->
  m (Either Text (Maybe Text))
uploadToS3 Nothing _ _ _ _ _ _ = pure $ Right Nothing
uploadToS3 (Just s3Handle) pgName mId mocId dayLabel fileName bs = do
  let logicalName = pgName <> "/" <> mId <> "/" <> mocId <> "/" <> dayLabel <> "/" <> fileName
  eKey <- try @_ @SomeException $ s3Handle.uploadCsv logicalName bs
  case eKey of
    Left ex -> pure $ Left $ "S3 upload failed: " <> T.pack (show ex)
    Right s3Key -> pure $ Right (Just s3Key)
