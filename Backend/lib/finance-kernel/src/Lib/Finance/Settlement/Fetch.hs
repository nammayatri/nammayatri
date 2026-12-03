module Lib.Finance.Settlement.Fetch
  ( fetchSettlementCsv,
    settlementServiceToPaymentGatewayName,
    SftpFetchMeta (..),
    module Lib.Finance.Settlement.Types,
  )
where

import qualified Data.ByteString.Lazy as LBS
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
import Lib.Finance.Settlement.Sources.SFTP (SftpFetchMeta (..))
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
  m (Either FetchError (LBS.ByteString, Maybe SftpFetchMeta, Maybe SplitSettlementCustomerType))
fetchSettlementCsv mbS3Handle SettlementServiceConfig {..} merchantId merchantOperatingCityId mbStartTime mbEndTime = do
  let pgName = settlementServiceToPaymentGatewayName settlementService
  case sourceConfig of
    EmailSourceConfig emailCfg -> do
      eCsv <- EmailSource.fetchSettlementFile emailCfg
      case eCsv of
        Left err -> do
          pure $ Left $ FetchFailed err
        Right bs -> do
          now <- getCurrentTime
          let dayLabel = T.pack $ formatTime defaultTimeLocale "%Y-%m-%d" now
              trackerFileName = "email_" <> pgName <> "_" <> dayLabel <> ".csv"
              ty = resolveSplitCustomerType parserTypeMap (fromMaybe "" emailCfg.subjectFilter)
          mbExisting <- QSFI.findByMerchantCityGatewayAndFileName merchantId merchantOperatingCityId pgName trackerFileName
          meta <- case mbExisting of
            Just row | row.status == COMPLETED -> do
              pure Nothing
            Just row | row.status == FAILED -> do
              pure Nothing
            Just row -> do
              pure $ Just $ SftpFetchMeta row.id 0 0 True
            Nothing -> do
              newId <- Id <$> generateGUID
              s3Key <- uploadToS3 mbS3Handle pgName merchantId dayLabel trackerFileName bs
              let row =
                    SettlementFileInfo
                      { id = newId,
                        paymentGatewayName = pgName,
                        fileName = trackerFileName,
                        s3Key = s3Key,
                        status = LANDED,
                        lastProcessedIndex = -1,
                        retryCount = Just 0,
                        merchantId,
                        merchantOperatingCityId,
                        createdAt = now,
                        updatedAt = now
                      }
              QSFI.create row
              logInfo $ "Email: created LANDED tracker id=" <> newId.getId <> " fileName=" <> trackerFileName <> " s3Key=" <> show s3Key
              pure $ Just $ SftpFetchMeta newId 0 0 True
          pure $ Right (bs, meta, Just ty)
    SFTPSourceConfig sftpCfg _unusedFragmentFromKernel -> do
      eCsv <-
        SFTPSource.fetchSettlementFile
          mbS3Handle
          merchantId
          merchantOperatingCityId
          (settlementServiceToPaymentGatewayName settlementService)
          parserTypeMap
          sftpCfg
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
        Left err -> do
          pure $ Left $ FetchFailed err
        Right (bs, mbMeta) -> do
          now <- getCurrentTime
          let dayLabel = T.pack $ formatTime defaultTimeLocale "%Y-%m-%d" now
          case mbMeta of
            Just meta -> do
              s3Key <- uploadToS3 mbS3Handle pgName merchantId dayLabel meta.trackedFileId.getId bs
              when (isJust s3Key) $ do
                QSFI.updateS3Key s3Key meta.trackedFileId
            Nothing -> pure ()
          pure $ Right (bs, mbMeta, Nothing)
    BillDeskApiSourceConfig _ ->
      pure $ Left $ FetchFailed "BillDeskApiSourceConfig is handled by Settlement-API-Strategy, not fetchSettlementCsv"

uploadToS3 ::
  (Monad m) =>
  Maybe (SettlementS3Handle m) ->
  Text ->
  Text ->
  Text ->
  Text ->
  LBS.ByteString ->
  m (Maybe Text)
uploadToS3 Nothing _ _ _ _ _ = pure Nothing
uploadToS3 (Just s3Handle) pgName mId dayLabel fileName bs = do
  let logicalName = pgName <> "/" <> mId <> "/" <> dayLabel <> "/" <> fileName
  s3Key <- s3Handle.uploadCsv logicalName bs
  pure (Just s3Key)
