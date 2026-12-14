module SharedLogic.DriverOnboarding.DocumentProtection
  ( DocumentProtectionFlow,
    readDocument,
    readDocumentIfAvailable,
    dropProcessingAccess,
    dropImagesProcessingAccess,
    dropRcImagesProcessingAccess,
    dropVehicleProcessingAccess,
    storeDocument,
  )
where

import qualified AWS.S3 as S3
import Control.Applicative ((<|>))
import Data.ByteString (ByteString)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Data.Time (utctDay)
import qualified Domain.Types.AadhaarCard as Fields
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.DriverGstin as Fields
import qualified Domain.Types.DriverLicense as Fields
import qualified Domain.Types.DriverPanCard as Fields
import qualified Domain.Types.DriverUdyam as Fields
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.Person as DP
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.VehicleFitnessCertificate as Fields
import qualified Domain.Types.VehicleInsurance as Fields
import qualified Domain.Types.VehicleNOC as Fields
import qualified Domain.Types.VehiclePUC as Fields
import qualified Domain.Types.VehiclePermit as Fields
import qualified Domain.Types.VehicleRegistrationCertificate as DRC
import EulerHS.Types (base64Decode, base64Encode)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Documents (VerificationStatus (..))
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.DocumentVault (DocumentVault, DocumentVaultError (..), SealedDocument, isSealedObject)
import qualified Storage.DocumentVault as Fields
import qualified Storage.Queries.AadhaarCard as QAadhaarCard
import qualified Storage.Queries.DriverGstin as QGstin
import qualified Storage.Queries.DriverLicense as QDL
import qualified Storage.Queries.DriverPanCard as QPan
import qualified Storage.Queries.DriverUdyam as QUdyam
import qualified Storage.Queries.Image as ImageQuery
import qualified Storage.Queries.VehicleFitnessCertificate as QFC
import qualified Storage.Queries.VehicleInsurance as QVI
import qualified Storage.Queries.VehicleNOC as QVNOC
import qualified Storage.Queries.VehiclePUC as QVPUC
import qualified Storage.Queries.VehiclePermit as QVPermit
import qualified Storage.Queries.VehicleRegistrationCertificate as QRC
import Tools.Error

type DocumentProtectionFlow m r =
  ( MonadFlow m,
    MonadReader r m,
    HasField "s3Env" r (S3.S3Env m),
    HasField "documentVault" r (Maybe DocumentVault)
  )

isVerifiedAtSource :: DVC.DocumentType -> Maybe Text -> Bool
isVerifiedAtSource imageType workflowTransactionId =
  isJust workflowTransactionId && imageType `elem` [DVC.PanCard, DVC.AadhaarCard]

storeDocument :: (DocumentProtectionFlow m r, CacheFlow m r) => Id DImage.Image -> DVC.DocumentType -> Maybe Text -> Text -> Text -> m (Maybe Text)
storeDocument imageId imageType workflowTransactionId path image = do
  mbVault <- asks (.documentVault)
  case mbVault of
    Just vault | vault.shouldSeal (show imageType) -> do
      document <- base64Decode image & fromMaybeM (InvalidRequest "Failed to decode base64 image")
      if isVerifiedAtSource imageType workflowTransactionId
        then do
          object <- tryVault (vault.sealForArchive imageId.getId document) >>= either vaultFailed pure
          putSealedObject object
          pure Nothing
        else do
          sealed <- sealWithTodaysKey vault imageId.getId document
          putSealedObject sealed.object
          pure . Just $ base64Encode sealed.encryptedDataKey
    _ -> do
      S3.put (T.unpack path) image
      pure Nothing
  where
    putSealedObject object = S3.putRaw (T.unpack path) object "application/octet-stream"

sealWithTodaysKey :: (MonadFlow m, CacheFlow m r) => DocumentVault -> Text -> ByteString -> m SealedDocument
sealWithTodaysKey vault documentId document =
  tryVault (vault.sealForProcessing documentId document) >>= \case
    Left ProcessingKeyMissing -> do
      day <- show . utctDay <$> getCurrentTime
      Redis.withWaitAndLockRedis (processingKeyLockKey day) 30 200000 $
        tryVault (vault.sealForProcessing documentId document) >>= \case
          Left ProcessingKeyMissing -> do
            keyRef <- tryVault vault.createProcessingKey >>= either vaultFailed pure
            sealed <- tryVault (vault.sealWithProcessingKey keyRef documentId document) >>= either vaultFailed pure
            waitForProcessingKey vault processingKeyReadyAttempts
            pure sealed
          result -> either vaultFailed pure result
    result -> either vaultFailed pure result

waitForProcessingKey :: MonadFlow m => DocumentVault -> Int -> m ()
waitForProcessingKey vault attemptsLeft =
  when (attemptsLeft > 0) $
    tryVault vault.processingKeyReady >>= \case
      Right True -> pure ()
      _ -> do
        threadDelay 500000
        waitForProcessingKey vault (attemptsLeft - 1)

processingKeyReadyAttempts :: Int
processingKeyReadyAttempts = 20

processingKeyLockKey :: Text -> Text
processingKeyLockKey day = "DocumentVault:processingKeyCreation:" <> day

tryVault :: MonadIO m => IO a -> m (Either DocumentVaultError a)
tryVault = liftIO . try

vaultFailed :: (MonadFlow m, Metrics.CoreMetrics m) => DocumentVaultError -> m a
vaultFailed = \case
  ProcessingKeyUnavailable reason -> do
    Metrics.incrementGenericMetrics "document_vault_key_unavailable"
    throwError . InternalError $ "No document processing key is available: " <> reason
  ProcessingKeyMissing -> do
    Metrics.incrementGenericMetrics "document_vault_key_unavailable"
    throwError $ InternalError "Document processing key is missing after creation"
  err -> do
    Metrics.incrementGenericMetrics "document_vault_failure"
    throwError . InternalError $ show err

readDocument :: DocumentProtectionFlow m r => DImage.Image -> m Text
readDocument image = readDocumentIfAvailable image >>= fromMaybeM (DocumentArchived image.id.getId)

readDocumentIfAvailable :: DocumentProtectionFlow m r => DImage.Image -> m (Maybe Text)
readDocumentIfAvailable image = do
  object <- S3.getRaw (T.unpack image.s3Path)
  if isSealedObject object
    then openSealedDocument image object
    else pure . Just $ TE.decodeUtf8With TE.lenientDecode object

openSealedDocument :: DocumentProtectionFlow m r => DImage.Image -> ByteString -> m (Maybe Text)
openSealedDocument image object = case image.encryptedDataKey >>= base64Decode of
  Nothing -> pure Nothing
  Just dataKey -> do
    vault <- asks (.documentVault) >>= fromMaybeM (InternalError "Document vault is not configured")
    result <- liftIO . try $ vault.openWithProcessingKey image.id.getId dataKey object
    case result of
      Right document -> pure . Just $ base64Encode document
      Left ProcessingWindowClosed -> pure Nothing
      Left err -> throwError . InternalError $ show err

dropProcessingAccess :: (DocumentProtectionFlow m r, CacheFlow m r, EsqDBFlow m r) => DTC.TransporterConfig -> Id DP.Person -> m ()
dropProcessingAccess transporterConfig personId = do
  mbVault <- asks (.documentVault)
  when (isJust mbVault) $
    ImageQuery.findAllByPersonId transporterConfig personId >>= dropSettledKeys

dropImagesProcessingAccess :: (MonadFlow m, MonadReader r m, CacheFlow m r, EsqDBFlow m r, HasField "documentVault" r (Maybe DocumentVault)) => [Id DImage.Image] -> m ()
dropImagesProcessingAccess imageIds = do
  mbVault <- asks (.documentVault)
  when (isJust mbVault) $
    catMaybes <$> mapM ImageQuery.findById imageIds >>= dropSettledKeys

dropRcImagesProcessingAccess :: (MonadFlow m, MonadReader r m, CacheFlow m r, EsqDBFlow m r, HasField "documentVault" r (Maybe DocumentVault)) => Id DRC.VehicleRegistrationCertificate -> m ()
dropRcImagesProcessingAccess rcId = do
  mbVault <- asks (.documentVault)
  when (isJust mbVault) $
    ImageQuery.findAllByRcId (Just rcId.getId) >>= dropSettledKeys

dropSettledKeys :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => [DImage.Image] -> m ()
dropSettledKeys images =
  forM_ (filter (isJust . (.encryptedDataKey)) images) $ \image ->
    whenM (isSettled image) $ ImageQuery.updateEncryptedDataKey Nothing image.id

dropVehicleProcessingAccess :: (DocumentProtectionFlow m r, CacheFlow m r, EsqDBFlow m r) => DRC.VehicleRegistrationCertificate -> m ()
dropVehicleProcessingAccess rc = do
  mbVault <- asks (.documentVault)
  when (isJust mbVault) $ do
    mbImage <- ImageQuery.findById rc.documentImageId
    whenJust (mfilter (isJust . (.encryptedDataKey)) mbImage) $ \image ->
      whenM (isSettled image) $ ImageQuery.updateEncryptedDataKey Nothing image.id

isSettled :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DImage.Image -> m Bool
isSettled image
  | image.verificationStatus == Just INVALID = pure True
  | otherwise = maybe False (`elem` [VALID, INVALID]) <$> documentRowStatus image

documentRowStatus :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DImage.Image -> m (Maybe VerificationStatus)
documentRowStatus image = case image.imageType of
  DVC.DriverLicense -> fmap (.verificationStatus) <$> QDL.findByImageId image.id
  DVC.VehicleRegistrationCertificate -> fmap (.verificationStatus) <$> QRC.findByAnyImageId image.id
  DVC.PanCard -> fmap (.verificationStatus) <$> QPan.findByImageId image.id
  DVC.GSTCertificate -> fmap (.verificationStatus) <$> QGstin.findByImageId image.id
  DVC.UDYAMCertificate -> fmap (.verificationStatus) <$> QUdyam.findByImageId image.id
  DVC.AadhaarCard -> do
    front <- QAadhaarCard.findByFrontImageId (Just image.id)
    back <- QAadhaarCard.findByBackImageId (Just image.id)
    pure $ (.verificationStatus) <$> (front <|> back)
  DVC.VehiclePermit -> fmap (.verificationStatus) <$> QVPermit.findByImageId image.id
  DVC.VehicleFitnessCertificate -> fmap (.verificationStatus) <$> QFC.findByImageId image.id
  DVC.VehicleInsurance -> fmap (.verificationStatus) <$> QVI.findByImageId image.id
  DVC.VehiclePUC -> fmap (.verificationStatus) <$> QVPUC.findByImageId image.id
  DVC.VehicleNOC -> fmap (.verificationStatus) <$> QVNOC.findByImageId image.id
  _ -> pure Nothing
