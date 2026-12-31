{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | A permit document: its photo is an 'Image' row and the rest is a
-- 'CommonDriverOnboardingDocuments' row whose entity id is the application.
module SharedLogic.Permit.Document
  ( PermitDocument (..),
    PermitDocumentData (..),
    findDocuments,
    findDocument,
    createDocument,
    replaceFile,
    updateVerification,
    updateVerificationForKey,
    deleteDocuments,
  )
where

import qualified Data.Aeson as A
import Data.Time (Day)
import qualified Domain.Types.CommonDocumentData as DCDD
import Domain.Types.CommonDriverOnboardingDocuments (CommonDriverOnboardingDocuments)
import qualified Domain.Types.CommonDriverOnboardingDocuments as DCDOD
import qualified Domain.Types.Image as DImage
import Domain.Types.PermitApplication (PermitApplication)
import qualified Domain.Types.PermitApplication as Fields
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.Permit.Types
import qualified Storage.Queries.CommonDriverOnboardingDocuments as QCDOD
import qualified Storage.Queries.Image as QImage

-- | What the permit keeps about a document, stored as the row's document data.
data PermitDocumentData = PermitDocumentData
  { contentType :: Text,
    sizeBytes :: Int,
    fileHash :: Text,
    validUntil :: Maybe Day,
    lifetime :: Bool,
    uploadedAt :: Maybe UTCTime,
    verificationStatus :: Maybe PermitVerificationStatus,
    verificationRequestId :: Maybe Text,
    verificationKey :: Maybe Text,
    verificationAttempts :: Maybe Int,
    verificationResult :: Maybe A.Value,
    verificationFacts :: Maybe A.Value,
    verifiedAt :: Maybe UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON)

data PermitDocument = PermitDocument
  { id :: Id CommonDriverOnboardingDocuments,
    applicationId :: Id PermitApplication,
    documentType :: PermitDocumentType,
    imageId :: Id DImage.Image,
    s3Path :: Text,
    contentType :: Text,
    sizeBytes :: Int,
    fileHash :: Text,
    validUntil :: Maybe Day,
    lifetime :: Bool,
    uploadedAt :: Maybe UTCTime,
    verificationStatus :: Maybe PermitVerificationStatus,
    verificationRequestId :: Maybe Text,
    verificationKey :: Maybe Text,
    verificationAttempts :: Maybe Int,
    verificationResult :: Maybe A.Value,
    verificationFacts :: Maybe A.Value,
    verifiedAt :: Maybe UTCTime,
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }

findDocuments :: PermitFlow m r => Id PermitApplication -> m [PermitDocument]
findDocuments applicationId = do
  rows <- QCDOD.findAllByEntityId (Just applicationId.getId)
  let imageIds = mapMaybe (.documentImageId) rows
  images <- if null imageIds then pure [] else QImage.findImagesByIds imageIds
  pure $ mapMaybe (\row -> toDocument row =<< find (\image -> Just image.id == row.documentImageId) images) rows

findDocument :: PermitFlow m r => Id CommonDriverOnboardingDocuments -> m (Maybe PermitDocument)
findDocument documentId =
  QCDOD.findById documentId >>= \case
    Just row | Just imageId <- row.documentImageId -> (toDocument row =<<) <$> QImage.findById imageId
    _ -> pure Nothing

toDocument :: CommonDriverOnboardingDocuments -> DImage.Image -> Maybe PermitDocument
toDocument row image = do
  applicationId <- Id <$> row.entityId
  documentType <- fromDocumentType row.documentType
  stored <- storedData row
  pure
    PermitDocument
      { id = row.id,
        applicationId,
        documentType,
        imageId = image.id,
        s3Path = image.s3Path,
        contentType = stored.contentType,
        sizeBytes = stored.sizeBytes,
        fileHash = stored.fileHash,
        validUntil = stored.validUntil,
        lifetime = stored.lifetime,
        uploadedAt = stored.uploadedAt,
        verificationStatus = stored.verificationStatus,
        verificationRequestId = stored.verificationRequestId,
        verificationKey = stored.verificationKey,
        verificationAttempts = stored.verificationAttempts,
        verificationResult = stored.verificationResult,
        verificationFacts = stored.verificationFacts,
        verifiedAt = stored.verifiedAt,
        createdAt = row.createdAt,
        updatedAt = row.updatedAt
      }

storedData :: CommonDriverOnboardingDocuments -> Maybe PermitDocumentData
storedData row = case row.documentData of
  DCDD.GenericData value -> case A.fromJSON value of
    A.Success stored -> Just stored
    A.Error _ -> Nothing
  _ -> Nothing

toRowData :: PermitDocumentData -> DCDD.CommonDocumentData
toRowData = DCDD.GenericData . A.toJSON

-- | The status other driver app readers of the row see.
rowStatus :: Maybe PermitVerificationStatus -> Documents.VerificationStatus
rowStatus = \case
  Just VERIFIED -> Documents.VALID
  Just FAILED -> Documents.INVALID
  Just UNAVAILABLE -> Documents.MANUAL_VERIFICATION_REQUIRED
  _ -> Documents.PENDING

-- | Reuses an existing row of this type, so an application keeps one row per document type.
createDocument :: PermitFlow m r => PermitApplication -> PermitDocumentType -> Id DImage.Image -> PermitDocumentData -> m ()
createDocument application documentType imageId stored =
  find (\row -> row.documentType == toDocumentType documentType) <$> QCDOD.findAllByEntityId (Just application.id.getId) >>= \case
    Just row ->
      withLatestData row.id $ \_ _ ->
        QCDOD.updateDocumentImageIdAndDocumentDataAndStatus (Just imageId) (toRowData stored) (rowStatus stored.verificationStatus) row.id
    Nothing -> do
      documentId <- generateGUID
      now <- getCurrentTime
      QCDOD.create
        DCDOD.CommonDriverOnboardingDocuments
          { id = documentId,
            documentImageId = Just imageId,
            documentImageId2 = Nothing,
            driverId = Nothing,
            rcId = Nothing,
            entityId = Just application.id.getId,
            documentType = toDocumentType documentType,
            documentData = toRowData stored,
            rejectReason = Nothing,
            verificationStatus = rowStatus stored.verificationStatus,
            merchantOperatingCityId = application.merchantOperatingCityId,
            merchantId = application.merchantId,
            createdAt = now,
            updatedAt = now
          }

-- | A new photo for the document. Its check, if any, is kept: the form decides what is checked.
replaceFile :: PermitFlow m r => PermitDocument -> Id DImage.Image -> Text -> Int -> Text -> Maybe Day -> Bool -> UTCTime -> m ()
replaceFile document imageId contentType sizeBytes fileHash validUntil lifetime uploadedAt =
  withLatestData document.id $ \row stored ->
    QCDOD.updateDocumentImageIdAndDocumentDataAndStatus
      (Just imageId)
      (toRowData (stored :: PermitDocumentData) {contentType, sizeBytes, fileHash, validUntil, lifetime, uploadedAt = Just uploadedAt})
      row.verificationStatus
      document.id

-- | Only the check fields change, on the row as it is now.
updateVerification ::
  PermitFlow m r =>
  Maybe PermitVerificationStatus ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Maybe A.Value ->
  Maybe A.Value ->
  Maybe UTCTime ->
  Id CommonDriverOnboardingDocuments ->
  m ()
updateVerification status requestId key attempts result facts checkedAt documentId =
  withLatestData documentId $ \_ stored ->
    saveVerification documentId (stored :: PermitDocumentData) {verificationStatus = status, verificationRequestId = requestId, verificationKey = key, verificationAttempts = attempts, verificationResult = result, verificationFacts = facts, verifiedAt = checkedAt}

-- | A check result, saved only while the document is still checked for that number.
updateVerificationForKey :: PermitFlow m r => Text -> PermitVerificationStatus -> Text -> A.Value -> A.Value -> UTCTime -> Id CommonDriverOnboardingDocuments -> m ()
updateVerificationForKey key status requestId result facts checkedAt documentId =
  withLatestData documentId $ \_ stored ->
    when (stored.verificationKey == Just key) $
      saveVerification documentId (stored :: PermitDocumentData) {verificationStatus = Just status, verificationRequestId = Just requestId, verificationResult = Just result, verificationFacts = Just facts, verifiedAt = Just checkedAt}

saveVerification :: PermitFlow m r => Id CommonDriverOnboardingDocuments -> PermitDocumentData -> m ()
saveVerification documentId stored = QCDOD.updateDocumentDataAndStatus (toRowData stored) (rowStatus stored.verificationStatus) documentId

-- | The file and its check share one JSON value, so a new photo and an Idfy result must not
-- overwrite each other's fields.
withLatestData :: PermitFlow m r => Id CommonDriverOnboardingDocuments -> (CommonDriverOnboardingDocuments -> PermitDocumentData -> m ()) -> m ()
withLatestData documentId act =
  Redis.withWaitAndLockRedis ("permit:documentLock:" <> documentId.getId) 10 50000 $
    QCDOD.findById documentId >>= \case
      Just row | Just stored <- storedData row -> act row stored
      _ -> logWarning ("Permit document missing or unreadable: " <> documentId.getId)

-- | The rows and their image rows. The caller removes the files.
deleteDocuments :: PermitFlow m r => [PermitDocument] -> m ()
deleteDocuments documents = unless (null documents) $ do
  QCDOD.deleteByIds (map (.id) documents)
  QImage.deleteByIds (map (.imageId) documents)
