module Storage.Queries.ImageExtra
  ( ImagesEntity (..),
    EntityImagesInfo (..),
    RcImagesInfo (..),
    findAllByEntityId,
    getPersonEntityId,
    findRecentByRcId,
    findDocumentsByRcId,
    deleteDocumentsByPersonId,
    getRcImagesInfoFromEntityImagesInfo,
    findAllByPersonId,
    findRecentByPersonIdAndImageType,
    findByPersonIdImageTypeAndValidationStatus,
    findByPersonIdAndImageTypes,
    findRecentLatestByPersonIdAndImagesType,
    findImagesByRCAndType,
    findImageGroup,
    updateVerificationStatusOnlyById,
    updateVerificationStatusByIdAndType,
    updateVerificationStatusAndFailureReason,
    replaceSelfieContent,
    filterRecentByEntityIdAndImageType,
    filterImagesByEntityAndType,
    filterImageByEntityIdAndImageTypeAndVerificationStatus,
    filterRecentLatestByEntityIdAndImageType,
    filterRecentByPersonRCAndImageType,
    updateVerificationStatusByRcIdAndImageTypes,
    deleteByPersonIdAndImageType,
    deleteByRcId,
  )
where

import qualified Data.List as DL
import qualified Data.Time as DT
import Database.Beam.Postgres (Postgres)
import Domain.Types.DocumentVerificationConfig
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.Person (Person)
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.VehicleRegistrationCertificate as DReg
import Kernel.Beam.Functions
import qualified Kernel.Beam.Functions as B
import Kernel.Prelude
import Kernel.Storage.Esqueleto as Esq hiding (on)
import Kernel.Types.Common
import qualified Kernel.Types.Documents
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, logDebug, logWarning)
import Kernel.Utils.Error.Throwing
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Sequelize as Se
import qualified Storage.Beam.Image as BeamI
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Storage.Queries.OrphanInstances.Image ()
import qualified Storage.Queries.Person as QP
import Tools.Error
import qualified Tools.Fields as Fields

-- Extra code goes here --
findAllByEntityId ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  DTC.TransporterConfig ->
  ImagesEntity ->
  m [DImage.Image]
findAllByEntityId transporterConfig (PersonEntity person) = findAllByPersonId transporterConfig person.id
findAllByEntityId transporterConfig (VehicleRCEntity rc) = findRecentByRcId transporterConfig rc.id

-- | RC takeover photos are evidence, not onboarding documents: left out of the reads capped by
--   onboardingDocsCountLimit, so repeated photo checks can't push real documents out.
notTakeoverPhoto :: Se.Clause Postgres BeamI.ImageT
notTakeoverPhoto = Se.Is BeamI.imageType $ Se.Not $ Se.Eq RCTakeoverPhoto

findAllByPersonId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DTC.TransporterConfig -> Id Person -> m [DImage.Image]
findAllByPersonId transporterConfig personId = do
  let onboardingDocsCountLimit = fromMaybe 50 transporterConfig.onboardingDocsCountLimit
  images <-
    findAllWithOptionsKV
      [ Se.And
          [ Se.Is BeamI.personId $ Se.Eq $ getId personId,
            notTakeoverPhoto
          ]
      ]
      (Se.Desc BeamI.createdAt)
      (Just onboardingDocsCountLimit)
      (Just 0)
  let imagesCount = length images
  when (imagesCount >= onboardingDocsCountLimit) $ do
    logWarning $ "Onboarding docs count limit reached. Some docs probably would be skipped: driverId: " <> show personId <> "; count: " <> show imagesCount
  pure images

-- | An RC's document images: 'findAllByRcId' without RC takeover photos.
findDocumentsByRcId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DReg.VehicleRegistrationCertificate -> m [DImage.Image]
findDocumentsByRcId rcId = findAllWithKV [Se.And [Se.Is BeamI.rcId $ Se.Eq $ Just rcId.getId, notTakeoverPhoto]]

-- | A person's document images: 'deleteByPersonId' without RC takeover photos, which record which photo a
--   takeover was approved on.
deleteDocumentsByPersonId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m ()
deleteDocumentsByPersonId personId = deleteWithKV [Se.And [Se.Is BeamI.personId $ Se.Eq personId.getId, notTakeoverPhoto]]

findRecentByRcId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DTC.TransporterConfig -> Id DReg.VehicleRegistrationCertificate -> m [DImage.Image]
findRecentByRcId transporterConfig rcId = do
  let onboardingDocsCountLimit = fromMaybe 50 transporterConfig.onboardingDocsCountLimit
  images <-
    findAllWithOptionsKV
      [ Se.And
          [ Se.Is BeamI.rcId $ Se.Eq $ Just rcId.getId,
            notTakeoverPhoto
          ]
      ]
      (Se.Desc BeamI.createdAt)
      (Just onboardingDocsCountLimit)
      (Just 0)
  let imagesCount = length images
  when (imagesCount >= onboardingDocsCountLimit) $ do
    logWarning $ "Onboarding docs count limit reached. Some docs probably would be skipped: rcId: " <> show rcId <> "; count: " <> show imagesCount
  pure images

findRecentByRcIdAndImageTypes :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DTC.TransporterConfig -> Id DReg.VehicleRegistrationCertificate -> [DocumentType] -> m [DImage.Image]
findRecentByRcIdAndImageTypes transporterConfig rcId imageTypes = do
  let onboardingDocsCountLimit = fromMaybe 50 transporterConfig.onboardingDocsCountLimit
  let onboardingRetryTimeInHours = transporterConfig.onboardingRetryTimeInHours
  now <- getCurrentTime
  images <-
    findAllWithOptionsKV
      [ Se.And
          [ Se.Is BeamI.rcId $ Se.Eq $ Just rcId.getId,
            Se.Is BeamI.createdAt $ Se.GreaterThanOrEq (hoursAgo onboardingRetryTimeInHours now),
            Se.Is BeamI.imageType $ Se.In imageTypes
          ]
      ]
      (Se.Desc BeamI.createdAt)
      (Just onboardingDocsCountLimit)
      (Just 0)
  let imagesCount = length images
  when (imagesCount >= onboardingDocsCountLimit) $ do
    logWarning $ "Onboarding docs count limit reached. Some docs probably would be skipped: rcId: " <> show rcId <> "; count: " <> show imagesCount
  pure images

findRecentByPersonIdAndImageType :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> DocumentType -> m [DImage.Image]
findRecentByPersonIdAndImageType personId imgType = do
  person <- B.runInReplica $ QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
  let onboardingRetryTimeInHours = transporterConfig.onboardingRetryTimeInHours
  now <- getCurrentTime
  findAllWithOptionsKV
    [ Se.And
        [Se.Is BeamI.personId $ Se.Eq $ getId personId, Se.Is BeamI.imageType $ Se.Eq imgType, Se.Is BeamI.createdAt $ Se.GreaterThanOrEq (hoursAgo onboardingRetryTimeInHours now)]
    ]
    (Se.Desc BeamI.createdAt)
    Nothing
    Nothing

hoursAgo :: Int -> UTCTime -> UTCTime
hoursAgo i now = negate (intToNominalDiffTime $ 3600 * i) `DT.addUTCTime` now

deleteByPersonIdAndImageType :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> DocumentType -> m ()
deleteByPersonIdAndImageType personId imgType =
  deleteWithKV
    [ Se.And
        [ Se.Is BeamI.personId $ Se.Eq $ getId personId,
          Se.Is BeamI.imageType $ Se.Eq imgType
        ]
    ]

findByPersonIdImageTypeAndValidationStatus :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> DocumentType -> DImage.SelfieFetchStatus -> m (Maybe DImage.Image)
findByPersonIdImageTypeAndValidationStatus persondId docType fetchStatus = do
  listToMaybe <$> case fetchStatus of
    DImage.APPROVED ->
      findAllWithOptionsKV
        [ Se.And
            [ Se.Is BeamI.personId $ Se.Eq $ getId persondId,
              Se.Is BeamI.imageType $ Se.Eq docType,
              Se.Is BeamI.verificationStatus $ Se.Eq (Just Documents.VALID)
            ]
        ]
        (Se.Desc BeamI.createdAt)
        (Just 1)
        Nothing
    DImage.NEEDS_REVIEW ->
      findAllWithOptionsKV
        [ Se.And
            [ Se.Is BeamI.personId $ Se.Eq $ persondId.getId,
              Se.Is BeamI.imageType $ Se.Eq docType,
              Se.Is BeamI.verificationStatus $ Se.Eq (Just Documents.MANUAL_VERIFICATION_REQUIRED)
            ]
        ]
        (Se.Desc BeamI.createdAt)
        (Just 1)
        Nothing

updateVerificationStatusOnlyById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Documents.VerificationStatus -> Kernel.Types.Id.Id DImage.Image -> m ())
updateVerificationStatusOnlyById verificationStatus (Kernel.Types.Id.Id id) = do
  _now <- getCurrentTime
  updateWithKV [Se.Set BeamI.verificationStatus (Just verificationStatus), Se.Set BeamI.updatedAt _now] [Se.Is BeamI.id $ Se.Eq id]

updateVerificationStatusByIdAndType ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  (Kernel.Types.Documents.VerificationStatus -> Kernel.Types.Id.Id DImage.Image -> DocumentType -> m ())
updateVerificationStatusByIdAndType verificationStatus (Kernel.Types.Id.Id id) imageType = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamI.verificationStatus (Just verificationStatus), Se.Set BeamI.updatedAt now]
    [ Se.And
        [ Se.Is BeamI.id $ Se.Eq id,
          Se.Is BeamI.imageType $ Se.Eq imageType
        ]
    ]

-- Bulk-set verificationStatus for all images of an RC matching any of the given types, in one call.
-- Used e.g. to invalidate every vehicle inspection photo when the aggregate VehicleInspectionForm is rejected.
updateVerificationStatusByRcIdAndImageTypes ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Documents.VerificationStatus ->
  Id DReg.VehicleRegistrationCertificate ->
  [DocumentType] ->
  m ()
updateVerificationStatusByRcIdAndImageTypes verificationStatus rcId imageTypes = do
  now <- getCurrentTime
  updateWithKV
    [Se.Set BeamI.verificationStatus (Just verificationStatus), Se.Set BeamI.updatedAt now]
    [ Se.And
        [ Se.Is BeamI.rcId $ Se.Eq (Just rcId.getId),
          Se.Is BeamI.imageType $ Se.In imageTypes
        ]
    ]

updateVerificationStatusAndFailureReason ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  (Kernel.Types.Documents.VerificationStatus -> DriverOnboardingError -> Kernel.Types.Id.Id DImage.Image -> m ())
updateVerificationStatusAndFailureReason verificationStatus failureReason (Kernel.Types.Id.Id id) = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set BeamI.verificationStatus (Just verificationStatus), Se.Set BeamI.failureReason (Just failureReason), Se.Set BeamI.updatedAt _now] [Se.Is BeamI.id $ Se.Eq id]

-- | Write a replaced selfie's content over its row, createdAt included: the generated updateByPrimaryKey never
--   writes createdAt, and the face match of a document only looks at selfies created recently.
replaceSelfieContent :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => DImage.Image -> m ()
replaceSelfieContent image =
  updateOneWithKV
    [ Se.Set BeamI.s3Path image.s3Path,
      Se.Set BeamI.workflowTransactionId image.workflowTransactionId,
      Se.Set BeamI.encryptedDataKey image.encryptedDataKey,
      Se.Set BeamI.verificationStatus image.verificationStatus,
      Se.Set BeamI.failureReason image.failureReason,
      Se.Set BeamI.createdAt image.createdAt,
      Se.Set BeamI.updatedAt image.updatedAt
    ]
    [Se.Is BeamI.id $ Se.Eq image.id.getId]

findByPersonIdAndImageTypes ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  (Kernel.Types.Id.Id Person -> [DocumentType] -> m [DImage.Image])
findByPersonIdAndImageTypes personId imageTypes = do
  findAllWithKV
    [ Se.And
        [ Se.Is BeamI.personId $ Se.Eq (Kernel.Types.Id.getId personId),
          Se.Is BeamI.imageType $ Se.In imageTypes
        ]
    ]

findImagesByRCAndType ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  (Id DM.Merchant -> Maybe Text -> Domain.Types.DocumentVerificationConfig.DocumentType -> Maybe Int -> m [DImage.Image])
findImagesByRCAndType merchantId rcId imageType mbLimit = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is BeamI.merchantId $ Se.Eq (Kernel.Types.Id.getId merchantId),
          Se.Is BeamI.rcId $ Se.Eq rcId,
          Se.Is BeamI.imageType $ Se.Eq imageType
        ]
    ]
    (Se.Desc BeamI.createdAt)
    mbLimit
    Nothing

findRecentLatestByPersonIdAndImagesType :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> DocumentType -> m [DImage.Image]
findRecentLatestByPersonIdAndImagesType driverId imgType = do
  findAllWithKVAndConditionalDB
    [ Se.And
        [ Se.Is BeamI.personId $ Se.Eq driverId.getId,
          Se.Is BeamI.imageType $ Se.Eq imgType
        ]
    ]
    Nothing
    >>= \case
      [] -> return []
      images -> do
        let latestImg = DL.maximumBy (compare `on` (.createdAt)) images
        return $ filter ((== latestImg.workflowTransactionId) . (.workflowTransactionId)) images

-- | The images registered together as one version of a document, in upload order (front is uploaded
--   before back, so this is the row's imageId1/imageId2 order). An image without a version id
--   predates versioning and stands alone.
findImageGroup :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DImage.Image -> m [DImage.Image]
findImageGroup image = case image.documentVersionId of
  Nothing -> pure [image]
  Just versionId -> do
    siblings <- findAllWithKV [Se.Is BeamI.documentVersionId $ Se.Eq (Just versionId)]
    pure $ DL.sortOn (.createdAt) (if any ((== image.id) . (.id)) siblings then siblings else image : siblings)

data ImagesEntity = PersonEntity Person | VehicleRCEntity DReg.VehicleRegistrationCertificate

data EntityImagesInfo = EntityImagesInfo
  { entity :: ImagesEntity,
    merchantOperatingCity :: DMOC.MerchantOperatingCity,
    entityImages :: [DImage.Image],
    transporterConfig :: DTC.TransporterConfig,
    now :: UTCTime,
    -- When True, document metadata (DL number, Aadhaar number, PAN, address proof details) is computed
    -- and returned in status responses. Driven by the caller's query param, not merchant config.
    enableDocumentMetadata :: Bool
  }

getPersonEntityId :: EntityImagesInfo -> Maybe (Id Person)
getPersonEntityId EntityImagesInfo {entity} = case entity of
  PersonEntity person -> Just person.id
  VehicleRCEntity _rc -> Nothing

-- filter on haskell level instead of db queries for performance reason: findRecentByEntityIdAndImageType
filterRecentByEntityIdAndImageType :: EntityImagesInfo -> DocumentType -> [DImage.Image]
filterRecentByEntityIdAndImageType EntityImagesInfo {transporterConfig, entityImages, now} imgType = do
  let onboardingRetryTimeInHours = transporterConfig.onboardingRetryTimeInHours
  filter (\img -> img.imageType == imgType && img.createdAt >= hoursAgo onboardingRetryTimeInHours now) entityImages

-- filter on haskell level instead of db queries for performance reason: findImagesByEntityAndType
filterImagesByEntityAndType ::
  EntityImagesInfo ->
  Id DM.Merchant ->
  DocumentType ->
  [DImage.Image]
filterImagesByEntityAndType EntityImagesInfo {entityImages} merchantId imageType =
  filter (\img -> img.merchantId == merchantId && img.imageType == imageType) entityImages

-- filter on haskell level instead of db queries for performance reason: findImageByEntityIdAndImageTypeAndVerificationStatus
filterImageByEntityIdAndImageTypeAndVerificationStatus :: EntityImagesInfo -> DocumentType -> [Documents.VerificationStatus] -> [DImage.Image]
filterImageByEntityIdAndImageTypeAndVerificationStatus EntityImagesInfo {entityImages} imageType verificationStatus = do
  filter (\img -> img.imageType == imageType && img.verificationStatus `elem` (Just <$> verificationStatus)) entityImages

-- filter on haskell level instead of db queries for performance reason: findRecentLatestByEntityIdAndImageType
filterRecentLatestByEntityIdAndImageType :: EntityImagesInfo -> DocumentType -> Maybe DImage.Image
filterRecentLatestByEntityIdAndImageType EntityImagesInfo {entityImages} imgType = do
  case filter (\img -> img.imageType == imgType) entityImages of
    [] -> Nothing
    images -> Just (DL.maximumBy (compare `on` (.createdAt)) images)

data RcImagesInfo = RcImagesInfo
  { rcId :: Id DReg.VehicleRegistrationCertificate,
    rcImages :: [DImage.Image],
    documentTypes :: [DocumentType]
  }

-- filter on haskell level instead of db queries for performance reason: findRecentByPersonRCAndImageType
filterRecentByPersonRCAndImageType :: RcImagesInfo -> DocumentType -> [DImage.Image]
filterRecentByPersonRCAndImageType RcImagesInfo {rcImages} imgType = do
  filter (\img -> img.imageType == imgType) rcImages

-- Optimized function: tries to extract RcImagesInfo from EntityImagesInfo cache,
-- falls back to DB query if cache doesn't contain suitable data
-- Assumes that for InspectionHub these conditions will often be met,
-- avoiding unnecessary DB queries
getRcImagesInfoFromEntityImagesInfo ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  EntityImagesInfo ->
  Id DReg.VehicleRegistrationCertificate ->
  [DocumentType] ->
  m RcImagesInfo
getRcImagesInfoFromEntityImagesInfo entityImagesInfo rcId documentTypes = do
  let EntityImagesInfo {entity, entityImages, transporterConfig, now} = entityImagesInfo
      onboardingDocsCountLimit = fromMaybe 50 transporterConfig.onboardingDocsCountLimit
      onboardingRetryTimeInHours = transporterConfig.onboardingRetryTimeInHours

  -- 1. Check entity type
  case entity of
    -- 2. If PersonEntity, fallback to DB (Person can have multiple RCs, we don't know which images we need)
    PersonEntity _ -> fallbackToDb
    -- 3. If VehicleRCEntity, check if it's the RC we need
    VehicleRCEntity rc -> do
      -- 4. If not the RC we need, fallback to DB
      if rc.id /= rcId
        then fallbackToDb
        else do
          -- 5. If it's the right RC, check limit
          let imagesCount = length entityImages
              limitReached = imagesCount >= onboardingDocsCountLimit
          -- 6. If limit reached, it might be due to other image types, log warning and fallback to DB
          if limitReached
            then do
              logWarning $ "Onboarding docs count limit reached in cache, possible missing images due to other types: rcId: " <> show rcId <> "; count: " <> show imagesCount <> "; falling back to DB"
              fallbackToDb
            else do
              -- 7. If limit not reached, filter by time and document types (same as findRecentByRcIdAndImageTypes)
              let cutoffTime = hoursAgo onboardingRetryTimeInHours now
                  filteredByTime = filter (\img -> img.createdAt >= cutoffTime) entityImages
                  filteredByType = filter (\img -> img.imageType `elem` documentTypes) filteredByTime
              logDebug $ "Use cached rc images: rcId: " <> show rcId <> "; count: " <> show (length filteredByType)
              pure $ RcImagesInfo {rcId, rcImages = filteredByType, documentTypes}
  where
    fallbackToDb = do
      rcImages <- findRecentByRcIdAndImageTypes entityImagesInfo.transporterConfig rcId documentTypes
      pure $ RcImagesInfo {rcId, rcImages, documentTypes}

-- | An RC's document images. RC takeover photos are kept: they record which photo a takeover was approved on.
deleteByRcId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DReg.VehicleRegistrationCertificate -> m ()
deleteByRcId rcId = deleteWithKV [Se.And [Se.Is BeamI.rcId $ Se.Eq (Just rcId.getId), notTakeoverPhoto]]
