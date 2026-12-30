module SharedLogic.DriverOnboarding.UniqueFields
  ( UniqueValue (..),
    uniqueFieldValues,
    claimUniqueFieldValues,
    claimUniqueFieldValuesWithConfigs,
    throwIfUniqueFieldConflicts,
    releaseUniqueFieldValues,
    reclaimCurrentApprovedValues,
    releaseAllUniqueFieldValues,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.ByteString.Lazy as BSL
import qualified Data.List as DL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Domain.Types.CommonDocumentData (renderCommonDocumentData)
import qualified Domain.Types.CommonDriverOnboardingDocuments as DCommonDoc
import qualified Domain.Types.DocumentUniqueValue as DDUV
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.VehicleRegistrationCertificate as DRC
import Kernel.External.Encryption (DbHash, getDbHash)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import qualified Storage.Queries.CommonDriverOnboardingDocumentsExtra as QCDODE
import qualified Storage.Queries.DocumentUniqueValue as QDUV
import qualified Storage.Queries.DocumentVerificationConfigExtra as QDVCExtra
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.VehicleRegistrationCertificate as QRC
import Tools.Error

data UniqueValue = PlainValue Text | HashedValue DbHash

uniqueFieldValues :: [DVC.FieldInfo] -> Text -> [(Text, UniqueValue)]
uniqueFieldValues fields documentData =
  case A.decodeStrict (TE.encodeUtf8 documentData) of
    Just (A.Object submitted) -> DL.nubBy (\a b -> fst a == fst b) (mapMaybe (valueOf submitted) fields)
    _ -> []
  where
    valueOf :: AKM.KeyMap A.Value -> DVC.FieldInfo -> Maybe (Text, UniqueValue)
    valueOf submitted field =
      if field.isUnique /= Just True
        then Nothing
        else do
          key <- field.requestKey
          submittedValue <- AKM.lookup (AK.fromText key) submitted
          case storedHash submittedValue of
            Just valueHash -> Just (key, HashedValue valueHash)
            Nothing -> do
              value <- scalarText submittedValue
              let cleaned = T.strip value
              if T.null cleaned then Nothing else Just (key, PlainValue cleaned)
    storedHash :: A.Value -> Maybe DbHash
    storedHash = \case
      A.Object stored -> case A.fromJSON <$> AKM.lookup (AK.fromText "hash") stored of
        Just (A.Success valueHash) -> Just valueHash
        _ -> Nothing
      _ -> Nothing
    scalarText :: A.Value -> Maybe Text
    scalarText = \case
      A.String text -> Just text
      number@(A.Number _) -> Just (TE.decodeUtf8 (BSL.toStrict (A.encode number)))
      _ -> Nothing

claimUniqueFieldValues ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) =>
  Bool ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id DP.Person) ->
  Maybe (Id DRC.VehicleRegistrationCertificate) ->
  DVC.DocumentType ->
  Text ->
  m [(Text, Text, Text)]
claimUniqueFieldValues = claimUniqueFieldValuesWithConfigs Nothing

claimUniqueFieldValuesWithConfigs ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) =>
  Maybe [DVC.DocumentVerificationConfig] ->
  Bool ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id DP.Person) ->
  Maybe (Id DRC.VehicleRegistrationCertificate) ->
  DVC.DocumentType ->
  Text ->
  m [(Text, Text, Text)]
claimUniqueFieldValuesWithConfigs mbConfigs checkOnly merchantId merchantOperatingCityId mbDriverId mbRcId documentType documentData = do
  (ownerId, hashedValues, fieldNames) <- ownerAndHashedValues mbConfigs merchantOperatingCityId mbDriverId mbRcId documentType documentData
  let ownerIds = DL.nub (ownerId : maybeToList (getId <$> mbDriverId))
      lockKeys = if checkOnly then [] else DL.sort (map (\(fieldKey, valueHash) -> claimLockKey fieldKey valueHash) hashedValues)
  withLocks lockKeys $ do
    valuesWithHolder <- forM hashedValues $ \(fieldKey, valueHash) -> do
      mbHolder <- find (isSameField fieldKey) <$> QDUV.findAllByValueHash valueHash
      pure (fieldKey, valueHash, mbHolder)
    let conflicts = mapMaybe (conflictOf ownerIds fieldNames) valuesWithHolder
    when (null conflicts && not checkOnly) $
      forM_ valuesWithHolder $ \(fieldKey, valueHash, mbHolder) ->
        unless (fmap (.ownerId) mbHolder == Just ownerId) $ do
          whenJust mbHolder $ \holder -> QDUV.deleteById holder.id
          id <- generateGUID
          now <- getCurrentTime
          QDUV.create
            DDUV.DocumentUniqueValue
              { id = id,
                documentType = documentType,
                fieldKey = fieldKey,
                valueHash = valueHash,
                ownerId = ownerId,
                merchantId = merchantId,
                merchantOperatingCityId = merchantOperatingCityId,
                createdAt = now,
                updatedAt = now
              }
    pure conflicts
  where
    withLocks keys action = foldr (\key inner -> Redis.withWaitAndLockRedis key 10 50000 inner) action keys

    conflictOf :: [Text] -> [(Text, Text)] -> (Text, DbHash, Maybe DDUV.DocumentUniqueValue) -> Maybe (Text, Text, Text)
    conflictOf ownerIds fieldNames (fieldKey, _, mbHolder) = do
      holder <- mbHolder
      if holder.ownerId `elem` ownerIds then Nothing else Just (fieldKey, fromMaybe fieldKey (lookup fieldKey fieldNames), holder.ownerId)

    isSameField :: Text -> DDUV.DocumentUniqueValue -> Bool
    isSameField fieldKey claim = claim.merchantId == merchantId && claim.documentType == documentType && claim.fieldKey == fieldKey

    claimLockKey :: Text -> DbHash -> Text
    claimLockKey fieldKey valueHash =
      "DocumentUniqueValue:" <> merchantId.getId <> ":" <> show documentType <> ":" <> fieldKey <> ":" <> TE.decodeUtf8 (BSL.toStrict (A.encode valueHash))

throwIfUniqueFieldConflicts :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => DVC.DocumentType -> [(Text, Text, Text)] -> m ()
throwIfUniqueFieldConflicts documentType conflicts =
  unless (null conflicts) $
    throwError (UniqueDocumentFieldsAlreadyLinked (show documentType) conflicts)

releaseUniqueFieldValues ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) =>
  Bool ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id DP.Person) ->
  Maybe (Id DRC.VehicleRegistrationCertificate) ->
  DVC.DocumentType ->
  Text ->
  m ()
releaseUniqueFieldValues thisDocOnly merchantId merchantOperatingCityId mbDriverId mbRcId documentType documentData = do
  (ownerId, documentValues, _) <- ownerAndHashedValues Nothing merchantOperatingCityId mbDriverId mbRcId documentType documentData
  ownClaims <- filter isSameDocument <$> QDUV.findAllByOwnerId ownerId
  forM_ (filter (shouldRelease documentValues) ownClaims) $ \own -> QDUV.deleteById own.id
  where
    isSameDocument :: DDUV.DocumentUniqueValue -> Bool
    isSameDocument claim = claim.merchantId == merchantId && claim.documentType == documentType

    shouldRelease :: [(Text, DbHash)] -> DDUV.DocumentUniqueValue -> Bool
    shouldRelease documentValues claim =
      let isDocumentValue = (claim.fieldKey, claim.valueHash) `elem` documentValues
       in if thisDocOnly then isDocumentValue else not isDocumentValue

releaseAllUniqueFieldValues :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Text -> m ()
releaseAllUniqueFieldValues ownerId = do
  ownClaims <- QDUV.findAllByOwnerId ownerId
  forM_ ownClaims $ \own -> QDUV.deleteById own.id

reclaimCurrentApprovedValues :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Maybe (Id DP.Person) -> Maybe (Id DRC.VehicleRegistrationCertificate) -> DVC.DocumentType -> m ()
reclaimCurrentApprovedValues mbDriverId mbRcId documentType =
  whenJust (QCDODE.mkCommonDocumentOwner mbDriverId mbRcId) $ \owner -> do
    mbCurrent <- QCDODE.findCurrentVersionByOwnerAndDocumentType owner documentType
    whenJust mbCurrent $ \(current :: DCommonDoc.CommonDriverOnboardingDocuments) ->
      when (current.verificationStatus == Documents.VALID) $
        void $ claimUniqueFieldValues False current.merchantId current.merchantOperatingCityId current.driverId current.rcId current.documentType (renderCommonDocumentData current.documentData)

ownerAndHashedValues ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) =>
  Maybe [DVC.DocumentVerificationConfig] ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id DP.Person) ->
  Maybe (Id DRC.VehicleRegistrationCertificate) ->
  DVC.DocumentType ->
  Text ->
  m (Text, [(Text, DbHash)], [(Text, Text)])
ownerAndHashedValues mbConfigs merchantOperatingCityId mbDriverId mbRcId documentType documentData = do
  configs <- case (mbConfigs, mbDriverId) of
    (Just givenConfigs, _) -> pure (filter (\config -> config.documentType == documentType) givenConfigs)
    (Nothing, Just driverId) ->
      DocConfigs.findDocConfigs
        DocConfigs.DocConfigContext
          { merchantOperatingCityId = merchantOperatingCityId,
            requestorId = driverId,
            docsRequired = DocConfigs.All,
            documentType = Just documentType,
            vehicleCategory = Nothing
          }
    (Nothing, Nothing) -> do
      mbRc <- maybe (pure Nothing) QRC.findById mbRcId
      onboardingType <- maybe (pure DFO.individualBaseOnboardingType) (QFDA.fleetOnboardingType . Id) (mbRc >>= (.fleetOwnerId))
      filter (\config -> config.documentType == documentType) <$> DocConfigs.findDocConfigsOfType merchantOperatingCityId DocConfigs.All onboardingType
  let fields = concatMap (fromMaybe [] . (.documentFields)) configs
      isVehicleDocument = any QDVCExtra.isVehicleSideDocConfig configs
      driverOwnerId = getId <$> mbDriverId
      rcOwnerId = getId <$> mbRcId
      mbOwnerId = if isVehicleDocument then rcOwnerId <|> driverOwnerId else driverOwnerId <|> rcOwnerId
  ownerId <- mbOwnerId & fromMaybeM (InvalidRequest "Common document has neither a driver nor an RC")
  hashedValues <- forM (uniqueFieldValues fields documentData) $ \(fieldKey, value) -> do
    valueHash <- case value of
      PlainValue plain -> getDbHash plain
      HashedValue stored -> pure stored
    pure (fieldKey, valueHash)
  let fieldNames = mapMaybe (\field -> (,field.name) <$> field.requestKey) fields
  pure (ownerId, hashedValues, fieldNames)
