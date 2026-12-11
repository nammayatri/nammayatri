module SharedLogic.DriverOnboarding.UniqueFields
  ( uniqueFieldValues,
    claimUniqueFieldValues,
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
import Environment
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

uniqueFieldValues :: [DVC.FieldInfo] -> Text -> [(Text, Text)]
uniqueFieldValues fields documentData =
  case A.decodeStrict (TE.encodeUtf8 documentData) of
    Just (A.Object submitted) -> DL.nubBy (\a b -> fst a == fst b) (mapMaybe (valueOf submitted) fields)
    _ -> []
  where
    valueOf :: AKM.KeyMap A.Value -> DVC.FieldInfo -> Maybe (Text, Text)
    valueOf submitted field =
      if field.isUnique /= Just True
        then Nothing
        else do
          key <- field.requestKey
          value <- AKM.lookup (AK.fromText key) submitted >>= scalarText
          let cleaned = T.strip value
          if T.null cleaned then Nothing else Just (key, cleaned)
    scalarText :: A.Value -> Maybe Text
    scalarText = \case
      A.String text -> Just text
      number@(A.Number _) -> Just (TE.decodeUtf8 (BSL.toStrict (A.encode number)))
      _ -> Nothing

claimUniqueFieldValues ::
  Bool ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id DP.Person) ->
  Maybe (Id DRC.VehicleRegistrationCertificate) ->
  DVC.DocumentType ->
  Text ->
  Flow [(Text, Text, Text)]
claimUniqueFieldValues checkOnly merchantId merchantOperatingCityId mbDriverId mbRcId documentType documentData = do
  (ownerId, hashedValues, fieldNames) <- ownerAndHashedValues merchantOperatingCityId mbDriverId mbRcId documentType documentData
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
    withLocks :: [Text] -> Flow a -> Flow a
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

throwIfUniqueFieldConflicts :: DVC.DocumentType -> [(Text, Text, Text)] -> Flow ()
throwIfUniqueFieldConflicts documentType conflicts =
  unless (null conflicts) $
    throwError (UniqueDocumentFieldsAlreadyLinked (show documentType) conflicts)

releaseUniqueFieldValues ::
  Bool ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id DP.Person) ->
  Maybe (Id DRC.VehicleRegistrationCertificate) ->
  DVC.DocumentType ->
  Text ->
  Flow ()
releaseUniqueFieldValues thisDocOnly merchantId merchantOperatingCityId mbDriverId mbRcId documentType documentData = do
  (ownerId, documentValues, _) <- ownerAndHashedValues merchantOperatingCityId mbDriverId mbRcId documentType documentData
  ownClaims <- filter isSameDocument <$> QDUV.findAllByOwnerId ownerId
  forM_ (filter (shouldRelease documentValues) ownClaims) $ \own -> QDUV.deleteById own.id
  where
    isSameDocument :: DDUV.DocumentUniqueValue -> Bool
    isSameDocument claim = claim.merchantId == merchantId && claim.documentType == documentType

    shouldRelease :: [(Text, DbHash)] -> DDUV.DocumentUniqueValue -> Bool
    shouldRelease documentValues claim =
      let isDocumentValue = (claim.fieldKey, claim.valueHash) `elem` documentValues
       in if thisDocOnly then isDocumentValue else not isDocumentValue

releaseAllUniqueFieldValues :: Text -> Flow ()
releaseAllUniqueFieldValues ownerId = do
  ownClaims <- QDUV.findAllByOwnerId ownerId
  forM_ ownClaims $ \own -> QDUV.deleteById own.id

reclaimCurrentApprovedValues :: Maybe (Id DP.Person) -> Maybe (Id DRC.VehicleRegistrationCertificate) -> DVC.DocumentType -> Flow ()
reclaimCurrentApprovedValues mbDriverId mbRcId documentType =
  whenJust (QCDODE.mkCommonDocumentOwner mbDriverId mbRcId) $ \owner -> do
    mbCurrent <- QCDODE.findCurrentVersionByOwnerAndDocumentType owner documentType
    whenJust mbCurrent $ \(current :: DCommonDoc.CommonDriverOnboardingDocuments) ->
      when (current.verificationStatus == Documents.VALID) $
        void $ claimUniqueFieldValues False current.merchantId current.merchantOperatingCityId current.driverId current.rcId current.documentType (renderCommonDocumentData current.documentData)

ownerAndHashedValues ::
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id DP.Person) ->
  Maybe (Id DRC.VehicleRegistrationCertificate) ->
  DVC.DocumentType ->
  Text ->
  Flow (Text, [(Text, DbHash)], [(Text, Text)])
ownerAndHashedValues merchantOperatingCityId mbDriverId mbRcId documentType documentData = do
  configs <- case mbDriverId of
    Just driverId ->
      DocConfigs.findDocConfigs
        DocConfigs.DocConfigContext
          { merchantOperatingCityId = merchantOperatingCityId,
            requestorId = driverId,
            docsRequired = DocConfigs.All,
            documentType = Just documentType,
            vehicleCategory = Nothing
          }
    Nothing -> do
      mbRc <- maybe (pure Nothing) QRC.findById mbRcId
      onboardingType <- maybe (pure DFO.individualBaseOnboardingType) (QFDA.fleetOnboardingType . Id) (mbRc >>= (.fleetOwnerId))
      filter (\config -> config.documentType == documentType) <$> DocConfigs.findDocConfigsOfType merchantOperatingCityId DocConfigs.All onboardingType Nothing
  let fields = concatMap (fromMaybe [] . (.documentFields)) configs
      isVehicleDocument = any QDVCExtra.isVehicleSideDocConfig configs
      driverOwnerId = getId <$> mbDriverId
      rcOwnerId = getId <$> mbRcId
      mbOwnerId = if isVehicleDocument then rcOwnerId <|> driverOwnerId else driverOwnerId <|> rcOwnerId
  ownerId <- mbOwnerId & fromMaybeM (InvalidRequest "Common document has neither a driver nor an RC")
  hashedValues <- forM (uniqueFieldValues fields documentData) $ \(fieldKey, value) -> do
    valueHash <- getDbHash value
    pure (fieldKey, valueHash)
  let fieldNames = mapMaybe (\field -> (,field.name) <$> field.requestKey) fields
  pure (ownerId, hashedValues, fieldNames)
