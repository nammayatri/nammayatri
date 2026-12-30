module SharedLogic.DriverOnboarding.CommonDocumentWrite
  ( encryptedDocumentValue,
    udyamDocumentData,
    panCardDocumentData,
    gstDocumentData,
    aadhaarCardDocumentData,
    driverLicenseDocumentData,
    saveVerifiedCommonDocument,
    saveVerifiedCommonDocumentWithBack,
    saveVerifiedCommonDocumentWithConfigs,
    updateCommonDocumentStatus,
    rejectCommonDocumentOfDriver,
    rejectCommonDocumentOfImage,
    invalidateCommonDocumentsOfDriver,
  )
where

import Control.Applicative ((<|>))
import qualified Domain.Types.AadhaarCard as DAadhaar
import qualified Domain.Types.CommonDocumentData as DCDD
import qualified Domain.Types.CommonDriverOnboardingDocuments as DCommonDoc
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.DriverGstin as DGst
import qualified Domain.Types.DriverLicense as DDL
import qualified Domain.Types.DriverPanCard as DPan
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.DriverOnboarding.UniqueFields as SUniqueFields
import qualified Storage.Queries.CommonDriverOnboardingDocuments as QCommonDoc
import qualified Storage.Queries.CommonDriverOnboardingDocumentsExtra as QCommonDocExtra
import Tools.Error (DriverOnboardingError (ImageNotFound))

encryptedDocumentValue :: EncryptedHashedField 'AsEncrypted Text -> DCDD.EncryptedDocumentValue
encryptedDocumentValue value =
  DCDD.EncryptedDocumentValue
    { encrypted = unEncrypted value.encrypted,
      hash = value.hash
    }

udyamDocumentData :: EncryptedHashedField 'AsEncrypted Text -> Maybe Text -> Maybe Text -> Maybe Text -> DCDD.CommonDocumentData
udyamDocumentData udyamNumber enterpriseName enterpriseType verificationProvider =
  DCDD.UdyamData
    DCDD.UdyamDocumentData
      { udyamNumber = encryptedDocumentValue udyamNumber,
        enterpriseName = enterpriseName,
        enterpriseType = enterpriseType,
        verificationProvider = verificationProvider,
        extraFields = Nothing
      }

panCardDocumentData :: DPan.DriverPanCard -> DCDD.CommonDocumentData
panCardDocumentData panCard =
  DCDD.PanData
    DCDD.PanDocumentData
      { panNumber = encryptedDocumentValue panCard.panCardNumber,
        panType = show <$> panCard.docType,
        nameOnCard = panCard.driverName,
        nameOnGovtDB = panCard.driverNameOnGovtDB,
        dateOfBirth = panCard.driverDob,
        verifiedBy = show <$> panCard.verifiedBy,
        extraFields = Nothing
      }

gstDocumentData :: DGst.DriverGstin -> DCDD.CommonDocumentData
gstDocumentData gst =
  DCDD.GstData
    DCDD.GstDocumentData
      { gstNumber = encryptedDocumentValue gst.gstin,
        legalName = gst.legalName,
        tradeName = gst.tradeName,
        address = gst.address,
        constitutionOfBusiness = gst.constitutionOfBusiness,
        typeOfRegistration = gst.typeOfRegistration,
        panNumber = gst.panNumber,
        dateOfLiability = gst.dateOfLiability,
        validFrom = gst.validFrom,
        validUpto = gst.validUpto,
        isProvisional = gst.isProvisional,
        pincode = gst.pincode,
        stateName = gst.stateName,
        verifiedBy = show <$> gst.verifiedBy,
        extraFields = Nothing
      }

aadhaarCardDocumentData :: DAadhaar.AadhaarCard -> DCDD.CommonDocumentData
aadhaarCardDocumentData aadhaar =
  DCDD.AadhaarData
    DCDD.AadhaarDocumentData
      { aadhaarNumber = encryptedDocumentValue <$> aadhaar.aadhaarNumber,
        maskedAadhaarNumber = aadhaar.maskedAadhaarNumber,
        nameOnCard = aadhaar.nameOnCard,
        dateOfBirth = aadhaar.dateOfBirth,
        driverGender = aadhaar.driverGender,
        address = aadhaar.address,
        extraFields = Nothing
      }

driverLicenseDocumentData :: DDL.DriverLicense -> DCDD.CommonDocumentData
driverLicenseDocumentData dl =
  DCDD.DriverLicenseData
    DCDD.DlDocumentData
      { licenseNumber = Just (encryptedDocumentValue dl.licenseNumber),
        driverName = dl.driverName,
        driverDob = dl.driverDob,
        licenseExpiry = Just dl.licenseExpiry,
        classOfVehicles = Just dl.classOfVehicles,
        dateOfIssue = dl.dateOfIssue,
        vehicleCategory = show <$> dl.vehicleCategory,
        extraFields = Nothing
      }

saveVerifiedCommonDocument ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) =>
  DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  Id DImage.Image ->
  DVC.DocumentType ->
  DCDD.CommonDocumentData ->
  Documents.VerificationStatus ->
  m ()
saveVerifiedCommonDocument person merchantOpCityId imageId = saveVerifiedCommonDocumentWithBack person merchantOpCityId imageId Nothing

saveVerifiedCommonDocumentWithBack ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) =>
  DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  Id DImage.Image ->
  Maybe (Id DImage.Image) ->
  DVC.DocumentType ->
  DCDD.CommonDocumentData ->
  Documents.VerificationStatus ->
  m ()
saveVerifiedCommonDocumentWithBack = saveCommonDocument Nothing

saveVerifiedCommonDocumentWithConfigs ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) =>
  Maybe [DVC.DocumentVerificationConfig] ->
  DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  Id DImage.Image ->
  DVC.DocumentType ->
  DCDD.CommonDocumentData ->
  Documents.VerificationStatus ->
  m ()
saveVerifiedCommonDocumentWithConfigs mbUniqueFieldConfigs person merchantOpCityId imageId = saveCommonDocument mbUniqueFieldConfigs person merchantOpCityId imageId Nothing

saveCommonDocument ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) =>
  Maybe [DVC.DocumentVerificationConfig] ->
  DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  Id DImage.Image ->
  Maybe (Id DImage.Image) ->
  DVC.DocumentType ->
  DCDD.CommonDocumentData ->
  Documents.VerificationStatus ->
  m ()
saveCommonDocument mbUniqueFieldConfigs person merchantOpCityId imageId mbBackImageId docType newDocumentData status = do
  mbExisting <- QCommonDocExtra.findByAnyImageId imageId
  whenJust mbExisting $ \existing ->
    unless (existing.driverId == Just person.id && existing.documentType == docType) $
      throwError (ImageNotFound imageId.getId)
  let documentData = maybe newDocumentData (\existing -> DCDD.carryOverFields existing.documentData newDocumentData) mbExisting
      renderedData = DCDD.renderCommonDocumentData documentData
      approved = status == Documents.VALID
  conflicts <- SUniqueFields.claimUniqueFieldValuesWithConfigs mbUniqueFieldConfigs (not approved) person.merchantId merchantOpCityId (Just person.id) Nothing docType renderedData
  savedStatus <-
    if null conflicts
      then pure status
      else
        if approved
          then do
            logWarning $ show docType <> " of driver " <> person.id.getId <> " was verified but its unique fields are held by another owner, keeping it for manual review"
            pure Documents.MANUAL_VERIFICATION_REQUIRED
          else SUniqueFields.throwIfUniqueFieldConflicts docType conflicts >> pure status
  now <- getCurrentTime
  case mbExisting of
    Just existing -> do
      QCommonDoc.updateByPrimaryKey
        existing
          { DCommonDoc.documentData = documentData,
            DCommonDoc.documentImageId2 = mbBackImageId <|> existing.documentImageId2,
            DCommonDoc.verificationStatus = savedStatus,
            DCommonDoc.rejectReason = Nothing,
            DCommonDoc.updatedAt = now
          }
      let previousData = DCDD.renderCommonDocumentData existing.documentData
      when (previousData /= renderedData) $ do
        SUniqueFields.releaseUniqueFieldValues True existing.merchantId existing.merchantOperatingCityId existing.driverId existing.rcId docType previousData
        when (savedStatus == Documents.VALID) $
          void $ SUniqueFields.claimUniqueFieldValuesWithConfigs mbUniqueFieldConfigs False person.merchantId merchantOpCityId (Just person.id) Nothing docType renderedData
        SUniqueFields.reclaimCurrentApprovedValues existing.driverId existing.rcId docType
    Nothing -> do
      documentId <- generateGUID
      QCommonDoc.create
        DCommonDoc.CommonDriverOnboardingDocuments
          { id = documentId,
            documentImageId = Just imageId,
            documentImageId2 = mbBackImageId,
            documentType = docType,
            driverId = Just person.id,
            rcId = Nothing,
            entityId = Nothing,
            documentData = documentData,
            rejectReason = Nothing,
            verificationStatus = savedStatus,
            merchantOperatingCityId = merchantOpCityId,
            merchantId = person.merchantId,
            createdAt = now,
            updatedAt = now
          }

updateCommonDocumentStatus :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => DP.Person -> Id DImage.Image -> DVC.DocumentType -> Documents.VerificationStatus -> m ()
updateCommonDocumentStatus person imageId docType status =
  QCommonDocExtra.findByAnyImageId imageId >>= \case
    Just document -> saveVerifiedCommonDocument person document.merchantOperatingCityId (fromMaybe imageId document.documentImageId) docType document.documentData status
    Nothing -> logWarning $ show docType <> " common document for image " <> imageId.getId <> " not found, status " <> show status <> " not saved"

rejectCommonDocumentOfDriver :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Id DP.Person -> DVC.DocumentType -> Maybe Text -> m ()
rejectCommonDocumentOfDriver driverId docType rejectReason = do
  mbCommon <- QCommonDocExtra.findCurrentVersionByOwnerAndDocumentType (QCommonDocExtra.OwnedByDriver driverId) docType
  forM_ (mfilter (DCDD.isOwnVerifiedData . (.documentData)) mbCommon) $ rejectCommonDocument rejectReason

rejectCommonDocumentOfImage :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Id DImage.Image -> Maybe Text -> m ()
rejectCommonDocumentOfImage imageId rejectReason = do
  mbCommon <- QCommonDocExtra.findByAnyImageId imageId
  forM_ (mfilter (DCDD.isOwnVerifiedData . (.documentData)) mbCommon) $ rejectCommonDocument rejectReason

invalidateCommonDocumentsOfDriver :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Id DP.Person -> DVC.DocumentType -> m ()
invalidateCommonDocumentsOfDriver driverId docType = do
  versions <- QCommonDocExtra.findAllVersionsByOwnerAndDocumentType (QCommonDocExtra.OwnedByDriver driverId) docType
  forM_ (filter (\document -> document.verificationStatus /= Documents.INVALID) versions) $ rejectCommonDocument Nothing

rejectCommonDocument :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Maybe Text -> DCommonDoc.CommonDriverOnboardingDocuments -> m ()
rejectCommonDocument rejectReason document = do
  QCommonDoc.updateByPrimaryKey document {DCommonDoc.verificationStatus = Documents.INVALID, DCommonDoc.rejectReason = rejectReason}
  SUniqueFields.releaseUniqueFieldValues True document.merchantId document.merchantOperatingCityId document.driverId document.rcId document.documentType (DCDD.renderCommonDocumentData document.documentData)
  SUniqueFields.reclaimCurrentApprovedValues document.driverId document.rcId document.documentType
