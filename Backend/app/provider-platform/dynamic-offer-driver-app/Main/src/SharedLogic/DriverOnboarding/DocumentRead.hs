module SharedLogic.DriverOnboarding.DocumentRead
  ( isCommonDocumentImage,
    commonToDriverPanCard,
    commonToDriverUdyam,
    findDriverUdyam,
    findDriverUdyamByImageId,
    findDriverUdyamById,
    findDriverPanCard,
    findValidDriverPanCard,
    findDriverPanCardByImageId,
    findDriverPanCardById,
    commonToDriverGstin,
    findDriverGstin,
    findValidDriverGstin,
    findDriverGstinByImageId,
    findDriverGstinById,
    commonToAadhaarCard,
    findDriverAadhaarCard,
    findDriverAadhaarCardByImageId,
    commonToDriverLicense,
    findDriverLicense,
    findDriverLicenseByImageId,
    findDriverLicenseById,
    commonToVehiclePermit,
    findVehiclePermitByImageId,
    findVehiclePermitsByRcId,
    commonToVehiclePUC,
    findVehiclePUCByImageId,
    commonToVehicleInsurance,
    findVehicleInsuranceByImageId,
    commonToVehicleFitnessCertificate,
    findVehicleFitnessCertificateByImageId,
    commonToVehicleNOC,
    findVehicleNOCByImageId,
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
import qualified Domain.Types.DriverUdyam as DUdyam
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.Person as DP
import qualified Domain.Types.VehicleFitnessCertificate as DFitness
import qualified Domain.Types.VehicleInsurance as DInsurance
import qualified Domain.Types.VehicleNOC as DNOC
import qualified Domain.Types.VehiclePUC as DPUC
import qualified Domain.Types.VehiclePermit as DPermit
import qualified Domain.Types.VehicleRegistrationCertificate as DRC
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.Queries.AadhaarCard as QAadhaarCard
import qualified Storage.Queries.CommonDriverOnboardingDocuments as QCommonDoc
import qualified Storage.Queries.CommonDriverOnboardingDocumentsExtra as QCommonDocExtra
import qualified Storage.Queries.DriverGstin as QGst
import qualified Storage.Queries.DriverLicense as QDL
import qualified Storage.Queries.DriverPanCard as QPan
import qualified Storage.Queries.DriverUdyam as QUdyam
import qualified Storage.Queries.VehicleFitnessCertificate as QFitness
import qualified Storage.Queries.VehicleInsurance as QInsurance
import qualified Storage.Queries.VehicleNOC as QNOC
import qualified Storage.Queries.VehiclePUC as QPUC
import qualified Storage.Queries.VehiclePermit as QPermit

storedEncryptedValue :: DCDD.EncryptedDocumentValue -> EncryptedHashedField 'AsEncrypted Text
storedEncryptedValue value = EncryptedHashed (Encrypted value.encrypted) value.hash

isCommonDocumentImage :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DImage.Image -> m Bool
isCommonDocumentImage imageId = maybe False (DCDD.isOwnVerifiedData . (.documentData)) <$> QCommonDocExtra.findByAnyImageId imageId

latestWritten :: (a -> Documents.VerificationStatus) -> (a -> UTCTime) -> Maybe a -> Maybe a -> Maybe a
latestWritten statusOf updatedAtOf mbCommon mbTyped = case (mbCommon, mbTyped) of
  (Just common, Just typed) -> Just (if rank typed > rank common then typed else common)
  _ -> mbCommon <|> mbTyped
  where
    rank document = (statusOf document == Documents.VALID, updatedAtOf document)

commonToDriverUdyam :: DCommonDoc.CommonDriverOnboardingDocuments -> Maybe DUdyam.DriverUdyam
commonToDriverUdyam document = case document.documentData of
  DCDD.UdyamData udyamData -> do
    driverId <- document.driverId
    imageId <- document.documentImageId
    pure
      DUdyam.DriverUdyam
        { documentImageId = imageId,
          driverId = driverId,
          enterpriseName = udyamData.enterpriseName,
          enterpriseType = udyamData.enterpriseType,
          id = cast document.id,
          merchantOperatingCityId = Just document.merchantOperatingCityId,
          rejectReason = document.rejectReason,
          udyamNumber = storedEncryptedValue udyamData.udyamNumber,
          verificationStatus = document.verificationStatus,
          verifiedBy = Nothing,
          merchantId = Just document.merchantId,
          createdAt = document.createdAt,
          updatedAt = document.updatedAt
        }
  _ -> Nothing

findDriverUdyam :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DP.Person -> m (Maybe DUdyam.DriverUdyam)
findDriverUdyam driverId = do
  mbCommon <- QCommonDocExtra.findCurrentVersionByOwnerAndDocumentType (QCommonDocExtra.OwnedByDriver driverId) DVC.UDYAMCertificate
  mbTyped <- QUdyam.findByDriverId driverId
  pure $ latestWritten (.verificationStatus) (.updatedAt) (mbCommon >>= commonToDriverUdyam) mbTyped

findDriverUdyamByImageId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DImage.Image -> m (Maybe DUdyam.DriverUdyam)
findDriverUdyamByImageId imageId = do
  mbCommon <- QCommonDoc.findByImageId (Just imageId)
  maybe (QUdyam.findByImageId imageId) (pure . Just) (mbCommon >>= commonToDriverUdyam)

findDriverUdyamById :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> m (Maybe DUdyam.DriverUdyam)
findDriverUdyamById documentId = do
  mbCommon <- QCommonDoc.findById (Id documentId)
  maybe (QUdyam.findById (Id documentId)) (pure . Just) (mbCommon >>= commonToDriverUdyam)

commonToDriverPanCard :: DCommonDoc.CommonDriverOnboardingDocuments -> Maybe DPan.DriverPanCard
commonToDriverPanCard document = case document.documentData of
  DCDD.PanData panData -> do
    driverId <- document.driverId
    imageId <- document.documentImageId
    pure
      DPan.DriverPanCard
        { consent = True,
          consentTimestamp = document.createdAt,
          docType = panData.panType >>= readMaybe . toString,
          documentImageId1 = imageId,
          documentImageId2 = Nothing,
          driverDob = panData.dateOfBirth,
          driverId = driverId,
          driverName = panData.nameOnCard,
          driverNameOnGovtDB = panData.nameOnGovtDB,
          failedRules = [],
          id = cast document.id,
          merchantId = Just document.merchantId,
          merchantOperatingCityId = Just document.merchantOperatingCityId,
          panAadhaarLinkage = Nothing,
          panCardNumber = storedEncryptedValue panData.panNumber,
          rejectReason = document.rejectReason,
          verificationStatus = document.verificationStatus,
          verifiedBy = panData.verifiedBy >>= readMaybe . toString,
          createdAt = document.createdAt,
          updatedAt = document.updatedAt
        }
  _ -> Nothing

findDriverPanCard :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DP.Person -> m (Maybe DPan.DriverPanCard)
findDriverPanCard driverId = do
  mbCommon <- QCommonDocExtra.findCurrentVersionByOwnerAndDocumentType (QCommonDocExtra.OwnedByDriver driverId) DVC.PanCard
  mbTyped <- QPan.findByDriverId driverId
  pure $ latestWritten (.verificationStatus) (.updatedAt) (mbCommon >>= commonToDriverPanCard) mbTyped

findValidDriverPanCard :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DP.Person -> m (Maybe DPan.DriverPanCard)
findValidDriverPanCard driverId = do
  mbLatest <- findDriverPanCard driverId
  pure $ mfilter (\pan -> pan.verificationStatus == Documents.VALID) mbLatest

findDriverPanCardByImageId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DImage.Image -> m (Maybe DPan.DriverPanCard)
findDriverPanCardByImageId imageId = do
  mbCommon <- QCommonDoc.findByImageId (Just imageId)
  maybe (QPan.findByImageId imageId) (pure . Just) (mbCommon >>= commonToDriverPanCard)

findDriverPanCardById :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> m (Maybe DPan.DriverPanCard)
findDriverPanCardById documentId = do
  mbCommon <- QCommonDoc.findById (Id documentId)
  maybe (QPan.findById (Id documentId)) (pure . Just) (mbCommon >>= commonToDriverPanCard)

commonToDriverGstin :: DCommonDoc.CommonDriverOnboardingDocuments -> Maybe DGst.DriverGstin
commonToDriverGstin document = case document.documentData of
  DCDD.GstData gstData -> do
    driverId <- document.driverId
    imageId <- document.documentImageId
    pure
      DGst.DriverGstin
        { address = gstData.address,
          constitutionOfBusiness = gstData.constitutionOfBusiness,
          dateOfLiability = gstData.dateOfLiability,
          documentImageId1 = imageId,
          documentImageId2 = Nothing,
          driverId = driverId,
          driverName = Nothing,
          gstin = storedEncryptedValue gstData.gstNumber,
          id = cast document.id,
          isProvisional = gstData.isProvisional,
          legalName = gstData.legalName,
          merchantOperatingCityId = Just document.merchantOperatingCityId,
          panNumber = gstData.panNumber,
          pincode = gstData.pincode,
          rejectReason = document.rejectReason,
          stateName = gstData.stateName,
          tradeName = gstData.tradeName,
          typeOfRegistration = gstData.typeOfRegistration,
          validFrom = gstData.validFrom,
          validUpto = gstData.validUpto,
          verificationStatus = document.verificationStatus,
          verifiedBy = gstData.verifiedBy >>= readMaybe . toString,
          merchantId = Just document.merchantId,
          createdAt = document.createdAt,
          updatedAt = document.updatedAt
        }
  _ -> Nothing

findDriverGstin :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DP.Person -> m (Maybe DGst.DriverGstin)
findDriverGstin driverId = do
  mbCommon <- QCommonDocExtra.findCurrentVersionByOwnerAndDocumentType (QCommonDocExtra.OwnedByDriver driverId) DVC.GSTCertificate
  mbTyped <- QGst.findByDriverId driverId
  pure $ latestWritten (.verificationStatus) (.updatedAt) (mbCommon >>= commonToDriverGstin) mbTyped

findValidDriverGstin :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DP.Person -> m (Maybe DGst.DriverGstin)
findValidDriverGstin driverId = do
  mbLatest <- findDriverGstin driverId
  pure $ mfilter (\gst -> gst.verificationStatus == Documents.VALID) mbLatest

findDriverGstinByImageId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DImage.Image -> m (Maybe DGst.DriverGstin)
findDriverGstinByImageId imageId = do
  mbCommon <- QCommonDoc.findByImageId (Just imageId)
  maybe (QGst.findByImageId imageId) (pure . Just) (mbCommon >>= commonToDriverGstin)

findDriverGstinById :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> m (Maybe DGst.DriverGstin)
findDriverGstinById documentId = do
  mbCommon <- QCommonDoc.findById (Id documentId)
  maybe (QGst.findById (Id documentId)) (pure . Just) (mbCommon >>= commonToDriverGstin)

commonToAadhaarCard :: DCommonDoc.CommonDriverOnboardingDocuments -> Maybe DAadhaar.AadhaarCard
commonToAadhaarCard document = case document.documentData of
  DCDD.AadhaarData aadhaarData -> do
    driverId <- document.driverId
    pure
      DAadhaar.AadhaarCard
        { aadhaarBackImageId = document.documentImageId2,
          aadhaarFrontImageId = document.documentImageId,
          aadhaarNumber = storedEncryptedValue <$> aadhaarData.aadhaarNumber,
          address = aadhaarData.address,
          consent = True,
          consentTimestamp = document.createdAt,
          createdAt = document.createdAt,
          dateOfBirth = aadhaarData.dateOfBirth,
          driverGender = aadhaarData.driverGender,
          driverId = driverId,
          driverImage = Nothing,
          driverImagePath = Nothing,
          maskedAadhaarNumber = aadhaarData.maskedAadhaarNumber,
          merchantId = document.merchantId,
          merchantOperatingCityId = document.merchantOperatingCityId,
          nameOnCard = aadhaarData.nameOnCard,
          rejectReason = document.rejectReason,
          updatedAt = document.updatedAt,
          verificationStatus = document.verificationStatus
        }
  _ -> Nothing

findDriverAadhaarCard :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DP.Person -> m (Maybe DAadhaar.AadhaarCard)
findDriverAadhaarCard driverId = do
  mbCommon <- QCommonDocExtra.findCurrentVersionByOwnerAndDocumentType (QCommonDocExtra.OwnedByDriver driverId) DVC.AadhaarCard
  mbTyped <- QAadhaarCard.findByPrimaryKey driverId
  pure $ latestWritten (.verificationStatus) (.updatedAt) (mbCommon >>= commonToAadhaarCard) mbTyped

findDriverAadhaarCardByImageId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DImage.Image -> m (Maybe DAadhaar.AadhaarCard)
findDriverAadhaarCardByImageId imageId = do
  mbCommon <- QCommonDocExtra.findByAnyImageId imageId
  case mbCommon >>= commonToAadhaarCard of
    Just aadhaar -> pure (Just aadhaar)
    Nothing -> QAadhaarCard.findByFrontImageId (Just imageId) >>= maybe (QAadhaarCard.findByBackImageId (Just imageId)) (pure . Just)

commonToDriverLicense :: DCommonDoc.CommonDriverOnboardingDocuments -> Maybe DDL.DriverLicense
commonToDriverLicense document = case document.documentData of
  DCDD.DriverLicenseData dlData -> do
    driverId <- document.driverId
    imageId <- document.documentImageId
    licenseNumber <- dlData.licenseNumber
    licenseExpiry <- dlData.licenseExpiry
    pure
      DDL.DriverLicense
        { classOfVehicles = fromMaybe [] dlData.classOfVehicles,
          consent = True,
          consentTimestamp = document.createdAt,
          dateOfIssue = dlData.dateOfIssue,
          documentImageId1 = imageId,
          documentImageId2 = document.documentImageId2,
          driverDob = dlData.driverDob,
          driverId = driverId,
          driverName = dlData.driverName,
          failedRules = [],
          id = cast document.id,
          licenseExpiry = licenseExpiry,
          licenseNumber = storedEncryptedValue licenseNumber,
          rejectReason = document.rejectReason,
          rejectReasonKey = Nothing,
          vehicleCategory = dlData.vehicleCategory >>= readMaybe . toString,
          verificationStatus = document.verificationStatus,
          merchantId = Just document.merchantId,
          createdAt = document.createdAt,
          updatedAt = document.updatedAt
        }
  _ -> Nothing

findDriverLicense :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DP.Person -> m (Maybe DDL.DriverLicense)
findDriverLicense driverId = do
  mbCommon <- QCommonDocExtra.findCurrentVersionByOwnerAndDocumentType (QCommonDocExtra.OwnedByDriver driverId) DVC.DriverLicense
  mbTyped <- QDL.findByDriverId driverId
  pure $ latestWritten (.verificationStatus) (.updatedAt) (mbCommon >>= commonToDriverLicense) mbTyped

findDriverLicenseByImageId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DImage.Image -> m (Maybe DDL.DriverLicense)
findDriverLicenseByImageId imageId = do
  mbCommon <- QCommonDocExtra.findByAnyImageId imageId
  maybe (QDL.findByImageId imageId) (pure . Just) (mbCommon >>= commonToDriverLicense)

findDriverLicenseById :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> m (Maybe DDL.DriverLicense)
findDriverLicenseById documentId = do
  mbCommon <- QCommonDoc.findById (Id documentId)
  maybe (QDL.findById (Id documentId)) (pure . Just) (mbCommon >>= commonToDriverLicense)

data VehicleDocumentOwner = VehicleDocumentOwner
  { imageId :: Id DImage.Image,
    driverId :: Id DP.Person,
    rcId :: Id DRC.VehicleRegistrationCertificate
  }

vehicleDocumentOwner :: DCommonDoc.CommonDriverOnboardingDocuments -> Maybe VehicleDocumentOwner
vehicleDocumentOwner document = VehicleDocumentOwner <$> document.documentImageId <*> document.driverId <*> document.rcId

commonOrTypedByImageId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => (DCommonDoc.CommonDriverOnboardingDocuments -> Maybe a) -> (Id DImage.Image -> m (Maybe a)) -> Id DImage.Image -> m (Maybe a)
commonOrTypedByImageId fromCommon findTyped imageId = do
  mbCommon <- QCommonDocExtra.findByAnyImageId imageId
  maybe (findTyped imageId) (pure . Just) (mbCommon >>= fromCommon)

commonToVehiclePermit :: DCommonDoc.CommonDriverOnboardingDocuments -> Maybe DPermit.VehiclePermit
commonToVehiclePermit document = case document.documentData of
  DCDD.PermitData permit -> do
    owner <- vehicleDocumentOwner document
    pure
      DPermit.VehiclePermit
        { documentImageId = owner.imageId,
          driverId = owner.driverId,
          id = cast document.id,
          issueDate = permit.issueDate,
          nameOfPermitHolder = permit.nameOfPermitHolder,
          permitExpiry = permit.permitExpiry,
          permitNumber = storedEncryptedValue permit.permitNumber,
          purposeOfJourney = permit.purposeOfJourney,
          rcId = owner.rcId,
          regionCovered = permit.regionCovered,
          verificationStatus = document.verificationStatus,
          merchantId = Just document.merchantId,
          merchantOperatingCityId = Just document.merchantOperatingCityId,
          createdAt = document.createdAt,
          updatedAt = document.updatedAt
        }
  _ -> Nothing

findVehiclePermitByImageId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DImage.Image -> m (Maybe DPermit.VehiclePermit)
findVehiclePermitByImageId = commonOrTypedByImageId commonToVehiclePermit QPermit.findByImageId

findVehiclePermitsByRcId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DRC.VehicleRegistrationCertificate -> m [DPermit.VehiclePermit]
findVehiclePermitsByRcId rcId = do
  commonRows <- QCommonDocExtra.findAllVersionsByOwnerAndDocumentType (QCommonDocExtra.OwnedByRc rcId) DVC.VehiclePermit
  typed <- QPermit.findByRcId Nothing Nothing rcId
  pure (mapMaybe commonToVehiclePermit commonRows <> typed)

commonToVehiclePUC :: DCommonDoc.CommonDriverOnboardingDocuments -> Maybe DPUC.VehiclePUC
commonToVehiclePUC document = case document.documentData of
  DCDD.PucData puc -> do
    owner <- vehicleDocumentOwner document
    pure
      DPUC.VehiclePUC
        { documentImageId = owner.imageId,
          driverId = owner.driverId,
          id = cast document.id,
          pucExpiry = puc.pucExpiry,
          pucNumber = storedEncryptedValue <$> puc.pucNumber,
          rcId = owner.rcId,
          testDate = puc.testDate,
          verificationStatus = document.verificationStatus,
          merchantId = Just document.merchantId,
          merchantOperatingCityId = Just document.merchantOperatingCityId,
          createdAt = document.createdAt,
          updatedAt = document.updatedAt
        }
  _ -> Nothing

findVehiclePUCByImageId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DImage.Image -> m (Maybe DPUC.VehiclePUC)
findVehiclePUCByImageId = commonOrTypedByImageId commonToVehiclePUC QPUC.findByImageId

commonToVehicleInsurance :: DCommonDoc.CommonDriverOnboardingDocuments -> Maybe DInsurance.VehicleInsurance
commonToVehicleInsurance document = case document.documentData of
  DCDD.InsuranceData insurance -> do
    owner <- vehicleDocumentOwner document
    pure
      DInsurance.VehicleInsurance
        { documentImageId = owner.imageId,
          driverId = owner.driverId,
          id = cast document.id,
          insuredName = insurance.insuredName,
          issueDate = insurance.issueDate,
          limitsOfLiability = insurance.limitsOfLiability,
          policyExpiry = insurance.policyExpiry,
          policyNumber = storedEncryptedValue insurance.policyNumber,
          policyProvider = insurance.policyProvider,
          rcId = owner.rcId,
          rejectReason = document.rejectReason,
          rejectReasonKey = Nothing,
          verificationStatus = document.verificationStatus,
          merchantId = Just document.merchantId,
          merchantOperatingCityId = Just document.merchantOperatingCityId,
          createdAt = document.createdAt,
          updatedAt = document.updatedAt
        }
  _ -> Nothing

findVehicleInsuranceByImageId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DImage.Image -> m (Maybe DInsurance.VehicleInsurance)
findVehicleInsuranceByImageId = commonOrTypedByImageId commonToVehicleInsurance QInsurance.findByImageId

commonToVehicleFitnessCertificate :: DCommonDoc.CommonDriverOnboardingDocuments -> Maybe DFitness.VehicleFitnessCertificate
commonToVehicleFitnessCertificate document = case document.documentData of
  DCDD.FitnessData fitness -> do
    owner <- vehicleDocumentOwner document
    pure
      DFitness.VehicleFitnessCertificate
        { applicationNumber = storedEncryptedValue fitness.applicationNumber,
          categoryOfVehicle = fitness.categoryOfVehicle,
          documentImageId = owner.imageId,
          driverId = owner.driverId,
          fitnessExpiry = fitness.fitnessExpiry,
          id = cast document.id,
          inspectingAuthority = fitness.inspectingAuthority,
          inspectingOn = fitness.inspectingOn,
          nextInspectionDate = fitness.nextInspectionDate,
          rcId = owner.rcId,
          receiptDate = fitness.receiptDate,
          verificationStatus = document.verificationStatus,
          merchantId = Just document.merchantId,
          merchantOperatingCityId = Just document.merchantOperatingCityId,
          createdAt = document.createdAt,
          updatedAt = document.updatedAt
        }
  _ -> Nothing

findVehicleFitnessCertificateByImageId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DImage.Image -> m (Maybe DFitness.VehicleFitnessCertificate)
findVehicleFitnessCertificateByImageId = commonOrTypedByImageId commonToVehicleFitnessCertificate QFitness.findByImageId

commonToVehicleNOC :: DCommonDoc.CommonDriverOnboardingDocuments -> Maybe DNOC.VehicleNOC
commonToVehicleNOC document = case document.documentData of
  DCDD.NocData noc -> do
    owner <- vehicleDocumentOwner document
    pure
      DNOC.VehicleNOC
        { documentImageId = owner.imageId,
          driverId = owner.driverId,
          id = cast document.id,
          nocExpiry = noc.nocExpiry,
          nocNumber = storedEncryptedValue noc.nocNumber,
          rcId = owner.rcId,
          verificationStatus = document.verificationStatus,
          merchantId = Just document.merchantId,
          merchantOperatingCityId = Just document.merchantOperatingCityId,
          createdAt = document.createdAt,
          updatedAt = document.updatedAt
        }
  _ -> Nothing

findVehicleNOCByImageId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DImage.Image -> m (Maybe DNOC.VehicleNOC)
findVehicleNOCByImageId = commonOrTypedByImageId commonToVehicleNOC QNOC.findByImageId
