{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Management.DriverRegistration
  ( getDriverRegistrationDocumentsList,
    getDriverRegistrationGetDocument,
    getDocumentFor,
    getDriverRegistrationGetDocumentChecked,
    postDriverRegistrationDocumentUpload,
    postDriverRegistrationDocumentsCommon,
    postDriverRegistrationRegisterDl,
    postDriverRegistrationRegisterRc,
    postDriverRegistrationRegisterGenerateAadhaarOtp,
    postDriverRegistrationRegisterVerifyAadhaarOtp,
    getDriverRegistrationUnderReviewDrivers,
    getDriverRegistrationDocumentsInfo,
    postDriverRegistrationDocumentsUpdate,
    postDriverRegistrationRegisterAadhaar,
    postDriverRegistrationUnlinkDocument,
    postDriverRegistrationGenerateTempAppCode,
    postDriverRegistrationOnboardingLink,
    postDriverRegistrationAddDrivers,
    postDriverRegistrationAddVehicles,
    mkRCApproveDetails,
    mapDocumentType,
    convertValidationStatus,
    sendDocumentDecisionNotification,
    DocumentDecision (..),
    getDriverRegistrationVerificationStatus,
    postDriverRegistrationTriggerReminder,
    postDriverRegistrationVerifyBankAccount,
    getDriverRegistrationInfoBankAccount,
    getDriverRegistrationPayoutRegistration,
    getDriverRegistrationPayoutOrderStatus,
    postDriverRegistrationDeleteBankAccount,
    getDriverRegistrationDocumentsCommonList,
    getDriverRegistrationCommonDocumentsList,
    postDriverRegistrationDocumentRegister,
    postDriverRegistrationDocumentRegisterWithVerifiedBy,
  )
where

import qualified "this" API.Types.ProviderPlatform.Fleet.Driver as CommonFleet
import qualified API.Types.ProviderPlatform.Management.Account as Common
import qualified "this" API.Types.ProviderPlatform.Management.DriverRegistration as Common
import qualified API.Types.UI.DriverOnboardingV2
import qualified API.Types.UI.DriverOnboardingV2 as DOVT
import qualified Dashboard.Common.Driver as CommonDriver
import qualified Dashboard.Common.Merchant as DCM
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as DAK
import qualified Data.Aeson.KeyMap as DAKM
import qualified Data.ByteString.Lazy as BSL
import Data.Char (isDigit)
import qualified Data.HashMap.Strict as HM
import Data.List (nub, (\\))
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day, UTCTime (..), utctDay)
import qualified Domain.Action.Dashboard.Common as DCommon
import qualified Domain.Action.Dashboard.Common.BulkUpload as BulkUpload
import qualified Domain.Action.Dashboard.Fleet.RegistrationV2 as DRegistrationV2
import qualified Domain.Action.Dashboard.Management.Driver as DDriver
import qualified Domain.Action.UI.Driver as Fields
import qualified Domain.Action.UI.DriverOnboarding.AadhaarVerification as AV
import qualified Domain.Action.UI.DriverOnboarding.BankAccountVerification as BankAccountVerification
import Domain.Action.UI.DriverOnboarding.DriverLicense
import qualified Domain.Action.UI.DriverOnboarding.GstVerification as DGV
import Domain.Action.UI.DriverOnboarding.Image
import qualified Domain.Action.UI.DriverOnboarding.Status as DStatus
import qualified Domain.Action.UI.DriverOnboarding.UdyamVerification as UDYAM
import Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate
import qualified Domain.Action.UI.DriverOnboardingV2 as DOV
import qualified Domain.Action.UI.ReferralPayout as ReferralPayout
import qualified Domain.Action.UI.Registration as DRegistration
import qualified Domain.Types.AadhaarCard as DAadhaar
import qualified Domain.Types.BusinessLicense as DBL
import qualified Domain.Types.CommonDocumentData as DCommonDocData
import qualified Domain.Types.CommonDriverOnboardingDocuments as DCommonDoc
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.DocumentVersionMetadata as DDVM
import qualified Domain.Types.DriverGstin as DGstin
import qualified Domain.Types.DriverIdentityInfo as DII
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverLicense as DDL
import qualified Domain.Types.DriverPanCard as DPan
import qualified Domain.Types.DriverRCAssociation as DRCA
import qualified Domain.Types.DriverSSN as Fields
import qualified Domain.Types.DriverUdyam as DUdyam
import qualified Domain.Types.FleetOwnerInformation as DFOI
import qualified Domain.Types.HyperVergeVerification as Fields
import qualified Domain.Types.IdfyVerification as Fields
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantMessage as DMM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPushNotification as Fields
import qualified Domain.Types.OperationHubRequests as DOHR
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Plan as DPlan
import qualified Domain.Types.SubscriptionConfig as Fields
import Domain.Types.TranslationKey (storedText, textAsReceived)
import Domain.Types.TranslationKeys (DriverPushKey (..), TranslationKey (..))
import qualified Domain.Types.VehicleCategory as DVCat
import qualified Domain.Types.VehicleFitnessCertificate as DFC
import qualified Domain.Types.VehicleInsurance as DVI
import qualified Domain.Types.VehicleNOC as DNOC
import qualified Domain.Types.VehiclePUC as DPUC
import qualified Domain.Types.VehiclePermit as DVPermit
import qualified Domain.Types.VehicleRegistrationCertificate as DRC
import Domain.Types.VehicleVariant (castVehicleVariantToVehicleCategory)
import Environment
import EulerHS.Prelude hiding (elem, find, foldl', forM_, length, map, mapM_, notElem, null, whenJust)
import Kernel.Beam.Functions
import Kernel.External.AadhaarVerification.Interface.Types
import Kernel.External.Encryption (decrypt, encrypt, getDbHash, hash)
import qualified Kernel.External.Notification.FCM.Types as FCM
import qualified Kernel.External.Payment.Interface.Types as Payment
import qualified Kernel.External.Payout.Interface.Types as PayoutTypes
import Kernel.External.Types (ServiceFlow)
import qualified Kernel.External.Types as Lang
import Kernel.External.Verification.Interface.Types
import qualified Kernel.External.Verification.Types as VerificationTypes
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig (..))
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Beckn.Context as Context
import Kernel.Types.Documents (VerificationStatus (..))
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.Validation
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as Fields
import qualified Lib.Finance.Domain.Types.Invoice as Fields
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransaction as QIndirectTaxExtra
import qualified Lib.Finance.Storage.Queries.Invoice as QFinanceInvoice
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as Fields
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import SharedLogic.Analytics as Analytics
import qualified SharedLogic.Association.Change as AC
import qualified SharedLogic.DriverFleetOperatorAssociation as DFOA
import qualified SharedLogic.DriverOnboarding as SDO
import qualified SharedLogic.DriverOnboarding.Common as SOnbCommon
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import SharedLogic.DriverOnboarding.DocumentProtection (dropImagesProcessingAccess)
import qualified SharedLogic.DriverOnboarding.DocumentRead as SDocRead
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Guard as SGuard
import qualified SharedLogic.DriverOnboarding.Status as SStatus
import qualified SharedLogic.DriverOnboarding.UniqueFields as SUniqueFields
import qualified SharedLogic.DriverOnboarding.VehicleDocs as VDocs
import SharedLogic.DriverOnboarding.VerifiedDocument (documentStorageFor)
import qualified SharedLogic.DriverOnboarding.VerifiedDocument as SVerifiedDoc
import qualified SharedLogic.DriverOnboardingDocumentVersion as SDocVersion
import qualified SharedLogic.Finance.TdsRate as STds
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.MessageBuilder as MessageBuilder
import SharedLogic.Reminder.Helper (createReminder)
import qualified Storage.CachedQueries.Merchant.MerchantMessage as QMM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CPN
import qualified Storage.CachedQueries.SubscriptionConfig as CQSC
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.AadhaarCard as QAadhaarCard
import qualified Storage.Queries.BusinessLicense as QBL
import qualified Storage.Queries.BusinessLicenseExtra as QBLExtra
import qualified Storage.Queries.CommonDriverOnboardingDocuments as QCommonDriverOnboardingDocuments
import qualified Storage.Queries.CommonDriverOnboardingDocumentsExtra as QCommonDriverOnboardingDocumentsExtra
import qualified Storage.Queries.DocumentVerificationConfigExtra as QDVCExtra
import qualified Storage.Queries.DocumentVersionMetadata as QDVM
import qualified Storage.Queries.DriverGstin as QGstin
import qualified Storage.Queries.DriverIdentityInfo as QDII
import qualified Storage.Queries.DriverInformation as QDriverInfo
import qualified Storage.Queries.DriverLicense as QDL
import qualified Storage.Queries.DriverPanCard as QPan
import qualified Storage.Queries.DriverRCAssociation as QRCAssoc
import qualified Storage.Queries.DriverSSN as QSSN
import qualified Storage.Queries.DriverUdyam as QUdyam
import qualified Storage.Queries.DriverUdyamExtra as QUdyamExtra
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.FleetOwnerInformationExtra as QFOIE
import qualified Storage.Queries.HyperVergeVerificationExtra as HVQuery
import qualified Storage.Queries.IdfyVerificationExtra as IDQuery
import Storage.Queries.Image as QImage
import qualified Storage.Queries.OperationHubRequests as QOHR
import qualified Storage.Queries.Person as QDriver
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VehicleFitnessCertificate as QFC
import qualified Storage.Queries.VehicleInsurance as QVI
import qualified Storage.Queries.VehicleNOC as QVNOC
import qualified Storage.Queries.VehiclePUC as QVPUC
import qualified Storage.Queries.VehiclePermit as QVPermit
import qualified Storage.Queries.VehicleRegistrationCertificate as QRC
import qualified TempAppCode.Types as Fields
import qualified Tools.AadhaarVerification as AadhaarVerification
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Notifications as Notify
import qualified Tools.Payment as TPayment
import qualified Tools.SMS as Sms
import qualified UrlShortner.Common as UrlShortner

-- TDS Certificate validation (kept in sync with UI DriverOnboardingV2 flow)

parseTDSCertificateData :: Text -> Flow API.Types.UI.DriverOnboardingV2.TDSCertificateData
parseTDSCertificateData jsonText =
  case A.eitherDecode (BSL.fromStrict $ TE.encodeUtf8 jsonText) of
    Left err -> throwError $ InvalidRequest $ "Invalid TDS certificate data JSON: " <> show err
    Right data_ -> pure data_

validateTDSCertificate :: API.Types.UI.DriverOnboardingV2.TDSCertificateData -> Flow [API.Types.UI.DriverOnboardingV2.TDSCertificateValidationError]
validateTDSCertificate tdsData = do
  invoiceErrors <- fmap concat $ mapM validateInvoiceEntry tdsData.tdsCertificates

  let sumOfTds = Kernel.Prelude.sum $ map (.tdsAmountAgainstInvoice) tdsData.tdsCertificates
  let overallError =
        if sumOfTds == tdsData.overallTdsAmount
          then []
          else
            [ API.Types.UI.DriverOnboardingV2.TDSCertificateValidationError
                { field = "overallTdsAmount",
                  invoiceId = "N/A",
                  errorMessage = "Sum of invoice TDS amounts " <> show sumOfTds <> " does not match overall TDS amount " <> show tdsData.overallTdsAmount
                }
            ]

  pure $ overallError <> invoiceErrors

validateInvoiceEntry :: API.Types.UI.DriverOnboardingV2.TDSInvoiceEntry -> Flow [API.Types.UI.DriverOnboardingV2.TDSCertificateValidationError]
validateInvoiceEntry entry = do
  let mkError field errorMessage =
        API.Types.UI.DriverOnboardingV2.TDSCertificateValidationError
          { field,
            invoiceId = entry.invoiceId,
            errorMessage
          }

  let roundTo2 :: HighPrecMoney -> HighPrecMoney
      roundTo2 x = fromIntegral (round (x * 100) :: Integer) / 100

  mbInvoice <- QFinanceInvoice.findById (Id entry.invoiceId)
  let invoiceErrors =
        case mbInvoice of
          Nothing -> [mkError "invoiceId" "Invoice ID not found in records"]
          Just invoice ->
            catMaybes
              [ if utctDay invoice.issuedAt /= utctDay entry.invoiceDate
                  then Just (mkError "invoiceDate" "Invoice date does not match records")
                  else Nothing,
                if invoice.invoiceNumber /= entry.invoiceNumber
                  then Just (mkError "invoiceNumber" "Invoice number does not match records")
                  else Nothing,
                if roundTo2 invoice.totalAmount /= roundTo2 entry.invoiceValue
                  then Just (mkError "invoiceValue" "Invoice value does not match records")
                  else Nothing
              ]

  taxTxns <- QIndirectTaxExtra.findByInvoiceNumber (Just entry.invoiceNumber)
  let totalTaxableValue = Kernel.Prelude.sum $ map (.taxableValue) taxTxns
      totalGstAmount = Kernel.Prelude.sum $ map (.totalGstAmount) taxTxns

  let taxErrors =
        catMaybes
          [ if roundTo2 totalTaxableValue /= roundTo2 entry.baseValue
              then Just (mkError "baseValue" "Base value does not match records")
              else Nothing,
            if roundTo2 totalGstAmount /= roundTo2 entry.gst
              then Just (mkError "gst" "GST amount does not match records")
              else Nothing
          ]

  pure (invoiceErrors <> taxErrors)

extractInvoiceIds :: DCommonDocData.CommonDocumentData -> [Text]
extractInvoiceIds docData =
  case A.eitherDecode (BSL.fromStrict $ TE.encodeUtf8 $ DCommonDocData.renderCommonDocumentData docData) of
    Right tdsData -> map (.invoiceId) (tdsData :: API.Types.UI.DriverOnboardingV2.TDSCertificateData).tdsCertificates
    Left _ -> []

getDriverRegistrationDocumentsList :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Maybe Common.DocumentType -> Maybe Text -> Flow Common.DocumentsListResponse
getDriverRegistrationDocumentsList merchantShortId city driverId mbDocType mbRcId = do
  merchant <- findMerchantByShortId merchantShortId
  let matches dt = case mbDocType of
        Nothing -> True
        Just filterDt -> mapDocumentType filterDt == dt
      whenMatch dt fetch = if matches dt then fetch else pure []
  odometerImg <- whenMatch DVC.Odometer $ getVehicleImages merchant.id DVC.Odometer
  vehicleFrontImgs <- whenMatch DVC.VehicleFront $ getVehicleImages merchant.id DVC.VehicleFront
  vehicleBackImgs <- whenMatch DVC.VehicleBack $ getVehicleImages merchant.id DVC.VehicleBack
  vehicleRightImgs <- whenMatch DVC.VehicleRight $ getVehicleImages merchant.id DVC.VehicleRight
  vehicleLeftImgs <- whenMatch DVC.VehicleLeft $ getVehicleImages merchant.id DVC.VehicleLeft
  vehicleFrontInteriorImgs <- whenMatch DVC.VehicleFrontInterior $ getVehicleImages merchant.id DVC.VehicleFrontInterior
  vehicleBackInteriorImgs <- whenMatch DVC.VehicleBackInterior $ getVehicleImages merchant.id DVC.VehicleBackInterior
  pucImages <- whenMatch DVC.VehiclePUC $ getVehicleDocImages merchant.id DVC.VehiclePUC
  permitImages <- whenMatch DVC.VehiclePermit $ getVehicleDocImages merchant.id DVC.VehiclePermit
  dlImages <- if matches DVC.DriverLicense then runInReplica (findImagesByPersonAndType Nothing Nothing merchant.id (cast driverId) DVC.DriverLicense) else pure []
  let dlImgs = groupByTxnIdInHM dlImages
  vInspectionImgs <- whenMatch DVC.VehicleInspectionForm $ getDriverImages merchant.id DVC.VehicleInspectionForm
  vehRegImgs <- whenMatch DVC.VehicleRegistrationCertificate $ getRcImages merchant.id
  uploadProfImgs <- whenMatch DVC.UploadProfile $ getDriverImages merchant.id DVC.UploadProfile
  vehicleFitnessCertImgs <- whenMatch DVC.VehicleFitnessCertificate $ getVehicleDocImages merchant.id DVC.VehicleFitnessCertificate
  vehicleInsImgs <- whenMatch DVC.VehicleInsurance $ getVehicleDocImages merchant.id DVC.VehicleInsurance
  profilePics <- whenMatch DVC.ProfilePhoto $ getDriverImages merchant.id DVC.ProfilePhoto
  gstImgs <- whenMatch DVC.GSTCertificate $ getDriverImages merchant.id DVC.GSTCertificate
  udyamImgs <- whenMatch DVC.UDYAMCertificate $ getDriverImages merchant.id DVC.UDYAMCertificate
  panImgs <- whenMatch DVC.PanCard $ getDriverImages merchant.id DVC.PanCard
  businessLicenseImgs <- whenMatch DVC.BusinessLicense $ getDriverImages merchant.id DVC.BusinessLicense
  aadhaarImgs <- whenMatch DVC.AadhaarCard $ getDriverImages merchant.id DVC.AadhaarCard
  vehicleNOCImgs <- whenMatch DVC.VehicleNOC $ getVehicleDocImages merchant.id DVC.VehicleNOC
  driverVehicleNOCImgs <- whenMatch DVC.DriverVehicleNOC $ getDriverImages merchant.id DVC.DriverVehicleNOC
  localResidenceProofImgs <- whenMatch DVC.LocalResidenceProof $ getDriverImages merchant.id DVC.LocalResidenceProof
  policeVerificationCertificateImgs <- whenMatch DVC.PoliceVerificationCertificate $ getDriverImages merchant.id DVC.PoliceVerificationCertificate
  drivingSchoolCertificateImgs <- whenMatch DVC.DrivingSchoolCertificate $ getDriverImages merchant.id DVC.DrivingSchoolCertificate
  medicalCertificateImgs <- whenMatch DVC.MedicalCertificate $ getDriverImages merchant.id DVC.MedicalCertificate
  commonDocumentsData <- runInReplica (QCommonDriverOnboardingDocuments.findByDriverId (Just (cast driverId)))
  let commonDocuments = map toCommonDocumentItem . sortOn (Down . (.createdAt)) $ filter (\doc -> matches doc.documentType) commonDocumentsData
  allDlImgs <- runInReplica (QDL.findAllByImageId (map (Id) $ mapMaybe listToMaybe dlImgs))
  allRCImgs <- runInReplica (QRC.findAllByImageId (map (.id) vehRegImgs))
  allDLDetails <- mapM convertDLToDLDetails allDlImgs
  allRCDetails <- mapM convertRCToRCDetails allRCImgs
  ssnEntry <- QSSN.findByDriverId (cast driverId)
  ssnUnenc <- case ssnEntry of
    Just ssnRecord -> do
      ssnDecrypt <- decrypt ssnRecord.ssn
      return $ Just ssnDecrypt
    _ -> return Nothing
  pure
    Common.DocumentsListResponse
      { driverLicense = dlImgs,
        vehicleRegistrationCertificate = imageIds vehRegImgs,
        vehicleInsurance = imageIds vehicleInsImgs,
        uploadProfile = imageIds uploadProfImgs,
        ssn = ssnUnenc,
        vehicleFitnessCertificate = imageIds vehicleFitnessCertImgs,
        profilePhoto = imageIds profilePics,
        driverLicenseDetails = allDLDetails,
        vehicleRegistrationCertificateDetails = allRCDetails,
        vehicleInspectionForm = imageIds vInspectionImgs,
        vehiclePermit = imageIds permitImages,
        vehiclePUC = imageIds pucImages,
        vehicleFront = imageIds vehicleFrontImgs,
        vehicleBack = imageIds vehicleBackImgs,
        vehicleRight = imageIds vehicleRightImgs,
        vehicleLeft = imageIds vehicleLeftImgs,
        vehicleFrontInterior = imageIds vehicleFrontInteriorImgs,
        vehicleBackInterior = imageIds vehicleBackInteriorImgs,
        pan = imageIds panImgs,
        businessLicense = imageIds businessLicenseImgs,
        aadhaar = imageIds aadhaarImgs,
        vehicleNOC = imageIds vehicleNOCImgs,
        driverVehicleNOC = imageIds driverVehicleNOCImgs,
        odometer = imageIds odometerImg,
        gstCertificate = imageIds gstImgs,
        localResidenceProof = imageIds localResidenceProofImgs,
        policeVerificationCertificate = imageIds policeVerificationCertificateImgs,
        drivingSchoolCertificate = imageIds drivingSchoolCertificateImgs,
        udyamCertificate = imageIds udyamImgs,
        medicalCertificate = imageIds medicalCertificateImgs,
        commonDocuments = commonDocuments,
        imageDetails = map toImageDetails (concat [dlImages, odometerImg, vehicleFrontImgs, vehicleBackImgs, vehicleRightImgs, vehicleLeftImgs, vehicleFrontInteriorImgs, vehicleBackInteriorImgs, pucImages, permitImages, vInspectionImgs, vehRegImgs, uploadProfImgs, vehicleFitnessCertImgs, vehicleInsImgs, profilePics, gstImgs, udyamImgs, panImgs, businessLicenseImgs, aadhaarImgs, vehicleNOCImgs, driverVehicleNOCImgs, localResidenceProofImgs, policeVerificationCertificateImgs, drivingSchoolCertificateImgs, medicalCertificateImgs])
      }
  where
    getVehicleImages merchantId imageType = case mbRcId of
      Just rcId -> runInReplica (findImagesByRCAndType merchantId (Just rcId) imageType Nothing)
      Nothing -> pure []

    -- Vehicle documents belong to the RC when the caller names one. Uploads from before rcId was
    -- recorded carry none, so when the RC has no tagged images the person's uploads are listed.
    getVehicleDocImages merchantId imageType = case mbRcId of
      Just rcId ->
        runInReplica (findImagesByRCAndType merchantId (Just rcId) imageType Nothing) >>= \case
          [] -> getDriverImages merchantId imageType
          imagesTaggedWithRcId -> pure imagesTaggedWithRcId
      Nothing -> getDriverImages merchantId imageType

    -- The RC doc row's own front/back images are included even when they predate rcId tagging.
    getRcImages merchantId = case mbRcId of
      Nothing -> getDriverImages merchantId DVC.VehicleRegistrationCertificate
      Just rcId -> do
        imagesTaggedWithRcId <- runInReplica (findImagesByRCAndType merchantId (Just rcId) DVC.VehicleRegistrationCertificate Nothing)
        mbRcDocRow <- runInReplica (QRC.findById (Id rcId))
        let docRowImageIds = maybe [] (\rcDocRow -> rcDocRow.documentImageId : maybeToList rcDocRow.documentImageId2) mbRcDocRow
            docRowImageIdsNotTagged = filter (`notElem` map (.id) imagesTaggedWithRcId) docRowImageIds
        docRowImagesNotTagged <- if null docRowImageIdsNotTagged then pure [] else runInReplica (findImagesByIds docRowImageIdsNotTagged)
        pure $ sortOn (Down . (.createdAt)) (imagesTaggedWithRcId <> docRowImagesNotTagged)

    getDriverImages merchantId imageType = runInReplica (findImagesByPersonAndType Nothing Nothing merchantId (cast driverId) imageType)

    imageIds = map (.id.getId)

    toImageDetails img =
      Common.ImageDetails
        { imageId = img.id.getId,
          documentVersionId = img.documentVersionId,
          verificationStatus = DCommon.castVerificationStatus <$> img.verificationStatus,
          failureReason = VDocs.extractImageFailReason img.failureReason,
          createdAt = img.createdAt,
          updatedAt = img.updatedAt
        }

    groupByTxnIdInHM = handleNullTxnIds . foldl' (\acc img -> HM.insertWith (++) (fromMaybe "Nothing" img.workflowTransactionId) [img.id.getId] acc) (HM.empty :: HM.HashMap Text [Text])
    handleNullTxnIds hm = (maybe [] (map (: [])) $ HM.lookup "Nothing" hm) ++ (HM.elems $ HM.delete "Nothing" hm)
    convertDLToDLDetails dl = do
      driverLicenseNumberDec <- decrypt dl.licenseNumber
      pure $
        Common.DLDetails
          { driverName = dl.driverName,
            driverLicenseNumber = driverLicenseNumberDec,
            operatingCity = show city,
            driverDateOfBirth = dl.driverDob,
            classOfVehicles = dl.classOfVehicles,
            vehicleCategory = show <$> dl.vehicleCategory,
            imageId1 = dl.documentImageId1.getId,
            imageId2 = getId <$> dl.documentImageId2,
            createdAt = dl.createdAt,
            dateOfIssue = dl.dateOfIssue
          }
    convertRCToRCDetails rc = do
      certificateNumberDec <- decrypt rc.certificateNumber
      pure $
        Common.RCDetails
          { vehicleRegistrationCertNumber = certificateNumberDec,
            imageId = rc.documentImageId.getId,
            imageId2 = getId <$> rc.documentImageId2,
            operatingCity = show city,
            vehicleCategory = show <$> rc.userPassedVehicleCategory,
            airConditioned = rc.airConditioned,
            oxygen = rc.oxygen,
            ventilator = rc.ventilator,
            vehicleManufacturer = rc.vehicleManufacturer,
            vehicleModel = rc.vehicleModel,
            vehicleColor = rc.vehicleColor,
            vehicleDoors = rc.vehicleDoors,
            vehicleSeatBelts = rc.vehicleSeatBelts,
            createdAt = rc.createdAt,
            dateOfRegistration = rc.dateOfRegistration,
            vehicleModelYear = rc.vehicleModelYear,
            failedRules = rc.failedRules,
            verificationStatus = Just $ DCommon.castVerificationStatus rc.verificationStatus,
            permitExpiry = rc.permitExpiry
          }

    toCommonDocumentItem :: DCommonDoc.CommonDriverOnboardingDocuments -> Common.CommonDocumentItem
    toCommonDocumentItem doc =
      Common.CommonDocumentItem
        { documentId = cast doc.id,
          documentType = SDO.castDocumentType doc.documentType,
          documentData = DCommonDocData.renderCommonDocumentData doc.documentData,
          verificationStatus = DCommon.castVerificationStatus doc.verificationStatus,
          rejectReason = doc.rejectReason,
          documentImageId = getId <$> doc.documentImageId,
          createdAt = doc.createdAt,
          updatedAt = doc.updatedAt
        }

getDriverRegistrationCommonDocumentsList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe [Common.DocumentType] ->
  Maybe [Common.VerificationStatus] ->
  Maybe [Id Common.Driver] ->
  Maybe Text ->
  Maybe Text ->
  Flow Common.CommonDocumentsListRes
getDriverRegistrationCommonDocumentsList merchantShortId opCity mbLimit mbOffset mbFrom mbTo mbDocTypes mbVerStatuses mbDriverIds mbSortByField mbSortOrder = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let mbPersonIds = fmap (map (cast @Common.Driver @DP.Person)) mbDriverIds
      mbDomainDocTypes = fmap (map mapDocumentType) mbDocTypes
      convertStatus = \case
        Common.PENDING -> Documents.PENDING
        Common.VALID -> Documents.VALID
        Common.INVALID -> Documents.INVALID
        Common.MANUAL_VERIFICATION_REQUIRED -> Documents.MANUAL_VERIFICATION_REQUIRED
        Common.UNAUTHORIZED -> Documents.UNAUTHORIZED
      mbDomainVerStatuses = fmap (map convertStatus) mbVerStatuses
  let filters =
        QCommonDriverOnboardingDocumentsExtra.CommonDocumentsFilter
          { merchantId = merchant.id,
            merchantOperatingCityId = merchantOpCityId,
            driverIds = mbPersonIds,
            documentTypes = mbDomainDocTypes,
            verificationStatuses = mbDomainVerStatuses,
            from = mbFrom,
            to = mbTo,
            limit = mbLimit,
            offset = mbOffset,
            sortByField = mbSortByField,
            sortOrder = mbSortOrder
          }
  docs <- runInReplica $ QCommonDriverOnboardingDocumentsExtra.findAllForCommonDocuments filters
  let documents = map toCommonDocumentListItem docs
      summary =
        Common.Summary
          { totalCount = 20,
            count = Kernel.Prelude.length documents
          }
  pure
    Common.CommonDocumentsListRes
      { summary = summary,
        documents = documents
      }
  where
    toCommonDocumentListItem :: DCommonDoc.CommonDriverOnboardingDocuments -> Common.CommonDocumentListItem
    toCommonDocumentListItem doc =
      Common.CommonDocumentListItem
        { documentId = cast doc.id,
          driverId = (.getId) <$> doc.driverId,
          documentType = SDO.castDocumentType doc.documentType,
          documentData = DCommonDocData.renderCommonDocumentData doc.documentData,
          verificationStatus = DCommon.castVerificationStatus doc.verificationStatus,
          rejectReason = doc.rejectReason,
          documentImageId = (.getId) <$> doc.documentImageId,
          createdAt = doc.createdAt,
          updatedAt = doc.updatedAt
        }

-- Backwards-compatible name expected by generated API.Action module
getDriverRegistrationDocumentsCommonList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe [Common.DocumentType] ->
  Maybe [Common.VerificationStatus] ->
  Maybe [Id Common.Driver] ->
  Maybe Text ->
  Maybe Text ->
  Flow Common.CommonDocumentsListRes
getDriverRegistrationDocumentsCommonList =
  getDriverRegistrationCommonDocumentsList

getDriverRegistrationGetDocument :: ShortId DM.Merchant -> Context.City -> Maybe Lang.Language -> Text -> Maybe Common.DocumentType -> Maybe Common.EntityType -> Flow Common.GetDocumentResponse
getDriverRegistrationGetDocument = getDocumentWith (\_ _ -> pure ()) Nothing

-- | With a requestor (the driver app), the document must be the requestor's own or belong to a driver or fleet they manage.
getDocumentFor :: Maybe (Id DP.Person) -> ShortId DM.Merchant -> Context.City -> Maybe Lang.Language -> Text -> Maybe Common.DocumentType -> Maybe Common.EntityType -> Flow Common.GetDocumentResponse
getDocumentFor = getDocumentWith (\_ _ -> pure ())

-- | 'getDriverRegistrationGetDocument' for a dashboard caller who may not read every document in the merchant.
-- @checkOwner@ is given the person and the vehicle the document is of, where it has them, and runs before anything
-- is returned.
getDriverRegistrationGetDocumentChecked ::
  (Maybe Text -> Maybe Text -> Flow ()) ->
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Lang.Language ->
  Text ->
  Maybe Common.DocumentType ->
  Maybe Common.EntityType ->
  Flow Common.GetDocumentResponse
getDriverRegistrationGetDocumentChecked checkOwner = getDocumentWith checkOwner Nothing

getDocumentWith :: (Maybe Text -> Maybe Text -> Flow ()) -> Maybe (Id DP.Person) -> ShortId DM.Merchant -> Context.City -> Maybe Lang.Language -> Text -> Maybe Common.DocumentType -> Maybe Common.EntityType -> Flow Common.GetDocumentResponse
getDocumentWith checkOwner mbRequestorId merchantShortId opCity mbLanguage entityId mbDocType mbEntityType = do
  merchant <- findMerchantByShortId merchantShortId
  case fromMaybe Common.ImageEntity mbEntityType of
    Common.ImageEntity -> do
      let imageId = Id entityId
      mbFound <- QImage.findById imageId
      -- Before the file is read, so nothing is fetched for a caller who may not see it.
      whenJust mbFound checkImageOwner
      image <- mbFound & fromMaybeM (InternalError "Image not found by image id")
      whenJust mbRequestorId $ \requestorId -> ensureDocumentReadable requestorId image.personId
      img <- getImage merchant.id imageId
      let docType = maybe image.imageType mapDocumentType mbDocType
      -- A version's own details come first: the row and the other sources only know the current version.
      mbVersionMetadata <- maybe (pure Nothing) QDVM.findByPrimaryKey image.documentVersionId
      mbVersionMeta <- maybe (pure Nothing) (SDocVersion.mkVersionMetadata (Just imageId.getId)) mbVersionMetadata
      mbMeta <- maybe (metadataByImageId docType image) (pure . Just) mbVersionMeta
      let mbFinalMeta = mbMeta <|> (VDocs.imageMetadataToDocumentMetadata docType (Just imageId.getId) =<< image.metadata)
      pure Common.GetDocumentResponse {imageBase64 = img, status = castVerificationStatus <$> image.verificationStatus, createdAt = Just image.createdAt, commonDocumentData = Nothing, rejectReason = Nothing, metadata = A.toJSON <$> mbFinalMeta}
    Common.DocumentEntity -> do
      docType <- mbDocType & fromMaybeM (InvalidRequest "docType is required for DocumentEntity")
      (mbImgId, mbCommonDocData, mbRejectReason, mbDocStatus, mbMeta, mbOwnerId, mbDocRcId) <- resolveDocumentDetails (mapDocumentType docType) entityId
      mbImage <- maybe (pure Nothing) QImage.findById mbImgId
      -- An RC names no driver, so its image's uploader stands for the owner.
      whenJust mbRequestorId $ \requestorId ->
        (mbOwnerId <|> (mbImage <&> (.personId))) & fromMaybeM AccessDenied >>= ensureDocumentReadable requestorId
      -- Before the file is read, so nothing is fetched for a caller who may not see it.
      -- The vehicle the document resolved to counts as well as the image's own, since an older image may name none.
      case (mbImage, mbImgId) of
        (Just image, _) -> checkOwner (Just image.personId.getId) (image.rcId <|> mbDocRcId)
        (Nothing, Just _) -> checkOwner Nothing Nothing
        (Nothing, Nothing) -> do
          mbCommonDoc <- QCommonDriverOnboardingDocuments.findById (Id entityId)
          checkOwner (((mbCommonDoc >>= (.driverId)) <|> mbOwnerId) <&> (.getId)) ((mbCommonDoc >>= (.rcId) <&> (.getId)) <|> mbDocRcId)
      mbImg <- maybe (pure Nothing) (getImage merchant.id) mbImgId
      let mbFinalMeta = mbMeta <|> (mbImage >>= \image -> VDocs.imageMetadataToDocumentMetadata (mapDocumentType docType) (Just image.id.getId) =<< image.metadata)
      -- the city is only needed to read a keyed reject reason's row
      rejectReason <- case mbRejectReason of
        Just reason | isJust (VDocs.documentRejectReasonByKey reason) -> do
          merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
          VDocs.translateRejectReason merchantOpCityId (fromMaybe Lang.ENGLISH mbLanguage) mbRejectReason
        _ -> pure (textAsReceived <$> mbRejectReason)
      pure Common.GetDocumentResponse {imageBase64 = mbImg, status = castVerificationStatus <$> mbDocStatus, createdAt = mbImage <&> (.createdAt), commonDocumentData = mbCommonDocData, rejectReason = rejectReason, metadata = A.toJSON <$> mbFinalMeta}
  where
    checkImageOwner :: DImage.Image -> Flow ()
    checkImageOwner image = checkOwner (Just image.personId.getId) image.rcId

    withRc :: (DRC.VehicleRegistrationCertificate -> Maybe a -> Flow (Maybe VDocs.DocumentMetadata)) -> Maybe a -> Id DRC.VehicleRegistrationCertificate -> Flow (Maybe VDocs.DocumentMetadata)
    withRc mk mbDoc rcId = QRC.findById rcId >>= maybe (pure Nothing) (\rc -> mk rc mbDoc)

    metadataByImageId :: DVC.DocumentType -> DImage.Image -> Flow (Maybe VDocs.DocumentMetadata)
    metadataByImageId docType image = do
      let imageId = image.id
      mbMeta <- case docType of
        DVC.DriverLicense -> SDocRead.findDriverLicenseByImageId imageId >>= SStatus.mkDLMetadata
        DVC.VehicleRegistrationCertificate -> QRC.findByImageId imageId >>= mapM VDocs.mkRCMetadata
        DVC.PanCard -> SDocRead.findDriverPanCardByImageId imageId >>= SStatus.mkPanMetadata
        DVC.GSTCertificate -> SDocRead.findDriverGstinByImageId imageId >>= SStatus.mkGSTMetadata
        DVC.UDYAMCertificate -> SDocRead.findDriverUdyamByImageId imageId >>= maybe (pure Nothing) (\u -> SStatus.mkUDYAMMetadata u.driverId (Just u))
        DVC.AadhaarCard -> SDocRead.findDriverAadhaarCardByImageId imageId >>= SStatus.mkAadhaarMetadata
        DVC.VehiclePUC -> SDocRead.findVehiclePUCByImageId imageId >>= maybe (pure Nothing) (\d -> withRc VDocs.mkVehiclePUCMetadata (Just d) d.rcId)
        DVC.VehiclePermit -> SDocRead.findVehiclePermitByImageId imageId >>= maybe (pure Nothing) (\d -> withRc VDocs.mkVehiclePermitMetadata (Just d) d.rcId)
        DVC.VehicleInsurance -> SDocRead.findVehicleInsuranceByImageId imageId >>= maybe (pure Nothing) (\d -> withRc VDocs.mkVehicleInsuranceMetadata (Just d) d.rcId)
        DVC.VehicleFitnessCertificate -> SDocRead.findVehicleFitnessCertificateByImageId imageId >>= maybe (pure Nothing) (\d -> withRc VDocs.mkVehicleFitnessMetadata (Just d) d.rcId)
        DVC.VehicleNOC -> SDocRead.findVehicleNOCByImageId imageId >>= maybe (pure Nothing) (\d -> withRc VDocs.mkVehicleNOCMetadata (Just d) d.rcId)
        _ -> pure Nothing
      case mbMeta of
        Just meta -> pure (Just meta)
        Nothing -> do
          mbIdfy <- IDQuery.findLatestPendingByDocTypeAndImage image.personId docType imageId
          mbHV <- HVQuery.findLatestPendingByDocTypeAndImage image.personId docType imageId
          maybe (pure Nothing) VDocs.mkInProgressMetadata (VDocs.getLatestVerificationRecord mbIdfy mbHV)

    castVerificationStatus :: VerificationStatus -> Common.VerificationStatus
    castVerificationStatus = \case
      PENDING -> Common.PENDING
      VALID -> Common.VALID
      INVALID -> Common.INVALID
      MANUAL_VERIFICATION_REQUIRED -> Common.MANUAL_VERIFICATION_REQUIRED
      UNAUTHORIZED -> Common.UNAUTHORIZED
      PULL_REQUIRED -> Common.PENDING

    resolveDocumentDetails :: DVC.DocumentType -> Text -> Flow (Maybe (Id DImage.Image), Maybe Text, Maybe Text, Maybe VerificationStatus, Maybe VDocs.DocumentMetadata, Maybe (Id DP.Person), Maybe Text)
    resolveDocumentDetails docType docId = do
      mbCd <- QCommonDriverOnboardingDocuments.findById (Id docId)
      case mbCd of
        Just cd -> pure (cd.documentImageId, Just $ DCommonDocData.renderCommonDocumentData cd.documentData, cd.rejectReason, Just cd.verificationStatus, Nothing, cd.driverId, cd.rcId <&> (.getId))
        Nothing -> resolveImageIdFromDomainDoc docType docId

    resolveImageIdFromDomainDoc :: DVC.DocumentType -> Text -> Flow (Maybe (Id DImage.Image), Maybe Text, Maybe Text, Maybe VerificationStatus, Maybe VDocs.DocumentMetadata, Maybe (Id DP.Person), Maybe Text)
    resolveImageIdFromDomainDoc docType docId = case docType of
      DVC.DriverLicense -> do
        mb <- SDocRead.findDriverLicenseById docId
        mbMeta <- SStatus.mkDLMetadata mb
        pure (mb <&> (.documentImageId1), Nothing, mb >>= \d -> VDocs.storedRejectReason d.rejectReasonKey d.rejectReason, mb <&> (.verificationStatus), mbMeta, mb <&> (.driverId), Nothing)
      DVC.VehicleRegistrationCertificate -> do
        mb <- QRC.findById (Id docId)
        mbMeta <- forM mb VDocs.mkRCMetadata
        pure (mb <&> (.documentImageId), Nothing, mb >>= \d -> VDocs.storedRejectReason d.rejectReasonKey d.rejectReason, mb <&> (.verificationStatus), mbMeta, Nothing, mb <&> (.id.getId))
      DVC.PanCard -> do
        mb <- SDocRead.findDriverPanCardById docId
        mbMeta <- SStatus.mkPanMetadata mb
        pure (mb <&> (.documentImageId1), Nothing, mb >>= (.rejectReason), mb <&> (.verificationStatus), mbMeta, mb <&> (.driverId), Nothing)
      DVC.GSTCertificate -> do
        mb <- SDocRead.findDriverGstinById docId
        mbMeta <- SStatus.mkGSTMetadata mb
        pure (mb <&> (.documentImageId1), Nothing, mb >>= (.rejectReason), mb <&> (.verificationStatus), mbMeta, mb <&> (.driverId), Nothing)
      DVC.VehiclePUC -> do
        mb <- QVPUC.findByPrimaryKey (Id docId)
        mbMeta <- maybe (pure Nothing) (\d -> withRc VDocs.mkVehiclePUCMetadata (Just d) d.rcId) mb
        pure (mb <&> (.documentImageId), Nothing, Nothing, mb <&> (.verificationStatus), mbMeta, mb <&> (.driverId), mb <&> (.rcId.getId))
      DVC.VehiclePermit -> do
        mb <- QVPermit.findByPrimaryKey (Id docId)
        mbMeta <- maybe (pure Nothing) (\d -> withRc VDocs.mkVehiclePermitMetadata (Just d) d.rcId) mb
        pure (mb <&> (.documentImageId), Nothing, Nothing, mb <&> (.verificationStatus), mbMeta, mb <&> (.driverId), mb <&> (.rcId.getId))
      DVC.VehicleInsurance -> do
        mb <- QVI.findByPrimaryKey (Id docId)
        mbMeta <- maybe (pure Nothing) (\d -> withRc VDocs.mkVehicleInsuranceMetadata (Just d) d.rcId) mb
        pure (mb <&> (.documentImageId), Nothing, mb >>= \d -> VDocs.storedRejectReason d.rejectReasonKey d.rejectReason, mb <&> (.verificationStatus), mbMeta, mb <&> (.driverId), mb <&> (.rcId.getId))
      DVC.VehicleFitnessCertificate -> do
        mb <- QFC.findByPrimaryKey (Id docId)
        mbMeta <- maybe (pure Nothing) (\d -> withRc VDocs.mkVehicleFitnessMetadata (Just d) d.rcId) mb
        pure (mb <&> (.documentImageId), Nothing, Nothing, mb <&> (.verificationStatus), mbMeta, mb <&> (.driverId), mb <&> (.rcId.getId))
      DVC.VehicleNOC -> do
        mb <- QVNOC.findByPrimaryKey (Id docId)
        mbMeta <- maybe (pure Nothing) (\d -> withRc VDocs.mkVehicleNOCMetadata (Just d) d.rcId) mb
        pure (mb <&> (.documentImageId), Nothing, Nothing, mb <&> (.verificationStatus), mbMeta, mb <&> (.driverId), mb <&> (.rcId.getId))
      DVC.UDYAMCertificate -> do
        mb <- SDocRead.findDriverUdyamById docId
        mbMeta <- maybe (pure Nothing) (\udyam -> SStatus.mkUDYAMMetadata udyam.driverId (Just udyam)) mb
        pure (mb <&> (.documentImageId), Nothing, mb >>= (.rejectReason), mb <&> (.verificationStatus), mbMeta, mb <&> (.driverId), Nothing)
      DVC.AadhaarCard -> do
        mbCommonAadhaar <- QCommonDriverOnboardingDocuments.findById (Id docId)
        mbAadhaar <- maybe (QAadhaarCard.findByPrimaryKey (Id docId)) (pure . Just) (mbCommonAadhaar >>= SDocRead.commonToAadhaarCard)
        mbMeta <- SStatus.mkAadhaarMetadata mbAadhaar
        pure (mbAadhaar >>= \aa -> aa.aadhaarFrontImageId <|> aa.aadhaarBackImageId, Nothing, mbAadhaar >>= (.rejectReason), mbAadhaar <&> (.verificationStatus), mbMeta, mbAadhaar <&> (.driverId), Nothing)
      _ -> do
        mbCd <- QCommonDriverOnboardingDocuments.findById (Id docId)
        pure (mbCd >>= (.documentImageId), mbCd <&> DCommonDocData.renderCommonDocumentData . (.documentData), mbCd >>= (.rejectReason), mbCd <&> (.verificationStatus), Nothing, mbCd >>= (.driverId), mbCd >>= (.rcId) <&> (.getId))

-- | Fleet owners and operators reach the documents of drivers and fleets linked to them; anyone else (a driver) only their own.
ensureDocumentReadable :: Id DP.Person -> Id DP.Person -> Flow ()
ensureDocumentReadable requestorId ownerId =
  unless (requestorId == ownerId) $ do
    requestor <- QPerson.findById requestorId >>= fromMaybeM (PersonNotFound requestorId.getId)
    owner <- QPerson.findById ownerId >>= fromMaybeM (PersonNotFound ownerId.getId)
    allowed <-
      if requestor.role `elem` [DP.FLEET_OWNER, DP.FLEET_BUSINESS, DP.OPERATOR]
        then DFOA.isAssociationBetweenTwoPerson requestor owner
        else pure False
    unless allowed $ throwError AccessDenied

mapDocumentType :: Common.DocumentType -> DVC.DocumentType
mapDocumentType Common.DriverLicense = DVC.DriverLicense
mapDocumentType Common.BankAccount = DVC.BankingDetails
mapDocumentType Common.VehicleRegistrationCertificate = DVC.VehicleRegistrationCertificate
mapDocumentType Common.VehiclePUCImage = DVC.VehiclePUC
mapDocumentType Common.VehiclePermitImage = DVC.VehiclePermit
mapDocumentType Common.VehicleInsuranceImage = DVC.VehicleInsurance
mapDocumentType Common.VehicleFitnessCertificateImage = DVC.VehicleFitnessCertificate
mapDocumentType Common.VehicleInspectionImage = DVC.VehicleInspectionForm
mapDocumentType Common.DriverInspectionFormImage = DVC.DriverInspectionForm
mapDocumentType Common.TrainingFormImage = DVC.TrainingForm
mapDocumentType Common.ProfilePhotoImage = DVC.ProfilePhoto
mapDocumentType Common.PanCard = DVC.PanCard
mapDocumentType Common.Permissions = DVC.Permissions
mapDocumentType Common.SubscriptionPlan = DVC.SubscriptionPlan
mapDocumentType Common.ProfileDetails = DVC.ProfileDetails
mapDocumentType Common.AadhaarCard = DVC.AadhaarCard
mapDocumentType Common.SocialSecurityNumber = DVC.SocialSecurityNumber
mapDocumentType Common.GSTCertificate = DVC.GSTCertificate
mapDocumentType Common.BackgroundVerification = DVC.BackgroundVerification
mapDocumentType Common.UploadProfileImage = DVC.UploadProfile
mapDocumentType Common.VehicleNOC = DVC.VehicleNOC
mapDocumentType Common.DriverVehicleNOC = DVC.DriverVehicleNOC
mapDocumentType Common.BusinessLicense = DVC.BusinessLicense
mapDocumentType Common.VehicleFront = DVC.VehicleFront
mapDocumentType Common.VehicleBack = DVC.VehicleBack
mapDocumentType Common.VehicleFrontInterior = DVC.VehicleFrontInterior
mapDocumentType Common.VehicleBackInterior = DVC.VehicleBackInterior
mapDocumentType Common.VehicleLeft = DVC.VehicleLeft
mapDocumentType Common.VehicleRight = DVC.VehicleRight
mapDocumentType Common.Odometer = DVC.Odometer
mapDocumentType Common.InspectionHub = DVC.InspectionHub
mapDocumentType Common.DriverInspectionHub = DVC.DriverInspectionHub
-- Netherlands Document Types
mapDocumentType Common.KIWADriverCard = DVC.KIWADriverCard
mapDocumentType Common.KIWATaxiPermit = DVC.KIWATaxiPermit
mapDocumentType Common.KvKChamberOfCommerceRegistration = DVC.KvKChamberOfCommerceRegistration
mapDocumentType Common.TAXDetails = DVC.TAXDetails
mapDocumentType Common.BankingDetails = DVC.BankingDetails
mapDocumentType Common.VehicleDetails = DVC.VehicleDetails
mapDocumentType Common.SchipolAirportAgreement = DVC.SchipolAirportAgreement
mapDocumentType Common.SchipolSmartcardProof = DVC.SchipolSmartcardProof
mapDocumentType Common.TXQualityMark = DVC.TXQualityMark
-- Finland Document Types
mapDocumentType Common.TaxiDriverPermit = DVC.TaxiDriverPermit
mapDocumentType Common.TaxiTransportLicense = DVC.TaxiTransportLicense
mapDocumentType Common.FinnishIDResidencePermit = DVC.FinnishIDResidencePermit
mapDocumentType Common.BusinessRegistrationExtract = DVC.BusinessRegistrationExtract
mapDocumentType Common.PersonalId = DVC.PersonalId
mapDocumentType Common.LocalResidenceProof = DVC.LocalResidenceProof
mapDocumentType Common.PoliceVerificationCertificate = DVC.PoliceVerificationCertificate
mapDocumentType Common.DrivingSchoolCertificate = DVC.DrivingSchoolCertificate
-- India Certificate Document Types
mapDocumentType Common.LDCCertificate = DVC.LDCCertificate
mapDocumentType Common.TDSCertificate = DVC.TDSCertificate
mapDocumentType Common.TANCertificate = DVC.TANCertificate
mapDocumentType Common.UDYAMCertificate = DVC.UDYAMCertificate
mapDocumentType Common.PanAadhaarLink = DVC.PanAadhaarLinkage
mapDocumentType Common.VoterIdCard = DVC.VoterIdCard
mapDocumentType Common.OperatorPartnerCode = DVC.OperatorPartnerCode
mapDocumentType Common.MedicalCertificate = DVC.MedicalCertificate
mapDocumentType Common.Rating = DVC.Rating
mapDocumentType Common.BotApproval = DVC.BotApproval
mapDocumentType Common.NomineeDetails = DVC.NomineeDetails
mapDocumentType Common.FleetRegistration = DVC.FleetRegistration
mapDocumentType Common.NationalID = DVC.NationalID
mapDocumentType Common.WorkingHoursMeter = DVC.WorkingHoursMeter
mapDocumentType Common.IndividualLegalEntityId = DVC.IndividualLegalEntityId
mapDocumentType Common.IndividualTAXDetails = DVC.IndividualTAXDetails
mapDocumentType Common.IndividualCompanyDetails = DVC.IndividualCompanyDetails
mapDocumentType Common.LegalEntityLegalEntityId = DVC.LegalEntityLegalEntityId
mapDocumentType Common.LegalEntityTAXDetails = DVC.LegalEntityTAXDetails
mapDocumentType Common.LegalEntityCompanyDetails = DVC.LegalEntityCompanyDetails
mapDocumentType Common.TermsAndConditions = DVC.TermsAndConditions
mapDocumentType Common.LedgerAdjustmentProof = DVC.LedgerAdjustmentProof
mapDocumentType Common.BusinessAgreement = DVC.BusinessAgreement
mapDocumentType Common.RoadTax = DVC.RoadTax
mapDocumentType Common.SpeedLimiter = DVC.SpeedLimiter
mapDocumentType Common.ChallanStatus = DVC.ChallanStatus
mapDocumentType Common.ApplicantAadhaar = DVC.ApplicantAadhaar
mapDocumentType Common.DriverAadhaar = DVC.DriverAadhaar

postDriverRegistrationDocumentUpload :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.UploadDocumentReq -> Flow Common.UploadDocumentResp
postDriverRegistrationDocumentUpload merchantShortId opCity driverId_ req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let docType = mapDocumentType req.imageType
  directDocConfigs <-
    DocConfigs.findDocConfigs
      DocConfigs.DocConfigContext
        { merchantOperatingCityId = merchantOpCityId,
          requestorId = cast driverId_,
          docsRequired = DocConfigs.All,
          documentType = Just docType,
          vehicleCategory = Nothing
        }
  docConfigs <-
    if null directDocConfigs && docType `elem` VDocs.vehicleDocsByRcIdList
      then
        DocConfigs.findDocConfigs
          DocConfigs.DocConfigContext
            { merchantOperatingCityId = merchantOpCityId,
              requestorId = cast driverId_,
              docsRequired = DocConfigs.All,
              documentType = Just DVC.VehicleInspectionForm,
              vehicleCategory = Nothing
            }
      else pure directDocConfigs
  -- Nothing or empty list = no role restriction (all allowed); non-empty = only those roles can upload (enforced in validateImageHandler)
  let mbRolesAllowed = listToMaybe docConfigs >>= (.rolesAllowedToUploadDocument)
  let isRoleRestricted = case mbRolesAllowed of Nothing -> False; Just roles -> not (Kernel.Prelude.null roles)
  mbUploaderRole <-
    if isRoleRestricted
      then do
        -- When requestorId is present, get their role for validation; when absent, skip and use Nothing
        case req.requestorId of
          Nothing -> return Nothing
          Just requestorId -> do
            mbRequestor <- QPerson.findById (Id requestorId)
            return (DP.role <$> mbRequestor)
      else do
        -- When requestorId is present and requestor exists at BPP, validate association; when absent or not at BPP (e.g. Admin), allow. Single query for both.
        whenJust req.requestorId $ \requestorId -> do
          entities <- QPerson.findAllByPersonIdsAndMerchantOpsCityId [Id requestorId, cast driverId_] merchantOpCityId
          entity <- find (\e -> e.id == cast driverId_) entities & fromMaybeM (PersonDoesNotExist driverId_.getId)
          whenJust (find (\e -> e.id == Id requestorId) entities) $ \requestor -> do
            isValid <- DDriver.isAssociationBetweenTwoPerson requestor entity
            unless isValid $ throwError (InvalidRequest "Driver is not associated with the entity")
        return Nothing
  res <-
    validateImage
      True
      mbUploaderRole
      (Just docConfigs)
      (cast driverId_, cast merchant.id, merchantOpCityId)
      ImageValidateRequest
        { image = req.imageBase64,
          imageType = mapDocumentType req.imageType,
          rcNumber = req.rcNumber,
          validationStatus = Nothing,
          workflowTransactionId = Nothing,
          vehicleCategory = Nothing,
          sdkFailureReason = Nothing,
          fileExtension = req.fileExtension
        }
  let shouldRefreshVehicleDocsStatus = Kernel.Prelude.any ((== Just DVC.Vehicle) . (.documentCategory)) docConfigs
  let uploadedImageId = cast res.imageId :: Id DImage.Image
  when shouldRefreshVehicleDocsStatus $ do
    mbRcId <- resolveRcIdFromDocument docType uploadedImageId
    whenJust mbRcId $ \rcId ->
      void $
        withTryCatch
          "refreshVehicleDocsVerificationStatusForRC:postDriverRegistrationDocumentUpload"
          (void $ SStatus.runRefreshOnboardingFlagsVehicle Nothing rcId)
  pure $ Common.UploadDocumentResp {imageId = cast res.imageId}

postDriverRegistrationDocumentsCommon ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Common.CommonDocumentCreateReq ->
  Flow Common.CommonDocumentCreateRes
postDriverRegistrationDocumentsCommon merchantShortId opCity driverId req
  | docType `elem` DCommonDocData.verifiedFormatDocumentTypes = do
    merchant <- findMerchantByShortId merchantShortId
    merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
    storage <- registerStorageOf merchantOpCityId driverPersonId req
    unless (storage == SDO.CommonDocumentStorage) $
      throwError $ InvalidRequest $ "Document type " <> show req.documentType <> " cannot be registered as a common document."
    void $ postDriverRegistrationDocumentRegister merchantShortId opCity driverId Nothing Common.DocumentRegisterReq {metadata = Common.CommonData req}
    savedDocuments <- QCommonDriverOnboardingDocuments.findByDriverIdAndDocumentType (Just driverPersonId) docType
    let savedWithImage = find (\document -> isJust req.imageId && document.documentImageId == (cast <$> req.imageId)) savedDocuments
        latestSaved = listToMaybe (sortOn (Down . (.updatedAt)) savedDocuments)
    document <- (savedWithImage <|> latestSaved) & fromMaybeM (InvalidRequest $ show req.documentType <> " was not saved as a common document")
    pure $ Common.CommonDocumentCreateRes {result = "Success", documentId = cast document.id}
  | otherwise = do
    res <- createCommonDocument merchantShortId opCity driverId req
    refreshOnboardingFlags (cast driverId)
    pure res
  where
    docType = mapDocumentType req.documentType
    driverPersonId = cast @Common.Driver @DP.Person driverId

registerStorageOf :: Id DMOC.MerchantOperatingCity -> Id DP.Person -> Common.CommonDocumentCreateReq -> Flow SDO.DocumentStorage
registerStorageOf merchantOpCityId personId commonReq = do
  (configStorage, _) <- commonDocumentConfig merchantOpCityId personId commonReq.documentType commonReq.vehicleCategory
  if mapDocumentType commonReq.documentType == DVC.GSTCertificate
    then do
      person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
      snd <$> DGV.gstDocumentStorage merchantOpCityId person
    else pure configStorage

commonDocumentConfig ::
  Id DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  Common.DocumentType ->
  Maybe DVCat.VehicleCategory ->
  Flow (SDO.DocumentStorage, Maybe DVC.DocumentVerificationConfig)
commonDocumentConfig merchantOpCityId personId documentType vehicleCategory = do
  void $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mbDocConfig <-
    listToMaybe
      <$> DocConfigs.findDocConfigs
        DocConfigs.DocConfigContext
          { merchantOperatingCityId = merchantOpCityId,
            requestorId = personId,
            docsRequired = DocConfigs.All,
            documentType = Just (mapDocumentType documentType),
            vehicleCategory = Just (fromMaybe DVCat.CAR vehicleCategory)
          }
  let storage = SDO.documentStorage (maybeToList mbDocConfig) (mapDocumentType documentType)
  pure (storage, mbDocConfig)

createCommonDocument ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Common.CommonDocumentCreateReq ->
  Flow Common.CommonDocumentCreateRes
createCommonDocument merchantShortId opCity driverId Common.CommonDocumentCreateReq {..} = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let driverPersonId = cast @Common.Driver @DP.Person driverId
  (storage, mbDocConfig) <- commonDocumentConfig merchantOpCityId driverPersonId documentType vehicleCategory
  unless (storage == SDO.CommonDocumentStorage) $
    throwError $ InvalidRequest $ "Document type " <> show documentType <> " cannot be registered as a common document."
  whenJust imageId $ \imgId -> do
    void $ QImage.findById (cast imgId) >>= fromMaybeM (InvalidRequest "Image not found")
  when (mapDocumentType documentType `elem` [DVC.PanCard, DVC.GSTCertificate] && isNothing imageId) $
    throwError $ InvalidRequest $ show documentType <> " needs its uploaded image"
  when (mapDocumentType documentType `elem` DCommonDocData.verifiedFormatDocumentTypes) $
    either (throwError . InvalidRequest) (const (pure ())) (DCommonDocData.parseCommonDocumentDataByType (mapDocumentType documentType) documentData)

  let isVehicleDoc = ((.documentCategory) =<< mbDocConfig) == Just DVC.Vehicle
  mbVehicleRcId <- forM registrationNo $ \rcNo -> do
    rc <- QRC.findLastVehicleRCWrapper rcNo >>= fromMaybeM (InvalidRequest $ "RC not found for registrationNo: " <> rcNo)
    pure rc.id
  when (isVehicleDoc && isNothing mbVehicleRcId) $
    throwError $ InvalidRequest $ "registrationNo is required for vehicle document type " <> show documentType

  -- Validate TDSCertificate document data (same as UI /driver/register/commonDocument)
  when (documentType == Common.TDSCertificate) $ do
    tdsData <- parseTDSCertificateData documentData
    validationErrors <- validateTDSCertificate tdsData
    unless (Kernel.Prelude.null validationErrors) $ do
      let errorJson = TE.decodeUtf8 $ BSL.toStrict $ A.encode validationErrors
      throwError $ InvalidRequest $ "TDS Certificate validation failed: " <> errorJson

    -- Check for duplicate invoiceIds within the new list itself
    let newInvoiceIds = map (.invoiceId) tdsData.tdsCertificates
        uniqueNewInvoiceIds = nub newInvoiceIds
        intraDuplicateIds = newInvoiceIds \\ uniqueNewInvoiceIds
    unless (Kernel.Prelude.null intraDuplicateIds) $
      throwError $ InvalidRequest $ "Duplicate TDS invoiceIds in the same request: " <> T.intercalate ", " (nub intraDuplicateIds)

  SUniqueFields.claimUniqueFieldValues True merchant.id merchantOpCityId (Just driverPersonId) mbVehicleRcId (mapDocumentType documentType) documentData
    >>= SUniqueFields.throwIfUniqueFieldConflicts (mapDocumentType documentType)

  let createDocumentEntry = do
        documentId <- generateGUID
        now <- getCurrentTime
        let typedDocumentData = DCommonDocData.parseCommonDocumentDataSafe (mapDocumentType documentType) documentData
        let documentEntry =
              DCommonDoc.CommonDriverOnboardingDocuments
                { id = documentId,
                  documentImageId = cast <$> imageId,
                  documentImageId2 = Nothing,
                  documentType = mapDocumentType documentType,
                  driverId = Just driverPersonId,
                  rcId = mbVehicleRcId,
                  entityId = Nothing,
                  documentData = typedDocumentData,
                  rejectReason = Nothing,
                  verificationStatus = Documents.MANUAL_VERIFICATION_REQUIRED,
                  merchantOperatingCityId = merchantOpCityId,
                  merchantId = merchant.id,
                  createdAt = now,
                  updatedAt = now
                }
        savedId <- QCommonDriverOnboardingDocumentsExtra.createOrReplaceUnreviewed documentEntry
        pure $ Common.CommonDocumentCreateRes {result = "Success", documentId = cast savedId}

  res <-
    if documentType == Common.TDSCertificate
      then do
        -- Redis lock to prevent TOCTOU race on duplicate invoice check + create
        let lockKey = "tds-dedup-lock:" <> driverPersonId.getId
        Redis.withWaitAndLockRedis lockKey 10 50000 $ do
          -- Check for duplicate invoiceIds across existing TDS documents for this driver
          tdsData' <- parseTDSCertificateData documentData
          let newInvoiceIds' = map (.invoiceId) tdsData'.tdsCertificates
          existingDocs <- QCommonDriverOnboardingDocuments.findByDriverIdAndDocumentType (Just driverPersonId) DVC.TDSCertificate
          let activeDocs = filter (\d -> d.verificationStatus /= Documents.INVALID) existingDocs
          let existingInvoiceIds = Kernel.Prelude.concatMap (extractInvoiceIds . (.documentData)) activeDocs
              duplicateIds = filter (`elem` existingInvoiceIds) newInvoiceIds'
          unless (Kernel.Prelude.null duplicateIds) $
            throwError $ InvalidRequest $ "Duplicate TDS invoiceIds already submitted: " <> T.intercalate ", " duplicateIds
          createDocumentEntry
      else createDocumentEntry
  pure res

postDriverRegistrationUnlinkDocument :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.DocumentType -> Maybe Text -> Flow Common.UnlinkDocumentResp
postDriverRegistrationUnlinkDocument merchantShortId opCity personId documentType mbRequestorId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  person <- case mbRequestorId of
    Just requestorId -> do
      -- Single query for both person and requestor; if requestor not present at BPP (e.g. Admin), allow
      entities <- QPerson.findAllByPersonIdsAndMerchantOpsCityId [Id requestorId, cast personId] merchantOpCityId
      entity <- find (\e -> e.id == cast personId) entities & fromMaybeM (PersonDoesNotExist personId.getId)
      whenJust (find (\e -> e.id == Id requestorId) entities) $ \requestor -> do
        isValid <- DDriver.isAssociationBetweenTwoPerson requestor entity
        unless isValid $ throwError (InvalidRequest "Driver is not associated with the entity")
      pure entity
    Nothing -> runInReplica $ QPerson.findById (cast personId) >>= fromMaybeM (PersonDoesNotExist personId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let guardTarget =
        if DCommon.checkFleetOwnerRole person.role
          then SGuard.TargetFleetOwner person.id
          else SGuard.TargetDriver person.id
  res <- SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.UnlinkDocument guardTarget $ do
    SDO.unlinkDriverDocument merchantOpCityId (mapDocumentType documentType) person
  return
    Common.UnlinkDocumentResp
      { mandatoryDocumentRemoved = res
      }

-- DEPRECATED: Use postDriverRegistrationDocumentRegister with DLData metadata instead.
postDriverRegistrationRegisterDl :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.RegisterDLReq -> Flow APISuccess
postDriverRegistrationRegisterDl merchantShortId opCity driverId_ Common.RegisterDLReq {..} = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let verifyBy = case accessType of
        Just accessTypeValue -> case accessTypeValue of
          Common.DASHBOARD_ADMIN -> DPan.DASHBOARD_ADMIN
          Common.DASHBOARD_USER -> DPan.DASHBOARD_USER
          _ -> DPan.DASHBOARD
        Nothing -> DPan.DASHBOARD
  verifyDL
    verifyBy
    False
    (Just merchant)
    (cast driverId_, cast merchant.id, merchantOpCityId)
    DriverDLReq
      { imageId1 = cast imageId1,
        imageId2 = fmap cast imageId2,
        vehicleCategory = vehicleCategory,
        nameOnCardFromSdk = Nothing,
        requestId = Nothing,
        sdkTransactionId = Nothing,
        nameOnCard = Nothing,
        isDLImageValidated = Nothing,
        ..
      }

convertValidationStatus :: Common.ValidationStatus -> API.Types.UI.DriverOnboardingV2.ValidationStatus
convertValidationStatus = \case
  Common.APPROVED -> API.Types.UI.DriverOnboardingV2.APPROVED
  Common.DECLINED -> API.Types.UI.DriverOnboardingV2.DECLINED
  Common.AUTO_APPROVED -> API.Types.UI.DriverOnboardingV2.AUTO_APPROVED
  Common.AUTO_DECLINED -> API.Types.UI.DriverOnboardingV2.AUTO_DECLINED
  Common.NEEDS_REVIEW -> API.Types.UI.DriverOnboardingV2.NEEDS_REVIEW

mkRCApproveDetails :: Id Common.Image -> Text -> Maybe DriverVehicleDetails -> Common.RCApproveDetails
mkRCApproveDetails imageId vehicleNumberPlate mbVehicleDetails =
  Common.RCApproveDetails
    { documentImageId = imageId,
      vehicleNumberPlate = Just vehicleNumberPlate,
      vehicleManufacturer = (.vehicleManufacturer) <$> mbVehicleDetails,
      vehicleModel = (.vehicleModel) <$> mbVehicleDetails,
      vehicleColor = (.vehicleColour) <$> mbVehicleDetails,
      vehicleVariant = Nothing,
      vehicleModelYear = (.vehicleModelYear) =<< mbVehicleDetails,
      vehicleDoors = (.vehicleDoors) =<< mbVehicleDetails,
      vehicleSeatBelts = (.vehicleSeatBelts) =<< mbVehicleDetails,
      fitnessExpiry = Nothing,
      permitExpiry = Nothing
    }

castVehicleDetails :: Common.DriverVehicleDetails -> DriverVehicleDetails
castVehicleDetails Common.DriverVehicleDetails {..} =
  DriverVehicleDetails
    { vehicleManufacturer = vehicleManufacturer,
      vehicleModel = vehicleModel,
      vehicleColour = vehicleColour,
      vehicleDoors = vehicleDoors,
      vehicleSeatBelts = vehicleSeatBelts,
      vehicleModelYear = vehicleModelYear
    }

-- DEPRECATED: Use postDriverRegistrationDocumentRegister with RCData metadata instead.
postDriverRegistrationRegisterRc :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.RegisterRCReq -> Flow APISuccess
postDriverRegistrationRegisterRc merchantShortId opCity driverId_ req@Common.RegisterRCReq {..} = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  isFleetOwner <- QFOI.findByPrimaryKey (cast driverId_)
  let (vehicleDetailsToPass, vehicleClassToPass) =
        if transporterConfig.allowDashboardToPassVehicleDetails == Just True
          then (castVehicleDetails <$> req.vehicleDetails, req.vehicleClass)
          else (Nothing, Nothing)
  verifyRC
    True
    False
    (Just merchant)
    (cast driverId_, cast merchant.id, merchantOpCityId)
    ( DriverRCReq
        { imageId = cast imageId,
          imageId2 = cast <$> imageId2,
          udinNumber = udinNumber,
          vehicleCategory = req.vehicleCategory,
          vehicleClass = vehicleClassToPass,
          vehicleDetails = vehicleDetailsToPass,
          isRCImageValidated = Nothing,
          engineNumber = req.engineNumber,
          chassisNumber = req.chassisNumber,
          previousRcNumber = Nothing,
          ..
        }
    )
    False
    (bool Nothing (Just (cast driverId_)) (isJust isFleetOwner))

postDriverRegistrationDocumentRegister :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Maybe Bool -> Common.DocumentRegisterReq -> Flow APISuccess
postDriverRegistrationDocumentRegister = postDriverRegistrationDocumentRegisterWithVerifiedBy DPan.DASHBOARD

postDriverRegistrationDocumentRegisterWithVerifiedBy :: DPan.VerifiedBy -> ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Maybe Bool -> Common.DocumentRegisterReq -> Flow APISuccess
postDriverRegistrationDocumentRegisterWithVerifiedBy defaultVerifyBy merchantShortId opCity driverId_ mbAutoApprove Common.DocumentRegisterReq {..} = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let autoApprove = mbAutoApprove == Just True && transporterConfig.autoApproveOnAdminUpload == Just True
  mbApproveDetails <- registerDocument merchant merchantOpCityId autoApprove
  case (autoApprove, mbApproveDetails) of
    (True, Just approveDetails) -> void $ postDriverRegistrationDocumentsUpdate merchantShortId opCity (Common.Approve approveDetails)
    _ -> refreshOnboardingFlags (cast driverId_)
  pure Success
  where
    registerDocument merchant merchantOpCityId autoApprove = registerMetadata merchant merchantOpCityId autoApprove metadata

    registerMetadata merchant merchantOpCityId autoApprove registerMetadataReq =
      case registerMetadataReq of
        Common.DLData dlReq -> do
          void $ registerDL merchant merchantOpCityId autoApprove dlReq
          pure . Just . Common.DL $
            Common.DLApproveDetails
              { documentImageId = dlReq.imageId1,
                driverLicenseNumber = Just dlReq.driverLicenseNumber,
                driverDateOfBirth = Just dlReq.driverDateOfBirth,
                dateOfExpiry = dlReq.dateOfExpiry
              }
        Common.RCData rcReq -> do
          void $ registerRC merchant merchantOpCityId autoApprove rcReq
          pure . Just . Common.RC $ mkRCApproveDetails rcReq.imageId rcReq.vehicleRegistrationCertNumber (castVehicleDetails <$> rcReq.vehicleDetails)
        Common.AadhaarData aadhaarReq -> void (registerAadhaar merchant merchantOpCityId aadhaarReq) >> pure Nothing
        Common.PanData panReq -> void (registerPan merchant merchantOpCityId panReq) >> pure Nothing
        Common.GSTData gstReq -> void (registerGst merchant merchantOpCityId gstReq) >> pure Nothing
        Common.UDYAMData udyamReq -> void (registerUdyam merchantOpCityId udyamReq) >> pure Nothing
        Common.CommonData commonReq -> do
          let docType = mapDocumentType commonReq.documentType
          storage <- registerStorageOf merchantOpCityId (cast driverId_) commonReq
          case (ownVerificationMetadata opCity storage commonReq, storage) of
            (Just ownMetadata, _) -> do
              result <- either (throwError . InvalidRequest) (registerMetadata merchant merchantOpCityId autoApprove) ownMetadata
              when (storage == SDO.CommonDocumentStorage) $ keepRequestExtraFields commonReq
              pure result
            (_, SDO.CommonDocumentStorage)
              | docType == DVC.AadhaarCard,
                Just aadhaarNumber <- commonDocumentTextField "aadhaarNumber" commonReq -> do
                frontImageId <- commonReq.imageId & fromMaybeM (InvalidRequest "AadhaarCard needs its uploaded image")
                void $
                  AV.verifyAadhaar
                    defaultVerifyBy
                    (Just merchant)
                    (cast driverId_, merchant.id, merchantOpCityId)
                    AV.DriverAadhaarReq
                      { aadhaarNumber = Just aadhaarNumber,
                        aadhaarFrontImageId = frontImageId.getId,
                        aadhaarBackImageId = Nothing,
                        consent = True,
                        driverId = driverId_.getId,
                        aadhaarName = Nothing
                      }
                    Nothing
                keepRequestExtraFields commonReq
                pure Nothing
            (_, SDO.CommonDocumentStorage) -> do
              ownFormatReq <- ownFormatCommonDocumentReq (cast driverId_) commonReq
              res <- createCommonDocument merchantShortId opCity driverId_ ownFormatReq
              pure . Just . Common.CommonDocument $
                Common.CommonDocumentApproveDetails {documentId = res.documentId, updatedDocumentData = Nothing}
            (_, SDO.ImageOnlyStorage) -> do
              whenJust commonReq.imageId $ \imgId ->
                void $ QImage.findById (cast imgId) >>= fromMaybeM (InvalidRequest "Image not found")
              logInfo $ "document/register: " <> show docType <> " is image only in its config, keeping only the uploaded image"
              pure Nothing
            (_, SDO.TypedDocumentStorage) -> case typedRegisterMetadata (cast driverId_) commonReq of
              Right (Just typedMetadata) -> registerMetadata merchant merchantOpCityId autoApprove typedMetadata
              Right Nothing -> do
                whenJust commonReq.imageId $ \imgId ->
                  void $ QImage.findById (cast imgId) >>= fromMaybeM (InvalidRequest "Image not found")
                logInfo $ "document/register: " <> show docType <> " has no document table, keeping only the uploaded image"
                pure Nothing
              Left err -> throwError $ InvalidRequest err
        Common.VehiclePermitData req -> registerDocWithData merchant merchantOpCityId DVC.VehiclePermit (Just req.rcNumber) (\st -> upsertPermit st req) <&> bool Nothing (Just (Common.VehiclePermit req))
        Common.VehiclePUCData req -> registerDocWithData merchant merchantOpCityId DVC.VehiclePUC (Just req.rcNumber) (\st -> upsertPUC st req) <&> bool Nothing (Just (Common.VehiclePUC req))
        Common.VehicleFitnessData req -> registerDocWithData merchant merchantOpCityId DVC.VehicleFitnessCertificate (Just req.rcNumber) (\st -> upsertFitnessCertificate st req) <&> bool Nothing (Just (Common.VehicleFitnessCertificate req))
        Common.VehicleInsuranceData req -> registerDocWithData merchant merchantOpCityId DVC.VehicleInsurance (Just req.rcNumber) (\st -> upsertInsurance st (insuranceApproveDetails req)) <&> bool Nothing (Just (Common.VehicleInsurance (insuranceApproveDetails req)))
        Common.VehicleNOCData req -> registerDocWithData merchant merchantOpCityId DVC.VehicleNOC (Just req.rcNumber) (\st -> upsertNOC st req) <&> bool Nothing (Just (Common.NOC req))
        Common.GSTCertificateData req -> registerDocWithData merchant merchantOpCityId DVC.GSTCertificate Nothing (\st -> upsertGST st req) <&> bool Nothing (Just (Common.GSTApprove req))
        Common.BusinessLicenseData req -> registerDocWithData merchant merchantOpCityId DVC.BusinessLicense Nothing (\st -> upsertBusinessLicense st req) <&> bool Nothing (Just (Common.BusinessLicenseImg req))

    registerDL merchant merchantOpCityId autoApprove Common.RegisterDLReq {..} = do
      let verifyBy = case defaultVerifyBy of
            DPan.FRONTEND_SDK -> DPan.FRONTEND_SDK
            _ -> case accessType of
              Just accessTypeValue -> case accessTypeValue of
                Common.DASHBOARD_ADMIN -> DPan.DASHBOARD_ADMIN
                Common.DASHBOARD_USER -> DPan.DASHBOARD_USER
                _ -> DPan.DASHBOARD
              Nothing -> defaultVerifyBy
      verifyDL
        verifyBy
        autoApprove
        (Just merchant)
        (cast driverId_, cast merchant.id, merchantOpCityId)
        DriverDLReq
          { imageId1 = cast imageId1,
            imageId2 = fmap cast imageId2,
            vehicleCategory = vehicleCategory,
            nameOnCardFromSdk = Nothing,
            requestId = Nothing,
            sdkTransactionId = Nothing,
            nameOnCard = Nothing,
            isDLImageValidated = Nothing,
            ..
          }

    registerRC merchant merchantOpCityId autoApprove req@Common.RegisterRCReq {..} = do
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
      isFleetOwner <- QFOI.findByPrimaryKey (cast driverId_)
      let isDashboard = defaultVerifyBy /= DPan.FRONTEND_SDK
          -- The category is the user's pick, not a vehicle fact: it passes like on every other RC path.
          (vehicleDetailsToPass, vehicleClassToPass) =
            if transporterConfig.allowDashboardToPassVehicleDetails == Just True
              then (castVehicleDetails <$> req.vehicleDetails, req.vehicleClass)
              else (Nothing, Nothing)
      verifyRC
        isDashboard
        autoApprove
        (Just merchant)
        (cast driverId_, cast merchant.id, merchantOpCityId)
        ( DriverRCReq
            { imageId = cast imageId,
              imageId2 = cast <$> imageId2,
              udinNumber = udinNumber,
              vehicleCategory = req.vehicleCategory,
              vehicleClass = vehicleClassToPass,
              vehicleDetails = vehicleDetailsToPass,
              isRCImageValidated = Nothing,
              engineNumber = req.engineNumber,
              chassisNumber = req.chassisNumber,
              ..
            }
        )
        False
        (bool Nothing (Just (cast driverId_)) (isJust isFleetOwner))

    registerAadhaar merchant merchantOpCityId req =
      DOV.postDriverRegisterAadhaarCard
        (Just (cast driverId_), merchant.id, merchantOpCityId)
        (castAadhaarReq req)
      where
        castAadhaarReq Common.AadhaarCardReq {..} =
          API.Types.UI.DriverOnboardingV2.AadhaarCardReq
            { aadhaarBackImageId = cast <$> aadhaarBackImageId,
              aadhaarFrontImageId = cast <$> aadhaarFrontImageId,
              validationStatus = convertValidationStatus validationStatus,
              ..
            }

    registerPan merchant merchantOpCityId req =
      DOV.postDriverRegisterPancard
        (Just (cast driverId_), merchant.id, merchantOpCityId)
        (castPanReq req)
      where
        castPanReq Common.RegisterPanReq {..} =
          API.Types.UI.DriverOnboardingV2.DriverPanReq
            { imageId1 = cast imageId1,
              imageId2 = cast <$> imageId2,
              validationStatus = fmap convertValidationStatus validationStatus,
              docType = fmap convertPanType docType,
              verifiedBy = Just defaultVerifyBy,
              ..
            }
        convertPanType = \case
          Common.INDIVIDUAL -> DPan.INDIVIDUAL
          Common.BUSINESS -> DPan.BUSINESS

    registerGst merchant merchantOpCityId Common.RegisterGstReq {..} = do
      _ <-
        DGV.verifyGstin
          defaultVerifyBy
          (Just merchant)
          (cast driverId_, cast merchant.id, merchantOpCityId)
          DGV.DriverGstinReq
            { gstin = gstin,
              imageId = imageId.getId,
              driverId = driverId_.getId
            }
          Nothing
          (defaultVerifyBy /= DPan.FRONTEND_SDK)
      return Success

    registerUdyam merchantOpCityId Common.RegisterUdyamReq {..} = do
      _ <-
        UDYAM.verifyUdyam
          (cast driverId_, merchantOpCityId)
          UDYAM.DriverUdyamReq
            { uamNumber = uamNumber,
              imageId1 = cast imageId1
            }
      return Success

    registerDocWithData merchant merchantOpCityId docType mbRcNumber upsertDoc = do
      mbVehicleCategory <- maybe (pure Nothing) rcVehicleCategory mbRcNumber
      storage <- documentStorageFor merchantOpCityId (cast driverId_) docType mbVehicleCategory
      if storage == SDO.ImageOnlyStorage
        then do
          logInfo $ "document/register: " <> show docType <> " is image only in its config, keeping only the uploaded image"
          pure False
        else do
          docStatus <- docRegisterStatus merchantOpCityId docType mbVehicleCategory
          void $ upsertDoc docStatus merchant.id merchantOpCityId
          pure True

    rcVehicleCategory :: Text -> Flow (Maybe DVCat.VehicleCategory)
    rcVehicleCategory rcNumber = do
      mbRc <- QRC.findLastVehicleRCWrapper rcNumber
      pure $ castVehicleVariantToVehicleCategory <$> (mbRc >>= (.vehicleVariant))

    docRegisterStatus :: Id DMOC.MerchantOperatingCity -> DVC.DocumentType -> Maybe DVCat.VehicleCategory -> Flow VerificationStatus
    docRegisterStatus merchantOpCityId docType mbVehicleCategory = do
      mbDocConfig <-
        listToMaybe
          <$> DocConfigs.findDocConfigs
            DocConfigs.DocConfigContext
              { merchantOperatingCityId = merchantOpCityId,
                requestorId = cast driverId_,
                docsRequired = DocConfigs.All,
                documentType = Just docType,
                vehicleCategory = mbVehicleCategory
              }
      pure $
        if maybe False (.doStrictVerifcation) mbDocConfig
          then Documents.PENDING
          else Documents.MANUAL_VERIFICATION_REQUIRED

keepRequestExtraFields :: Common.CommonDocumentCreateReq -> Flow ()
keepRequestExtraFields req =
  whenJust req.imageId $ \imageId -> do
    mbDocument <- QCommonDriverOnboardingDocumentsExtra.findByAnyImageId (cast imageId)
    whenJust mbDocument $ \document -> do
      let withExtraFields = DCommonDocData.carryOverFields (DCommonDocData.rawCommonDocumentData req.documentData) document.documentData
      unless (withExtraFields == document.documentData) $
        QCommonDriverOnboardingDocuments.updateByPrimaryKey document {DCommonDoc.documentData = withExtraFields}

commonDocumentTextField :: Text -> Common.CommonDocumentCreateReq -> Maybe Text
commonDocumentTextField key req = case documentDataFields req of
  Right fields -> case DAKM.lookup (DAK.fromText key) fields of
    Just (A.String value) | not (T.null (T.strip value)) -> Just (T.strip value)
    _ -> Nothing
  Left _ -> Nothing

documentDataFields :: Common.CommonDocumentCreateReq -> Either Text A.Object
documentDataFields req =
  if T.null (T.strip req.documentData)
    then Right DAKM.empty
    else case A.eitherDecodeStrict (TE.encodeUtf8 req.documentData) of
      Right (A.Object obj) -> Right obj
      Right A.Null -> Right DAKM.empty
      Right _ -> Left $ show docType <> " details must be a JSON object"
      Left err -> Left $ show docType <> " details are not valid JSON: " <> T.pack err
  where
    docType = mapDocumentType req.documentType

ownVerificationMetadata :: Context.City -> SDO.DocumentStorage -> Common.CommonDocumentCreateReq -> Maybe (Either Text Common.DocumentRegisterMetadata)
ownVerificationMetadata opCity storage req = case documentDataFields req of
  Left _ -> Nothing
  Right fields -> ownMetadataFrom fields
  where
    ownMetadataFrom fields = case docType of
      DVC.UDYAMCertificate ->
        textField "udyamNumber" fields <&> \uamNumber -> do
          imageId1 <- uploadedImage
          Right $ Common.UDYAMData Common.RegisterUdyamReq {uamNumber = uamNumber, imageId1 = imageId1}
      DVC.GSTCertificate
        | storage == SDO.CommonDocumentStorage ->
          textField "gstNumber" fields <&> \gstin -> do
            imageId <- uploadedImage
            Right $ Common.GSTData Common.RegisterGstReq {gstin = gstin, imageId = imageId}
      DVC.PanCard
        | storage == SDO.CommonDocumentStorage ->
          textField "panNumber" fields <&> \panNumber -> do
            imageId1 <- uploadedImage
            Right $
              Common.PanData
                Common.RegisterPanReq
                  { panNumber = panNumber,
                    imageId1 = imageId1,
                    imageId2 = Nothing,
                    consent = True,
                    nameOnCard = textField "nameOnCard" fields,
                    dateOfBirth = Nothing,
                    consentTimestamp = Nothing,
                    validationStatus = Nothing,
                    transactionId = Nothing,
                    nameOnGovtDB = Nothing,
                    docType = Nothing
                  }
      DVC.DriverLicense | storage == SDO.CommonDocumentStorage -> do
        dlNumber <- textField "licenseNumber" fields
        dob <- timeField "driverDob" fields
        pure $ do
          imageId1 <- uploadedImage
          Right $
            Common.DLData
              Common.RegisterDLReq
                { driverLicenseNumber = dlNumber,
                  operatingCity = show opCity,
                  driverDateOfBirth = dob,
                  vehicleCategory = req.vehicleCategory,
                  imageId1 = imageId1,
                  imageId2 = Nothing,
                  dateOfIssue = Nothing,
                  dateOfExpiry = timeField "licenseExpiry" fields,
                  accessType = Nothing
                }
      _ -> Nothing
    uploadedImage = maybe (Left $ show docType <> " needs its uploaded image") Right req.imageId
    docType = mapDocumentType req.documentType
    textField key fields = case DAKM.lookup (DAK.fromText key) fields of
      Just (A.String value) | not (T.null (T.strip value)) -> Just (T.strip value)
      _ -> Nothing
    timeField key fields = do
      value <- textField key fields
      case A.fromJSON (A.String value) of
        A.Success time -> Just time
        A.Error _ -> case (A.fromJSON (A.String value) :: A.Result Day) of
          A.Success day -> Just (UTCTime day 0)
          A.Error _ -> Nothing

ownFormatCommonDocumentReq :: Id DP.Person -> Common.CommonDocumentCreateReq -> Flow Common.CommonDocumentCreateReq
ownFormatCommonDocumentReq personId req = case typedRegisterMetadata personId req of
  Right (Just metadata)
    | Just approveDetails <- vehicleApproveDetails metadata -> do
      mbDocumentData <- approvedCommonDocumentData approveDetails (DCommonDocData.GenericData A.Null)
      pure $ case mbDocumentData of
        Just documentData ->
          req{Common.documentData = DCommonDocData.renderCommonDocumentData (DCommonDocData.carryOverFields (DCommonDocData.rawCommonDocumentData req.documentData) documentData),
              Common.registrationNo = req.registrationNo <|> vehicleRcNumber approveDetails
             }
        Nothing -> req
  _ -> pure req
  where
    vehicleApproveDetails = \case
      Common.VehiclePermitData permitReq -> Just (Common.VehiclePermit permitReq)
      Common.VehiclePUCData pucReq -> Just (Common.VehiclePUC pucReq)
      Common.VehicleFitnessData fitnessReq -> Just (Common.VehicleFitnessCertificate fitnessReq)
      Common.VehicleInsuranceData insuranceReq -> Just (Common.VehicleInsurance (insuranceApproveDetails insuranceReq))
      Common.VehicleNOCData nocReq -> Just (Common.NOC nocReq)
      _ -> Nothing
    vehicleRcNumber = \case
      Common.VehiclePermit permitReq -> Just permitReq.rcNumber
      Common.VehiclePUC pucReq -> Just pucReq.rcNumber
      Common.VehicleFitnessCertificate fitnessReq -> Just fitnessReq.rcNumber
      Common.VehicleInsurance insuranceReq -> insuranceReq.rcNumber
      Common.NOC nocReq -> Just nocReq.rcNumber
      _ -> Nothing

typedRegisterMetadata :: Id DP.Person -> Common.CommonDocumentCreateReq -> Either Text (Maybe Common.DocumentRegisterMetadata)
typedRegisterMetadata personId req = do
  fields <- documentDataFields req
  let requestFields =
        DAKM.fromList $
          catMaybes
            [ (\imgId -> (DAK.fromText "documentImageId", A.toJSON imgId)) <$> req.imageId,
              (\rcNo -> (DAK.fromText "rcNumber", A.String rcNo)) <$> req.registrationNo,
              Just (DAK.fromText "fleetOwnerId", A.toJSON personId)
            ]
      typedFields = A.Object (requestFields <> DAKM.map dateOnlyToUTC fields)
      decodeAs :: A.FromJSON a => (a -> Common.DocumentRegisterMetadata) -> Either Text (Maybe Common.DocumentRegisterMetadata)
      decodeAs mkMetadata = case A.fromJSON typedFields of
        A.Success typedReq -> Right (Just (mkMetadata typedReq))
        A.Error err -> Left $ show docType <> " details are missing or invalid: " <> T.pack err
  case docType of
    DVC.VehicleInsurance -> decodeAs Common.VehicleInsuranceData
    DVC.VehiclePUC -> decodeAs Common.VehiclePUCData
    DVC.VehiclePermit -> decodeAs Common.VehiclePermitData
    DVC.VehicleFitnessCertificate -> decodeAs Common.VehicleFitnessData
    DVC.VehicleNOC -> decodeAs Common.VehicleNOCData
    DVC.GSTCertificate -> decodeAs Common.GSTCertificateData
    DVC.BusinessLicense -> decodeAs Common.BusinessLicenseData
    DVC.DriverLicense -> ownVerification
    DVC.VehicleRegistrationCertificate -> ownVerification
    DVC.AadhaarCard -> ownVerification
    DVC.PanCard -> ownVerification
    DVC.UDYAMCertificate -> Left $ show docType <> " details need udyamNumber"
    _ -> Right Nothing
  where
    docType = mapDocumentType req.documentType
    ownVerification = Left $ show docType <> " is registered through its own verification, not as a common document."
    dateOnlyToUTC = \case
      A.String value | isDateOnly value -> A.String (value <> "T00:00:00Z")
      other -> other
    isDateOnly value = T.length value == 10 && T.index value 4 == '-' && T.index value 7 == '-' && T.all (\c -> isDigit c || c == '-') value

insuranceApproveDetails :: Common.VInsuranceRegisterReq -> Common.VInsuranceApproveDetails
insuranceApproveDetails Common.VInsuranceRegisterReq {..} =
  Common.VInsuranceApproveDetails
    { documentImageId = documentImageId,
      insuredName = insuredName,
      issueDate = issueDate,
      limitsOfLiability = limitsOfLiability,
      policyExpiry = Just policyExpiry,
      policyNumber = Just policyNumber,
      policyProvider = Just policyProvider,
      rcNumber = Just rcNumber
    }

refreshOnboardingFlags :: Id DP.Person -> Flow ()
refreshOnboardingFlags personId = do
  mbPerson <- QPerson.findById personId
  void $
    withTryCatch "refreshDocsStatus:registerDocWithData" $
      case mbPerson of
        Just person
          | DCommon.checkFleetOwnerRole person.role ->
            void $ SStatus.runRefreshOnboardingFlagsFleet (Just person) Nothing personId
        _ ->
          void $ SStatus.runRefreshOnboardingFlagsDriver mbPerson Nothing personId

-- DEPRECATED: Use postDriverRegistrationDocumentRegister with AadhaarData metadata instead.
postDriverRegistrationRegisterAadhaar :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.AadhaarCardReq -> Flow APISuccess
postDriverRegistrationRegisterAadhaar merchantShortId opCity driverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  DOV.postDriverRegisterAadhaarCard (Just (cast driverId), merchant.id, merchantOpCityId) (castAadharReq req)
  where
    castAadharReq Common.AadhaarCardReq {..} = API.Types.UI.DriverOnboardingV2.AadhaarCardReq {aadhaarBackImageId = cast <$> aadhaarBackImageId, aadhaarFrontImageId = cast <$> aadhaarFrontImageId, validationStatus = convertValidationStatus validationStatus, ..}

--make a separate function casting the driverVehiclereq

postDriverRegistrationRegisterGenerateAadhaarOtp :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.GenerateAadhaarOtpReq -> Flow Common.GenerateAadhaarOtpRes
postDriverRegistrationRegisterGenerateAadhaarOtp merchantShortId opCity driverId_ req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  res <-
    AV.generateAadhaarOtp
      True
      (Just merchant)
      (cast driverId_)
      merchantOpCityId
      AadhaarVerification.AadhaarOtpReq
        { aadhaarNumber = req.aadhaarNumber,
          consent = req.consent
        }
  pure (convertVerifyOtp res)

postDriverRegistrationRegisterVerifyAadhaarOtp :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.VerifyAadhaarOtpReq -> Flow Common.VerifyAadhaarOtpRes
postDriverRegistrationRegisterVerifyAadhaarOtp merchantShortId opCity driverId_ req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  res <-
    AV.verifyAadhaarOtp
      (Just merchant)
      (cast driverId_)
      merchantOpCityId
      AV.VerifyAadhaarOtpReq
        { otp = req.otp,
          shareCode = req.shareCode
        }
  pure (convertSubmitOtp res)

getDriverRegistrationUnderReviewDrivers :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Flow Common.UnderReviewDriversListResponse
getDriverRegistrationUnderReviewDrivers _merchantShortId _opCity _limit _offset = throwError (InternalError "Not Implemented")

getDriverRegistrationDocumentsInfo :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow Common.StatusRes
getDriverRegistrationDocumentsInfo merchantShortId opCity driverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  statusRes <- DStatus.statusHandler (Id driverId.getId, merchant.id, merchantOpCity.id) Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
  pure $ castToManagementStatusRes statusRes

castToManagementStatusRes :: DStatus.StatusRes -> Common.StatusRes
castToManagementStatusRes res =
  Common.StatusRes
    { driverDocuments = castDocStatusItem <$> res.driverDocuments,
      driverLicenseDetails = fmap (castMgmtDLDetails <$>) res.driverLicenseDetails,
      vehicleDocuments = castVehicleDocItem <$> res.vehicleDocuments,
      vehicleRegistrationCertificateDetails = fmap (castMgmtRCDetails <$>) res.vehicleRegistrationCertificateDetails,
      enabled = res.enabled,
      verified = res.verified,
      approved = res.approved,
      blocked = res.blocked,
      blockedReason = res.blockedReason,
      onboardingAs = castMgmtOnboardingAs <$> res.onboardingAs,
      disabledReasonFlag = castMgmtDisabledReasonFlag <$> res.disabledReasonFlag,
      recentFleetInfo = castMgmtFleetInfoToAssociationInfo <$> res.recentFleetInfo,
      manualVerificationRequired = res.manualVerificationRequired
    }

castMgmtOnboardingAs :: DI.OnboardingAs -> CommonDriver.OnboardingAs
castMgmtOnboardingAs DI.FLEET_DRIVER = CommonDriver.FLEET_DRIVER
castMgmtOnboardingAs DI.INDIVIDUAL = CommonDriver.INDIVIDUAL

castMgmtDisabledReasonFlag :: DI.DisabledReasonFlag -> CommonDriver.DisabledReasonFlag
castMgmtDisabledReasonFlag DI.FleetDisabled = CommonDriver.FleetDisabled
castMgmtDisabledReasonFlag DI.AdminDisabled = CommonDriver.AdminDisabled
castMgmtDisabledReasonFlag DI.DriverDisabled = CommonDriver.DriverDisabled

castMgmtFleetInfoToAssociationInfo :: DOVT.FleetInfo -> CommonDriver.DriverAssociationInfo
castMgmtFleetInfoToAssociationInfo f =
  CommonDriver.DriverAssociationInfo
    { personId = Id f.id,
      name = Just f.ownerName,
      mobileCountryCode = Nothing,
      mobileNumber = f.phoneNumber,
      fleetName = f.fleetName,
      verified = Nothing,
      enabled = Nothing,
      isActive = f.isActive,
      isAssociated = f.isAssociated,
      associatedTill = f.associatedTill,
      requestReason = f.requestReason,
      responseReason = f.responseReason,
      requestedBy = DCommon.castRequestedBy <$> f.requestedBy,
      consentGiven = f.consentGiven
    }

castDocStatusItem :: SStatus.DocumentStatusItem -> Common.DocumentStatusItem
castDocStatusItem item =
  Common.DocumentStatusItem
    { documentType = SDO.castDocumentType item.documentType,
      documentId = item.documentId,
      verificationStatus = castMgmtResponseStatus item.verificationStatus,
      verificationMessage = item.verificationMessage,
      s3Path = item.s3Path,
      expiryDate = item.documentExpiry,
      commonDocumentData = item.commonDocumentData
    }

castMgmtDLDetails :: SStatus.DLDetails -> Common.DLDetails
castMgmtDLDetails dl =
  Common.DLDetails
    { driverName = dl.driverName,
      driverLicenseNumber = dl.driverLicenseNumber,
      operatingCity = dl.operatingCity,
      driverDateOfBirth = dl.driverDateOfBirth,
      classOfVehicles = dl.classOfVehicles,
      vehicleCategory = dl.vehicleCategory,
      imageId1 = dl.imageId1,
      imageId2 = dl.imageId2,
      dateOfIssue = dl.dateOfIssue,
      createdAt = dl.createdAt
    }

castMgmtRCDetails :: SStatus.RCDetails -> Common.RCDetails
castMgmtRCDetails rc =
  Common.RCDetails
    { vehicleRegistrationCertNumber = rc.vehicleRegistrationCertNumber,
      imageId = rc.imageId,
      imageId2 = rc.imageId2,
      operatingCity = rc.operatingCity,
      dateOfRegistration = rc.dateOfRegistration,
      vehicleCategory = rc.vehicleCategory,
      airConditioned = rc.airConditioned,
      vehicleManufacturer = rc.vehicleManufacturer,
      vehicleModel = rc.vehicleModel,
      vehicleColor = rc.vehicleColor,
      vehicleDoors = rc.vehicleDoors,
      vehicleSeatBelts = rc.vehicleSeatBelts,
      vehicleModelYear = rc.vehicleModelYear,
      oxygen = rc.oxygen,
      ventilator = rc.ventilator,
      createdAt = rc.createdAt,
      failedRules = rc.failedRules,
      verificationStatus = DCommon.castVerificationStatus <$> rc.verificationStatus,
      permitExpiry = rc.permitExpiry
    }

castVehicleDocItem :: SStatus.VehicleDocumentItem -> Common.VehicleDocumentItem
castVehicleDocItem vd =
  Common.VehicleDocumentItem
    { registrationNo = vd.registrationNo,
      userSelectedVehicleCategory = vd.userSelectedVehicleCategory,
      verifiedVehicleCategory = vd.verifiedVehicleCategory,
      isVerified = vd.isVerified,
      isActive = vd.isActive,
      isApproved = fromMaybe False vd.isApproved,
      isApprovedV2 = vd.isApproved,
      vehicleModel = vd.vehicleModel,
      documents = castDocStatusItem <$> vd.documents,
      dateOfUpload = vd.dateOfUpload,
      s3Path = vd.s3Path,
      expiryDate = vd.documentExpiry
    }

castMgmtResponseStatus :: SStatus.ResponseStatus -> Common.VerificationStatus
castMgmtResponseStatus = \case
  SStatus.NO_DOC_AVAILABLE -> Common.PENDING
  SStatus.PENDING -> Common.PENDING
  SStatus.VALID -> Common.VALID
  SStatus.FAILED -> Common.INVALID
  SStatus.INVALID -> Common.INVALID
  SStatus.LIMIT_EXCEED -> Common.INVALID
  SStatus.MANUAL_VERIFICATION_REQUIRED -> Common.MANUAL_VERIFICATION_REQUIRED
  SStatus.UNAUTHORIZED -> Common.UNAUTHORIZED
  SStatus.PULL_REQUIRED -> Common.PENDING
  SStatus.CONSENT_DENIED -> Common.INVALID

approveAndUpdateRC :: Common.RCApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdateRC req merchantId merchantOpCityId = do
  let imageId = Id req.documentImageId.getId
  rcImage <- findApproveImage DVC.VehicleRegistrationCertificate imageId
  SDO.withDocumentOperationLock "RC" rcImage.personId.getId $ do
    versionImages <- QImage.findImageGroup rcImage
    transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
    mbRc <- QRC.findByAnyImageId imageId
    -- Fallback for re-upload-after-reject: the VRC row's documentImageId still
    -- points at the prior (rejected) image, so findByImageId misses it. Look up
    -- by certificate-number hash to recover the existing row and re-point it.
    mbRcResolved <- case mbRc of
      Just _ -> pure mbRc
      Nothing -> case req.vehicleNumberPlate of
        Just plate -> QRC.findLastVehicleRCWrapper plate
        Nothing -> pure Nothing
    case mbRcResolved of
      Just rc -> do
        certificateNumber <- mapM encrypt req.vehicleNumberPlate
        -- Check for duplicate vehicle number plate if being changed
        whenJust req.vehicleNumberPlate $ \plate -> do
          mbExistingRC <- QRC.findLastVehicleRCWrapper plate
          whenJust mbExistingRC $ \existingRC ->
            when (existingRC.id /= rc.id) $
              throwError (InvalidRequest "RC with this vehicle number plate already exists")
        -- Approving the current version keeps the row's images; an older version re-points both.
        let (imageId', mbImageId2')
              | imageId `elem` (rc.documentImageId : maybeToList rc.documentImageId2) = (rc.documentImageId, rc.documentImageId2)
              | otherwise = versionImageIds imageId versionImages
            udpatedRC =
              rc
                { DRC.documentImageId = imageId',
                  DRC.documentImageId2 = mbImageId2',
                  DRC.vehicleVariant = req.vehicleVariant <|> rc.vehicleVariant,
                  DRC.verificationStatus = VALID,
                  DRC.rejectReason = Nothing,
                  DRC.rejectReasonKey = Nothing,
                  DRC.failedRules = [],
                  DRC.certificateNumber = fromMaybe rc.certificateNumber certificateNumber,
                  DRC.vehicleManufacturer = req.vehicleManufacturer <|> rc.vehicleManufacturer,
                  DRC.vehicleModel = req.vehicleModel <|> rc.vehicleModel,
                  DRC.vehicleModelYear = req.vehicleModelYear <|> rc.vehicleModelYear,
                  DRC.vehicleColor = req.vehicleColor <|> rc.vehicleColor,
                  DRC.vehicleDoors = req.vehicleDoors <|> rc.vehicleDoors,
                  DRC.vehicleSeatBelts = req.vehicleSeatBelts <|> rc.vehicleSeatBelts,
                  DRC.fitnessExpiry = if isJust req.fitnessExpiry then fromJust req.fitnessExpiry else rc.fitnessExpiry,
                  DRC.permitExpiry = req.permitExpiry <|> rc.permitExpiry
                }
        QRC.updateByPrimaryKey udpatedRC
        SDocVersion.saveRCVersionMetadata udpatedRC
        forM_ (imageId' : maybeToList mbImageId2') $ \img ->
          QImage.updateVerificationStatusByIdAndType VALID img DVC.VehicleRegistrationCertificate
        QImage.updateRcIdByIds (Just rc.id.getId) (imageId' : maybeToList mbImageId2')
        createReminder
          DVC.VehicleRegistrationCertificate
          rcImage.personId
          merchantId
          merchantOpCityId
          (Just $ udpatedRC.id.getId)
          (Just udpatedRC.fitnessExpiry)
          Nothing
      Nothing -> do
        case transporterConfig.createDocumentRequired of
          Just True -> do
            vehicleNumberPlate <- req.vehicleNumberPlate & fromMaybeM (InvalidRequest "vehicleNumberPlate is required for creating RC document")
            fitnessExpiry <- req.fitnessExpiry & fromMaybeM (InvalidRequest "fitnessExpiry is required for creating RC document")
            encryptedRC <- encrypt vehicleNumberPlate
            -- Check if RC already exists for this number plate
            mbExistingRC <- QRC.findLastVehicleRCWrapper vehicleNumberPlate
            whenJust mbExistingRC $ \_ ->
              throwError (InvalidRequest "RC with this vehicle number plate already exists")
            now <- getCurrentTime
            rcId <- generateGUID
            let (imageId', mbImageId2') = versionImageIds imageId versionImages
                newRC =
                  DRC.VehicleRegistrationCertificate
                    { DRC.id = rcId,
                      DRC.isNew = Nothing,
                      DRC.documentImageId = imageId',
                      DRC.documentImageId2 = mbImageId2',
                      DRC.certificateNumber = encryptedRC,
                      DRC.fitnessExpiry = fitnessExpiry,
                      DRC.permitExpiry = req.permitExpiry,
                      DRC.pucExpiry = Nothing,
                      DRC.vehicleClass = Nothing,
                      DRC.vehicleVariant = req.vehicleVariant,
                      DRC.vehicleManufacturer = req.vehicleManufacturer,
                      DRC.vehicleCapacity = Nothing,
                      DRC.vehicleModel = req.vehicleModel,
                      DRC.vehicleColor = req.vehicleColor,
                      DRC.vehicleDoors = req.vehicleDoors,
                      DRC.vehicleSeatBelts = req.vehicleSeatBelts,
                      DRC.manufacturerModel = Nothing,
                      DRC.vehicleEnergyType = Nothing,
                      DRC.reviewedAt = Nothing,
                      DRC.reviewRequired = Nothing,
                      DRC.insuranceValidity = Nothing,
                      DRC.mYManufacturing = Nothing,
                      DRC.verificationStatus = VALID,
                      DRC.fleetOwnerId = Nothing,
                      DRC.userPassedVehicleCategory = Nothing,
                      DRC.airConditioned = Nothing,
                      DRC.oxygen = Nothing,
                      DRC.ventilator = Nothing,
                      DRC.luggageCapacity = Nothing,
                      DRC.vehicleRating = Nothing,
                      DRC.vehicleRatingRemark = Nothing,
                      DRC.failedRules = [],
                      DRC.dateOfRegistration = Nothing,
                      DRC.vehicleModelYear = req.vehicleModelYear,
                      DRC.rejectReason = Nothing,
                      DRC.rejectReasonKey = Nothing,
                      DRC.unencryptedCertificateNumber = Just vehicleNumberPlate,
                      DRC.approved = Nothing,
                      DRC.vehicleImageId = Nothing,
                      DRC.merchantId = Just merchantId,
                      DRC.merchantOperatingCityId = Just merchantOpCityId,
                      DRC.createdAt = now,
                      DRC.updatedAt = now,
                      DRC.verified = Nothing,
                      DRC.docsVerificationStatusUpdatedAt = Just now,
                      DRC.pendingChallan = Nothing,
                      DRC.initiatedBy = Nothing,
                      DRC.rcVehicleType = Nothing,
                      DRC.isBlocked = Nothing
                    }
            QRC.create newRC
            SDocVersion.saveRCVersionMetadata newRC
            -- Create driver RC association so the RC is linked to the driver
            assocId <- generateGUID
            let driverRCAssoc =
                  DRCA.DriverRCAssociation
                    { DRCA.id = assocId,
                      DRCA.driverId = rcImage.personId,
                      DRCA.rcId = rcId,
                      DRCA.associatedOn = now,
                      DRCA.associatedTill = convertTextToUTC (Just "2099-12-12"),
                      DRCA.errorMessage = Nothing,
                      DRCA.takeoverVerifyResponse = Nothing,
                      DRCA.consent = True,
                      DRCA.consentTimestamp = now,
                      DRCA.isRcActive = True,
                      DRCA.merchantId = Just merchantId,
                      DRCA.merchantOperatingCityId = Just merchantOpCityId,
                      DRCA.createdAt = now,
                      DRCA.updatedAt = now
                    }
            QRCAssoc.create driverRCAssoc
            forM_ (imageId' : maybeToList mbImageId2') $ \img ->
              QImage.updateVerificationStatusByIdAndType VALID img DVC.VehicleRegistrationCertificate
            QImage.updateRcIdByIds (Just rcId.getId) (imageId' : maybeToList mbImageId2')
            createReminder
              DVC.VehicleRegistrationCertificate
              rcImage.personId
              merchantId
              merchantOpCityId
              (Just $ rcId.getId)
              (Just fitnessExpiry)
              Nothing
          _ -> throwError (InternalError "RC not found by image id")

approveAndUpdateInsurance :: Common.VInsuranceApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdateInsurance req = upsertInsurance VALID req

upsertInsurance :: VerificationStatus -> Common.VInsuranceApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
upsertInsurance docStatus req@Common.VInsuranceApproveDetails {..} mId mOpCityId = do
  let imageId = Id req.documentImageId.getId
  QImage.updateVerificationStatusAndExpiry (Just docStatus) req.policyExpiry DVC.VehicleInsurance imageId
  vinsurance <- QVI.findByImageId imageId
  now <- getCurrentTime
  uuid <- generateGUID
  case vinsurance of
    Just insurance -> do
      policyNo <- mapM encrypt req.policyNumber
      let updatedInsurance =
            insurance
              { DVI.insuredName = req.insuredName <|> insurance.insuredName,
                DVI.issueDate = req.issueDate <|> insurance.issueDate,
                DVI.limitsOfLiability = req.limitsOfLiability <|> insurance.limitsOfLiability,
                DVI.policyNumber = fromMaybe insurance.policyNumber policyNo,
                DVI.policyProvider = fromMaybe insurance.policyProvider req.policyProvider,
                DVI.verificationStatus = docStatus,
                DVI.policyExpiry = fromMaybe insurance.policyExpiry req.policyExpiry
              }
      QVI.updateByPrimaryKey updatedInsurance
      -- Create reminders for Insurance when it's updated
      createReminder
        DVC.VehicleInsurance
        updatedInsurance.driverId
        mId
        mOpCityId
        (Just $ updatedInsurance.rcId.getId)
        (Just updatedInsurance.policyExpiry)
        Nothing
    Nothing -> do
      case (req.policyNumber, req.policyExpiry, req.policyProvider, req.rcNumber) of
        (Just policyNum, Just policyExp, Just provider, Just rcNo) -> do
          insuranceImage <- findApproveImage DVC.VehicleInsurance imageId
          rc <- QRC.findLastVehicleRCWrapper rcNo >>= fromMaybeM (InternalError "RC not found by RC number")
          policyNo <- encrypt policyNum
          let insurance =
                DVI.VehicleInsurance
                  { documentImageId = imageId,
                    driverId = insuranceImage.personId,
                    id = uuid,
                    policyNumber = policyNo,
                    rcId = rc.id,
                    verificationStatus = docStatus,
                    createdAt = now,
                    updatedAt = now,
                    merchantId = Just mId,
                    merchantOperatingCityId = Just mOpCityId,
                    policyExpiry = policyExp,
                    policyProvider = provider,
                    rejectReason = Nothing,
                    rejectReasonKey = Nothing,
                    ..
                  }
          QVI.create insurance
          -- Create reminders for Insurance when it's created
          createReminder
            DVC.VehicleInsurance
            insurance.driverId
            mId
            mOpCityId
            (Just $ insurance.rcId.getId)
            (Just insurance.policyExpiry)
            Nothing
        _ -> do
          transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mOpCityId.getId)
          case transporterConfig.createDocumentRequired of
            Just True -> throwError (InternalError "Provide all the details for creating insurance document: policyNumber, policyExpiry, policyProvider, rcNumber")
            _ -> pure ()

approveAndUpdatePUC :: Common.VPUCApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdatePUC req = upsertPUC VALID req

upsertPUC :: VerificationStatus -> Common.VPUCApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
upsertPUC docStatus req@Common.VPUCApproveDetails {..} mId mOpCityId = do
  let imageId = Id req.documentImageId.getId
  QImage.updateVerificationStatusAndExpiry (Just docStatus) (Just req.pucExpiry) DVC.VehiclePUC imageId
  vpuc <- QVPUC.findByImageId imageId
  now <- getCurrentTime
  uuid <- generateGUID
  rc <- QRC.findLastVehicleRCWrapper rcNumber >>= fromMaybeM (InternalError "RC not found by RC number")
  pucNoEnc <- encrypt req.pucNumber
  case vpuc of
    Just puc -> do
      let updatedpuc =
            puc{DPUC.pucNumber = Just pucNoEnc,
                DPUC.pucExpiry = req.pucExpiry,
                DPUC.rcId = rc.id,
                DPUC.testDate = req.testDate <|> puc.testDate,
                DPUC.verificationStatus = docStatus
               }
      QVPUC.updateByPrimaryKey updatedpuc
      -- Create reminders for PUC when it's updated
      createReminder
        DVC.VehiclePUC
        updatedpuc.driverId
        mId
        mOpCityId
        (Just $ updatedpuc.rcId.getId)
        (Just updatedpuc.pucExpiry)
        Nothing
    Nothing -> do
      pucImage <- findApproveImage DVC.VehiclePUC imageId
      let puc =
            DPUC.VehiclePUC
              { documentImageId = imageId,
                driverId = pucImage.personId,
                id = uuid,
                pucExpiry = req.pucExpiry,
                pucNumber = Just pucNoEnc,
                rcId = rc.id,
                testDate = req.testDate,
                verificationStatus = docStatus,
                merchantId = Just mId,
                merchantOperatingCityId = Just mOpCityId,
                createdAt = now,
                updatedAt = now
              }
      QVPUC.create puc
      -- Create reminders for PUC when it's created
      createReminder
        DVC.VehiclePUC
        puc.driverId
        mId
        mOpCityId
        (Just $ puc.rcId.getId)
        (Just puc.pucExpiry)
        Nothing

approveAndUpdatePermit :: Common.VPermitApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdatePermit req = upsertPermit VALID req

upsertPermit :: VerificationStatus -> Common.VPermitApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
upsertPermit docStatus req@Common.VPermitApproveDetails {..} mId mOpCityId = do
  let imageId = Id req.documentImageId.getId
  QImage.updateVerificationStatusAndExpiry (Just docStatus) (Just req.permitExpiry) DVC.VehiclePermit imageId
  vPremit <- QVPermit.findByImageId imageId
  now <- getCurrentTime
  uuid <- generateGUID
  rc <- QRC.findLastVehicleRCWrapper rcNumber >>= fromMaybeM (InternalError "RC not found by RC number")
  permitNumEnc <- encrypt req.permitNumber
  case vPremit of
    Just permit -> do
      let updatedpermit =
            permit
              { DVPermit.issueDate = req.issueDate <|> permit.issueDate,
                DVPermit.nameOfPermitHolder = req.nameOfPermitHolder <|> permit.nameOfPermitHolder,
                DVPermit.permitExpiry = req.permitExpiry,
                DVPermit.permitNumber = permitNumEnc,
                DVPermit.purposeOfJourney = req.purposeOfJourney <|> permit.purposeOfJourney,
                DVPermit.rcId = rc.id,
                DVPermit.regionCovered = req.regionCovered,
                DVPermit.verificationStatus = docStatus
              }
      QVPermit.updateByPrimaryKey updatedpermit
      -- Create reminders for Permit when it's updated
      createReminder
        DVC.VehiclePermit
        updatedpermit.driverId
        mId
        mOpCityId
        (Just $ updatedpermit.rcId.getId)
        (Just updatedpermit.permitExpiry)
        Nothing
    Nothing -> do
      permitImage <- findApproveImage DVC.VehiclePermit imageId
      let permit =
            DVPermit.VehiclePermit
              { documentImageId = imageId,
                driverId = permitImage.personId,
                id = uuid,
                issueDate = req.issueDate,
                nameOfPermitHolder = req.nameOfPermitHolder,
                permitExpiry = req.permitExpiry,
                permitNumber = permitNumEnc,
                purposeOfJourney = req.purposeOfJourney,
                rcId = rc.id,
                regionCovered = req.regionCovered,
                verificationStatus = docStatus,
                merchantId = Just mId,
                merchantOperatingCityId = Just mOpCityId,
                createdAt = now,
                updatedAt = now
              }
      QVPermit.create permit
      -- Create reminders for Permit when it's created
      createReminder
        DVC.VehiclePermit
        permit.driverId
        mId
        mOpCityId
        (Just $ permit.rcId.getId)
        (Just permit.permitExpiry)
        Nothing

approveAndUpdateFitnessCertificate :: Common.FitnessApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdateFitnessCertificate req = upsertFitnessCertificate VALID req

upsertFitnessCertificate :: VerificationStatus -> Common.FitnessApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
upsertFitnessCertificate docStatus req@Common.FitnessApproveDetails {..} mId mOpCityId = do
  let imageId = Id req.documentImageId.getId
  QImage.updateVerificationStatusByIdAndType docStatus imageId DVC.VehicleFitnessCertificate
  mbFitnessCert <- QFC.findByImageId imageId
  applicationNo <- encrypt req.applicationNumber
  now <- getCurrentTime
  uuid <- generateGUID
  case mbFitnessCert of
    Just certificate -> do
      let updatedFitnessCert =
            certificate
              { DFC.applicationNumber = applicationNo,
                DFC.categoryOfVehicle = req.categoryOfVehicle <|> certificate.categoryOfVehicle,
                DFC.fitnessExpiry = req.fitnessExpiry,
                DFC.inspectingAuthority = req.inspectingAuthority <|> certificate.inspectingAuthority,
                DFC.inspectingOn = req.inspectingOn <|> certificate.inspectingOn,
                DFC.nextInspectionDate = req.nextInspectionDate <|> certificate.nextInspectionDate,
                DFC.receiptDate = req.receiptDate <|> certificate.receiptDate,
                DFC.verificationStatus = docStatus
              }
      QFC.updateByPrimaryKey updatedFitnessCert
      -- Create reminders for Fitness Certificate when it's updated
      createReminder
        DVC.VehicleFitnessCertificate
        updatedFitnessCert.driverId
        mId
        mOpCityId
        (Just $ updatedFitnessCert.rcId.getId)
        (Just updatedFitnessCert.fitnessExpiry)
        Nothing
    Nothing -> do
      certificateImage <- findApproveImage DVC.VehicleFitnessCertificate imageId
      rc <- QRC.findLastVehicleRCWrapper rcNumber >>= fromMaybeM (InternalError "RC not found by rc number")
      let fitnessCert =
            DFC.VehicleFitnessCertificate
              { applicationNumber = applicationNo,
                documentImageId = imageId,
                driverId = certificateImage.personId,
                id = uuid,
                rcId = rc.id,
                verificationStatus = docStatus,
                createdAt = now,
                updatedAt = now,
                merchantId = Just mId,
                merchantOperatingCityId = Just mOpCityId,
                ..
              }
      QFC.create fitnessCert
      -- Create reminders for Fitness Certificate when it's created
      createReminder
        DVC.VehicleFitnessCertificate
        fitnessCert.driverId
        mId
        mOpCityId
        (Just $ fitnessCert.rcId.getId)
        (Just fitnessCert.fitnessExpiry)
        Nothing

-- | Wrapper over the per-document domain rows so approve flows can share one validation path.
data ApproveDocumentData
  = DLApproveData DDL.DriverLicense
  | PanApproveData DPan.DriverPanCard
  | AadhaarApproveData DAadhaar.AadhaarCard
  | GstApproveData DGstin.DriverGstin
  | BusinessLicenseApproveData DBL.BusinessLicense
  | UdyamApproveData DUdyam.DriverUdyam

approveDocDriverId :: ApproveDocumentData -> Id DP.Person
approveDocDriverId = \case
  DLApproveData dl -> dl.driverId
  PanApproveData pan -> pan.driverId
  AadhaarApproveData aadhaar -> aadhaar.driverId
  GstApproveData gst -> gst.driverId
  BusinessLicenseApproveData bl -> bl.driverId
  UdyamApproveData udyam -> udyam.driverId

approveDocStatus :: ApproveDocumentData -> Documents.VerificationStatus
approveDocStatus = \case
  DLApproveData dl -> dl.verificationStatus
  PanApproveData pan -> pan.verificationStatus
  AadhaarApproveData aadhaar -> aadhaar.verificationStatus
  GstApproveData gst -> gst.verificationStatus
  BusinessLicenseApproveData bl -> bl.verificationStatus
  UdyamApproveData udyam -> udyam.verificationStatus

-- | Common validation for document approve flows (DL, PAN, Aadhaar, GST, BusinessLicense, UDYAM).
--
-- 'mbExistDocData' is the row the caller resolved via imageId (or its own doc-number fallback).
-- When it is Nothing we additionally look the row up by the requested document number, so a
-- number already linked elsewhere is still validated in the create path.
--
-- Checks:
--   1. Number check: the stored number must match the requested one. Mismatch means one entity
--      uploaded the document with number D1 but the admin approved with number D2.
--   2. Document check: a VALID row for this number must not belong to a different driver.
--      case:- Exist -> (D1-N1-VALID) and Request (D1-N1) -> allow (admin may want to update image and details)
--   3. Driver check: the requesting driver must not already hold a VALID document of this type
--      on a different row. For handle this case:- Exist -> (D2-N2-VALID, D1-N1-INVALID) and Request -> (D2-N1)
-- | Directly deletes ALL of the requesting driver's INVALID rows for the document type
-- (a driver may have multiple) without a prior get, so the approve flow can upsert the
-- approved row cleanly. Call right before the upsert/create in approve functions.
deleteInvalidDocumentOfDriver :: DVC.DocumentType -> Id DP.Person -> Flow ()
deleteInvalidDocumentOfDriver documentType reqDriverId = case documentType of
  DVC.DriverLicense -> QDL.deleteByDriverIdAndStatus reqDriverId Documents.INVALID
  DVC.PanCard -> QPan.deleteByDriverIdAndStatus reqDriverId Documents.INVALID
  DVC.AadhaarCard -> QAadhaarCard.deleteByDriverIdAndStatus reqDriverId Documents.INVALID
  DVC.GSTCertificate -> QGstin.deleteByDriverIdAndStatus reqDriverId Documents.INVALID
  DVC.BusinessLicense -> QBLExtra.deleteByDriverIdAndStatus reqDriverId Documents.INVALID
  DVC.UDYAMCertificate -> QUdyamExtra.deleteByDriverIdAndStatus reqDriverId Documents.INVALID
  _ -> pure ()

validateDocumentApprovalChecks :: DVC.DocumentType -> Maybe Text -> Id DP.Person -> Maybe ApproveDocumentData -> Flow ()
validateDocumentApprovalChecks documentType mbReqDocNum reqDriverId mbExistDocData = do
  mbDocData <- case mbExistDocData of
    Just docData -> pure (Just docData)
    Nothing -> maybe (pure Nothing) findDocumentByNumber mbReqDocNum
  whenJust mbDocData $ \docData -> do
    when
      (approveDocStatus docData == Documents.VALID && approveDocDriverId docData /= reqDriverId) -- Need to discuss that if req document already present in pending or any other status with other driver then in the case of admin, we will overirde the driverId or not.
      throwDocumentAlreadyLinked
  mbDriverDoc <- findValidDocumentByDriverId
  whenJust mbDriverDoc $ \driverDoc ->
    case mbDocData of
      Just docData ->
        when (approveDocDriverId driverDoc /= approveDocDriverId docData) $
          throwError DriverAlreadyLinked
      Nothing -> throwError DriverAlreadyLinked
  where
    findDocumentByNumber docNum = case documentType of
      DVC.DriverLicense -> do
        driverPerson <- QPerson.findById reqDriverId >>= fromMaybeM (PersonDoesNotExist reqDriverId.getId)
        fmap DLApproveData <$> QDL.findByDLNumber docNum driverPerson.merchantId
      DVC.PanCard -> do
        panHash <- getDbHash docNum
        panList <- QPan.findAllByEncryptedPanNumber panHash
        pure $ PanApproveData <$> (find (\pan -> pan.driverId == reqDriverId) panList <|> listToMaybe panList)
      DVC.AadhaarCard -> do
        aadhaarHash <- getDbHash docNum
        aadhaarList <- QAadhaarCard.findAllByEncryptedAadhaarNumber (Just aadhaarHash)
        pure $ AadhaarApproveData <$> (find (\aadhaar -> aadhaar.driverId == reqDriverId) aadhaarList <|> listToMaybe aadhaarList)
      DVC.GSTCertificate -> fmap GstApproveData <$> QGstin.findUnInvalidByGstNumber docNum
      DVC.BusinessLicense -> do
        licenseHash <- getDbHash docNum
        fmap BusinessLicenseApproveData . listToMaybe <$> QBLExtra.findAllByLicenseNumberHash licenseHash
      DVC.UDYAMCertificate -> do
        udyamHash <- getDbHash docNum
        fmap UdyamApproveData . listToMaybe <$> QUdyam.findAllByEncryptedUdyamNumber udyamHash
      _ -> throwError $ InvalidRequest $ "Approve validation not supported for document type " <> show documentType
    findValidDocumentByDriverId = case documentType of
      DVC.DriverLicense -> fmap DLApproveData <$> QDL.findByDriverIdAndVerificationStatus reqDriverId Documents.VALID
      DVC.PanCard -> fmap PanApproveData <$> SDocRead.findValidDriverPanCard reqDriverId
      DVC.AadhaarCard -> do
        mbAadhaar <- QAadhaarCard.findByPrimaryKey reqDriverId
        pure $ case mbAadhaar of
          Just aadhaar | aadhaar.verificationStatus == Documents.VALID -> Just (AadhaarApproveData aadhaar)
          _ -> Nothing
      DVC.GSTCertificate -> fmap GstApproveData <$> SDocRead.findValidDriverGstin reqDriverId
      DVC.BusinessLicense -> fmap BusinessLicenseApproveData <$> QBLExtra.findByPersonIdAndVerificationStatus reqDriverId Documents.VALID
      DVC.UDYAMCertificate -> fmap UdyamApproveData <$> QUdyam.findByDriverIdAndVerificationStatus reqDriverId Documents.VALID
      _ -> pure Nothing
    throwDocumentAlreadyLinked :: Flow ()
    throwDocumentAlreadyLinked = case documentType of
      DVC.DriverLicense -> throwError DLAlreadyLinked
      DVC.PanCard -> throwError PanAlreadyLinked
      DVC.AadhaarCard -> throwError AadhaarAlreadyLinked
      DVC.GSTCertificate -> throwError GstAlreadyLinked
      DVC.UDYAMCertificate -> throwError UdyamAlreadyLinked
      docType -> throwError $ DocumentAlreadyLinkedToAnotherDriver (show docType)

findApproveImage :: DVC.DocumentType -> Id DImage.Image -> Flow DImage.Image
findApproveImage imageType imageId = do
  image <- QImage.findById imageId >>= fromMaybeM (ImageNotFound imageId.getId)
  unless (image.imageType == imageType) $ throwError (InvalidRequest "Image type does not match the expected document type")
  pure image

whenCreateDocumentRequired :: Id DMOC.MerchantOperatingCity -> Flow () -> Flow () -> Flow ()
whenCreateDocumentRequired mOpCityId onSkip createAction = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mOpCityId.getId)
  if transporterConfig.createDocumentRequired == Just True then createAction else onSkip

approveAndUpdateDL :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Common.DLApproveDetails -> Flow ()
approveAndUpdateDL merchantId merchantOpCityId req = do
  let imageId = Id req.documentImageId.getId
  dlImage <- findApproveImage DVC.DriverLicense imageId
  SDO.withDocumentOperationLock "DL" dlImage.personId.getId $ do
    let driverId = dlImage.personId
    versionImages <- QImage.findImageGroup dlImage
    mbDlResolved <-
      QDL.findByImageId imageId
        |<|>| maybe (pure Nothing) (\dlNum -> QDL.findByDLNumber dlNum merchantId) req.driverLicenseNumber
        |<|>| QDL.findByDriverId driverId
    -- Common approve-time checks: number mismatch, document linked to another driver, driver already linked
    validateDocumentApprovalChecks DVC.DriverLicense req.driverLicenseNumber driverId (DLApproveData <$> mbDlResolved)
    whenJust mbDlResolved $ \dl ->
      when (dl.driverId /= driverId) $ do
        otherDriver <- QPerson.findById dl.driverId >>= fromMaybeM (PersonDoesNotExist dl.driverId.getId)
        void $ SDO.unlinkDriverDocument otherDriver.merchantOperatingCityId DVC.DriverLicense otherDriver
    case mbDlResolved of
      Just dl -> do
        licenseNumber <- mapM encrypt req.driverLicenseNumber
        -- A driver has one licence number, so approving can't change it: a new number needs the licence unlinked first.
        whenJust licenseNumber $ \numberToApprove ->
          unless ((numberToApprove & hash) == (dl.licenseNumber & hash)) $
            throwError (InvalidRequest "DL number can't be changed on approve; unlink the current licence and upload the new number")
        mbVersionMetadata <- SDocVersion.findVersionMetadata imageId
        let mbVersionExpiry = case mbVersionMetadata >>= (.metadata) of
              Just (DDVM.DLMetadata dlMetadata) -> dlMetadata.dateOfExpiry
              _ -> Nothing
        -- Approving the current version keeps the row's images; an older version re-points both.
        let (imageId1', mbImageId2')
              | imageId `elem` (dl.documentImageId1 : maybeToList dl.documentImageId2) = (dl.documentImageId1, dl.documentImageId2)
              | otherwise = versionImageIds imageId versionImages
            updatedDL =
              dl
                { DDL.documentImageId1 = imageId1',
                  DDL.documentImageId2 = mbImageId2',
                  DDL.licenseNumber = fromMaybe dl.licenseNumber licenseNumber,
                  DDL.driverDob = req.driverDateOfBirth <|> dl.driverDob,
                  DDL.licenseExpiry = fromMaybe dl.licenseExpiry (req.dateOfExpiry <|> mbVersionExpiry),
                  DDL.verificationStatus = VALID,
                  DDL.rejectReason = Nothing,
                  DDL.rejectReasonKey = Nothing,
                  DDL.driverId = driverId
                }
        -- Clean up stale INVALID rows, then upsert (the driver's own row may be among the deleted)
        deleteInvalidDocumentOfDriver DVC.DriverLicense driverId
        QDL.upsert updatedDL
        SDocVersion.saveDLVersionMetadata updatedDL
        forM_ (imageId1' : maybeToList mbImageId2') $ \img ->
          QImage.updateVerificationStatusByIdAndType VALID img DVC.DriverLicense
        -- Create reminders for DL when it's updated
        createReminder
          DVC.DriverLicense
          updatedDL.driverId
          merchantId
          merchantOpCityId
          (Just $ updatedDL.id.getId)
          (Just updatedDL.licenseExpiry)
          Nothing
      Nothing -> whenCreateDocumentRequired merchantOpCityId (throwError (InternalError "DL not found by image id")) $ do
        dlNumber <- req.driverLicenseNumber & fromMaybeM (InvalidRequest "driverLicenseNumber is required for creating DL document")
        dlExpiry <- req.dateOfExpiry & fromMaybeM (InvalidRequest "dateOfExpiry is required for creating DL document")
        encryptedDLNumber <- encrypt dlNumber
        now <- getCurrentTime
        dlId <- generateGUID
        let (imageId1', mbImageId2') = versionImageIds imageId versionImages
            newDL =
              DDL.DriverLicense
                { DDL.id = dlId,
                  DDL.driverId = driverId,
                  DDL.documentImageId1 = imageId1',
                  DDL.documentImageId2 = mbImageId2',
                  DDL.licenseNumber = encryptedDLNumber,
                  DDL.licenseExpiry = dlExpiry,
                  DDL.driverDob = req.driverDateOfBirth,
                  DDL.driverName = Nothing,
                  DDL.classOfVehicles = [],
                  DDL.verificationStatus = VALID,
                  DDL.failedRules = [],
                  DDL.dateOfIssue = Nothing,
                  DDL.rejectReason = Nothing,
                  DDL.rejectReasonKey = Nothing,
                  DDL.vehicleCategory = Nothing,
                  DDL.consent = True,
                  DDL.consentTimestamp = now,
                  DDL.merchantId = Just merchantId,
                  DDL.createdAt = now,
                  DDL.updatedAt = now
                }
        deleteInvalidDocumentOfDriver DVC.DriverLicense driverId
        QDL.create newDL
        SDocVersion.saveDLVersionMetadata newDL
        forM_ (imageId1' : maybeToList mbImageId2') $ \img ->
          QImage.updateVerificationStatusByIdAndType VALID img DVC.DriverLicense
        createReminder
          DVC.DriverLicense
          driverId
          merchantId
          merchantOpCityId
          (Just $ dlId.getId)
          (Just dlExpiry)
          Nothing

approveAndUpdateNOC :: Common.NOCApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdateNOC req = upsertNOC VALID req

upsertNOC :: VerificationStatus -> Common.NOCApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
upsertNOC docStatus req@Common.NOCApproveDetails {..} mId mOpCityId = do
  let imageId = Id req.documentImageId.getId
  QImage.updateVerificationStatusAndExpiry (Just docStatus) (Just req.nocExpiry) DVC.VehicleNOC imageId
  vnoc <- QVNOC.findByImageId imageId
  now <- getCurrentTime
  uuid <- generateGUID
  rc <- QRC.findLastVehicleRCWrapper rcNumber >>= fromMaybeM (InternalError "RC not found by RC number")
  nocNoEnc <- encrypt req.nocNumber
  case vnoc of
    Just noc -> do
      let updatednoc =
            noc{DNOC.nocNumber = nocNoEnc,
                DNOC.nocExpiry = req.nocExpiry,
                DNOC.rcId = rc.id,
                DNOC.verificationStatus = docStatus
               }
      QVNOC.updateByPrimaryKey updatednoc
    Nothing -> do
      nocImage <- findApproveImage DVC.VehicleNOC imageId
      let noc =
            DNOC.VehicleNOC
              { documentImageId = imageId,
                driverId = nocImage.personId,
                id = uuid,
                nocExpiry = req.nocExpiry,
                nocNumber = nocNoEnc,
                rcId = rc.id,
                verificationStatus = docStatus,
                merchantId = Just mId,
                merchantOperatingCityId = Just mOpCityId,
                createdAt = now,
                updatedAt = now
              }
      QVNOC.create noc

approveAndUpdateBusinessLicense :: Common.BusinessLicenseApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdateBusinessLicense req = upsertBusinessLicense VALID req

upsertBusinessLicense :: VerificationStatus -> Common.BusinessLicenseApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
upsertBusinessLicense docStatus req mId mOpCityId = do
  let imageId = Id req.documentImageId.getId
  blImage <- findApproveImage DVC.BusinessLicense imageId
  let driverId = blImage.personId
  person <- validatePersonForDocumentApproval driverId mId
  licenseHash <- getDbHash req.businessLicenseNumber
  mbBlByImage <- QBL.findByImageId imageId
  -- Fallback for re-upload-after-reject: the BL row's documentImageId still points at the
  -- prior (rejected) image. Look up by license number hash to recover the existing row.
  mbBl <- case mbBlByImage of
    Just _ -> pure mbBlByImage
    Nothing -> listToMaybe <$> QBLExtra.findAllByLicenseNumberHash licenseHash
  -- Common approve-time checks: number mismatch, document linked to another driver, driver already linked
  validateDocumentApprovalChecks DVC.BusinessLicense (Just req.businessLicenseNumber) driverId (BusinessLicenseApproveData <$> mbBl)
  case mbBl of
    Just bl -> do
      businessLicenseNumberEnc <- encrypt req.businessLicenseNumber
      QImage.updateVerificationStatusAndExpiry (Just docStatus) (Just req.licenseExpiry) DVC.BusinessLicense imageId
      let updatedBl =
            bl
              { DBL.documentImageId = imageId,
                DBL.licenseNumber = businessLicenseNumberEnc,
                DBL.licenseExpiry = req.licenseExpiry,
                DBL.verificationStatus = docStatus,
                DBL.driverId = driverId
              }
      -- Clean up stale INVALID rows, then upsert (the driver's own row may be among the deleted)
      deleteInvalidDocumentOfDriver DVC.BusinessLicense driverId
      QBLExtra.upsert updatedBl
      createReminder
        DVC.BusinessLicense
        updatedBl.driverId
        mId
        mOpCityId
        (Just $ updatedBl.id.getId)
        (Just updatedBl.licenseExpiry)
        Nothing
      when (docStatus == VALID) $
        updateFleetOwnerInfoOnDocApproval person $ \personId ->
          QFOIE.updateBusinessLicenseImageAndNumber (Just imageId.getId) (Just businessLicenseNumberEnc) personId
    Nothing -> whenCreateDocumentRequired mOpCityId (throwError (InternalError "Business License not found by image id")) $ do
      businessLicenseNumberEnc <- encrypt req.businessLicenseNumber
      now <- getCurrentTime
      uuid <- generateGUID
      QImage.updateVerificationStatusAndExpiry (Just docStatus) (Just req.licenseExpiry) DVC.BusinessLicense imageId
      let bl =
            DBL.BusinessLicense
              { documentImageId = imageId,
                driverId = driverId,
                id = uuid,
                licenseExpiry = req.licenseExpiry,
                licenseNumber = businessLicenseNumberEnc,
                verificationStatus = docStatus,
                merchantId = Just mId,
                merchantOperatingCityId = Just mOpCityId,
                createdAt = now,
                updatedAt = now
              }
      deleteInvalidDocumentOfDriver DVC.BusinessLicense driverId
      QBL.create bl
      createReminder
        DVC.BusinessLicense
        bl.driverId
        mId
        mOpCityId
        (Just $ bl.id.getId)
        (Just bl.licenseExpiry)
        Nothing
      when (docStatus == VALID) $
        updateFleetOwnerInfoOnDocApproval person $ \personId ->
          QFOIE.updateBusinessLicenseImageAndNumber (Just imageId.getId) (Just businessLicenseNumberEnc) personId

approveAndUpdatePan :: Common.PanApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdatePan req mId mOpCityId = do
  let imageId = Id req.documentImageId.getId
  panImage <- findApproveImage DVC.PanCard imageId
  let driverId = panImage.personId
  person <- validatePersonForDocumentApproval driverId mId
  panHash <- getDbHash req.panNumber
  panInfoList <- QPan.findAllByEncryptedPanNumber panHash
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mOpCityId.getId)
  case transporterConfig.allowDuplicatePan of
    Just False -> do
      let otherDriverIds = filter (/= driverId) (map (.driverId) panInfoList)
      unless (Kernel.Prelude.null otherDriverIds) $ throwError PanAlreadyLinked
    _ -> pure ()
  -- Fallback for re-upload: if no PAN row points to this image, recover the driver's existing PAN row
  mbPanByImage <- QPan.findByImageId imageId
  mbPan <- case mbPanByImage of
    Just _ -> pure mbPanByImage
    Nothing -> pure $ find (\p -> p.driverId == driverId) panInfoList
  -- Common approve-time checks: number mismatch, document linked to another driver, driver already linked
  validateDocumentApprovalChecks DVC.PanCard (Just req.panNumber) driverId (PanApproveData <$> mbPan)
  now <- getCurrentTime
  uuid <- generateGUID
  panNoEnc <- encrypt req.panNumber
  QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.PanCard
  case mbPan of
    Just pan -> do
      let updatedPan =
            pan{DPan.panCardNumber = panNoEnc,
                DPan.verificationStatus = VALID,
                DPan.docType = castReqTypeToDomain <$> req.docType,
                DPan.driverNameOnGovtDB = req.driverNameOnGovtDB,
                DPan.driverDob = req.driverDob,
                DPan.documentImageId1 = imageId,
                DPan.driverId = driverId
               }
      -- Clean up stale INVALID rows, then upsert (the driver's own row may be among the deleted)
      deleteInvalidDocumentOfDriver DVC.PanCard driverId
      QPan.upsert updatedPan
    Nothing -> do
      let pan =
            DPan.DriverPanCard
              { panCardNumber = panNoEnc,
                documentImageId1 = imageId,
                driverId = driverId,
                id = uuid,
                verificationStatus = VALID,
                rejectReason = Nothing,
                merchantId = Just mId,
                merchantOperatingCityId = Just mOpCityId,
                createdAt = now,
                updatedAt = now,
                consent = True,
                consentTimestamp = now,
                docType = castReqTypeToDomain <$> req.docType,
                documentImageId2 = Nothing,
                driverDob = req.driverDob,
                driverName = Just person.firstName,
                driverNameOnGovtDB = req.driverNameOnGovtDB,
                failedRules = [],
                verifiedBy = Just DPan.DASHBOARD,
                panAadhaarLinkage = Nothing
              }
      deleteInvalidDocumentOfDriver DVC.PanCard driverId
      QPan.create pan
  updateFleetOwnerInfoOnDocApproval person $ \personId ->
    QFOIE.updatePanImage (Just panNoEnc) (Just imageId.getId) personId
  STds.materializeTdsRateFor person

approveAndUpdateAadhaar :: Common.AadhaarApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdateAadhaar req mId mOpCityId = do
  let imageId = Id req.documentImageId.getId
      mbImageId2 = Id . (.getId) <$> req.documentImageId2
  images <- QImage.findImagesByIds (imageId : maybeToList mbImageId2)
  let findValidAadhaarImage imgId = do
        img <- find (\i -> i.id == imgId) images & fromMaybeM (ImageNotFound imgId.getId)
        unless (img.imageType == DVC.AadhaarCard) $
          throwError (InvalidRequest "Image type does not match the expected document type")
        pure img
  aadhaarImage <- findValidAadhaarImage imageId
  let driverId = aadhaarImage.personId
  whenJust mbImageId2 $ \backImageId -> do
    backImage <- findValidAadhaarImage backImageId
    unless (backImage.personId == driverId) $
      throwError (InvalidRequest "Aadhaar back image does not belong to this driver")
  person <- validatePersonForDocumentApproval driverId mId
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mOpCityId.getId)
  aadhaarHash <- getDbHash req.aadhaarNumber
  encryptedAadhaar <- encrypt req.aadhaarNumber
  aadhaarInfoList <- QAadhaarCard.findAllByEncryptedAadhaarNumber (Just aadhaarHash)
  case transporterConfig.allowDuplicateAadhaar of
    Just False -> do
      let otherDriverIds = filter (/= driverId) (map (.driverId) aadhaarInfoList)
      unless (Kernel.Prelude.null otherDriverIds) $ throwError AadhaarAlreadyLinked
    _ -> pure ()
  -- Fallback for re-upload: if no aadhaar row points to this image, recover the driver's existing row by aadhaar number.
  -- Aadhaar is driver-keyed (one record per driver), so also fall back to the primary key lookup to make sure an
  -- existing row with a different number resolves to an update instead of a duplicate create.
  mbAadhaarByImage <- QAadhaarCard.findByFrontImageId (Just imageId)
  mbAadhaar <- case mbAadhaarByImage of
    Just _ -> pure mbAadhaarByImage
    Nothing -> pure $ find (\a -> a.driverId == driverId) aadhaarInfoList
  -- Common approve-time checks: number mismatch, document linked to another driver, driver already linked
  validateDocumentApprovalChecks DVC.AadhaarCard (Just req.aadhaarNumber) driverId (AadhaarApproveData <$> mbAadhaar)
  QImage.updateVerificationStatusByIdAndType VALID imageId DVC.AadhaarCard
  whenJust mbImageId2 $ \backImageId ->
    QImage.updateVerificationStatusByIdAndType VALID backImageId DVC.AadhaarCard
  now <- getCurrentTime
  let maskedNumber = T.replicate (T.length req.aadhaarNumber - 4) "X" <> T.takeEnd 4 req.aadhaarNumber
  case mbAadhaar of
    Just aadhaar -> do
      let updatedAadhaar =
            aadhaar
              { DAadhaar.aadhaarNumber = Just encryptedAadhaar,
                DAadhaar.maskedAadhaarNumber = Just maskedNumber,
                DAadhaar.nameOnCard = req.nameOnCard <|> aadhaar.nameOnCard,
                DAadhaar.dateOfBirth = req.dateOfBirth <|> aadhaar.dateOfBirth,
                DAadhaar.address = req.address <|> aadhaar.address,
                DAadhaar.aadhaarFrontImageId = Just imageId,
                DAadhaar.aadhaarBackImageId = mbImageId2 <|> aadhaar.aadhaarBackImageId,
                DAadhaar.verificationStatus = VALID,
                DAadhaar.updatedAt = now,
                DAadhaar.driverId = driverId
              }
      -- Clean up stale INVALID rows, then upsert (the driver's own row may be among the deleted)
      deleteInvalidDocumentOfDriver DVC.AadhaarCard driverId
      QAadhaarCard.upsertAadhaarRecord updatedAadhaar
    Nothing -> do
      let aadhaarCard =
            DAadhaar.AadhaarCard
              { DAadhaar.driverId = driverId,
                DAadhaar.aadhaarNumber = Just encryptedAadhaar,
                DAadhaar.maskedAadhaarNumber = Just maskedNumber,
                DAadhaar.nameOnCard = req.nameOnCard,
                DAadhaar.dateOfBirth = req.dateOfBirth,
                DAadhaar.address = req.address,
                DAadhaar.verificationStatus = VALID,
                DAadhaar.rejectReason = Nothing,
                DAadhaar.consent = True,
                DAadhaar.consentTimestamp = now,
                DAadhaar.aadhaarFrontImageId = Just imageId,
                DAadhaar.aadhaarBackImageId = mbImageId2,
                DAadhaar.driverGender = Nothing,
                DAadhaar.driverImage = Nothing,
                DAadhaar.driverImagePath = Nothing,
                DAadhaar.merchantId = mId,
                DAadhaar.merchantOperatingCityId = mOpCityId,
                DAadhaar.createdAt = now,
                DAadhaar.updatedAt = now
              }
      deleteInvalidDocumentOfDriver DVC.AadhaarCard driverId
      QAadhaarCard.create aadhaarCard
  updateFleetOwnerInfoOnDocApproval person $ \personId ->
    QFOIE.updateAadhaarImage (Just encryptedAadhaar) (Just imageId.getId) ((.getId) <$> mbImageId2) personId

approveAndUpdateCommonDocument :: Common.CommonDocumentApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdateCommonDocument = approveAndUpdateCommonDocumentWithBackImage Nothing

approveAndUpdateCommonDocumentWithBackImage :: Maybe (Id DImage.Image) -> Common.CommonDocumentApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdateCommonDocumentWithBackImage mbBackImageId req _mId _mOpCityId = do
  let documentId = Id req.documentId.getId
  -- Get the existing document
  mbDocument <- QCommonDriverOnboardingDocuments.findById documentId
  document <- mbDocument & fromMaybeM (DocumentNotFound documentId.getId)

  -- Update document with new data if provided, otherwise just update verification status
  let approvedDocument = case req.updatedDocumentData of
        Just newData -> document {DCommonDoc.documentData = DCommonDocData.parseCommonDocumentDataSafe document.documentType newData, DCommonDoc.verificationStatus = VALID}
        Nothing -> document {DCommonDoc.verificationStatus = VALID}
      updatedDocument = approvedDocument {DCommonDoc.documentImageId2 = mbBackImageId <|> approvedDocument.documentImageId2}
      approvedData = DCommonDocData.renderCommonDocumentData updatedDocument.documentData
  SUniqueFields.claimUniqueFieldValues False document.merchantId document.merchantOperatingCityId document.driverId document.rcId document.documentType approvedData
    >>= SUniqueFields.throwIfUniqueFieldConflicts document.documentType
  QCommonDriverOnboardingDocuments.updateByPrimaryKey updatedDocument
  SUniqueFields.releaseUniqueFieldValues False document.merchantId document.merchantOperatingCityId document.driverId document.rcId document.documentType approvedData
  -- Keep image and common-doc statuses in sync for common document approvals.
  whenJust document.documentImageId $ \documentImageId ->
    QImage.updateVerificationStatusOnlyById VALID (Id documentImageId.getId)

  -- When approving BusinessLicense or TAXDetails (used for BID/VAT in international flow),
  -- also update the fleet_owner_information table.
  let finalDocData = updatedDocument.documentData
      mbIdentifier = extractIdentifierFromDocData finalDocData
  whenJust document.driverId $ \driverId -> do
    let personId = cast driverId
    case document.documentType of
      DVC.BusinessLicense ->
        whenJust mbIdentifier $ \identifierNumber -> do
          encNumber <- encrypt identifierNumber
          QFOIE.updateBusinessLicenseNumberById (Just encNumber) personId
      DVC.TAXDetails ->
        QFOIE.updateVatNumberById mbIdentifier personId
      DVC.PanCard -> whenJust (SDocRead.commonToDriverPanCard updatedDocument) $ \pan -> do
        person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
        updateFleetOwnerInfoOnDocApproval person $ \fleetOwnerId ->
          QFOIE.updatePanImage (Just pan.panCardNumber) (Just pan.documentImageId1.getId) fleetOwnerId
        STds.materializeTdsRateFor person
      DVC.GSTCertificate -> whenJust (SDocRead.commonToDriverGstin updatedDocument) $ \gst -> do
        person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
        updateFleetOwnerInfoOnDocApproval person $ \fleetOwnerId ->
          QFOIE.updateGstImage (Just gst.gstin) (Just gst.documentImageId1.getId) fleetOwnerId
      DVC.AadhaarCard -> whenJust (SDocRead.commonToAadhaarCard updatedDocument) $ \aadhaar ->
        whenJust aadhaar.aadhaarNumber $ \aadhaarNumber -> do
          person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
          updateFleetOwnerInfoOnDocApproval person $ \fleetOwnerId ->
            QFOIE.updateAadhaarImage (Just aadhaarNumber) ((.getId) <$> aadhaar.aadhaarFrontImageId) ((.getId) <$> aadhaar.aadhaarBackImageId) fleetOwnerId
      _ -> pure ()
  where
    extractIdentifierFromDocData :: DCommonDocData.CommonDocumentData -> Maybe Text
    extractIdentifierFromDocData docData = do
      let parsed = A.decode (BSL.fromStrict (TE.encodeUtf8 (DCommonDocData.renderCommonDocumentData docData))) :: Maybe A.Object
      parsed >>= DAKM.lookup (DAK.fromText "identifierNumber") >>= \case
        A.String s -> if T.null s then Nothing else Just s
        _ -> Nothing

rejectAndUpdateCommonDocument :: Common.CommonDocumentRejectDetails -> Id DMOC.MerchantOperatingCity -> Flow ()
rejectAndUpdateCommonDocument req _mOpCityId = do
  let documentId = Id req.documentId.getId
  -- Get the existing document
  mbDocument <- QCommonDriverOnboardingDocuments.findById documentId
  document <- mbDocument & fromMaybeM (DocumentNotFound documentId.getId)

  -- Update document with rejection status and reason
  let updatedDocument = document {DCommonDoc.verificationStatus = INVALID, DCommonDoc.rejectReason = Just req.reason}

  QCommonDriverOnboardingDocuments.updateByPrimaryKey updatedDocument
  SUniqueFields.releaseUniqueFieldValues True document.merchantId document.merchantOperatingCityId document.driverId document.rcId document.documentType (DCommonDocData.renderCommonDocumentData document.documentData)
  SUniqueFields.reclaimCurrentApprovedValues document.driverId document.rcId document.documentType
  whenJust document.documentImageId $ \imageId ->
    QImage.updateVerificationStatusAndFailureReason INVALID (ImageNotValid req.reason) imageId
  when (document.documentType == DVC.PanCard) $
    whenJust document.driverId $ \driverId -> do
      person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      STds.materializeTdsRateFor person
  whenJust ((,) <$> document.driverId <*> document.documentImageId) $ \(driverId, imageId) ->
    case document.documentType of
      DVC.GSTCertificate -> SVerifiedDoc.clearFleetOwnerGstOfImage driverId imageId
      DVC.PanCard -> SVerifiedDoc.clearFleetOwnerPanOfImage driverId imageId
      _ -> pure ()

approveAndUpdateUdyamDocument :: Common.UDYAMApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdateUdyamDocument req merchantId merchantOpCityId = do
  let imageId = Id req.documentImageId.getId
  udyamImage <- findApproveImage DVC.UDYAMCertificate imageId
  let driverId = udyamImage.personId
  STds.assertValidTdsRateFor merchantOpCityId driverId req.tdsRate
  mbUdyamByImage <- QUdyam.findByImageId imageId
  -- Fallback for re-upload-after-reject: the UDYAM row's documentImageId still points at the
  -- prior (rejected) image. Look up by udyam number hash to recover the existing row.
  mbUdyamResolved <- case mbUdyamByImage of
    Just _ -> pure mbUdyamByImage
    Nothing -> case req.udyamNumber of
      Just uNum -> do
        udyamHash <- getDbHash uNum
        listToMaybe <$> QUdyam.findAllByEncryptedUdyamNumber udyamHash
      Nothing -> pure Nothing
  -- Common approve-time checks: number mismatch, document linked to another driver, driver already linked
  validateDocumentApprovalChecks DVC.UDYAMCertificate req.udyamNumber driverId (UdyamApproveData <$> mbUdyamResolved)
  case mbUdyamResolved of
    Just udyam -> do
      storedUamNumber <- decrypt udyam.udyamNumber
      let uamNumber = fromMaybe storedUamNumber req.udyamNumber
      encryptedUam <- encrypt uamNumber
      let updatedUdyam =
            udyam
              { DUdyam.documentImageId = imageId,
                DUdyam.udyamNumber = encryptedUam,
                DUdyam.verificationStatus = VALID,
                DUdyam.rejectReason = Nothing,
                DUdyam.driverId = driverId
              }
      -- Clean up stale INVALID rows, then upsert (the driver's own row may be among the deleted)
      deleteInvalidDocumentOfDriver DVC.UDYAMCertificate driverId
      QUdyamExtra.upsert updatedUdyam
      QImage.updateVerificationStatusByIdAndType VALID imageId DVC.UDYAMCertificate
      whenJust req.tdsRate $ \rate ->
        STds.setTdsRateValidatedFor merchantOpCityId driverId True (Just rate)
    Nothing -> whenCreateDocumentRequired merchantOpCityId (pure ()) $ do
      uamNumber <- req.udyamNumber & fromMaybeM (InvalidRequest "udyamNumber is required for creating UDYAM document")
      encryptedUam <- encrypt uamNumber
      now <- getCurrentTime
      udyamId <- generateGUID
      let newUdyam =
            DUdyam.DriverUdyam
              { id = udyamId,
                driverId = driverId,
                documentImageId = imageId,
                udyamNumber = encryptedUam,
                verificationStatus = VALID,
                verifiedBy = Nothing,
                merchantId = Just merchantId,
                merchantOperatingCityId = Just merchantOpCityId,
                enterpriseName = Nothing,
                enterpriseType = Nothing,
                rejectReason = Nothing,
                createdAt = now,
                updatedAt = now
              }
      deleteInvalidDocumentOfDriver DVC.UDYAMCertificate driverId
      QUdyam.create newUdyam
      QImage.updateVerificationStatusByIdAndType VALID imageId DVC.UDYAMCertificate
      whenJust req.tdsRate $ \rate ->
        STds.setTdsRateValidatedFor merchantOpCityId driverId True (Just rate)

approveAndUpdateLdcDocument :: Common.LDCApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdateLdcDocument req _mId mOpCityId = do
  let imageId = Id req.documentImageId.getId
  image <- findApproveImage DVC.LDCCertificate imageId
  STds.assertValidTdsRateFor mOpCityId image.personId req.tdsRate
  QImage.updateVerificationStatusByIdAndType VALID imageId DVC.LDCCertificate
  let baseMeta =
        fromMaybe
          DImage.ImageMetadata
            { documentNumber = Nothing,
              nameOnCard = Nothing,
              dateOfBirth = Nothing,
              vehicleClass = Nothing,
              manufacturer = Nothing,
              vehicleModel = Nothing,
              fuelType = Nothing,
              colour = Nothing,
              chassisNumber = Nothing,
              engineNumber = Nothing,
              registrationDate = Nothing,
              ownerName = Nothing
            }
          image.metadata
      incomingLdcNumber =
        req.ldcNumber >>= \n ->
          let trimmed = T.strip n
           in if T.null trimmed then Nothing else Just trimmed
      mergedMeta = baseMeta {DImage.documentNumber = incomingLdcNumber <|> baseMeta.documentNumber}
  when (isJust mergedMeta.documentNumber) $ QImage.updateMetadata (Just mergedMeta) imageId
  whenJust req.tdsRate $ \rate ->
    STds.setTdsRateValidatedFor mOpCityId image.personId True (Just rate)

approveAndUpdateTanDocument :: Common.TANApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdateTanDocument req _mId mOpCityId = do
  let imageId = Id req.documentImageId.getId
  image <- findApproveImage DVC.TANCertificate imageId
  STds.assertValidTdsRateFor mOpCityId image.personId req.tdsRate
  QImage.updateVerificationStatusByIdAndType VALID imageId DVC.TANCertificate
  whenJust req.tdsRate $ \rate ->
    STds.setTdsRateValidatedFor mOpCityId image.personId True (Just rate)

castReqTypeToDomain :: Common.PanType -> DPan.PanType
castReqTypeToDomain = \case
  Common.INDIVIDUAL -> DPan.INDIVIDUAL
  Common.BUSINESS -> DPan.BUSINESS

handleMandatoryDocRejection :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DP.Person -> DVC.DocumentType -> Id DImage.Image -> Flow ()
handleMandatoryDocRejection _merchantId merchantOperatingCityId personId docType imageId = do
  docConfigs <-
    DocConfigs.findDocConfigs
      DocConfigs.DocConfigContext
        { merchantOperatingCityId = merchantOperatingCityId,
          requestorId = personId,
          docsRequired = DocConfigs.All,
          documentType = Just docType,
          vehicleCategory = Nothing
        }
  let blocksVerified = Kernel.Prelude.any (.isMandatory) docConfigs
      blocksEnabled = Kernel.Prelude.any (\cfg -> fromMaybe cfg.isMandatory cfg.isMandatoryForEnabling) docConfigs
  when (blocksEnabled || blocksVerified) $ do
    transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
    person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
    let isFleet = DCommon.checkFleetOwnerRole person.role
        enableBotFlow = transporterConfig.enableBotFlow == Just True
        unifiedRecompute = transporterConfig.unifiedOnboardingFlagsRecompute == Just True
        isVehicleDoc = docType `elem` QDVCExtra.defaultVehicleDocumentTypes
        separateEnablement = transporterConfig.separateDriverVehicleEnablement == Just True
        downgradePerson
          | isFleet =
            if unifiedRecompute
              then void $ SStatus.runRefreshOnboardingFlagsFleet (Just person) (Just transporterConfig) personId
              else
                if enableBotFlow
                  then when (blocksEnabled || blocksVerified) $ QFOI.updateFleetOwnerDowngradeStatus blocksEnabled blocksVerified personId
                  else when blocksVerified $ QFOI.updateFleetOwnerEnabledStatus False personId
          | otherwise =
            if unifiedRecompute
              then void $ SStatus.runRefreshOnboardingFlagsDriver (Just person) (Just transporterConfig) personId
              else
                if enableBotFlow
                  then SDO.applyDriverDocInvalidation transporterConfig personId blocksEnabled blocksVerified
                  else when blocksEnabled $ Analytics.updateEnabledVerifiedStateWithAnalytics Nothing transporterConfig personId False (Just False)
    if isVehicleDoc
      then do
        mbRcId <- resolveRcIdFromDocument docType imageId
        whenJust mbRcId $ \rcId -> do
          mbAssoc <- QRCAssoc.findActiveAssociationByRC rcId True
          whenJust mbAssoc $ \assoc -> when (assoc.driverId == personId) $ do
            QRCAssoc.deactivateRCForDriver False personId rcId
            QVehicle.deleteById personId
            unless separateEnablement downgradePerson
          when unifiedRecompute $
            void $ SStatus.runRefreshOnboardingFlagsVehicle (Just transporterConfig) rcId
      else downgradePerson

-- | A version's images as the row's (front, back) ids, oldest first; the sent image when the version is unknown.
versionImageIds :: Id DImage.Image -> [DImage.Image] -> (Id DImage.Image, Maybe (Id DImage.Image))
versionImageIds fallbackId images = case map (.id) images of
  (a : b : _) -> (a, Just b)
  [a] -> (a, Nothing)
  [] -> (fallbackId, Nothing)

resolveRcIdFromDocument :: DVC.DocumentType -> Id DImage.Image -> Flow (Maybe (Id DRC.VehicleRegistrationCertificate))
resolveRcIdFromDocument docType imageId = case docType of
  DVC.VehicleRegistrationCertificate -> do
    mbRc <- QRC.findByImageId imageId
    pure $ (.id) <$> mbRc
  DVC.VehiclePermit -> do
    mbPermit <- SDocRead.findVehiclePermitByImageId imageId
    pure $ (.rcId) <$> mbPermit
  DVC.VehicleFitnessCertificate -> do
    mbFc <- SDocRead.findVehicleFitnessCertificateByImageId imageId
    pure $ (.rcId) <$> mbFc
  DVC.VehicleInsurance -> do
    mbInsurance <- SDocRead.findVehicleInsuranceByImageId imageId
    pure $ (.rcId) <$> mbInsurance
  DVC.VehiclePUC -> do
    mbPuc <- SDocRead.findVehiclePUCByImageId imageId
    pure $ (.rcId) <$> mbPuc
  DVC.VehicleNOC -> do
    mbNoc <- SDocRead.findVehicleNOCByImageId imageId
    pure $ (.rcId) <$> mbNoc
  _ -> do
    mbImage <- QImage.findById imageId
    pure $ Id <$> (mbImage >>= (.rcId))

getImageIdsFromApproveDetails :: Common.ApproveDetails -> [Id Common.Image]
getImageIdsFromApproveDetails = \case
  Common.DL req -> [req.documentImageId]
  Common.RC req -> [req.documentImageId]
  Common.VehicleInsurance req -> [req.documentImageId]
  Common.VehiclePUC req -> [req.documentImageId]
  Common.VehiclePermit req -> [req.documentImageId]
  Common.VehicleFitnessCertificate req -> [req.documentImageId]
  Common.VehicleInspectionForm req -> [req.documentImageId]
  Common.Pan req -> [req.documentImageId]
  Common.NOC req -> [req.documentImageId]
  Common.BusinessLicenseImg req -> [req.documentImageId]
  Common.Aadhaar req -> req.documentImageId : maybeToList req.documentImageId2
  Common.UploadProfile imgId -> [imgId]
  Common.ProfilePhoto imgId -> [imgId]
  Common.VehicleFrontImg imgId -> [imgId]
  Common.VehicleBackImg imgId -> [imgId]
  Common.VehicleRightImg imgId -> [imgId]
  Common.VehicleLeftImg imgId -> [imgId]
  Common.VehicleFrontInteriorImg imgId -> [imgId]
  Common.VehicleBackInteriorImg imgId -> [imgId]
  Common.OdometerImg imgId -> [imgId]
  Common.LocalResidenceProofApprove req -> [req.documentImageId]
  Common.PoliceVerificationCertificateImg imgId -> [imgId]
  Common.BusinessAgreementImg imgId -> [imgId]
  Common.DriverVehicleNOCImg imgId -> [imgId]
  Common.SSNApprove _ -> []
  Common.CommonDocument _ -> []
  Common.UDYAMApprove req -> [req.documentImageId]
  Common.LDCApprove req -> [req.documentImageId]
  Common.GSTApprove req -> [req.documentImageId]
  Common.TANApprove req -> [req.documentImageId]

validatePersonForDocumentApproval :: Id DP.Person -> Id DM.Merchant -> Flow DP.Person
validatePersonForDocumentApproval personId merchantId = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  blocked <- case person.role of
    role | DCommon.checkFleetOwnerRole role -> do
      foi <- QFOI.findByPrimaryKey personId >>= fromMaybeM (PersonNotFound personId.getId)
      pure foi.blocked
    _ -> do
      driverInfo <- QDriverInfo.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
      pure driverInfo.blocked
  when blocked $ throwError AccountBlocked
  unless (merchantId == person.merchantId) $ throwError (PersonNotFound personId.getId)
  pure person

updateFleetOwnerInfoOnDocApproval :: DP.Person -> (Id DP.Person -> Flow ()) -> Flow ()
updateFleetOwnerInfoOnDocApproval person updateAction =
  when (DCommon.checkFleetOwnerRole person.role) $ updateAction person.id

approveAndUpdateLocalResidenceProof :: Common.LocalResidenceProofApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveAndUpdateLocalResidenceProof req merchantId merchantOperatingCityId = do
  let address = req.address
      addressState = req.state
      proofDocumentType = req.proofDocumentType
  let imageId = Id req.documentImageId.getId
  image <- findApproveImage DVC.LocalResidenceProof imageId
  QImage.updateVerificationStatusByIdAndType VALID imageId DVC.LocalResidenceProof
  now <- getCurrentTime
  person <- QPerson.findById image.personId >>= fromMaybeM (PersonNotFound image.personId.getId)
  if DCommon.checkFleetOwnerRole person.role
    then do
      void $ QFOI.findByPrimaryKey image.personId >>= fromMaybeM (FleetOwnerNotFound image.personId.getId)
      QFOI.updateLocalAddressDetails
        (Just address)
        (Just addressState)
        (Just (DDriver.castFromCommon proofDocumentType))
        image.personId
    else do
      mbInfo <- QDII.findByPrimaryKey image.personId
      case mbInfo of
        Just info ->
          QDII.updateByPrimaryKey info {DII.addressState = Just addressState, DII.addressDocumentType = Just (DDriver.castFromCommon proofDocumentType), DII.address = Just address, DII.updatedAt = now}
        Nothing ->
          QDII.create
            DII.DriverIdentityInfo
              { DII.driverId = image.personId,
                DII.merchantId = merchantId,
                DII.merchantOperatingCityId = merchantOperatingCityId,
                DII.addressState = Just addressState,
                DII.addressDocumentType = Just (DDriver.castFromCommon proofDocumentType),
                DII.address = Just address,
                DII.courtRecord = Nothing,
                DII.nomineeDob = Nothing,
                DII.nomineeName = Nothing,
                DII.nomineeRelationship = Nothing,
                DII.createdAt = now,
                DII.updatedAt = now
              }

approveDocumentImageId :: Common.ApproveDetails -> Maybe (Id Common.Image)
approveDocumentImageId = \case
  Common.Pan req -> Just req.documentImageId
  Common.Aadhaar req -> Just req.documentImageId
  Common.DL req -> Just req.documentImageId
  Common.UDYAMApprove req -> Just req.documentImageId
  Common.GSTApprove req -> Just req.documentImageId
  Common.VehicleInsurance req -> Just req.documentImageId
  Common.VehiclePUC req -> Just req.documentImageId
  Common.VehiclePermit req -> Just req.documentImageId
  Common.VehicleFitnessCertificate req -> Just req.documentImageId
  Common.NOC req -> Just req.documentImageId
  Common.BusinessLicenseImg req -> Just req.documentImageId
  _ -> Nothing

approveDocumentType :: Common.ApproveDetails -> Maybe DVC.DocumentType
approveDocumentType = \case
  Common.Pan _ -> Just DVC.PanCard
  Common.Aadhaar _ -> Just DVC.AadhaarCard
  Common.DL _ -> Just DVC.DriverLicense
  Common.UDYAMApprove _ -> Just DVC.UDYAMCertificate
  Common.GSTApprove _ -> Just DVC.GSTCertificate
  Common.VehicleInsurance _ -> Just DVC.VehicleInsurance
  Common.VehiclePUC _ -> Just DVC.VehiclePUC
  Common.VehiclePermit _ -> Just DVC.VehiclePermit
  Common.VehicleFitnessCertificate _ -> Just DVC.VehicleFitnessCertificate
  Common.NOC _ -> Just DVC.VehicleNOC
  Common.BusinessLicenseImg _ -> Just DVC.BusinessLicense
  _ -> Nothing

approvalStorageTarget :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Common.ApproveDetails -> Flow (Maybe (DImage.Image, SDO.DocumentStorage))
approvalStorageTarget merchantId merchantOpCityId approveReq =
  case approveDocumentImageId approveReq of
    Nothing -> pure Nothing
    Just imgId ->
      QImage.findById (Id imgId.getId) >>= \case
        Just image
          | image.merchantId == merchantId,
            maybe True (== merchantOpCityId) image.merchantOperatingCityId,
            approveDocumentType approveReq == Just image.imageType -> do
            storage <- imageDocumentStorage merchantOpCityId image
            pure $ Just (image, storage)
        _ -> pure Nothing

imageDocumentStorage :: Id DMOC.MerchantOperatingCity -> DImage.Image -> Flow SDO.DocumentStorage
imageDocumentStorage merchantOpCityId image = do
  mbRc <- maybe (pure Nothing) (QRC.findById . Id) image.rcId
  let mbVehicleCategory = mbRc >>= \rc -> rc.userPassedVehicleCategory <|> (castVehicleVariantToVehicleCategory <$> rc.vehicleVariant)
  documentStorageFor merchantOpCityId image.personId image.imageType mbVehicleCategory

hasApprovedCommonVersion :: DCommonDoc.CommonDriverOnboardingDocuments -> Flow Bool
hasApprovedCommonVersion document =
  case (QCommonDriverOnboardingDocumentsExtra.OwnedByRc <$> document.rcId) <|> (QCommonDriverOnboardingDocumentsExtra.OwnedByDriver <$> document.driverId) of
    Nothing -> pure False
    Just owner -> do
      mbCurrent <- QCommonDriverOnboardingDocumentsExtra.findCurrentVersionByOwnerAndDocumentType owner document.documentType
      pure $ (mbCurrent <&> (.verificationStatus)) == Just VALID

usesCommonDocumentFlow :: SDO.DocumentStorage -> DCommonDoc.CommonDriverOnboardingDocuments -> Bool
usesCommonDocumentFlow storage document = storage == SDO.CommonDocumentStorage || DCommonDocData.isOwnVerifiedData document.documentData

approveCommonDocumentOf :: Common.ApproveDetails -> DCommonDoc.CommonDriverOnboardingDocuments -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveCommonDocumentOf approveReq document merchantId merchantOpCityId = do
  when (document.documentType `elem` [DVC.PanCard, DVC.AadhaarCard, DVC.GSTCertificate, DVC.BusinessLicense]) $
    whenJust document.driverId $ \driverId -> void $ validatePersonForDocumentApproval driverId merchantId
  let mbUdyamReq = case approveReq of
        Common.UDYAMApprove req -> Just req
        _ -> Nothing
  whenJust ((,) <$> document.driverId <*> mbUdyamReq) $ \(driverId, req) -> STds.assertValidTdsRateFor merchantOpCityId driverId req.tdsRate
  mbApprovedData <- fmap (DCommonDocData.carryOverFields document.documentData) <$> approvedCommonDocumentData approveReq document.documentData
  let mbBackImageId = case approveReq of
        Common.Aadhaar req -> Id . (.getId) <$> req.documentImageId2
        _ -> Nothing
  whenJust mbBackImageId $ \backImageId -> do
    backImage <- QImage.findById backImageId >>= fromMaybeM (ImageNotFound backImageId.getId)
    unless (Just backImage.personId == document.driverId && backImage.imageType == document.documentType) $
      throwError (InvalidRequest "Aadhaar back image does not belong to this driver")
  approveAndUpdateCommonDocumentWithBackImage
    mbBackImageId
    Common.CommonDocumentApproveDetails {documentId = cast document.id, updatedDocumentData = DCommonDocData.renderCommonDocumentData <$> mbApprovedData}
    merchantId
    merchantOpCityId
  whenJust mbBackImageId $ \backImageId -> QImage.updateVerificationStatusByIdAndType VALID backImageId DVC.AadhaarCard
  case approveReq of
    Common.DL _ -> whenJust document.documentImageId2 $ \backImageId -> QImage.updateVerificationStatusByIdAndType VALID backImageId DVC.DriverLicense
    _ -> pure ()
  whenJust ((,) <$> document.driverId <*> (mbUdyamReq >>= (.tdsRate))) $ \(driverId, rate) -> STds.setTdsRateValidatedFor merchantOpCityId driverId True (Just rate)

approveNewCommonDocument :: Common.ApproveDetails -> DImage.Image -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveNewCommonDocument approveReq image merchantId merchantOpCityId = do
  documentData <-
    approvedCommonDocumentData approveReq (DCommonDocData.GenericData A.Null)
      >>= fromMaybeM (InvalidRequest $ show image.imageType <> " approval needs the document number to create its common document")
  mbRcId <- case (image.rcId, approvedRcNumber) of
    (Just rcId, _) -> pure (Just (Id rcId))
    (Nothing, Just rcNo) -> Just . (.id) <$> (QRC.findLastVehicleRCWrapper rcNo >>= fromMaybeM (InvalidRequest $ "RC not found for registrationNo: " <> rcNo))
    (Nothing, Nothing) -> pure Nothing
  documentId <- generateGUID
  now <- getCurrentTime
  let document =
        DCommonDoc.CommonDriverOnboardingDocuments
          { id = documentId,
            documentImageId = Just image.id,
            documentImageId2 = Nothing,
            documentType = image.imageType,
            driverId = Just image.personId,
            rcId = mbRcId,
            entityId = Nothing,
            documentData = documentData,
            rejectReason = Nothing,
            verificationStatus = Documents.MANUAL_VERIFICATION_REQUIRED,
            merchantOperatingCityId = merchantOpCityId,
            merchantId = merchantId,
            createdAt = now,
            updatedAt = now
          }
  QCommonDriverOnboardingDocuments.create document
  approveCommonDocumentOf approveReq document merchantId merchantOpCityId
  where
    approvedRcNumber = case approveReq of
      Common.VehiclePermit req -> Just req.rcNumber
      Common.VehiclePUC req -> Just req.rcNumber
      Common.VehicleFitnessCertificate req -> Just req.rcNumber
      Common.NOC req -> Just req.rcNumber
      _ -> Nothing

approvedCommonDocumentData :: Common.ApproveDetails -> DCommonDocData.CommonDocumentData -> Flow (Maybe DCommonDocData.CommonDocumentData)
approvedCommonDocumentData approveReq existing = case approveReq of
  Common.Pan req -> forM (nonBlankText req.panNumber) $ \panNumber -> do
    panNoEnc <- encrypt panNumber
    let previous = case existing of
          DCommonDocData.PanData pan -> Just pan
          _ -> Nothing
    pure . DCommonDocData.PanData $
      DCommonDocData.PanDocumentData
        { panNumber = SVerifiedDoc.encryptedDocumentValue panNoEnc,
          panType = (show . castReqTypeToDomain <$> req.docType) <|> (previous >>= (.panType)),
          nameOnCard = previous >>= (.nameOnCard),
          nameOnGovtDB = req.driverNameOnGovtDB <|> (previous >>= (.nameOnGovtDB)),
          dateOfBirth = req.driverDob <|> (previous >>= (.dateOfBirth)),
          verifiedBy = Just (show DPan.DASHBOARD),
          extraFields = previous >>= (.extraFields)
        }
  Common.GSTApprove req -> forM (nonBlankText req.gstNumber) $ \gstNumber -> do
    gstEnc <- encrypt gstNumber
    let previous = case existing of
          DCommonDocData.GstData gst -> Just gst
          _ -> Nothing
    pure . DCommonDocData.GstData $
      DCommonDocData.GstDocumentData
        { gstNumber = SVerifiedDoc.encryptedDocumentValue gstEnc,
          legalName = previous >>= (.legalName),
          tradeName = previous >>= (.tradeName),
          address = previous >>= (.address),
          constitutionOfBusiness = previous >>= (.constitutionOfBusiness),
          typeOfRegistration = previous >>= (.typeOfRegistration),
          panNumber = previous >>= (.panNumber),
          dateOfLiability = previous >>= (.dateOfLiability),
          validFrom = previous >>= (.validFrom),
          validUpto = previous >>= (.validUpto),
          isProvisional = previous >>= (.isProvisional),
          pincode = previous >>= (.pincode),
          stateName = previous >>= (.stateName),
          verifiedBy = Just (show DPan.DASHBOARD),
          extraFields = previous >>= (.extraFields)
        }
  Common.Aadhaar req -> forM (nonBlankText req.aadhaarNumber) $ \aadhaarNumber -> do
    encryptedAadhaar <- encrypt aadhaarNumber
    let previous = case existing of
          DCommonDocData.AadhaarData aadhaar -> Just aadhaar
          _ -> Nothing
    pure . DCommonDocData.AadhaarData $
      DCommonDocData.AadhaarDocumentData
        { aadhaarNumber = Just (SVerifiedDoc.encryptedDocumentValue encryptedAadhaar),
          maskedAadhaarNumber = Just (T.replicate (T.length aadhaarNumber - 4) "X" <> T.takeEnd 4 aadhaarNumber),
          nameOnCard = req.nameOnCard <|> (previous >>= (.nameOnCard)),
          dateOfBirth = req.dateOfBirth <|> (previous >>= (.dateOfBirth)),
          driverGender = previous >>= (.driverGender),
          address = req.address <|> (previous >>= (.address)),
          extraFields = previous >>= (.extraFields)
        }
  Common.DL req -> do
    let previous = case existing of
          DCommonDocData.DriverLicenseData dl -> Just dl
          _ -> Nothing
        hasCorrection = isJust req.driverDateOfBirth || isJust req.dateOfExpiry
    mbLicenseNumber <- case req.driverLicenseNumber >>= nonBlankText of
      Just dlNumber -> Just . SVerifiedDoc.encryptedDocumentValue <$> encrypt dlNumber
      Nothing -> pure $ if hasCorrection then previous >>= (.licenseNumber) else Nothing
    forM mbLicenseNumber $ \licenseNumber ->
      pure . DCommonDocData.DriverLicenseData $
        DCommonDocData.DlDocumentData
          { licenseNumber = Just licenseNumber,
            driverName = previous >>= (.driverName),
            driverDob = req.driverDateOfBirth <|> (previous >>= (.driverDob)),
            licenseExpiry = req.dateOfExpiry <|> (previous >>= (.licenseExpiry)),
            classOfVehicles = previous >>= (.classOfVehicles),
            dateOfIssue = previous >>= (.dateOfIssue),
            vehicleCategory = previous >>= (.vehicleCategory),
            extraFields = previous >>= (.extraFields)
          }
  Common.UDYAMApprove req -> forM (req.udyamNumber >>= nonBlankText) $ \uamNumber -> do
    encryptedUam <- encrypt uamNumber
    let previous = case existing of
          DCommonDocData.UdyamData udyam -> Just udyam
          _ -> Nothing
    pure . DCommonDocData.UdyamData $
      DCommonDocData.UdyamDocumentData
        { udyamNumber = SVerifiedDoc.encryptedDocumentValue encryptedUam,
          enterpriseName = previous >>= (.enterpriseName),
          enterpriseType = previous >>= (.enterpriseType),
          verificationProvider = previous >>= (.verificationProvider),
          extraFields = previous >>= (.extraFields)
        }
  Common.VehiclePermit req -> forM (nonBlankText req.permitNumber) $ \permitNumber -> do
    permitNumberEnc <- encrypt permitNumber
    let previous = case existing of
          DCommonDocData.PermitData permit -> Just permit
          _ -> Nothing
    pure . DCommonDocData.PermitData $
      DCommonDocData.PermitDocumentData
        { permitNumber = SVerifiedDoc.encryptedDocumentValue permitNumberEnc,
          permitExpiry = req.permitExpiry,
          regionCovered = req.regionCovered,
          issueDate = req.issueDate <|> (previous >>= (.issueDate)),
          nameOfPermitHolder = req.nameOfPermitHolder <|> (previous >>= (.nameOfPermitHolder)),
          purposeOfJourney = req.purposeOfJourney <|> (previous >>= (.purposeOfJourney)),
          extraFields = previous >>= (.extraFields)
        }
  Common.VehiclePUC req -> do
    pucNumberEnc <- mapM encrypt (nonBlankText req.pucNumber)
    let previous = case existing of
          DCommonDocData.PucData puc -> Just puc
          _ -> Nothing
    pure . Just . DCommonDocData.PucData $
      DCommonDocData.PucDocumentData
        { pucNumber = (SVerifiedDoc.encryptedDocumentValue <$> pucNumberEnc) <|> (previous >>= (.pucNumber)),
          pucExpiry = req.pucExpiry,
          testDate = req.testDate <|> (previous >>= (.testDate)),
          extraFields = previous >>= (.extraFields)
        }
  Common.VehicleInsurance req -> do
    let previous = case existing of
          DCommonDocData.InsuranceData insurance -> Just insurance
          _ -> Nothing
    policyNumberEnc <- mapM encrypt (req.policyNumber >>= nonBlankText)
    pure $ do
      policyNumber <- (SVerifiedDoc.encryptedDocumentValue <$> policyNumberEnc) <|> (previous <&> (.policyNumber))
      policyExpiry <- req.policyExpiry <|> (previous <&> (.policyExpiry))
      policyProvider <- (req.policyProvider >>= nonBlankText) <|> (previous <&> (.policyProvider))
      pure . DCommonDocData.InsuranceData $
        DCommonDocData.InsuranceDocumentData
          { policyNumber = policyNumber,
            policyExpiry = policyExpiry,
            policyProvider = policyProvider,
            insuredName = req.insuredName <|> (previous >>= (.insuredName)),
            issueDate = req.issueDate <|> (previous >>= (.issueDate)),
            limitsOfLiability = req.limitsOfLiability <|> (previous >>= (.limitsOfLiability)),
            extraFields = previous >>= (.extraFields)
          }
  Common.VehicleFitnessCertificate req -> forM (nonBlankText req.applicationNumber) $ \applicationNumber -> do
    applicationNumberEnc <- encrypt applicationNumber
    let previous = case existing of
          DCommonDocData.FitnessData fitness -> Just fitness
          _ -> Nothing
    pure . DCommonDocData.FitnessData $
      DCommonDocData.FitnessDocumentData
        { applicationNumber = SVerifiedDoc.encryptedDocumentValue applicationNumberEnc,
          fitnessExpiry = req.fitnessExpiry,
          categoryOfVehicle = req.categoryOfVehicle <|> (previous >>= (.categoryOfVehicle)),
          inspectingAuthority = req.inspectingAuthority <|> (previous >>= (.inspectingAuthority)),
          inspectingOn = req.inspectingOn <|> (previous >>= (.inspectingOn)),
          nextInspectionDate = req.nextInspectionDate <|> (previous >>= (.nextInspectionDate)),
          receiptDate = req.receiptDate <|> (previous >>= (.receiptDate)),
          extraFields = previous >>= (.extraFields)
        }
  Common.NOC req -> forM (nonBlankText req.nocNumber) $ \nocNumber -> do
    nocNumberEnc <- encrypt nocNumber
    pure . DCommonDocData.NocData $
      DCommonDocData.NocDocumentData
        { nocNumber = SVerifiedDoc.encryptedDocumentValue nocNumberEnc,
          nocExpiry = req.nocExpiry,
          extraFields = Nothing
        }
  Common.BusinessLicenseImg req ->
    pure $
      nonBlankText req.businessLicenseNumber <&> \licenseNumber ->
        DCommonDocData.BusinessLicenseData
          DCommonDocData.BusinessDocumentData
            { identifierNumber = licenseNumber,
              expiryDate = Just req.licenseExpiry
            }
  _ -> pure Nothing

nonBlankText :: Text -> Maybe Text
nonBlankText value = if T.null (T.strip value) then Nothing else Just value

handleApproveRequest :: Common.ApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
handleApproveRequest approveReq merchantId merchantOperatingCityId = do
  mbTarget <- approvalStorageTarget merchantId merchantOperatingCityId approveReq
  mbCommonDocument <- maybe (pure Nothing) (\(image, _) -> QCommonDriverOnboardingDocumentsExtra.findByAnyImageId image.id) mbTarget
  case (mbTarget, mbCommonDocument) of
    (Just (image, storage), Just document)
      | usesCommonDocumentFlow storage document ->
        doApproveWithRevert [Id image.id.getId] $
          approveCommonDocumentOf approveReq document merchantId merchantOperatingCityId
    (Just (image, SDO.ImageOnlyStorage), Nothing) -> QImage.updateVerificationStatusByIdAndType VALID image.id image.imageType
    (Just (image, SDO.CommonDocumentStorage), Nothing)
      | image.imageType `elem` DCommonDocData.verifiedFormatDocumentTypes ->
        doApproveWithRevert [Id image.id.getId] $
          approveNewCommonDocument approveReq image merchantId merchantOperatingCityId
    _ ->
      doApproveWithRevert (getImageIdsFromApproveDetails approveReq) $
        case approveReq of
          Common.DL dlReq -> approveAndUpdateDL merchantId merchantOperatingCityId dlReq
          Common.RC rcApproveReq -> approveAndUpdateRC rcApproveReq merchantId merchantOperatingCityId
          Common.VehicleInsurance vInsuranceReq -> approveAndUpdateInsurance vInsuranceReq merchantId merchantOperatingCityId
          Common.VehiclePUC pucReq -> approveAndUpdatePUC pucReq merchantId merchantOperatingCityId
          Common.VehiclePermit permitReq -> approveAndUpdatePermit permitReq merchantId merchantOperatingCityId
          Common.VehicleFitnessCertificate fitnessReq -> approveAndUpdateFitnessCertificate fitnessReq merchantId merchantOperatingCityId
          Common.UploadProfile imageId -> QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.UploadProfile
          Common.ProfilePhoto imageId -> QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.ProfilePhoto
          Common.VehicleInspectionForm req -> do
            QImage.updateVerificationStatusByIdAndType VALID (Id req.documentImageId.getId) DVC.VehicleInspectionForm
            QImage.updateDocumentExpiry req.dateOfExpiry (Id req.documentImageId.getId)
          Common.SSNApprove ssnNum -> do
            ssnEnc <- encrypt ssnNum
            QSSN.updateVerificationStatusAndReasonBySSN VALID Nothing (ssnEnc & hash)
          Common.NOC req -> approveAndUpdateNOC req merchantId merchantOperatingCityId
          Common.BusinessLicenseImg req -> approveAndUpdateBusinessLicense req merchantId merchantOperatingCityId
          Common.Pan req -> approveAndUpdatePan req merchantId merchantOperatingCityId
          Common.CommonDocument req -> approveAndUpdateCommonDocument req merchantId merchantOperatingCityId
          Common.Aadhaar req -> approveAndUpdateAadhaar req merchantId merchantOperatingCityId
          Common.VehicleFrontImg imageId -> QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.VehicleFront
          Common.VehicleBackImg imageId -> QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.VehicleBack
          Common.VehicleRightImg imageId -> QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.VehicleRight
          Common.VehicleLeftImg imageId -> QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.VehicleLeft
          Common.VehicleFrontInteriorImg imageId -> QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.VehicleFrontInterior
          Common.VehicleBackInteriorImg imageId -> QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.VehicleBackInterior
          Common.OdometerImg imageId -> QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.Odometer
          Common.LocalResidenceProofApprove req -> approveAndUpdateLocalResidenceProof req merchantId merchantOperatingCityId
          Common.PoliceVerificationCertificateImg imageId -> QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.PoliceVerificationCertificate
          Common.BusinessAgreementImg imageId -> QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.BusinessAgreement
          Common.DriverVehicleNOCImg imageId -> QImage.updateVerificationStatusByIdAndType VALID (Id imageId.getId) DVC.DriverVehicleNOC
          Common.UDYAMApprove req -> approveAndUpdateUdyamDocument req merchantId merchantOperatingCityId
          Common.LDCApprove req -> approveAndUpdateLdcDocument req merchantId merchantOperatingCityId
          Common.GSTApprove gstReq -> approveGST gstReq merchantId merchantOperatingCityId
          Common.TANApprove req -> approveAndUpdateTanDocument req merchantId merchantOperatingCityId

-- | On any exception from the approval action, mark the uploaded image(s) INVALID and re-throw
-- so the caller receives an error response. withTryCatch ensures the error is logged.
doApproveWithRevert :: [Id Common.Image] -> Flow () -> Flow ()
doApproveWithRevert imageIds action = do
  result <- withTryCatch "handleApproveRequest" action
  case result of
    Right () -> pure ()
    Left err -> do
      unless (null imageIds) $ do
        QImage.updateVerificationStatusByIds (Just INVALID) (map (Id . (.getId)) imageIds)
        void $ withTryCatch "doApproveWithRevert:dropImagesProcessingAccess" $ dropImagesProcessingAccess (map (Id . (.getId)) imageIds)
      throwM err

handleRejectRequest :: Common.RejectDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
handleRejectRequest rejectReq merchantId merchantOperatingCityId = do
  case rejectReq of
    Common.SSNReject ssnRejectReq -> rejectSSNAndSendNotification ssnRejectReq merchantOperatingCityId
    Common.ImageDocuments imageRejectReq -> do
      let imageId = Id imageRejectReq.documentImageId.getId
          reason = imageRejectReq.reason
      image <- QImage.findById imageId >>= fromMaybeM (ImageNotFound imageId.getId)
      -- DL/RC status lives on the row: the document counts as rejected only if the row is left without an approved version.
      storage <- imageDocumentStorage merchantOperatingCityId image
      mbCommonDocument <- mfilter (usesCommonDocumentFlow storage) <$> QCommonDriverOnboardingDocumentsExtra.findByAnyImageId imageId
      documentRejected <- case image.imageType of
        DVC.DriverLicense ->
          case mbCommonDocument of
            Just document -> do
              rejectAndUpdateCommonDocument Common.CommonDocumentRejectDetails {reason = reason, documentId = cast document.id} merchantOperatingCityId
              when (document.documentImageId /= Just imageId) $
                QImage.updateVerificationStatusAndFailureReason INVALID (ImageNotValid reason) imageId
              not <$> hasApprovedCommonVersion document
            Nothing -> rejectDriverLicenseImage image reason
        DVC.VehicleRegistrationCertificate -> rejectRcImage image reason
        _ ->
          case mbCommonDocument of
            Just document -> do
              rejectAndUpdateCommonDocument Common.CommonDocumentRejectDetails {reason = reason, documentId = cast document.id} merchantOperatingCityId
              when (document.documentImageId /= Just imageId) $
                QImage.updateVerificationStatusAndFailureReason INVALID (ImageNotValid reason) imageId
              not <$> hasApprovedCommonVersion document
            Nothing
              | storage == SDO.ImageOnlyStorage -> True <$ rejectImageWith reason imageId
              | otherwise -> True <$ rejectImageDocument imageRejectReq image
      when documentRejected $ do
        handleMandatoryDocRejection merchantId merchantOperatingCityId image.personId image.imageType imageId
        mbDriver <- QDriver.findById image.personId
        case mbDriver of
          Nothing -> logWarning $ "Driver not found for rejection notification, skipping: " <> image.personId.getId
          Just driver ->
            void $
              withTryCatch "ImageDocuments:sendRejectionNotification" $
                sendDocumentDecisionNotification merchantOperatingCityId image.imageType (DocumentRejected reason) driver
    Common.CommonDocumentReject commonRejectReq -> do
      let documentId = Id commonRejectReq.documentId.getId
      document <- QCommonDriverOnboardingDocuments.findById documentId >>= fromMaybeM (DocumentNotFound documentId.getId)
      rejectAndUpdateCommonDocument commonRejectReq merchantOperatingCityId
      -- Notify the driver only if the rejected version is the one that decides the document's status.
      mbCurrentVersion <-
        maybe (pure Nothing) (\owner -> QCommonDriverOnboardingDocumentsExtra.findCurrentVersionByOwnerAndDocumentType owner document.documentType) $
          QCommonDriverOnboardingDocumentsExtra.mkCommonDocumentOwner document.driverId document.rcId
      let documentRejected = ((.id) <$> mbCurrentVersion) == Just documentId
      when documentRejected $
        whenJust document.driverId $ \driverId -> do
          mbDriver <- QDriver.findById driverId
          case mbDriver of
            Nothing -> logWarning $ "Driver not found for rejection notification, skipping: " <> driverId.getId
            Just driver -> do
              let merchantOpCityId = document.merchantOperatingCityId
                  reason = commonRejectReq.reason
              void $
                withTryCatch "CommonDocumentReject:sendRejectionNotification" $
                  sendDocumentDecisionNotification merchantOpCityId document.documentType (DocumentRejected reason) driver
    Common.InspectionHubReject inspectionHubRejectReq -> do
      let requestId = Id inspectionHubRejectReq.requestId :: Id DOHR.OperationHubRequests
      request <- QOHR.findByPrimaryKey requestId >>= fromMaybeM (InternalError "Inspection hub request not found")
      unless (request.requestStatus == DOHR.APPROVED) $
        throwError (InvalidRequest "Inspection hub request is not in APPROVED state")
      now <- getCurrentTime
      QOHR.updateByPrimaryKey request {DOHR.requestStatus = DOHR.REJECTED, DOHR.remarks = Just inspectionHubRejectReq.reason, DOHR.updatedAt = now}
  where
    rejectImageWith reason imgId = do
      QImage.updateVerificationStatusAndFailureReason INVALID (ImageNotValid reason) imgId
      void $ withTryCatch "handleRejectRequest:dropImagesProcessingAccess" $ dropImagesProcessingAccess [imgId]

    rejectImageDocument imageRejectReq image = do
      let imageId = image.id
          reason = imageRejectReq.reason
          rejectImage = rejectImageWith reason
      case image.imageType of
        DVC.VehicleFitnessCertificate -> do
          rejectImage imageId
          QFC.updateVerificationStatus INVALID imageId
        DVC.VehicleInsurance -> do
          rejectImage imageId
          vInsurance <- QVI.findByImageId imageId
          whenJust vInsurance $ \_ ->
            QVI.updateVerificationStatusAndRejectReason INVALID reason Nothing imageId
        DVC.VehiclePermit -> do
          rejectImage imageId
          QVPermit.updateVerificationStatusByImageId INVALID imageId
        DVC.VehiclePUC -> do
          rejectImage imageId
          QVPUC.updateVerificationStatusByImageId INVALID imageId
        DVC.VehicleNOC -> do
          rejectImage imageId
          QVNOC.updateVerificationStatusByImageId INVALID imageId
        DVC.BusinessLicense -> do
          rejectImage imageId
          QBL.updateVerificationStatusByImageId INVALID imageId
        DVC.PanCard -> do
          rejectImage imageId
          QPan.updateVerificationStatusAndRejectReason INVALID (Just reason) imageId
          SVerifiedDoc.clearFleetOwnerPanOfImage image.personId imageId
          -- An invalidated PAN moves the person into the invalidPanTdsRate cohort.
          person <- QPerson.findById image.personId >>= fromMaybeM (PersonNotFound image.personId.getId)
          STds.materializeTdsRateFor person
        DVC.AadhaarCard -> do
          rejectImage imageId
          QAadhaarCard.updateVerificationStatusAndRejectReason INVALID (Just reason) image.personId
        DVC.GSTCertificate -> do
          rejectImage imageId
          QGstin.updateVerificationStatusAndRejectReason INVALID (Just reason) imageId
          SVerifiedDoc.clearFleetOwnerGstOfImage image.personId imageId
        DVC.LocalResidenceProof -> do
          rejectImage imageId
          person <- QPerson.findById image.personId >>= fromMaybeM (PersonNotFound image.personId.getId)
          if DCommon.checkFleetOwnerRole person.role
            then QFOI.updateLocalAddressDetails Nothing Nothing Nothing image.personId
            else QDII.updateLocalAddressDetails Nothing Nothing Nothing image.personId
        DVC.UDYAMCertificate -> do
          rejectImage imageId
          mbUdyam <- QUdyam.findByImageId imageId
          whenJust mbUdyam $ \udyam ->
            QUdyam.updateVerificationStatusAndRejectReason INVALID (Just reason) udyam.id
        DVC.LDCCertificate -> do
          -- LDC reject also resets the fleet owner's TDS: explicit rate from the request, else the configured default (mirrors approve)
          transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
          let mbTdsRate = imageRejectReq.tdsRate <|> ((.rate) <$> transporterConfig.taxConfig.defaultTdsRate)
          -- Validated before rejectImage for the same reason as the approve paths:
          -- a throw afterwards would leave the image rejected and the rate unchanged.
          whenJust mbTdsRate $ STds.assertValidTdsRate transporterConfig.taxConfig image.personId
          rejectImage imageId
          STds.setTdsRateValidatedWith transporterConfig.taxConfig image.personId True mbTdsRate
        _ -> rejectImage imageId

    -- Returns whether the document itself is now rejected.
    rejectDriverLicenseImage :: DImage.Image -> Text -> Flow Bool
    rejectDriverLicenseImage clickedImage reason = do
      -- The DL row only if its imageId1/imageId2 include the clicked image, i.e. the row holds the clicked version.
      mbDocRowHoldingClicked <- QDL.findByImageId clickedImage.id
      let docRowHoldingClickedImages = maybe [] (\dl -> dl.documentImageId1 : maybeToList dl.documentImageId2) mbDocRowHoldingClicked
      rejectClickedVersion clickedImage reason docRowHoldingClickedImages
      case mbDocRowHoldingClicked of
        Nothing -> pure False -- an older version was rejected; the row keeps the one it holds
        Just dl -> do
          driverDlImages <- QImage.findImagesByPersonAndType Nothing Nothing merchantId clickedImage.personId DVC.DriverLicense
          olderApprovedVersion docRowHoldingClickedImages driverDlImages >>= \case
            Just (front, back) -> False <$ moveDLToVersion dl front back -- row moves to it, stays VALID
            Nothing -> True <$ QDL.updateDocImageAndStatusById dl.id clickedImage.id INVALID reason -- nothing to fall back to

    -- Same shape for the RC row; its images are found by rcId (set at register/approve).
    rejectRcImage :: DImage.Image -> Text -> Flow Bool
    rejectRcImage clickedImage reason = do
      mbDocRowHoldingClicked <- QRC.findByAnyImageId clickedImage.id
      let docRowHoldingClickedImages = maybe [] (\rc -> rc.documentImageId : maybeToList rc.documentImageId2) mbDocRowHoldingClicked
      rejectClickedVersion clickedImage reason docRowHoldingClickedImages
      case mbDocRowHoldingClicked of
        Nothing -> pure False
        Just rc -> do
          vehicleRcImages <- QImage.findImagesByRCAndType merchantId (Just rc.id.getId) DVC.VehicleRegistrationCertificate Nothing
          olderApprovedVersion docRowHoldingClickedImages vehicleRcImages >>= \case
            Just (front, back) -> False <$ moveRCToVersion rc front back
            Nothing -> True <$ QRC.updateDocImageAndStatusById rc.id clickedImage.id INVALID reason

    -- The row takes the older version's images and the details that version was approved with. A driver has one
    -- licence number, so the number stays.
    moveDLToVersion :: DDL.DriverLicense -> Id DImage.Image -> Maybe (Id DImage.Image) -> Flow ()
    moveDLToVersion dl front back =
      SDocVersion.findVersionMetadata front >>= \case
        Just versionMetadata
          | Just (DDVM.DLMetadata dlMetadata) <- versionMetadata.metadata ->
            QDL.updateByPrimaryKey
              dl
                { DDL.documentImageId1 = front,
                  DDL.documentImageId2 = back,
                  DDL.driverDob = dlMetadata.driverDateOfBirth,
                  DDL.licenseExpiry = fromMaybe dl.licenseExpiry dlMetadata.dateOfExpiry,
                  DDL.verificationStatus = VALID,
                  DDL.rejectReason = Nothing,
                  DDL.rejectReasonKey = Nothing
                }
        _ -> QDL.updateDocImagesAndMarkValidById dl.id front back

    -- Same for the RC row; its number names the vehicle, so it stays too.
    moveRCToVersion :: DRC.VehicleRegistrationCertificate -> Id DImage.Image -> Maybe (Id DImage.Image) -> Flow ()
    moveRCToVersion rc front back =
      SDocVersion.findVersionMetadata front >>= \case
        Just versionMetadata
          | Just (DDVM.RCMetadata rcMetadata) <- versionMetadata.metadata ->
            QRC.updateByPrimaryKey
              rc
                { DRC.documentImageId = front,
                  DRC.documentImageId2 = back,
                  DRC.fitnessExpiry = fromMaybe rc.fitnessExpiry rcMetadata.fitnessExpiry,
                  DRC.vehicleVariant = rcMetadata.vehicleVariant,
                  DRC.vehicleManufacturer = rcMetadata.vehicleManufacturer,
                  DRC.vehicleModel = rcMetadata.vehicleModel,
                  DRC.vehicleModelYear = rcMetadata.vehicleModelYear,
                  DRC.vehicleColor = rcMetadata.vehicleColor,
                  DRC.verificationStatus = VALID,
                  DRC.rejectReason = Nothing,
                  DRC.rejectReasonKey = Nothing
                }
        _ -> QRC.updateDocImagesAndMarkValidById rc.id front back

    -- Rejects every image of the clicked version. Images uploaded before versioning have no version id;
    -- for them the row's pair is the version, when the row holds the clicked image.
    rejectClickedVersion :: DImage.Image -> Text -> [Id DImage.Image] -> Flow ()
    rejectClickedVersion clickedImage reason docRowHoldingClickedImages = do
      versionImages <- QImage.findImageGroup clickedImage
      let toReject
            | isJust clickedImage.documentVersionId = map (.id) versionImages
            | null docRowHoldingClickedImages = [clickedImage.id]
            | otherwise = docRowHoldingClickedImages
      mapM_ (rejectImageWith reason) toReject

    -- The most recently approved version the row is not holding, as (front, back).
    olderApprovedVersion :: [Id DImage.Image] -> [DImage.Image] -> Flow (Maybe (Id DImage.Image, Maybe (Id DImage.Image)))
    olderApprovedVersion docRowHoldingClickedImages images =
      case newestApproved of
        Nothing -> pure Nothing
        Just img
          | hasNoVersionId img -> pure Nothing -- registered before versioning: its other side is unknown, so it never becomes current again
          | otherwise -> Just . versionImageIds img.id <$> QImage.findImageGroup img
      where
        approvedOthers = filter (\img -> img.verificationStatus == Just VALID && img.id `notElem` docRowHoldingClickedImages) images
        newestApproved = listToMaybe (sortOn (Down . (.updatedAt)) approvedOthers)
        hasNoVersionId img = isNothing img.documentVersionId

    rejectSSNAndSendNotification req _merchantOpCityId = do
      ssnEnc <- encrypt req.ssn
      QSSN.updateVerificationStatusAndReasonBySSN INVALID (Just req.reason) (ssnEnc & hash)
      ssnEntry <- QSSN.findBySSN (ssnEnc & hash) >>= fromMaybeM (InternalError "SSN not found by ssn no")
      driver <- QDriver.findById ssnEntry.driverId >>= fromMaybeM (PersonNotFound ssnEntry.driverId.getId)
      let reason = req.reason
      void $
        withTryCatch "SSNReject:sendRejectionNotification" $
          sendDocumentDecisionNotification _merchantOpCityId DVC.SocialSecurityNumber (DocumentRejected reason) driver

data DocumentDecision = DocumentApproved | DocumentRejected Text

replacePlaceholders :: Text -> Text -> Text -> Text
replacePlaceholders translatedDocType reason template = T.replace "{#docType#}" "" $ T.replace "{#documentType#}" translatedDocType $ T.replace "{#reason#}" reason template

fetchDocumentSmsTemplates :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Lang.Language -> DMM.MessageKey -> m (Text, Text)
fetchDocumentSmsTemplates merchantOpCityId language messageKey = do
  mbMerchantMessage <- QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId messageKey (Just language) Nothing Nothing
  case mbMerchantMessage of
    Just mm -> pure ("", mm.message)
    Nothing -> do
      mbTitle <- storedText <$> CQTranslations.findTextByKey (Just merchantOpCityId) language (DocumentDecision_Title messageKey)
      mbBody <- storedText <$> CQTranslations.findTextByKey (Just merchantOpCityId) language (DocumentDecision_Body messageKey)
      pure $ fromMaybe ("", "") ((,) <$> mbTitle <*> mbBody)

fetchDocumentPushTemplates :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Lang.Language -> Maybe Lang.Language -> DMM.MessageKey -> m (Text, Text)
fetchDocumentPushTemplates merchantOpCityId language mbLanguage messageKey = do
  mbPN <- CPN.findMatchingMerchantPNByKey merchantOpCityId (DriverPush_DocumentDecision messageKey) Nothing Nothing mbLanguage Nothing
  case mbPN of
    Just pn -> pure (pn.title, pn.body)
    Nothing -> fetchDocumentSmsTemplates merchantOpCityId language messageKey

-- | Text comes only from the configured templates; an empty template means the city has not
--   configured that channel, and the caller skips it.
buildPushMessages :: Text -> Text -> (Text, Text) -> (Text, Text)
buildPushMessages translatedDocType reason (titleTemplate, bodyTemplate) =
  (replacePlaceholders translatedDocType reason titleTemplate, replacePlaceholders translatedDocType reason bodyTemplate)

buildSmsMessage :: Text -> Text -> (Text, Text) -> Text
buildSmsMessage translatedDocType reason (titleTemplate, bodyTemplate) =
  replacePlaceholders translatedDocType reason (if T.null bodyTemplate then titleTemplate else bodyTemplate)

sendDocumentSms :: (CacheFlow m r, EsqDBFlow m r, ServiceFlow m r, HasFlowEnv m r '["smsCfg" ::: SmsConfig]) => Id DMOC.MerchantOperatingCity -> Text -> DP.Person -> m ()
sendDocumentSms merchantOpCityId smsBody driver = do
  mbMobileNumber <- mapM decrypt driver.mobileNumber
  case mbMobileNumber of
    Nothing -> logWarning $ "Cannot send document SMS: mobile number missing for driver " <> driver.id.getId
    Just mobileNumber -> do
      logDebug $ "Sending SMS - Driver: " <> driver.id.getId <> ", Language: " <> show driver.language <> ", Message: " <> smsBody
      smsCfg <- asks (.smsCfg)
      let countryCode = fromMaybe "+91" driver.mobileCountryCode
          phoneNumber = countryCode <> mobileNumber
          sender = smsCfg.sender
          templateId = "" -- no dedicated template; send plain text
      Sms.sendSMS driver.merchantId merchantOpCityId (Sms.SendSMSReq (Sms.prebuiltSmsBody smsBody) phoneNumber sender templateId Nothing) >>= Sms.checkSmsResult

isDashboardSmsEnabled :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> m Bool
isDashboardSmsEnabled merchantOpCityId =
  getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
    >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
    <&> (.enableDashboardSms)

sendDocumentDecisionNotification :: (CacheFlow m r, EsqDBFlow m r, EncFlow m r, ServiceFlow m r, HasFlowEnv m r '["smsCfg" ::: SmsConfig], Redis.HedisLTSFlowEnv r) => Id DMOC.MerchantOperatingCity -> DVC.DocumentType -> DocumentDecision -> DP.Person -> m ()
sendDocumentDecisionNotification merchantOpCityId docType decision driver = do
  let (messageKey, fcmType, reason) = case decision of
        DocumentRejected r -> (DMM.DOCUMENT_INVALID, FCM.DOCUMENT_INVALID, r)
        DocumentApproved -> (DMM.DOCUMENT_VALID, FCM.DRIVER_NOTIFY, "")
      language = fromMaybe Lang.ENGLISH driver.language
  translatedDocType <- SDO.translateDocumentType merchantOpCityId language docType
  pushTemplates <- fetchDocumentPushTemplates merchantOpCityId language driver.language messageKey
  smsTemplates <- fetchDocumentSmsTemplates merchantOpCityId language messageKey
  let (title, body) = buildPushMessages translatedDocType reason pushTemplates
      smsBody = buildSmsMessage translatedDocType reason smsTemplates
  if T.null body
    then logInfo $ "Skipping " <> show messageKey <> " push for " <> driver.id.getId <> ": no template configured"
    else Notify.notifyDriver merchantOpCityId fcmType (Notify.prebuiltPushContent title body) driver driver.deviceToken
  smsEnabled <- isDashboardSmsEnabled merchantOpCityId
  when smsEnabled $
    if T.null smsBody
      then logInfo $ "Skipping " <> show messageKey <> " SMS for " <> driver.id.getId <> ": no template configured"
      else sendDocumentSms merchantOpCityId smsBody driver

postDriverRegistrationDocumentsUpdate :: ShortId DM.Merchant -> Context.City -> Common.UpdateDocumentRequest -> Flow Common.UpdateDocumentResp
postDriverRegistrationDocumentsUpdate _merchantShortId _opCity _req = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  let updateAndFetchEnabled mbPersonId = case mbPersonId of
        Just personId -> do
          person <- QDriver.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
          let refresh =
                if DCommon.checkFleetOwnerRole person.role
                  then SStatus.runRefreshOnboardingFlagsFleet (Just person) Nothing personId
                  else SStatus.runRefreshOnboardingFlagsDriver (Just person) Nothing personId
          result <- withTryCatch "updateAndFetchEnabled:refreshOnboardingFlags" $ fromMaybe False <$> refresh
          case result of
            Right isEnabled -> pure isEnabled
            Left e -> do
              logError $ "updateAndFetchEnabled:refreshOnboardingFlags failed for personId=" <> personId.getId <> ", error=" <> show e <> " — falling back to current enabled flag without refreshing docs_verification_status"
              if DCommon.checkFleetOwnerRole person.role
                then do
                  fleetOwnerInfo <- QFOI.findByPrimaryKey personId >>= fromMaybeM (PersonNotFound personId.getId)
                  pure fleetOwnerInfo.enabled
                else do
                  driverInfo <- QDriverInfo.findById personId >>= fromMaybeM DriverInfoNotFound
                  pure driverInfo.enabled
        Nothing -> pure False
      refreshVehicleDocsStatus mbRcId =
        whenJust mbRcId $ \rcId ->
          void $
            withTryCatch
              "refreshVehicleDocsVerificationStatusForRC:postDriverRegistrationDocumentsUpdate"
              (void $ SStatus.runRefreshOnboardingFlagsVehicle Nothing rcId)
      resolvePersonIdViaRc mbRcId = do
        case mbRcId of
          Nothing -> pure Nothing
          Just rcId -> do
            -- Try driver-RC association first
            mbDriverAssoc <- QRCAssoc.findActiveAssociationByRC rcId True
            case mbDriverAssoc of
              Just assoc -> pure $ Just assoc.driverId
              Nothing -> do
                -- Fallback: Try fleet-RC association for fleet-uploaded vehicles
                rc <- QRC.findById rcId
                case rc of
                  Just rcRecord -> do
                    -- Get person who uploaded the RC image
                    mbImage <- QImage.findById rcRecord.documentImageId
                    case mbImage of
                      Just image -> pure $ Just image.personId
                      Nothing -> pure Nothing
                  Nothing -> pure Nothing
  let mkUpdateResp mbPersonId enabled =
        Common.UpdateDocumentResp
          { result = "Success",
            personId = cast @DP.Person @Common.Driver <$> mbPersonId,
            enabled = enabled
          }
      processPostUpdate mbPersonIdRaw mbRcId = do
        mbPersonId <- maybe (resolvePersonIdViaRc mbRcId) (pure . Just) mbPersonIdRaw
        refreshVehicleDocsStatus mbRcId
        enabled <- updateAndFetchEnabled mbPersonId
        pure $ mkUpdateResp mbPersonId enabled
  case _req of
    Common.Approve approveReq -> do
      handleApproveRequest approveReq merchant.id merchantOpCityId
      whenJust (listToMaybe (getImageIdsFromApproveDetails approveReq)) $ \imgId -> do
        mbImage <- QImage.findById (Id imgId.getId)
        whenJust mbImage $ \image -> do
          person <- QPerson.findById image.personId >>= fromMaybeM (PersonNotFound image.personId.getId)
          when (DCommon.checkFleetOwnerRole person.role) $
            void $ DRegistrationV2.enableFleetIfPossible image.personId Nothing (DRegistrationV2.castRoleToFleetType person.role) merchantOpCityId Nothing
      mbPersonIdRaw <- getApproveTargetPersonId approveReq
      mbRcId <- getApproveTargetRcId approveReq
      resp <- processPostUpdate mbPersonIdRaw mbRcId
      mbDocType <- getApproveTargetDocumentType approveReq
      mbDriver <- maybe (pure Nothing) QDriver.findById (cast @Common.Driver @DP.Person <$> resp.personId)
      case (mbDocType, mbDriver) of
        (Just docType, Just driver) ->
          void $
            withTryCatch "Approve:sendDocumentDecisionNotification" $
              sendDocumentDecisionNotification merchantOpCityId docType DocumentApproved driver
        _ -> logWarning "Skipping approval notification: driver or document type not resolved"
      pure resp
    Common.Reject rejectReq -> do
      mbPersonIdRaw <- getRejectTargetPersonId rejectReq
      whenJust mbPersonIdRaw $ \personId -> do
        mbDocType <- getRejectTargetDocumentType rejectReq
        isMandatoryDoc <- case mbDocType of
          Just docType -> do
            docConfigs <-
              DocConfigs.findDocConfigs
                DocConfigs.DocConfigContext
                  { merchantOperatingCityId = merchantOpCityId,
                    requestorId = personId,
                    docsRequired = DocConfigs.All,
                    documentType = Just docType,
                    vehicleCategory = Nothing
                  }
            pure $ Kernel.Prelude.any (\config -> fromMaybe config.isMandatory config.isMandatoryForEnabling) docConfigs
          Nothing -> pure False
        when isMandatoryDoc $ AC.guardNoLiveRideByDriver personId
      handleRejectRequest rejectReq merchant.id merchantOpCityId
      mbRcId <- getRejectTargetRcId rejectReq
      processPostUpdate mbPersonIdRaw mbRcId
  where
    isVehicleDocType :: DVC.DocumentType -> Bool
    isVehicleDocType docType = docType `elem` QDVCExtra.defaultVehicleDocumentTypes

    getApproveTargetRcId :: Common.ApproveDetails -> Flow (Maybe (Id DRC.VehicleRegistrationCertificate))
    getApproveTargetRcId = \case
      Common.RC req -> resolveRcIdFromDocument DVC.VehicleRegistrationCertificate (Id req.documentImageId.getId)
      Common.VehicleInsurance req -> resolveRcIdFromDocument DVC.VehicleInsurance (Id req.documentImageId.getId)
      Common.VehiclePUC req -> resolveRcIdFromDocument DVC.VehiclePUC (Id req.documentImageId.getId)
      Common.VehiclePermit req -> resolveRcIdFromDocument DVC.VehiclePermit (Id req.documentImageId.getId)
      Common.VehicleFitnessCertificate req -> resolveRcIdFromDocument DVC.VehicleFitnessCertificate (Id req.documentImageId.getId)
      Common.NOC req -> resolveRcIdFromDocument DVC.VehicleNOC (Id req.documentImageId.getId)
      Common.CommonDocument req -> do
        mbDoc <- QCommonDriverOnboardingDocuments.findById (Id req.documentId.getId)
        case mbDoc of
          Just doc | isVehicleDocType doc.documentType ->
            case doc.rcId of
              Just rcId -> pure (Just rcId)
              Nothing -> maybe (pure Nothing) (resolveRcIdFromDocument doc.documentType) doc.documentImageId
          _ -> pure Nothing
      req
        | (imgId : _) <- getImageIdsFromApproveDetails req -> do
          mbImage <- QImage.findById (Id imgId.getId)
          case mbImage of
            Just image | isVehicleDocType image.imageType -> resolveRcIdFromDocument image.imageType (Id imgId.getId)
            _ -> pure Nothing
      _ -> pure Nothing

    getRejectTargetRcId :: Common.RejectDetails -> Flow (Maybe (Id DRC.VehicleRegistrationCertificate))
    getRejectTargetRcId = \case
      Common.ImageDocuments imgReq -> do
        let imageId = Id imgReq.documentImageId.getId
        mbImage <- QImage.findById imageId
        case mbImage of
          Just image | isVehicleDocType image.imageType -> resolveRcIdFromDocument image.imageType imageId
          _ -> pure Nothing
      Common.CommonDocumentReject req -> do
        mbDoc <- QCommonDriverOnboardingDocuments.findById (Id req.documentId.getId)
        case mbDoc of
          Just doc | isVehicleDocType doc.documentType ->
            case doc.rcId of
              Just rcId -> pure (Just rcId)
              Nothing -> maybe (pure Nothing) (resolveRcIdFromDocument doc.documentType) doc.documentImageId
          _ -> pure Nothing
      _ -> pure Nothing

    getApproveTargetPersonId :: Common.ApproveDetails -> Flow (Maybe (Id DP.Person))
    getApproveTargetPersonId = \case
      Common.CommonDocument req -> do
        mbDoc <- QCommonDriverOnboardingDocuments.findById (Id req.documentId.getId)
        case mbDoc of
          Just doc -> case doc.driverId of
            Just personId -> pure (Just personId)
            Nothing -> do
              case doc.documentImageId of
                Just imageId -> do
                  mbImage <- QImage.findById imageId
                  pure $ (.personId) <$> mbImage
                Nothing -> pure Nothing
          Nothing -> pure Nothing
      Common.SSNApprove ssnNum -> do
        ssnEnc <- encrypt ssnNum
        mbSsn <- QSSN.findBySSN (ssnEnc & hash)
        pure $ (.driverId) <$> mbSsn
      Common.UDYAMApprove req -> do
        mbImage <- QImage.findById (Id req.documentImageId.getId)
        pure $ (.personId) <$> mbImage
      Common.LDCApprove req -> do
        mbImage <- QImage.findById (Id req.documentImageId.getId)
        pure $ (.personId) <$> mbImage
      Common.TANApprove req -> do
        mbImage <- QImage.findById (Id req.documentImageId.getId)
        pure $ (.personId) <$> mbImage
      req
        | (imgId : _) <- getImageIdsFromApproveDetails req -> do
          mbImage <- QImage.findById (Id imgId.getId)
          pure $ (.personId) <$> mbImage
      _ -> pure Nothing

    getApproveTargetDocumentType :: Common.ApproveDetails -> Flow (Maybe DVC.DocumentType)
    getApproveTargetDocumentType = \case
      Common.CommonDocument req -> do
        mbDoc <- QCommonDriverOnboardingDocuments.findById (Id req.documentId.getId)
        pure $ (.documentType) <$> mbDoc
      Common.SSNApprove _ -> pure (Just DVC.SocialSecurityNumber)
      req
        | (imgId : _) <- getImageIdsFromApproveDetails req -> do
          mbImage <- QImage.findById (Id imgId.getId)
          pure $ (.imageType) <$> mbImage
      _ -> pure Nothing

    -- Document type of the rejected doc, used to gate the onRide guard to mandatory docs only.
    getRejectTargetDocumentType :: Common.RejectDetails -> Flow (Maybe DVC.DocumentType)
    getRejectTargetDocumentType = \case
      Common.ImageDocuments imgReq -> do
        mbImage <- QImage.findById (Id imgReq.documentImageId.getId)
        pure $ (.imageType) <$> mbImage
      Common.CommonDocumentReject req -> do
        mbDoc <- QCommonDriverOnboardingDocuments.findById (Id req.documentId.getId)
        pure $ (.documentType) <$> mbDoc
      Common.SSNReject _ -> pure (Just DVC.SocialSecurityNumber)
      Common.InspectionHubReject _ -> pure (Just DVC.InspectionHub)

    getRejectTargetPersonId :: Common.RejectDetails -> Flow (Maybe (Id DP.Person))
    getRejectTargetPersonId = \case
      Common.CommonDocumentReject req -> do
        let documentId = Id req.documentId.getId
        mbDocument <- QCommonDriverOnboardingDocuments.findById documentId
        case mbDocument of
          Just doc -> case doc.driverId of
            Just personId -> pure (Just personId)
            Nothing -> do
              case doc.documentImageId of
                Just imageId -> do
                  mbImage <- QImage.findById imageId
                  pure $ (.personId) <$> mbImage
                Nothing -> pure Nothing
          Nothing -> pure Nothing
      Common.ImageDocuments imgReq -> do
        let imageId = Id imgReq.documentImageId.getId
        mbImage <- QImage.findById imageId
        pure $ (.personId) <$> mbImage
      Common.SSNReject req -> do
        ssnEnc <- encrypt req.ssn
        mbSsnEntry <- QSSN.findBySSN (ssnEnc & hash)
        pure $ (.driverId) <$> mbSsnEntry
      Common.InspectionHubReject req -> do
        let requestId = Id req.requestId :: Id DOHR.OperationHubRequests
        mbRequest <- QOHR.findByPrimaryKey requestId
        pure $ (.driverId) =<< mbRequest

approveGST :: Common.GSTApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
approveGST req = upsertGST VALID req

upsertGST :: VerificationStatus -> Common.GSTApproveDetails -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
upsertGST docStatus req merchantId merchantOperatingCityId = do
  let fleetOwnerId = cast req.fleetOwnerId :: Id DP.Person
      imageId = Id req.documentImageId.getId
  gstImage <- findApproveImage DVC.GSTCertificate imageId
  when (gstImage.personId /= fleetOwnerId) $
    throwError (InvalidRequest "Image does not belong to the provided fleet owner")
  person <- validatePersonForDocumentApproval fleetOwnerId merchantId
  mbGstByImage <- QGstin.findByImageId imageId
  -- Fallback for re-upload: GST row's documentImageId1 still points to the prior (rejected) image.
  -- Recover the fleet owner's existing GST row via driverId lookup.
  mbGstin <- case mbGstByImage of
    Just _ -> pure mbGstByImage
    Nothing -> QGstin.findByDriverId fleetOwnerId
  -- Common approve-time checks: number mismatch, document linked to another driver, driver already linked
  validateDocumentApprovalChecks DVC.GSTCertificate (Just req.gstNumber) fleetOwnerId (GstApproveData <$> mbGstin)
  QImage.updateVerificationStatusByIdAndType docStatus imageId DVC.GSTCertificate
  gstEnc <- encrypt req.gstNumber
  now <- getCurrentTime
  uuid <- generateGUID
  case mbGstin of
    Just gstin -> do
      let updatedGstin =
            gstin
              { DGstin.gstin = gstEnc,
                DGstin.verificationStatus = docStatus,
                DGstin.verifiedBy = Just DPan.DASHBOARD,
                DGstin.updatedAt = now,
                DGstin.driverId = fleetOwnerId,
                DGstin.documentImageId1 = imageId
              }
      -- Clean up stale INVALID rows, then upsert (the fleet owner's own row may be among the deleted)
      deleteInvalidDocumentOfDriver DVC.GSTCertificate fleetOwnerId
      QGstin.upsertGstinRecord updatedGstin
    Nothing -> do
      let gstin =
            DGstin.DriverGstin
              { DGstin.id = uuid,
                DGstin.driverId = fleetOwnerId,
                DGstin.documentImageId1 = imageId,
                DGstin.documentImageId2 = Nothing,
                DGstin.gstin = gstEnc,
                DGstin.verificationStatus = docStatus,
                DGstin.rejectReason = Nothing,
                DGstin.verifiedBy = Just DPan.DASHBOARD,
                DGstin.driverName = Nothing,
                DGstin.legalName = Nothing,
                DGstin.tradeName = Nothing,
                DGstin.address = Nothing,
                DGstin.constitutionOfBusiness = Nothing,
                DGstin.dateOfLiability = Nothing,
                DGstin.isProvisional = Nothing,
                DGstin.panNumber = Nothing,
                DGstin.typeOfRegistration = Nothing,
                DGstin.validFrom = Nothing,
                DGstin.validUpto = Nothing,
                DGstin.merchantId = Just merchantId,
                DGstin.merchantOperatingCityId = Just merchantOperatingCityId,
                DGstin.createdAt = now,
                DGstin.updatedAt = now,
                pincode = Nothing,
                stateName = Nothing
              }
      deleteInvalidDocumentOfDriver DVC.GSTCertificate fleetOwnerId
      QGstin.create gstin
  when (docStatus == VALID) $
    updateFleetOwnerInfoOnDocApproval person $ \personId ->
      QFOIE.updateGstImage (Just gstEnc) (Just imageId.getId) personId

convertVerifyOtp :: AadhaarVerificationResp -> Common.GenerateAadhaarOtpRes
convertVerifyOtp AadhaarVerificationResp {..} = Common.GenerateAadhaarOtpRes {..}

convertSubmitOtp :: AadhaarOtpVerifyRes -> Common.VerifyAadhaarOtpRes
convertSubmitOtp AadhaarOtpVerifyRes {..} = Common.VerifyAadhaarOtpRes {..}

getDriverRegistrationVerificationStatus :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> UTCTime -> UTCTime -> Int -> Int -> Common.DocumentType -> Common.ServiceType -> Flow Common.VerificationStatusListResponse
getDriverRegistrationVerificationStatus _merchantShortId _opCity driverId fromDate toDate limit offset documentType serviceType = do
  let personId = cast @Common.Driver @DP.Person driverId
  _ <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  logDebug $ "serviceType: " <> show serviceType
  logDebug $ "documentType: " <> show documentType
  logDebug $ "personId: " <> show personId
  verificationStatuses <- case serviceType of
    Common.HyperVerge -> do
      entries <- HVQuery.findLatestByDriverIdAndDocType limit offset personId (mapDocumentType documentType) fromDate toDate
      pure $ map (\entry -> convertToVerificationStatusItem entry.status entry.hypervergeResponse entry.retryCount entry.requestId entry.createdAt) entries
    Common.Idfy -> do
      entries <- IDQuery.findLatestByDriverIdAndDocType limit offset personId (mapDocumentType documentType) fromDate toDate
      pure $ map (\entry -> convertToVerificationStatusItem entry.status entry.idfyResponse entry.retryCount entry.requestId entry.createdAt) entries
  logDebug $ "entries IDs: " <> show (map (\entry -> entry.requestId) verificationStatuses)
  pure Common.VerificationStatusListResponse {verificationStatuses = verificationStatuses}
  where
    convertToVerificationStatusItem status verificationMessage retryCount requestId createdAt =
      Common.VerificationStatusItem
        { documentType = documentType,
          status = status,
          verificationMessage = verificationMessage,
          retryCount = fromMaybe 0 retryCount,
          requestId = Just requestId,
          createdAt = createdAt
        }

-- | Map Common.DocumentType to Reminder.DocumentType
-- Only maps document types that support reminder triggers
mapDocumentTypeToReminderType :: Common.DocumentType -> Maybe DVC.DocumentType
mapDocumentTypeToReminderType = \case
  Common.DriverLicense -> Just DVC.DriverLicense
  Common.VehicleRegistrationCertificate -> Just DVC.VehicleRegistrationCertificate
  Common.VehicleInsuranceImage -> Just DVC.VehicleInsurance
  Common.VehiclePermitImage -> Just DVC.VehiclePermit
  Common.VehiclePUCImage -> Just DVC.VehiclePUC
  Common.VehicleFitnessCertificateImage -> Just DVC.VehicleFitnessCertificate
  Common.BusinessLicense -> Just DVC.BusinessLicense
  Common.InspectionHub -> Just DVC.InspectionHub
  Common.DriverInspectionHub -> Just DVC.DriverInspectionHub
  Common.TrainingFormImage -> Just DVC.TrainingForm
  _ -> Nothing -- Document types that don't support reminder triggers

postDriverRegistrationTriggerReminder ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Maybe Text ->
  Common.TriggerReminderReq ->
  Flow APISuccess
postDriverRegistrationTriggerReminder merchantShortId opCity driverId_ mbRequestorId req@Common.TriggerReminderReq {..} = do
  runRequestValidation Common.validateTriggerReminderReq req
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  -- Load driver (and requestor when present) in one query when mbRequestorId is Just; validate driver ownership and association
  let driverPersonId = cast @Common.Driver @DP.Person driverId_
  void $
    case mbRequestorId of
      Nothing -> do
        d <- runInReplica $ QPerson.findById driverPersonId >>= fromMaybeM (PersonNotFound driverPersonId.getId)
        unless (d.merchantId == merchant.id && d.merchantOperatingCityId == merchantOpCityId) $
          throwError (InvalidRequest "Driver does not belong to the specified merchant and operating city")
        pure ()
      Just requestorId -> do
        entities <- QPerson.findAllByPersonIdsAndMerchantOpsCityId [Id requestorId, driverPersonId] merchantOpCityId
        d <- find (\e -> e.id == driverPersonId) entities & fromMaybeM (PersonNotFound driverPersonId.getId)
        whenJust (find (\e -> e.id == Id requestorId) entities) $ \requestor -> do
          isValid <- DDriver.isAssociationBetweenTwoPerson requestor d
          unless isValid $ throwError (InvalidRequest "Only fleet owners, operators linked to the driver, or admins can trigger reminders")
        pure ()

  reminderDocumentType <- maybe (throwError $ InvalidRequest $ "Document type " <> show documentType <> " does not support reminder triggers") pure $ mapDocumentTypeToReminderType documentType
  createReminder reminderDocumentType driverPersonId merchant.id merchantOpCityId Nothing dueDate intervals
  pure Success

postDriverRegistrationVerifyBankAccount :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.VerifyBankAccountReq -> Flow Kernel.External.Verification.Interface.Types.VerifyAsyncResp
postDriverRegistrationVerifyBankAccount merchantShortId opCity driverId_ req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId_
  BankAccountVerification.verifyBankAccount (personId, merchant.id, merchantOpCityId) $
    BankAccountVerification.DriverBankAccountVerifyReq
      { bankAccountNo = req.bankAccountNo,
        bankIfscCode = req.bankIfscCode,
        nfVerification = False
      }

getDriverRegistrationInfoBankAccount :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Text -> Flow VerificationTypes.BankAccountVerificationResponse
getDriverRegistrationInfoBankAccount merchantShortId opCity driverId requestId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  BankAccountVerification.getInfoBankAccount (personId, merchant.id, merchantOpCityId) requestId

getDriverRegistrationPayoutRegistration :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Maybe Text -> Flow Common.PayoutRegistrationRes
getDriverRegistrationPayoutRegistration merchantShortId opCity driverId _mbRequestorId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  res <- ReferralPayout.getPayoutRegistration (Just personId, merchant.id, merchantOpCityId)
  pure $
    Common.PayoutRegistrationRes
      { orderId = res.orderId.getId,
        orderResp = res.orderResp
      }

getDriverRegistrationPayoutOrderStatus :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Text -> Flow PayoutTypes.PayoutOrderStatusResp
getDriverRegistrationPayoutOrderStatus merchantShortId opCity driverId orderId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  paymentOrder <- QOrder.findById (Id orderId) >>= fromMaybeM (InvalidRequest "UPI registration order not found")
  unless (paymentOrder.personId == cast driverId) $ throwError (InvalidRequest "Order does not belong to this driver")
  (freshStatus, mbCapturedVpa) <-
    if paymentOrder.status == Payment.CHARGED
      then pure (paymentOrder.status, Nothing)
      else do
        let commonPersonId = cast @Common.Driver @DPayment.Person driverId
            commonMerchantOpCityId = cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOpCityId
        serviceConfig <-
          CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOpCityId Nothing DPlan.YATRI_SUBSCRIPTION
            >>= fromMaybeM (InternalError "No subscription config found")
        let orderStatusCall = TPayment.orderStatus merchant.id merchantOpCityId serviceConfig.paymentServiceName (Just $ getId driverId)
        paymentStatus <- DPayment.orderStatusService commonMerchantOpCityId commonPersonId (Id orderId) orderStatusCall
        case paymentStatus of
          DPayment.PaymentStatus {status, payerVpa} -> do
            when ((status == Payment.CHARGED || status == Payment.AUTO_REFUNDED) && isJust payerVpa) $ do
              let personId = cast @Common.Driver @DP.Person driverId
              whenJust payerVpa $ \vpa ->
                QFOIE.updatePayoutVpaAndStatus (Just vpa) (Just DFOI.VIA_WEBHOOK) personId
              QOrder.updateVpa (Id orderId) payerVpa
            pure (status, payerVpa)
          _ -> do
            s <- DPayment.getTransactionStatus paymentStatus
            pure (s, Nothing)
  let registrationStatus =
        if freshStatus == Payment.AUTO_REFUNDED && isJust mbCapturedVpa
          then PayoutTypes.SUCCESS
          else mapTxnStatusToPayoutStatus freshStatus
  pure $
    PayoutTypes.CreatePayoutOrderResp
      { orderId = orderId,
        status = registrationStatus,
        amount = paymentOrder.amount,
        orderType = Nothing,
        udf1 = Nothing,
        udf2 = Nothing,
        udf3 = Nothing,
        udf4 = Nothing,
        udf5 = Nothing,
        refunds = Nothing,
        payments = Nothing,
        fulfillments = Nothing,
        customerId = Nothing,
        idAssignedByServiceProvider = Nothing,
        transferStatus = Nothing,
        transferId = Nothing
      }

mapTxnStatusToPayoutStatus :: Payment.TransactionStatus -> PayoutTypes.PayoutOrderStatus
mapTxnStatusToPayoutStatus = \case
  Payment.CHARGED -> PayoutTypes.SUCCESS
  Payment.AUTHENTICATION_FAILED -> PayoutTypes.FAILURE
  Payment.AUTHORIZATION_FAILED -> PayoutTypes.FAILURE
  Payment.JUSPAY_DECLINED -> PayoutTypes.FAILURE
  Payment.CANCELLED -> PayoutTypes.CANCELLED
  Payment.AUTO_REFUNDED -> PayoutTypes.REVERSED
  Payment.CLIENT_AUTH_TOKEN_EXPIRED -> PayoutTypes.INVALID
  _ -> PayoutTypes.INITIATED

postDriverRegistrationDeleteBankAccount :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow APISuccess
postDriverRegistrationDeleteBankAccount merchantShortId opCity driverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  _ <- BankAccountVerification.deleteBankAccount (personId, merchant.id, merchantOpCityId)
  pure Success

postDriverRegistrationGenerateTempAppCode ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Text ->
  Flow Common.TempAppCodeRes
postDriverRegistrationGenerateTempAppCode merchantShortId opCity driverId requestorId = do
  (_, driver) <- checkRequestorDriverAccessWithDriver merchantShortId opCity driverId requestorId
  -- The code redeems into an app session for whoever it was made for, so it may only be made for a driver.
  unless (driver.role == DP.DRIVER) $ throwError (InvalidRequest "A temp app code can only be generated for a driver")
  let personId = driver.id
  res <- DRegistration.generateTempAppCode DRegistration.operatorLinkTempAppCodeCfg personId
  pure $ Common.TempAppCodeRes {code = res.code, expiresAt = res.expiresAt}

postDriverRegistrationOnboardingLink ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Text ->
  Flow Common.OnboardingLinkRes
postDriverRegistrationOnboardingLink merchantShortId opCity driverId requestorId = do
  (merchantOpCityId, personId) <- checkRequestorDriverAccess merchantShortId opCity driverId requestorId
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  (expiryHours, codeRes) <- SOnbCommon.generateOnboardingCode transporterConfig personId
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId DMM.DRIVER_ONBOARDING_DEEPLINK_MESSAGE Nothing Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show DMM.DRIVER_ONBOARDING_DEEPLINK_MESSAGE))
  linkTemplate <- merchantMessage.jsonData.var1 & fromMaybeM (InvalidRequest "Missing json_data.var1 link template for DRIVER_ONBOARDING_DEEPLINK_MESSAGE")
  link <- MessageBuilder.shortenOnboardingLink UrlShortner.DRIVER_ONBOARDING_LINK (expiryHours + 24) (T.replace (MessageBuilder.templateText "code") codeRes.code linkTemplate)
  pure $ Common.OnboardingLinkRes {link, expiresAt = codeRes.expiresAt}

postDriverRegistrationAddDrivers :: ShortId DM.Merchant -> Context.City -> CommonDriver.OnboardingAs -> Common.AddDriversReq -> Flow Common.AddDriversResp
postDriverRegistrationAddDrivers merchantShortId opCity onboardingAs req =
  BulkUpload.addIndividualOrFleetSeekerDrivers merchantShortId opCity onboardingAs req.file

postDriverRegistrationAddVehicles :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Maybe Bool -> Common.AddVehiclesReq -> Flow DCM.APISuccessWithUnprocessedEntities
postDriverRegistrationAddVehicles merchantShortId opCity driverId mbAutoApprove req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  merchantOpCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (driver.role == DP.DRIVER && driver.merchantId == merchant.id && driver.merchantOperatingCityId == merchantOpCityId) $
    throwError (PersonDoesNotExist personId.getId)
  rows <- BulkUpload.readVehiclesCsv transporterConfig merchantOpCity req.file
  let autoApproved = mbAutoApprove == Just True && transporterConfig.autoApproveOnAdminUpload == Just True
  -- The driver in the path owns every row, so the file's driver phone column is ignored.
  let registerRow (rcReq, mbFleetNo) = do
        whenJust mbFleetNo $ \_ -> throwError (InvalidRequest "Fleet phone number is not applicable for adding vehicles under a driver")
        -- Where the city takes vehicle details from the dashboard the row must carry them; elsewhere the number alone goes to the verifier.
        when (transporterConfig.allowDashboardToPassVehicleDetails == Just True && isNothing rcReq.vehicleDetails) $
          throwError (InvalidRequest "Manufacturer, model and colour are required")
        let addVehicleReq = BulkUpload.convertToAddVehicleReq rcReq
        runRequestValidation (CommonFleet.validateAddVehicleReq transporterConfig.preProcessDocumentIdentifiers) addVehicleReq
        -- Bulk only creates vehicles; an existing plate is linked through the dashboard, as the single add does.
        mbExistingRC <- QRC.findLastVehicleRCWrapper rcReq.vehicleRegistrationCertNumber
        whenJust mbExistingRC $ \_ -> throwError (InvalidRequest "RC already exists for this vehicle number")
        imageId <- createBulkRcPlaceholderImage personId merchant.id merchantOpCityId
        let vehicleReq = (addVehicleReq :: CommonFleet.AddVehicleReq) {CommonFleet.imageId = Just (cast imageId)}
        registered <-
          withTryCatch "register:postDriverRegistrationAddVehicles" $
            DCommon.runVerifyRCFlow False personId merchant merchantOpCityId opCity transporterConfig vehicleReq False True autoApproved Nothing
        case registered of
          Right () -> pure ()
          Left err -> do
            -- A row refused before its RC existed leaves no image behind; an image an RC already holds stays, as after a failed approve.
            mbRc <- QRC.findByAnyImageId imageId
            when (isNothing mbRc) $ QImage.deleteByIdAndPerson imageId personId
            throwM err
        -- Only an RC built from the row's details exists at this point; one sent for external verification is settled by the verifier's answer.
        let mbVehicleDetails = DCommon.mkDashboardVehicleDetails transporterConfig vehicleReq
        -- An approved row's flags are recomputed by the approve; any other row refreshes them, as a single document register does.
        if autoApproved && isJust mbVehicleDetails
          then
            void $
              postDriverRegistrationDocumentsUpdate merchantShortId opCity $
                Common.Approve (Common.RC (mkRCApproveDetails (cast imageId) vehicleReq.registrationNo mbVehicleDetails))
          else refreshOnboardingFlags personId
  unprocessedEntities <-
    foldlM
      ( \unprocessed (rcReq, _, _, _, mbFleetNo, _) ->
          withTryCatch "process:postDriverRegistrationAddVehicles" (registerRow (rcReq, mbFleetNo)) <&> \case
            Left err -> unprocessed <> ["Unable to add Vehicle (" <> rcReq.vehicleRegistrationCertNumber <> "): " <> BulkUpload.rowErrorMessage err]
            Right () -> unprocessed
      )
      []
      rows
  pure DCM.APISuccessWithUnprocessedEntities {unprocessedEntities}

checkRequestorDriverAccess :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Text -> Flow (Id DMOC.MerchantOperatingCity, Id DP.Person)
checkRequestorDriverAccess merchantShortId opCity driverId requestorId = do
  (merchantOpCityId, driver) <- checkRequestorDriverAccessWithDriver merchantShortId opCity driverId requestorId
  pure (merchantOpCityId, driver.id)

checkRequestorDriverAccessWithDriver :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Text -> Flow (Id DMOC.MerchantOperatingCity, DP.Person)
checkRequestorDriverAccessWithDriver merchantShortId opCity driverId requestorId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  entities <- QPerson.findAllByPersonIdsAndMerchantOpsCityId [Id requestorId, personId] merchantOpCityId
  driver <- find (\e -> e.id == personId) entities & fromMaybeM (PersonDoesNotExist personId.getId)
  whenJust (find (\e -> e.id == Id requestorId) entities) $ \requestor -> do
    isValid <- isAssociationWithDriver requestor driver
    unless isValid $ throwError (InvalidRequest "Driver is not associated with the entity")
  pure (merchantOpCityId, driver)
  where
    isAssociationWithDriver requestor driver =
      case (requestor.role, driver.role) of
        (DP.ADMIN, DP.DRIVER) -> pure True
        (DP.OPERATOR, DP.DRIVER) -> DFOA.checkDriverOperatorAssociation driver.id requestor.id
        (DP.FLEET_OWNER, DP.DRIVER) -> DFOA.checkFleetDriverAssociationIgnoringActive requestor.id driver.id
        (DP.FLEET_BUSINESS, DP.DRIVER) -> DFOA.checkFleetDriverAssociationIgnoringActive requestor.id driver.id
        (requestorRole, _)
          | requestorRole `elem` [DP.FLEET_OWNER, DP.FLEET_BUSINESS] -> pure $ requestor.id == driver.id
        _ -> pure False
