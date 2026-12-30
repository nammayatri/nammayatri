{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.DriverOnboarding.PanVerification
  ( DriverPanReq (..),
    DriverPanRes,
    verifyPan,
    verifyPanFlow,
    onVerifyPan,
    onVerifyPanAadhaarLink,
    verifyPanAadhaarLinkageIfAadhaarExists,
    verifyPanAadhaarLinkageIfPanExists,
    triggerPanAadhaarLinkageWhenPanAndAadhaarExist,
  )
where

import qualified API.Types.UI.DriverOnboardingV2
import qualified API.Types.UI.DriverOnboardingV2 as DO
import Control.Applicative ((<|>))
import Control.Monad.Extra hiding (fromMaybeM, whenJust)
import qualified Control.Monad.Extra as CME
import Data.Aeson hiding (Success)
import Data.Text as T hiding (elem, filter, find, length, map, zip)
import Data.Time (defaultTimeLocale, formatTime)
import Data.Tuple.Extra (both)
import qualified Domain.Action.Dashboard.Common as DCommon
import qualified Domain.Action.Dashboard.Fleet.RegistrationV2 as DFR
import qualified Domain.Action.UI.DriverOnboarding.GstVerification as GstVerification
import qualified Domain.Action.UI.DriverOnboarding.Image as Image
import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as DVRC
import Domain.Types.DocumentVerificationConfig (DocumentVerificationConfig)
import qualified Domain.Types.DocumentVerificationConfig as DTO
import qualified Domain.Types.DocumentVerificationConfig as ODC
import qualified Domain.Types.DriverBlockTransactions as DTDBT
import qualified Domain.Types.DriverPanCard as DPan
import Domain.Types.Extra.IdfyVerification (docTypeToText)
import qualified Domain.Types.IdfyVerification as Domain
import qualified Domain.Types.Image as Image
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as Person
import qualified Domain.Types.TransporterConfig as DTC
import Domain.Types.VehicleCategory
import Environment
import Kernel.External.Encryption
import Kernel.External.Types (ServiceFlow)
import qualified Kernel.External.Verification.Idfy.Types.Response as Fields
import qualified Kernel.External.Verification.Interface as VI
import qualified Kernel.External.Verification.Types as VT
import Kernel.Prelude hiding (find)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import SharedLogic.DriverOnboarding
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import SharedLogic.DriverOnboarding.DocumentProtection (dropImagesProcessingAccess)
import qualified SharedLogic.DriverOnboarding.DocumentRead as SDocRead
import qualified SharedLogic.DriverOnboarding.Status as SStatus
import qualified SharedLogic.DriverOnboarding.VerifiedDocument as SVerifiedDoc
import SharedLogic.Finance.TdsRate (materializeTdsRateFor)
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as DIQuery
import Storage.Queries.DriverInformationExtra (updateDynamicBlockedStateWithActivity)
import qualified Storage.Queries.DriverPanCard as DPQuery
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.IdfyVerification as IVQuery
import qualified Storage.Queries.Image as ImageQuery
import qualified Storage.Queries.Person as Person
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Utils as Utils
import qualified Tools.Verification as Verification

data DriverPanReq = DriverPanReq
  { panNumber :: Text,
    imageId :: Text, --Image,
    driverId :: Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

type DriverPanRes = APISuccess

verifyPan ::
  DPan.VerifiedBy ->
  Maybe DM.Merchant ->
  (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  DriverPanReq ->
  Maybe Bool ->
  Maybe Text ->
  Bool ->
  Flow Bool
verifyPan verifyBy mbMerchant (personId, merchantId, merchantOpCityId) req adminApprovalRequired mbPanName isDashboard = do
  verifyPanHandler verifyBy mbMerchant (personId, merchantId, merchantOpCityId) req adminApprovalRequired mbPanName False isDashboard

verifyPanHandler ::
  DPan.VerifiedBy ->
  Maybe DM.Merchant ->
  (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  DriverPanReq ->
  Maybe Bool ->
  Maybe Text ->
  Bool ->
  Bool ->
  Flow Bool
verifyPanHandler verifyBy mbMerchant (personId, _, merchantOpCityId) req adminApprovalRequired panName isPanNameMandatory isDashboard = do
  when (isPanNameMandatory && isNothing panName) $ throwError (InvalidRequest "PAN name is required")
  externalServiceRateLimitOptions <- asks (.externalServiceRateLimitOptions)
  checkSlidingWindowLimitWithOptions (makeVerifyPanHitsCountKey req.panNumber) externalServiceRateLimitOptions
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  (blocked, driverDocument) <- getDriverDocumentInfo person
  when blocked $ throwError AccountBlocked
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
  validateIndividualPANCheck transporterConfig person req.panNumber
  storage <- SVerifiedDoc.documentStorageFor merchantOpCityId person.id ODC.PanCard Nothing
  when (storage == TypedDocumentStorage) $ case transporterConfig.allowDuplicatePan of
    Just False -> do
      panHash <- getDbHash req.panNumber
      panInfoList <- DPQuery.findAllByEncryptedPanNumber panHash
      let otherDriverIds = filter (/= person.id) (map (.driverId) panInfoList)
      unless (Kernel.Prelude.null otherDriverIds) $ do
        Utils.cleanupUploadedImages [Id req.imageId] person.id
        throwError PanAlreadyLinked
      when (not (fromMaybe False transporterConfig.allowPanReupload)) $ do
        panPersonDetails <- Person.getDriversByIdIn (map (.driverId) panInfoList)
        let getRoles = map (.role) panPersonDetails
        when (person.role `elem` getRoles) $ throwError PanAlreadyLinked
    _ -> pure ()

  merchantServiceUsageConfig <-
    getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
  let mbPanVerificationService =
        (if isDashboard then merchantServiceUsageConfig.dashboardPanVerificationService else merchantServiceUsageConfig.panVerificationService)
  whenJust mbMerchant $ \merchant -> do
    unless (merchant.id == person.merchantId) $ throwError (PersonNotFound personId.getId)
  let gstPanLinkCheckRequired = DCommon.checkFleetOwnerRole person.role && fromMaybe False transporterConfig.isGstPanLinkCheckRequired
  let runBody = do
        when gstPanLinkCheckRequired $
          GstVerification.assertUploadedPanLinkedToExistingGst transporterConfig person req.panNumber (Id req.imageId)
        mdriverPanInformation <- if storage == TypedDocumentStorage then DPQuery.findByDriverId person.id else pure Nothing
        whenJust mdriverPanInformation $ \driverPanInformation -> do
          let verificationStatus = driverPanInformation.verificationStatus
          when (verificationStatus == Documents.VALID && not (fromMaybe False transporterConfig.allowPanReupload)) $ do
            Utils.cleanupUploadedImages [Id req.imageId] person.id
            throwError $ DocumentAlreadyValidated "PAN"
          when (verificationStatus == Documents.INVALID && (transporterConfig.enableBotFlow == Just True || transporterConfig.unifiedOnboardingFlagsRecompute == Just True)) $ DPQuery.updateVerificationStatus Documents.PENDING person.id
        case mbPanVerificationService of
          Just VI.HyperVerge -> do
            let panReq = DO.DriverPanReq {panNumber = req.panNumber, imageId1 = Id req.imageId, imageId2 = Nothing, consent = True, nameOnCard = Nothing, dateOfBirth = Nothing, consentTimestamp = Nothing, validationStatus = Nothing, verifiedBy = Nothing, transactionId = Nothing, nameOnGovtDB = Nothing, docType = Nothing}
            mbNameFromGovtDB <- checkIfGenuineReq panReq person
            panCardDetails <- buildPanCard person Nothing mbNameFromGovtDB Nothing (Just verifyBy) (Id req.imageId) req.panNumber (Just Documents.VALID)
            savePanRecord storage person merchantOpCityId panCardDetails mdriverPanInformation
          Just VI.Idfy -> do
            void $ callIdfy storage person mdriverPanInformation driverDocument transporterConfig
          _ -> do
            panCardDetails <- buildPanCard person Nothing Nothing Nothing (Just verifyBy) (Id req.imageId) req.panNumber Nothing
            savePanRecord storage person merchantOpCityId panCardDetails mdriverPanInformation
        case person.role of
          role | DCommon.checkFleetOwnerRole role -> do
            encryptedPanNumber <- encrypt req.panNumber
            QFOI.updatePanImage (Just encryptedPanNumber) (Just req.imageId) person.id
          Person.DRIVER -> do
            encryptedPanNumber <- encrypt req.panNumber
            DIQuery.updatePanNumber (Just encryptedPanNumber) person.id
          _ -> pure ()

  if
      | storage == ImageOnlyStorage -> logInfo $ "PAN of " <> person.id.getId <> " is image only in its config, keeping only the uploaded image"
      | isNameCompareRequired transporterConfig verifyBy || gstPanLinkCheckRequired -> Redis.withWaitAndLockRedisWithTimeout (makeDocumentVerificationLockKey personId.getId) 10 10 50000 runBody
      | otherwise -> runBody
  void $ withTryCatch "verifyPan:dropImagesProcessingAccess" $ dropImagesProcessingAccess [Id req.imageId]
  mdriverPanCard <- if storage == TypedDocumentStorage then DPQuery.findByDriverId person.id else pure Nothing
  logInfo ("mdriverPanCard isJust: " <> show (isJust mdriverPanCard))
  verifyPanAadhaarLinkageIfAadhaarExists person merchantOpCityId mdriverPanCard
  res <- case person.role of
    Person.DRIVER -> do
      fork "enabling driver if all the mandatory document is verified" $ do
        void $ SStatus.runRefreshOnboardingFlagsDriver (Just person) (Just transporterConfig) person.id
      pure False
    role
      | DCommon.checkFleetOwnerRole role ->
        DFR.enableFleetIfPossible person.id adminApprovalRequired (DFR.castRoleToFleetType person.role) person.merchantOperatingCityId (Just transporterConfig)
    _ -> pure False
  pure res
  where
    callIdfy :: DocumentStorage -> Person.Person -> Maybe DPan.DriverPanCard -> DriverDocument -> DTC.TransporterConfig -> Flow APISuccess
    callIdfy storage person mdriverPanInformation driverDocument transporterConfig = do
      documentVerificationConfig <-
        listToMaybe
          <$> DocConfigs.findDocConfigs
            DocConfigs.DocConfigContext
              { merchantOperatingCityId = person.merchantOperatingCityId,
                requestorId = person.id,
                docsRequired = DocConfigs.Driver,
                documentType = Just DTO.PanCard,
                vehicleCategory = Just CAR
              }
          >>= fromMaybeM (DocumentVerificationConfigNotFound merchantOpCityId.getId (show DTO.PanCard))
      image1 <- getValidDocumentImage person.id req.imageId ODC.PanCard
      let extractReq =
            Verification.ExtractImageReq
              { image1 = image1,
                image2 = Nothing,
                driverId = person.id.getId
              }

      let validateExtractedPan resp = case resp.extractedPan of
            Just extractedPan -> do
              let extractedPanNo = preProcessDocumentIdentifier transporterConfig <$> extractedPan.id_number
              when (verifyBy /= DPan.FRONTEND_SDK) $
                unless (extractedPanNo == (Just $ preProcessDocumentIdentifier transporterConfig req.panNumber)) $
                  throwImageError (Id req.imageId) $
                    ImageDocumentNumberMismatch
                      (maybe "null" maskText extractedPanNo)
                      (maskText req.panNumber)
              let extractedNameOnCard = extractedPan.name_on_card
              logInfo ("extractedNameOnCard: " <> show extractedNameOnCard)
              logInfo ("panName: " <> show panName)
              -- Reuse the category-aware documentVerificationConfig resolved in callIdfy (was a category-agnostic re-fetch).
              fmOutcome <- runDocFaceMatch person documentVerificationConfig (Id req.imageId) (Just image1) (Just req.panNumber)
              when (fmOutcome == FMFail) $ throwError FaceMatchFailed
              when (verifyBy /= DPan.FRONTEND_SDK) $ do
                case (panName, extractedNameOnCard) of
                  (Just providedName, Just extractedName) | not (T.null providedName) && not (T.null extractedName) -> do
                    let nameCompareReq =
                          Verification.NameCompareReq
                            { extractedName = extractedName,
                              verifiedName = providedName,
                              percentage = Just True,
                              driverId = person.id.getId
                            }
                    isValid <- isNameComparePercentageValid person.merchantId merchantOpCityId nameCompareReq
                    unless isValid $ throwError (MismatchDataError "Provided name and extracted name on card do not match")
                  _ -> pure ()
                when documentVerificationConfig.doStrictVerifcation $ do
                  now <- getCurrentTime
                  let parsedDob = extractedPan.date_of_birth >>= DVRC.parseDateTime
                  verifyPanFlow person merchantOpCityId documentVerificationConfig (fromMaybe "" extractedPanNo) (fromMaybe now parsedDob) (Id req.imageId) extractedNameOnCard

              pure (extractedPan, fmOutcome)
            Nothing -> throwImageError (Id req.imageId) ImageExtractionFailed

      resp <- Verification.extractPanImage person.merchantId merchantOpCityId extractReq
      (extractedPan, fmOutcome) <- validateExtractedPan resp
      when (isNameCompareRequired transporterConfig verifyBy) $
        validateDocument person.merchantId merchantOpCityId person.id extractedPan.name_on_card extractedPan.date_of_birth (Just req.panNumber) ODC.PanCard driverDocument
      -- Non-strict path writes the final status here (no webhook): face match deferred -> PENDING until the selfie arrives.
      let nonStrictStatus = if fmOutcome == FMDeferred then Documents.PENDING else Documents.VALID
      panCardDetails <- buildPanCard person extractedPan.pan_type extractedPan.name_on_card extractedPan.date_of_birth (Just verifyBy) (Id req.imageId) req.panNumber (if not documentVerificationConfig.doStrictVerifcation then Just nonStrictStatus else Nothing)
      savePanRecord storage person merchantOpCityId panCardDetails mdriverPanInformation
      pure Success

    checkIfGenuineReq :: (ServiceFlow m r) => API.Types.UI.DriverOnboardingV2.DriverPanReq -> Person.Person -> m (Maybe Text)
    checkIfGenuineReq API.Types.UI.DriverOnboardingV2.DriverPanReq {..} person = do
      (txnId, valStatus) <- CME.fromMaybeM (Image.throwValidationError (Just imageId1) Nothing (Just "Cannot find necessary data for SDK response!!!!")) (return $ (,) <$> transactionId <*> validationStatus)
      hvResp <- Verification.verifySdkResp person.merchantId merchantOpCityId (VI.VerifySdkDataReq txnId)
      (respTxnId, respStatus, respUserDetails) <- CME.fromMaybeM (Image.throwValidationError (Just imageId1) Nothing (Just "Invalid data recieved while validating data.")) (return $ (,,) <$> hvResp.transactionId <*> hvResp.status <*> hvResp.userDetails)
      when (respTxnId /= txnId) $ void $ Image.throwValidationError (Just imageId1) Nothing Nothing
      when (Image.convertHVStatusToValidationStatus respStatus /= valStatus) $ void $ Image.throwValidationError (Just imageId1) Nothing Nothing
      case respUserDetails of
        VI.HVPanFlow (VI.PanFlow {pan = panFromResp, name = nameFromResp, dob = dobFromResp}) -> do
          panNum <- CME.fromMaybeM (Image.throwValidationError (Just imageId1) Nothing (Just "PAN number not found in SDK validation response even though it's compulsory for Pan")) (return panFromResp)
          when (panNumber /= panNum) $ void $ Image.throwValidationError (Just imageId1) Nothing Nothing
          when (nameOnCard /= nameFromResp) $ void $ Image.throwValidationError (Just imageId1) Nothing Nothing
          when (isJust dateOfBirth && (formatUTCToDateString <$> dateOfBirth) /= (T.unpack <$> dobFromResp)) $ do
            logDebug $ "date of Birth and dob is : " <> show (formatUTCToDateString <$> dateOfBirth) <> " " <> show dobFromResp
            void $ Image.throwValidationError (Just imageId1) Nothing Nothing
          pure nameFromResp
        _ -> Image.throwValidationError (Just imageId1) Nothing Nothing >> pure Nothing
      where
        formatUTCToDateString :: UTCTime -> String
        formatUTCToDateString = formatTime defaultTimeLocale "%d-%m-%Y"

makeVerifyPanHitsCountKey :: Text -> Text
makeVerifyPanHitsCountKey panNumber = "VerifyPan:panNumberHits:" <> panNumber <> ":hitsCount"

castTextToDomainType :: Maybe Text -> Maybe DPan.PanType
castTextToDomainType panType = case panType of
  Just "Individual" -> Just DPan.INDIVIDUAL
  Just _ -> Just DPan.BUSINESS
  Nothing -> Nothing

verifyPanFlow :: (ServiceFlow m r, MonadFlow m) => Person.Person -> Id DMOC.MerchantOperatingCity -> DocumentVerificationConfig -> Text -> UTCTime -> Id Image.Image -> Maybe Text -> m ()
verifyPanFlow person merchantOpCityId documentVerificationConfig panNumber driverDateOfBirth imageId1 nameOnCard = do
  logDebug $ "verifyPanFlow: " <> show panNumber
  now <- getCurrentTime
  encryptedPan <- encrypt panNumber
  let imageExtractionValidation =
        if documentVerificationConfig.checkExtraction
          then Domain.Success
          else Domain.Skipped
  verifyRes <-
    Verification.verifyPanAsync person.merchantId merchantOpCityId $
      Verification.VerifyPanAsyncReq {panNumber, driverId = person.id.getId, dateOfBirth = driverDateOfBirth, fullName = fromMaybe "" nameOnCard}
  logDebug $ "verifyRes: " <> show verifyRes
  case verifyRes.requestor of
    VT.Idfy -> IVQuery.create =<< mkIdfyVerificationEntity person imageId1 Nothing driverDateOfBirth Nothing nameOnCard verifyRes.requestId now imageExtractionValidation encryptedPan
    -- Adding an async provider branch? Extend pullSourcesFor + hvWorkflowHint in SyncVerificationStatus.
    _ -> throwError $ InternalError ("Service provider not configured to return PAN verification async responses. Provider Name : " <> (show verifyRes.requestor))

onVerifyPan :: VerificationReqRecord -> VT.PanVerificationResponse -> VT.VerificationService -> Flow AckResponse
onVerifyPan verificationReq output serviceName = do
  person <- Person.findById verificationReq.driverId >>= fromMaybeM (PersonNotFound verificationReq.driverId.getId)
  if verificationReq.imageExtractionValidation == Domain.Skipped
    && (output.dobMatch == Just False)
    then do
      case serviceName of
        VT.Idfy -> IVQuery.updateExtractValidationStatus Domain.Failed verificationReq.requestId
        _ -> throwError $ InternalError ("Unknown Service provider webhook encountered in onVerifyPan. Name of provider : " <> show serviceName)
      pure Ack
    else do
      onVerifyPanHandler person verificationReq.documentImageId1 verificationReq.documentImageId2 output
      pure Ack

onVerifyPanHandler :: Person.Person -> Id Image.Image -> Maybe (Id Image.Image) -> VT.PanVerificationResponse -> Flow ()
onVerifyPanHandler person imageId1 imageId2 output = do
  case output.inputDetails of
    Just details -> do
      mEncryptedPanNumber <- mapM encrypt (Just $ details.inputPanNumber)
      isCommonDocument <- SDocRead.isCommonDocumentImage imageId1
      let updatePanStatus status =
            if isCommonDocument
              then SVerifiedDoc.updateCommonDocumentStatus person imageId1 ODC.PanCard status
              else DPQuery.updateVerificationStatus status person.id
      let isvalid = (&&) <$> output.dobMatch <*> output.nameMatch
      (image1, image2) <- uncurry (liftA2 (,)) $ both (maybe (return Nothing) ImageQuery.findById) (Just imageId1, imageId2)
      -- Sticky INVALID: a face-match failure on the document image must not be overturned by a late 3P webhook.
      let docImageInvalid = (image1 >>= (.verificationStatus)) == Just Documents.INVALID
      -- Promote non-terminal images before resolution so MANUAL_VERIFICATION_REQUIRED doesn't read as FMDeferred.
      forM_ [(image1, Just imageId1), (image2, imageId2)] $ \(mbImg, mbImgId) ->
        when ((mbImg >>= (.verificationStatus)) `notElem` [Just Documents.VALID, Just Documents.INVALID]) $
          whenJust mbImgId $ ImageQuery.updateVerificationStatusAndFailureReason Documents.VALID (ImageNotValid "verificationStatus updated to VALID by dashboard.")
      when (isvalid == Just True && not docImageInvalid) $ do
        panConfig <-
          listToMaybe
            <$> DocConfigs.findDocConfigs
              DocConfigs.DocConfigContext
                { merchantOperatingCityId = person.merchantOperatingCityId,
                  requestorId = person.id,
                  docsRequired = DocConfigs.Driver,
                  documentType = Just DTO.PanCard,
                  vehicleCategory = Just CAR
                }
            >>= fromMaybeM (DocumentVerificationConfigNotFound person.merchantOperatingCityId.getId (show DTO.PanCard))
        -- Record stays PENDING until the face match passes; reuses a recorded result when the match already ran.
        finalStatus <- resolveFaceMatchVerificationStatus person panConfig imageId1 Nothing (Just details.inputPanNumber)
        updatePanStatus finalStatus
      when (isvalid == Just False) $ do
        updatePanStatus Documents.INVALID
        panDocCfg <-
          listToMaybe
            <$> DocConfigs.findDocConfigs
              DocConfigs.DocConfigContext
                { merchantOperatingCityId = person.merchantOperatingCityId,
                  requestorId = person.id,
                  docsRequired = DocConfigs.Driver,
                  documentType = Just DTO.PanCard,
                  vehicleCategory = Just CAR
                }
            >>= fromMaybeM (DocumentVerificationConfigNotFound person.merchantOperatingCityId.getId (show DTO.PanCard))
        when (fromMaybe False panDocCfg.doNotValidateDuringOnboarding) $
          -- No end time, so it wins over any timed block; dropped (and logged) only on top of
          -- another block with no end time. Nothing follows the block, so the result is unused.
          void $
            updateDynamicBlockedStateWithActivity
              (cast person.id)
              (Just "PAN verification failed")
              Nothing
              "PanWebhook:Idfy"
              person.merchantId
              "PanWebhook:Idfy"
              person.merchantOperatingCityId
              DTDBT.Application
              True
              Nothing
              Nothing
              DocumentInvalid
      void $ withTryCatch "onVerifyPanHandler:dropImagesProcessingAccess" $ dropImagesProcessingAccess (imageId1 : maybeToList imageId2)
      case person.role of
        role
          | DCommon.checkFleetOwnerRole role ->
            if isvalid == Just True && not docImageInvalid
              then QFOI.updatePanImage mEncryptedPanNumber (Just imageId1.getId) person.id
              else SVerifiedDoc.clearFleetOwnerPanOfImage person.id imageId1
        Person.DRIVER -> do
          DIQuery.updatePanNumber mEncryptedPanNumber person.id
        _ -> pure ()
    _ -> pure ()
  materializeTdsRateFor person

savePanRecord :: DocumentStorage -> Person.Person -> Id DMOC.MerchantOperatingCity -> DPan.DriverPanCard -> Maybe DPan.DriverPanCard -> Flow ()
savePanRecord storage person merchantOpCityId panCard mbExisting = case storage of
  CommonDocumentStorage -> SVerifiedDoc.saveVerifiedCommonDocument person merchantOpCityId panCard.documentImageId1 ODC.PanCard (SVerifiedDoc.panCardDocumentData panCard) panCard.verificationStatus
  _ -> DPQuery.upsertPanRecord panCard mbExisting

buildPanCard :: Person.Person -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe DPan.VerifiedBy -> Id Image.Image -> Text -> Maybe Documents.VerificationStatus -> Flow DPan.DriverPanCard
buildPanCard person panType panName panDob verifyBy image1 panNumber verificationStatus = do
  panNoEnc <- encrypt panNumber
  now <- getCurrentTime
  uuid <- generateGUID
  let parsedDob = panDob >>= DVRC.parseDateTime
  return $
    DPan.DriverPanCard
      { panCardNumber = panNoEnc,
        documentImageId1 = image1,
        driverId = person.id,
        id = uuid,
        verificationStatus = fromMaybe Documents.MANUAL_VERIFICATION_REQUIRED verificationStatus,
        rejectReason = Nothing,
        merchantId = Just person.merchantId,
        merchantOperatingCityId = Just person.merchantOperatingCityId,
        createdAt = now,
        updatedAt = now,
        consent = True,
        docType = castTextToDomainType panType <|> inferPanTypeFromNumber panNumber,
        consentTimestamp = now,
        documentImageId2 = Nothing,
        driverDob = parsedDob,
        driverName = Just person.firstName,
        driverNameOnGovtDB = panName,
        failedRules = [],
        verifiedBy = verifyBy,
        panAadhaarLinkage = Nothing
      }

mkIdfyVerificationEntity :: MonadFlow m => Person.Person -> Id Image.Image -> Maybe (Id Image.Image) -> UTCTime -> Maybe UTCTime -> Maybe Text -> Text -> UTCTime -> Domain.ImageExtractionValidation -> EncryptedHashedField 'AsEncrypted Text -> m Domain.IdfyVerification
mkIdfyVerificationEntity person imageId1 imageId2 driverDateOfBirth dateOfIssue nameOnCard requestId now imageExtractionValidation encryptedPan = do
  entityId <- generateGUID
  return $
    Domain.IdfyVerification
      { id = Id entityId,
        driverId = person.id,
        documentImageId1 = imageId1,
        documentImageId2 = imageId2,
        requestId,
        imageExtractionValidation = imageExtractionValidation,
        documentNumber = encryptedPan,
        issueDateOnDoc = dateOfIssue,
        driverDateOfBirth = Just driverDateOfBirth,
        docType = docTypeToText DTO.PanCard,
        status = "pending",
        idfyResponse = Nothing,
        retryCount = Just 0,
        nameOnCard,
        vehicleCategory = Nothing,
        merchantId = Just person.merchantId,
        merchantOperatingCityId = Just person.merchantOperatingCityId,
        airConditioned = Nothing,
        oxygen = Nothing,
        ventilator = Nothing,
        createdAt = now,
        updatedAt = now
      }

mkIdfyVerificationEntityPanAadhaarLink :: Person.Person -> Id Image.Image -> Text -> UTCTime -> EncryptedHashedField 'AsEncrypted Text -> Flow Domain.IdfyVerification
mkIdfyVerificationEntityPanAadhaarLink person imageId1 requestId now encryptedPan = do
  entityId <- generateGUID
  return $
    Domain.IdfyVerification
      { id = Id entityId,
        driverId = person.id,
        documentImageId1 = imageId1,
        documentImageId2 = Nothing,
        requestId,
        imageExtractionValidation = Domain.Skipped,
        documentNumber = encryptedPan,
        issueDateOnDoc = Nothing,
        driverDateOfBirth = Nothing,
        docType = docTypeToText ODC.PanAadhaarLinkage,
        status = "pending",
        idfyResponse = Nothing,
        retryCount = Just 0,
        nameOnCard = Nothing,
        vehicleCategory = Nothing,
        merchantId = Just person.merchantId,
        merchantOperatingCityId = Just person.merchantOperatingCityId,
        airConditioned = Nothing,
        oxygen = Nothing,
        ventilator = Nothing,
        createdAt = now,
        updatedAt = now
      }

-- | When the person has both PAN card (driver_pan_card) and Aadhaar number, triggers
-- PAN-Aadhaar linkage verification via verifyPanAadhaarLinkAsync and creates an entry
-- in the IdfyVerification table. No-op when Aadhaar number is Nothing.
triggerPanAadhaarLinkageWhenPanAndAadhaarExist ::
  Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Text ->
  Flow ()
triggerPanAadhaarLinkageWhenPanAndAadhaarExist person merchantOpCityId mbAadhaarNumber = do
  logInfo ("triggerPanAadhaarLinkageWhenPanAndAadhaarExist: " <> show mbAadhaarNumber)
  whenJust mbAadhaarNumber $ \aadhaarNumber -> do
    logInfo ("aadhaarNumber: " <> show aadhaarNumber)
    verifyPanAadhaarLinkageIfPanExists person merchantOpCityId aadhaarNumber

-- | Verifies PAN-Aadhaar linkage when PAN card exists for the driver.
-- Checks driver_pan_card table; if present, calls verifyPanAadhaarLinkAsync and
-- creates an entry in idfy_verification with docType PanAadhaarLinkage.
verifyPanAadhaarLinkageIfPanExists ::
  Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  Text ->
  Flow ()
verifyPanAadhaarLinkageIfPanExists person merchantOpCityId aadhaarNumber = do
  logInfo ("verifyPanAadhaarLinkageIfPanExists: " <> show aadhaarNumber)
  mdriverPanCard <- DPQuery.findByDriverId person.id
  whenJust mdriverPanCard $ \driverPanCard -> do
    panNumber <- decrypt driverPanCard.panCardNumber
    CME.whenM (shouldTriggerPanAadhaarLinkage person merchantOpCityId driverPanCard.docType panNumber) $ do
      verifyRes <-
        Verification.verifyPanAadhaarLinkAsync person.merchantId merchantOpCityId $
          VI.VerifyPanAadhaarLinkAsyncReq {panNumber, aadhaarNumber, driverId = person.id.getId}
      logInfo ("verifyRes: " <> show verifyRes)
      case verifyRes.requestor of
        VT.Idfy -> do
          encPan <- encrypt panNumber
          now <- getCurrentTime
          ivEntity <- mkIdfyVerificationEntityPanAadhaarLink person driverPanCard.documentImageId1 verifyRes.requestId now encPan
          IVQuery.create ivEntity
        _ -> throwError $ InternalError ("Service provider not configured for PAN-Aadhaar linkage. Provider: " <> show verifyRes.requestor)

-- | Centralized gate for the PAN-Aadhaar linkage API call. Skips the call when
-- merchant has disabled the linkage or when the PAN is a business PAN (docType
-- or number prefix). Both PAN-upload and Aadhaar-upload flows route through
-- this so the guard can't be forgotten on either path.
shouldTriggerPanAadhaarLinkage ::
  Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DPan.PanType ->
  Text ->
  Flow Bool
shouldTriggerPanAadhaarLinkage _ merchantOpCityId docType panNumber = do
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let allowed = fromMaybe True transporterConfig.allowPanAadhaarLinkage
      isBusiness = docType == Just DPan.BUSINESS || isBusinessPan (Just panNumber)
  pure (allowed && not isBusiness)

verifyPanAadhaarLinkageIfAadhaarExists ::
  Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DPan.DriverPanCard ->
  Flow ()
verifyPanAadhaarLinkageIfAadhaarExists person merchantOpCityId mdriverPanCard = do
  -- Get Aadhaar number: for fleet owners query FleetOwnerInformation table,
  -- for drivers query DriverInformation table (encrypted; decrypt to get Text for API).
  -- AadhaarCard only stores aadhaarNumberHash (one-way), not the full number.
  logInfo ("verifyPanAadhaarLinkageIfAadhaarExists: mdriverPanCard isJust=" <> show (isJust mdriverPanCard))
  whenJust mdriverPanCard $ \driverPanCard -> do
    panNumber <- decrypt driverPanCard.panCardNumber
    CME.whenM (shouldTriggerPanAadhaarLinkage person merchantOpCityId driverPanCard.docType panNumber) $ do
      mbAadhaarNumber <- case person.role of
        role | DCommon.checkFleetOwnerRole role -> do
          fleetOwnerInfo <- QFOI.findByPrimaryKey person.id >>= fromMaybeM (PersonNotFound person.id.getId)
          traverse decrypt fleetOwnerInfo.aadhaarNumber
        _ -> do
          driverInfo <- DIQuery.findById person.id >>= fromMaybeM (PersonNotFound person.id.getId)
          traverse decrypt driverInfo.aadhaarNumber
      whenJust mbAadhaarNumber $ \aadhaarNumber -> do
        verifyRes <-
          Verification.verifyPanAadhaarLinkAsync person.merchantId merchantOpCityId $
            VI.VerifyPanAadhaarLinkAsyncReq {panNumber, aadhaarNumber, driverId = person.id.getId}
        logInfo ("verifyRes: " <> show verifyRes)
        case verifyRes.requestor of
          VT.Idfy -> do
            encPan <- encrypt panNumber
            now <- getCurrentTime
            ivEntity <- mkIdfyVerificationEntityPanAadhaarLink person driverPanCard.documentImageId1 verifyRes.requestId now encPan
            IVQuery.create ivEntity
          _ -> throwError $ InternalError ("Service provider not configured for PAN-Aadhaar linkage. Provider: " <> show verifyRes.requestor)

onVerifyPanAadhaarLink :: VerificationReqRecord -> VT.PanAadhaarLinkResponse -> VT.VerificationService -> Flow AckResponse
onVerifyPanAadhaarLink verificationReq output serviceName = do
  person <- Person.findById verificationReq.driverId >>= fromMaybeM (PersonNotFound verificationReq.driverId.getId)
  case serviceName of
    VT.Idfy -> do
      logInfo ("onVerifyPanAadhaarLink: " <> show output)
      IVQuery.updateExtractValidationStatus Domain.Success verificationReq.requestId
      case (output.isLinked, output.message) of
        (Just True, _) ->
          DPQuery.updatePanAadhaarLinkage (Just DPan.PAN_AADHAAR_LINKED) person.id
        (Just False, Just "Aadhaar linked to some other PAN") ->
          DPQuery.updatePanAadhaarLinkage (Just DPan.AADHAAR_LINKED_TO_OTHER_PAN) person.id
        (Just False, Just "This PAN number does not exist") ->
          DPQuery.updatePanAadhaarLinkage (Just DPan.PAN_DOES_NOT_EXIST) person.id
        (Just False, _) ->
          DPQuery.updatePanAadhaarLinkage (Just DPan.PAN_AADHAAR_NOT_LINKED) person.id
        (Nothing, _) ->
          logWarning $ "onVerifyPanAadhaarLink: Idfy response had no isLinked field, leaving column NULL. Payload: " <> show output
    _ -> throwError $ InternalError ("Unknown Service provider webhook encopuntered in onVerifyPanAadhaarLink. Name of provider : " <> show serviceName)
  -- Recompute and materialize the effective TDS rate now that linkage status
  -- has been updated. No-op unless PAN-Aadhaar-link TDS is enabled.
  materializeTdsRateFor person
  pure Ack
