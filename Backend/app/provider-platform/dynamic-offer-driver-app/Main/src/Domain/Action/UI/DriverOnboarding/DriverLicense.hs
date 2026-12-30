{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE ApplicativeDo #-}

module Domain.Action.UI.DriverOnboarding.DriverLicense
  ( DriverDLReq (..),
    DriverDLRes,
    verifyDL,
    onVerifyDL,
    cacheExtractedDl,
    cacheExtractedDlName,
    onVerifyDLHandler,
    convertUTCTimetoDate,
    findDLConfig,
    dlTakeoverAllowed,
    findDriverWithInfo,
    nameOnCardOrCached,
    getValidOwnDlImage,
    assertDlFailedAttemptsWithinLimit,
    recordDlFailedAttempt,
    replaceLicenseWithOtherNumber,
    assertExtractedDlMatches,
    ProviderDL (..),
    verifyDLNow,
    saveProviderDL,
    licenseStatus,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Text as T
import Data.Time (nominalDay, utctDay)
import Data.Tuple.Extra (both)
import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as VC
import qualified Domain.Types.CommonDocumentData as DCDD
import qualified Domain.Types.CommonDriverOnboardingDocuments as DCommonDoc
import qualified Domain.Types.DocStatus as DocStatus
import Domain.Types.DocumentVerificationConfig (DocumentVerificationConfig)
import qualified Domain.Types.DocumentVerificationConfig as DTO
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverLicense as Domain
import qualified Domain.Types.DriverPanCard as DPan
import Domain.Types.Extra.IdfyVerification (docTypeToText)
import qualified Domain.Types.HyperVergeVerification as Domain
import qualified Domain.Types.IdfyVerification as Domain
import qualified Domain.Types.Image as Image
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as Person
import qualified Domain.Types.TransporterConfig as DTC
import Domain.Types.VehicleCategory
import Kernel.External.Encryption
import Kernel.External.Ticket.Interface.Types as Ticket
import qualified Kernel.External.Verification.Interface.Idfy as Idfy
import qualified Kernel.External.Verification.Interface.Types as VerificationIntTypes
import Kernel.External.Verification.SafetyPortal.Types
import qualified Kernel.External.Verification.Types as VT
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Predicate
import Kernel.Types.Validation
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Kernel.Utils.Validation
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import SharedLogic.DriverOnboarding
import qualified SharedLogic.DriverOnboarding.CommonDocumentWrite as SCommonDocWrite
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import SharedLogic.DriverOnboarding.DocumentProtection (dropImagesProcessingAccess, readDocument)
import qualified SharedLogic.DriverOnboarding.DocumentRead as SDocRead
import SharedLogic.DriverOnboarding.OnboardingFlags.Types (OnboardingFlow)
import SharedLogic.DriverOnboarding.ProfilePhoto (setProfilePhotoFromDL)
import qualified SharedLogic.DriverOnboarding.VerifiedDocument as SVerifiedDoc
import SharedLogic.DriverOnboardingDocumentVersion (saveDLVersionMetadata)
import SharedLogic.Reminder.Helper (createReminder)
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.CommonDriverOnboardingDocumentsExtra as QCommonDocExtra
import qualified Storage.Queries.DriverInformation as DriverInfo
import qualified Storage.Queries.DriverLicense as Query
import qualified Storage.Queries.HyperVergeVerification as HVQuery
import qualified Storage.Queries.IdfyVerification as IVQuery
import qualified Storage.Queries.Image as ImageQuery
import qualified Storage.Queries.MorthVerification as MorthQuery
import qualified Storage.Queries.Person as Person
import qualified Tools.DriverBackgroundVerification as DriverBackgroundVerification
import Tools.Error
import qualified Tools.Ticket as TT
import qualified Tools.Utils as Utils
import qualified Tools.Verification as Verification

data DriverDLReq = DriverDLReq
  { driverLicenseNumber :: Text,
    operatingCity :: Text,
    driverDateOfBirth :: UTCTime,
    vehicleCategory :: Maybe VehicleCategory,
    imageId1 :: Id Image.Image,
    imageId2 :: Maybe (Id Image.Image),
    dateOfIssue :: Maybe UTCTime,
    dateOfExpiry :: Maybe UTCTime, -- the expiry printed on the licence, stored when no provider verifies it
    nameOnCard :: Maybe Text,
    nameOnCardFromSdk :: Maybe Text, -- used when frontend sdk is used for extraction
    requestId :: Maybe Text, -- used when frontend sdk is used for extraction
    sdkTransactionId :: Maybe Text, -- used when frontend sdk is used for extraction
    isDLImageValidated :: Maybe Bool
  }
  deriving (Generic, ToSchema, ToJSON, FromJSON)

type DriverDLRes = APISuccess

validateDriverDLReq :: UTCTime -> Validate DriverDLReq
validateDriverDLReq now DriverDLReq {..} =
  sequenceA_
    [ validateField "driverLicenseNumber" driverLicenseNumber licenseNum,
      validateField "driverDateOfBirth" driverDateOfBirth $ InRange @UTCTime t60YearsAgo t18YearsAgo
    ]
  where
    licenseNum = LengthInRange 5 20
    t18YearsAgo = yearsAgo 18
    t60YearsAgo = yearsAgo 80
    yearsAgo i = negate (nominalDay * 365 * i) `addUTCTime` now

validateDriverDLReqRegexFlow :: UTCTime -> Validate DriverDLReq
validateDriverDLReqRegexFlow now DriverDLReq {..} =
  sequenceA_
    [ validateField "driverLicenseNumber" driverLicenseNumber (MinLength 1),
      validateField "driverDateOfBirth" driverDateOfBirth $ InRange @UTCTime t60YearsAgo t18YearsAgo
    ]
  where
    t18YearsAgo = yearsAgo 18
    t60YearsAgo = yearsAgo 80
    yearsAgo i = negate (nominalDay * 365 * i) `addUTCTime` now

isDLNumberFormatValid :: OnboardingFlow m r => DTC.TransporterConfig -> DTO.DocumentVerificationConfig -> Text -> m Bool
isDLNumberFormatValid transporterConfig documentVerificationConfig normalizedDLNumber =
  validateByRegex "DL" transporterConfig documentVerificationConfig normalizedDLNumber (pure True)

verifyDL ::
  OnboardingFlow m r =>
  DPan.VerifiedBy ->
  -- | the caller approves this submit right away (admin upload with auto-approve), so it may add a version to an approved DL
  Bool ->
  Maybe DM.Merchant ->
  (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  DriverDLReq ->
  m DriverDLRes
verifyDL verifyBy autoApproved mbMerchant (personId, merchantId, merchantOpCityId) req@DriverDLReq {..} = do
  let isDashboard = verifyBy == DPan.DASHBOARD
  externalServiceRateLimitOptions <- asks (.externalServiceRateLimitOptions)
  checkSlidingWindowLimitWithOptions (makeVerifyDLHitsCountKey req.driverLicenseNumber) externalServiceRateLimitOptions
  now <- getCurrentTime
  documentVerificationConfig <- findDLConfig personId merchantOpCityId (fromMaybe CAR req.vehicleCategory)
  storage <- SVerifiedDoc.documentStorageFor merchantOpCityId personId DTO.DriverLicense (Just (fromMaybe CAR req.vehicleCategory))
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  unless isDashboard $ assertDlFailedAttemptsWithinLimit documentVerificationConfig personId
  let regexRules = getRegexRulesFromDocumentConfig documentVerificationConfig
      hasRegexRules = not (null regexRules)
  if hasRegexRules
    then runRequestValidation (validateDriverDLReqRegexFlow now) req
    else runRequestValidation (validateDriverDLReq now) req
  (person, driverInfo) <- findDriverWithInfo (if isDashboard then DriverAccountBlocked else DriverBlockedForLicenseChange) personId
  whenJust mbMerchant $ \merchant -> do
    unless (merchant.id == person.merchantId) $ throwError (PersonNotFound personId.getId)
  let forceImageCheck = documentVerificationConfig.forceImageVerification == Just True && not isDashboard
  unless isDashboard $ forM_ (imageId1 : maybeToList imageId2) ensureOwnDlImage
  let normalizedDLNumber = normalizeDocumentIdentifier transporterConfig driverLicenseNumber
  checkDLFormat <- isDLNumberFormatValid transporterConfig documentVerificationConfig normalizedDLNumber
  unless checkDLFormat $
    throwError (InvalidRequest "DL number format is not valid")
  (extractedNameOnCard, dateOfBirth) <-
    if isJust nameOnCardFromSdk
      then return (nameOnCardFromSdk, Nothing)
      else
        if (forceImageCheck || isNothing dateOfIssue) && documentVerificationConfig.checkExtraction && (not isDashboard || transporterConfig.checkImageExtractionForDashboard)
          then
            if req.isDLImageValidated == Just True && not forceImageCheck
              then do
                let nameOnTheCard = req.nameOnCard
                let dateOfBirth = Just $ convertUTCTimetoDate req.driverDateOfBirth
                return (nameOnTheCard, dateOfBirth)
              else do
                image1 <- getValidOwnDlImage personId imageId1
                image2 <- getValidOwnDlImage personId `mapM` imageId2
                resp <-
                  Verification.extractDLImage person.merchantId
                    merchantOpCityId
                    (Verification.ExtractImageReq {image1, image2, driverId = person.id.getId})
                    Nothing
                if resp.provider == Just VT.InternalOCR
                  then return (Nothing, Nothing)
                  else case resp.extractedDL of
                    Just extractedDL -> do
                      let extractDLNumber = preProcessDocumentIdentifier transporterConfig <$> extractedDL.dlNumber
                      let _nameOnCard = extractedDL.nameOnCard
                      -- disable this check for debugging with mock-idfy
                      cacheExtractedDl person.id extractDLNumber operatingCity
                      assertExtractedDlMatches transporterConfig imageId1 driverLicenseNumber driverDateOfBirth extractedDL
                      return (_nameOnCard, extractedDL.dateOfBirth)
                    Nothing -> throwImageError imageId1 ImageExtractionFailed
          else return (Nothing, Nothing)
  nameOnTheCard <- nameOnCardOrCached person.id extractedNameOnCard
  decryptedPanNumber <- mapM decrypt driverInfo.panNumber
  decryptedAadhaarNumber <- mapM decrypt driverInfo.aadhaarNumber
  decryptedDlNumber <- mapM decrypt driverInfo.dlNumber
  whenJust transporterConfig.dlNumberVerification $ \dlNumberVerification -> do
    when dlNumberVerification $ do
      fork "driver license verification in safety portal" $ do
        dlVerificationRes <-
          DriverBackgroundVerification.searchAgent person.merchantId merchantOpCityId $
            Agent {dl = Just driverLicenseNumber, voterId = Nothing}
        case dlVerificationRes.suspect of
          [] -> return ()
          res -> do
            let description = encodeToText res
            logInfo $ "Success: " <> show description
            ticket <- TT.createTicket merchantId merchantOpCityId (mkTicket description transporterConfig)
            logInfo $ "Ticket: " <> show ticket
            return ()
  let runDlFaceMatch = do
        -- Reuse the category-aware documentVerificationConfig resolved above (was a category-agnostic lookup).
        dlFaceOutcome <- runDocFaceMatch person documentVerificationConfig imageId1 Nothing (Just driverLicenseNumber)
        when (dlFaceOutcome == FMFail) $ throwError FaceMatchFailed
  let runBody = do
        when (isNameCompareRequired transporterConfig verifyBy) $
          validateDocument merchantId merchantOpCityId person.id nameOnTheCard dateOfBirth Nothing DTO.DriverLicense DriverDocument {panNumber = decryptedPanNumber, aadhaarNumber = decryptedAadhaarNumber, dlNumber = decryptedDlNumber, gstNumber = Nothing}
        mbExistingLicense <- Query.findByDLNumber driverLicenseNumber person.merchantId
        uploadedNumberHash <- getDbHash driverLicenseNumber
        -- A driver has one licence number. An approved licence with another number must be unlinked first; an
        -- unapproved one is replaced once this upload passes its checks, so a refused upload keeps it.
        mbLicenseWithOtherNumber <- mfilter (\license -> (license.licenseNumber & hash) /= uploadedNumberHash) <$> Query.findByDriverId personId
        whenJust mbLicenseWithOtherNumber $ \licenseWithOtherNumber ->
          when (licenseWithOtherNumber.verificationStatus == Documents.VALID) $ do
            Utils.cleanupUploadedImages ([imageId1] <> maybe [] (\img -> [img]) imageId2) personId
            throwImageError imageId1 DriverAlreadyLinked
        let replaceOwnLicenseWithOtherNumber =
              when (isJust mbLicenseWithOtherNumber) $
                replaceLicenseWithOtherNumber personId merchantId driverLicenseNumber (imageId1 : maybeToList imageId2)
        -- let mdriverLicense =
        --       mbExistingLicense >>= \dl ->
        --         if dl.verificationStatus == Documents.INVALID
        --           then Nothing
        --           else Just dl
        case mbExistingLicense of
          Just driverLicense -> do
            logTagInfo "verifyDL" $ "found existing DL record | dlNumber=" <> maskText driverLicenseNumber <> " | id=" <> driverLicense.id.getId <> " | verificationStatus=" <> show driverLicense.verificationStatus
            when (driverLicense.driverId /= personId && driverLicense.verificationStatus == Documents.VALID) $ do
              Utils.cleanupUploadedImages ([imageId1] <> maybe [] (\img -> [img]) imageId2) personId
              -- The photos are gone, as on main: a takeover uploads them again. The answer says whether one is possible.
              throwError $ DLAlreadyLinkedWithTakeover (dlTakeoverAllowed documentVerificationConfig)
            when (driverLicense.driverId /= personId && driverLicense.verificationStatus /= Documents.VALID) $ do
              otherDriver <- Person.findById driverLicense.driverId >>= fromMaybeM (PersonNotFound driverLicense.driverId.getId)
              void $ unlinkDriverDocument otherDriver.merchantOperatingCityId DTO.DriverLicense otherDriver
            -- Re-upload over an approved licence without auto-approve: only a new pending version is added, and the
            -- approved licence stays as is until an admin approves that version.
            let addsPendingVersion = driverLicense.verificationStatus == Documents.VALID && not autoApproved && transporterConfig.unifiedOnboardingFlagsRecompute == Just True
            if addsPendingVersion || fromMaybe False documentVerificationConfig.allowLicenseTransfer
              then pure ()
              else unless (driverLicense.licenseExpiry > now || maybe False (> now) dateOfExpiry) $ throwImageError imageId1 DLAlreadyUpdated
            when (driverLicense.verificationStatus == Documents.VALID && not autoApproved && not addsPendingVersion && not (fromMaybe False documentVerificationConfig.allowLicenseTransfer) && not (fromMaybe False transporterConfig.allowDlReupload)) $ do
              Utils.cleanupUploadedImages ([imageId1] <> maybe [] (\img -> [img]) imageId2) personId
              throwError $ DocumentAlreadyValidated "DL"
            runDlFaceMatch
            if addsPendingVersion
              then pure (Just driverLicense {Domain.documentImageId1 = imageId1, Domain.documentImageId2 = imageId2, Domain.driverDob = Just driverDateOfBirth, Domain.licenseExpiry = fromMaybe driverLicense.licenseExpiry dateOfExpiry})
              else
                Nothing
                  <$ if documentVerificationConfig.doStrictVerifcation
                    then do
                      when (driverLicense.verificationStatus == Documents.INVALID) $
                        if transporterConfig.enableBotFlow == Just True || transporterConfig.unifiedOnboardingFlagsRecompute == Just True
                          then Query.updateVerificationStatus Documents.PENDING driverLicense.documentImageId1
                          else throwError DLInvalid
                      replaceOwnLicenseWithOtherNumber
                      verifyDLFlow person merchantOpCityId documentVerificationConfig driverLicenseNumber driverDateOfBirth imageId1 imageId2 dateOfIssue nameOnTheCard req.vehicleCategory req.requestId sdkTransactionId
                    else do
                      replaceOwnLicenseWithOtherNumber
                      onVerifyDLHandler person (Just driverLicenseNumber) (Just (maybe "2099-12-12" (T.pack . show . utctDay) dateOfExpiry)) Nothing Nothing (Just . T.pack . show . utctDay $ driverDateOfBirth) documentVerificationConfig req.imageId1 req.imageId2 nameOnTheCard dateOfIssue req.vehicleCategory
          Nothing -> do
            runDlFaceMatch
            replaceOwnLicenseWithOtherNumber
            Nothing
              <$ if documentVerificationConfig.doStrictVerifcation
                then verifyDLFlow person merchantOpCityId documentVerificationConfig driverLicenseNumber driverDateOfBirth imageId1 imageId2 dateOfIssue nameOnTheCard req.vehicleCategory req.requestId sdkTransactionId
                else onVerifyDLHandler person (Just driverLicenseNumber) (Just (maybe "2099-12-12" (T.pack . show . utctDay) dateOfExpiry)) Nothing Nothing (Just . T.pack . show . utctDay $ driverDateOfBirth) documentVerificationConfig req.imageId1 req.imageId2 nameOnTheCard dateOfIssue req.vehicleCategory
  let runCommonBody = do
        when (isNameCompareRequired transporterConfig verifyBy) $
          validateDocument merchantId merchantOpCityId person.id nameOnTheCard dateOfBirth Nothing DTO.DriverLicense DriverDocument {panNumber = decryptedPanNumber, aadhaarNumber = decryptedAadhaarNumber, dlNumber = decryptedDlNumber, gstNumber = Nothing}
        mbTypedHolder <- Query.findByDLNumber driverLicenseNumber person.merchantId
        whenJust mbTypedHolder $ \holder ->
          when (holder.driverId /= personId && holder.verificationStatus == Documents.VALID) $ do
            Utils.cleanupUploadedImages ([imageId1] <> maybeToList imageId2) personId
            throwError $ DLAlreadyLinkedWithTakeover (dlTakeoverAllowed documentVerificationConfig)
        uploadedNumberHash <- getDbHash driverLicenseNumber
        mbCurrentLicense <- SDocRead.findDriverLicense personId
        whenJust mbCurrentLicense $ \current ->
          when (current.verificationStatus == Documents.VALID && (current.licenseNumber & hash) /= uploadedNumberHash) $ do
            Utils.cleanupUploadedImages ([imageId1] <> maybeToList imageId2) personId
            throwImageError imageId1 DriverAlreadyLinked
        runDlFaceMatch
        let addsPendingVersion = maybe False ((== Documents.VALID) . (.verificationStatus)) mbCurrentLicense && not autoApproved && transporterConfig.unifiedOnboardingFlagsRecompute == Just True
        if
            | addsPendingVersion -> do
              encryptedDL <- encrypt driverLicenseNumber
              let pendingVersionData =
                    DCDD.DriverLicenseData
                      DCDD.DlDocumentData
                        { licenseNumber = Just (SCommonDocWrite.encryptedDocumentValue encryptedDL),
                          driverName = nameOnTheCard,
                          driverDob = Just driverDateOfBirth,
                          licenseExpiry = dateOfExpiry <|> (mbCurrentLicense <&> (.licenseExpiry)),
                          classOfVehicles = Nothing,
                          dateOfIssue = dateOfIssue,
                          vehicleCategory = show <$> req.vehicleCategory,
                          extraFields = Nothing
                        }
              SCommonDocWrite.saveVerifiedCommonDocumentWithBack person merchantOpCityId imageId1 imageId2 DTO.DriverLicense pendingVersionData Documents.PENDING
            | documentVerificationConfig.doStrictVerifcation -> do
              encryptedDL <- encrypt driverLicenseNumber
              let pendingData =
                    DCDD.DriverLicenseData
                      DCDD.DlDocumentData
                        { licenseNumber = Just (SCommonDocWrite.encryptedDocumentValue encryptedDL),
                          driverName = nameOnTheCard,
                          driverDob = Just driverDateOfBirth,
                          licenseExpiry = Nothing,
                          classOfVehicles = Nothing,
                          dateOfIssue = dateOfIssue,
                          vehicleCategory = show <$> req.vehicleCategory,
                          extraFields = Nothing
                        }
              SCommonDocWrite.saveVerifiedCommonDocumentWithBack person merchantOpCityId imageId1 imageId2 DTO.DriverLicense pendingData Documents.PENDING
              verifyResult <- withTryCatch "verifyDL:commonVerifyDLFlow" $ verifyDLFlow person merchantOpCityId documentVerificationConfig driverLicenseNumber driverDateOfBirth imageId1 imageId2 dateOfIssue nameOnTheCard req.vehicleCategory req.requestId sdkTransactionId
              case verifyResult of
                Left err -> do
                  SCommonDocWrite.updateCommonDocumentStatus person imageId1 DTO.DriverLicense Documents.INVALID
                  throwIO err
                Right () -> pure ()
            | otherwise -> onVerifyDLHandler person (Just driverLicenseNumber) (Just (maybe "2099-12-12" (T.pack . show . utctDay) dateOfExpiry)) Nothing Nothing (Just . T.pack . show . utctDay $ driverDateOfBirth) documentVerificationConfig req.imageId1 req.imageId2 nameOnTheCard dateOfIssue req.vehicleCategory
  -- Set when the licence row was left untouched: the details to store for the new pending version.
  mbPendingVersionDL <-
    if
        | storage == ImageOnlyStorage -> Nothing <$ logInfo ("DL of " <> personId.getId <> " is image only in its config, keeping only the uploaded images")
        | storage == CommonDocumentStorage -> Nothing <$ withDocumentOperationLock "DL" personId.getId runCommonBody
        | otherwise -> withDocumentOperationLock "DL" personId.getId runBody
  -- Only an accepted submit becomes a version; a rejected one leaves its images unstamped.
  groupRegisteredImages (imageId1 : maybeToList imageId2)
  mbRegisteredDL <- maybe (Query.findByImageId imageId1) (pure . Just) mbPendingVersionDL
  whenJust mbRegisteredDL saveDLVersionMetadata
  return Success
  where
    ensureOwnDlImage imageId = do
      imageMetadata <- ImageQuery.findById imageId >>= fromMaybeM (ImageNotFound imageId.getId)
      unless (imageMetadata.personId == personId) $ throwError (ImageNotFound imageId.getId)
      unless (imageMetadata.imageType == DTO.DriverLicense) $
        throwError (ImageInvalidType (show DTO.DriverLicense) "")
      fileContent <- readDocument imageMetadata
      when (T.null fileContent) $ throwError (ImageNotFound imageId.getId)

    -- unlinkDLFromDriver :: Id Person.Person -> Flow ()
    -- unlinkDLFromDriver pId = do
    --   Query.deleteByDriverId pId
    --   DriverInfo.updateEnabledVerifiedState (cast pId) False (Just False)

    mkTicket description tConfig =
      Ticket.CreateTicketReq
        { category = "BlackListPortal",
          subCategory = Just "Onboarding Dl Verification",
          disposition = tConfig.kaptureDisposition,
          queue = tConfig.kaptureQueue,
          issueId = Nothing,
          issueDescription = description,
          mediaFiles = Nothing,
          name = Nothing,
          phoneNo = Nothing,
          personId = personId.getId,
          classification = Ticket.DRIVER,
          rideDescription = Nothing,
          becknIssueId = Nothing,
          ticketContext = Just Ticket.IssueTicket,
          xyneChannelId = Nothing,
          xyneTicketBody = Nothing,
          xyneSenderName = Nothing,
          xyneExternalId = Nothing,
          xyneBotLabel = Nothing,
          xyneCustomerRating = Nothing,
          xyneAirportType = Nothing,
          xyneFormFields = Nothing,
          xyneAssignedToEmail = Nothing
        }

    makeVerifyDLHitsCountKey :: Text -> Text
    makeVerifyDLHitsCountKey dlNumber = "VerifyDL:dlNumberHits:" <> dlNumber <> ":hitsCount"

-- | Whether this city's DL config lets a driver take over a license held by another driver: takeovers on, and
--   strict verification (without it a license is saved for manual review, never VALID).
dlTakeoverAllowed :: DocumentVerificationConfig -> Bool
dlTakeoverAllowed config = config.allowLicenseTransfer == Just True && config.doStrictVerifcation

-- | The DL config for a driver and vehicle category.
findDLConfig :: OnboardingFlow m r => Id Person.Person -> Id DMOC.MerchantOperatingCity -> VehicleCategory -> m DocumentVerificationConfig
findDLConfig personId merchantOpCityId vehicleCategory =
  DocConfigs.findDocConfigs
    DocConfigs.DocConfigContext
      { merchantOperatingCityId = merchantOpCityId,
        requestorId = personId,
        docsRequired = DocConfigs.Driver,
        documentType = Just DTO.DriverLicense,
        vehicleCategory = Just vehicleCategory
      }
    >>= fromMaybeM (DocumentVerificationConfigNotFound merchantOpCityId.getId (show DTO.DriverLicense)) . listToMaybe

-- | The driver and their driver information; refused while the driver is blocked.
findDriverWithInfo :: OnboardingFlow m r => (BlockErrorPayload -> DriverError) -> Id Person.Person -> m (Person.Person, DI.DriverInformation)
findDriverWithInfo blockedError personId = do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  driverInfo <- DriverInfo.findById (cast personId) >>= fromMaybeM (PersonNotFound personId.getId)
  when driverInfo.blocked $ throwError $ blockedError (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason)
  pure (person, driverInfo)

-- | The content of one of the driver's own VALID DL images.
getValidOwnDlImage :: OnboardingFlow m r => Id Person.Person -> Id Image.Image -> m Text
getValidOwnDlImage personId imageId = do
  imageMetadata <- ImageQuery.findById imageId >>= fromMaybeM (ImageNotFound imageId.getId)
  unless (imageMetadata.verificationStatus == Just Documents.VALID) $ throwError (ImageNotValid imageId.getId)
  unless (imageMetadata.personId == personId) $ throwError (ImageNotFound imageId.getId)
  unless (imageMetadata.imageType == DTO.DriverLicense) $
    throwError (ImageInvalidType (show DTO.DriverLicense) "")
  readDocument imageMetadata

makeFailedDlAttemptsKey :: Id Person.Person -> Text
makeFailedDlAttemptsKey personId = "VerifyDL:failedAttempts:" <> personId.getId

assertDlFailedAttemptsWithinLimit :: OnboardingFlow m r => DocumentVerificationConfig -> Id Person.Person -> m ()
assertDlFailedAttemptsWithinLimit config personId =
  whenJust ((,) <$> config.failedAttemptLimit <*> config.failedAttemptWindowSeconds) $ \(limit, windowSeconds) -> do
    attempts <- fromMaybe 0 <$> Redis.get @Int (makeFailedDlAttemptsKey personId)
    when (attempts >= limit) $ throwError (HitsLimitError windowSeconds)

recordDlFailedAttempt :: OnboardingFlow m r => DocumentVerificationConfig -> Id Person.Person -> m ()
recordDlFailedAttempt config personId =
  whenJust ((,) <$> config.failedAttemptLimit <*> config.failedAttemptWindowSeconds) $ \(_, windowSeconds) -> do
    attempts <- fromMaybe 0 <$> Redis.get @Int (makeFailedDlAttemptsKey personId)
    Redis.setExp (makeFailedDlAttemptsKey personId) (attempts + 1) windowSeconds

verifyDLFlow :: OnboardingFlow m r => Person.Person -> Id DMOC.MerchantOperatingCity -> DocumentVerificationConfig -> Text -> UTCTime -> Id Image.Image -> Maybe (Id Image.Image) -> Maybe UTCTime -> Maybe Text -> Maybe VehicleCategory -> Maybe Text -> Maybe Text -> m ()
verifyDLFlow person merchantOpCityId documentVerificationConfig dlNumber driverDateOfBirth imageId1 imageId2 dateOfIssue nameOnTheCard mbVehicleCategory mbReqId mbTxnId = do
  now <- getCurrentTime
  encryptedDL <- encrypt dlNumber
  case mbReqId of
    Just reqId -> HVQuery.create =<< mkHyperVergeVerificationEntity person imageId1 imageId2 mbVehicleCategory driverDateOfBirth dateOfIssue nameOnTheCard reqId now Domain.Success encryptedDL mbTxnId
    Nothing -> do
      let imageExtractionValidation =
            if isNothing dateOfIssue && documentVerificationConfig.checkExtraction
              then Domain.Success
              else Domain.Skipped
      verifyDLResult <-
        Verification.verifyDL person.merchantId merchantOpCityId $
          Verification.VerifyDLReq {dlNumber, dateOfBirth = driverDateOfBirth, driverId = person.id.getId, returnState = Just True, applicantMobile = Nothing}

      case verifyDLResult.verifyDLResp of
        VerificationIntTypes.AsyncDLResp res -> case res.requestor of
          VT.Idfy -> IVQuery.create =<< mkIdfyVerificationEntity person imageId1 imageId2 mbVehicleCategory driverDateOfBirth dateOfIssue nameOnTheCard res.requestId now imageExtractionValidation encryptedDL
          VT.HyperVergeRCDL -> HVQuery.create =<< mkHyperVergeVerificationEntity person imageId1 imageId2 mbVehicleCategory driverDateOfBirth dateOfIssue nameOnTheCard res.requestId now imageExtractionValidation encryptedDL res.transactionId
          _ -> throwError $ InternalError ("Service provider not configured to return DL verification async responses. Provider Name : " <> (show res.requestor))
        VerificationIntTypes.SyncDLResp resp -> do
          recordMorthDLResult person documentVerificationConfig encryptedDL dateOfIssue driverDateOfBirth mbVehicleCategory now resp
          onVerifyDLHandler person resp.response.licenseNumber (resp.response.t_validity_to <|> resp.response.nt_validity_to <|> Just "2099-12-12") resp.response.covs resp.response.driverName resp.response.dob documentVerificationConfig imageId1 imageId2 nameOnTheCard dateOfIssue mbVehicleCategory

-- | Remove the driver's license when it has another number than the given one, keeping the given upload's
--   images. Like an unlink, but the photos of this upload stay.
replaceLicenseWithOtherNumber :: OnboardingFlow m r => Id Person.Person -> Id DM.Merchant -> Text -> [Id Image.Image] -> m ()
replaceLicenseWithOtherNumber personId merchantId dlNumber keepImageIds = do
  numberHash <- getDbHash dlNumber
  mbOther <- mfilter (\license -> (license.licenseNumber & hash) /= numberHash) <$> Query.findByDriverId personId
  whenJust mbOther $ \_ -> do
    licenseImages <- ImageQuery.findImagesByPersonAndType Nothing Nothing merchantId personId DTO.DriverLicense
    Utils.cleanupUploadedImages (filter (`notElem` keepImageIds) (map (.id) licenseImages)) personId
    Query.deleteByDriverId personId

-- | The license number read from the photo is the typed one, and the dates of birth match.
assertExtractedDlMatches :: OnboardingFlow m r => DTC.TransporterConfig -> Id Image.Image -> Text -> UTCTime -> VerificationIntTypes.ExtractedDL -> m ()
assertExtractedDlMatches transporterConfig imageId typedNumber dob extractedDL = do
  let onCard = preProcessDocumentIdentifier transporterConfig <$> extractedDL.dlNumber
      typed = Just (preProcessDocumentIdentifier transporterConfig typedNumber)
  unless (onCard == typed) $
    throwImageError imageId $ ImageDocumentNumberMismatch (maybe "null" maskText onCard) (maybe "null" maskText typed)
  void $ compareDateOfBirth (VC.parseDateTime =<< extractedDL.dateOfBirth) (Just dob)

-- | Store a Morth answer, and count a license Morth didn't find as a failed attempt. Other providers: nothing.
recordMorthDLResult ::
  OnboardingFlow m r =>
  Person.Person ->
  DocumentVerificationConfig ->
  EncryptedHashedField 'AsEncrypted Text ->
  Maybe UTCTime ->
  UTCTime ->
  Maybe VehicleCategory ->
  UTCTime ->
  VerificationIntTypes.VerifyDLSyncResp ->
  m ()
recordMorthDLResult person config encryptedDL dateOfIssue dob mbVehicleCategory now resp =
  when (resp.requestor == VT.Morth || resp.requestor == VT.MorthV2) $ do
    let mbStatus = DocStatus.docStatusEnumToText $ if isJust resp.response.status then DocStatus.DOC_SUCCESS else DocStatus.DOC_FAILED
    morthEntity <- VC.mkMorthVerificationEntity person Nothing DTO.DriverLicense encryptedDL mbStatus dateOfIssue (Just dob) mbVehicleCategory Nothing Nothing (Just $ show resp.response) now
    MorthQuery.create morthEntity
    when (isNothing resp.response.status) $ recordDlFailedAttempt config person.id

-- | What a DL provider that answers at once says about a license it found.
data ProviderDL = ProviderDL
  { licenseNumber :: Text,
    expiry :: Maybe Text,
    covs :: Maybe [Idfy.CovDetail],
    driverName :: Maybe Text,
    dob :: Maybe Text
  }

-- | Check the license with the city's DL provider and wait for the answer. Nothing unless the provider says
--   VALID and gives a license number: MoRTH answers INVALID for a license it has no validity for, still echoing
--   the typed number, so any other answer counts as a failed attempt (a Morth miss is counted when recorded). A
--   provider that only answers later through its webhook is refused: the caller can't wait for it.
verifyDLNow ::
  OnboardingFlow m r =>
  Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  DocumentVerificationConfig ->
  Text ->
  UTCTime ->
  Maybe UTCTime ->
  Maybe VehicleCategory ->
  m (Maybe ProviderDL)
verifyDLNow person merchantOpCityId config dlNumber dob dateOfIssue mbVehicleCategory = do
  result <-
    Verification.verifyDL person.merchantId merchantOpCityId $
      Verification.VerifyDLReq {dlNumber, dateOfBirth = dob, driverId = person.id.getId, returnState = Just True, applicantMobile = Nothing}
  case result.verifyDLResp of
    VerificationIntTypes.AsyncDLResp _ -> throwError $ DocumentVerificationInProgress "DL"
    VerificationIntTypes.SyncDLResp resp -> do
      now <- getCurrentTime
      encryptedDL <- encrypt dlNumber
      recordMorthDLResult person config encryptedDL dateOfIssue dob mbVehicleCategory now resp
      let found = resp.response.status == Just "VALID"
      when (isJust resp.response.status && not found) $ recordDlFailedAttempt config person.id
      pure $
        (guard found *> resp.response.licenseNumber) <&> \licenseNumber ->
          ProviderDL
            { licenseNumber,
              expiry = resp.response.t_validity_to <|> resp.response.nt_validity_to <|> Just "2099-12-12",
              covs = resp.response.covs,
              driverName = resp.response.driverName,
              dob = resp.response.dob
            }

-- | Save a license the provider confirmed, as verifyDLFlow does with a provider's answer.
saveProviderDL :: OnboardingFlow m r => Person.Person -> DocumentVerificationConfig -> ProviderDL -> Id Image.Image -> Maybe (Id Image.Image) -> Maybe Text -> Maybe UTCTime -> Maybe VehicleCategory -> m ()
saveProviderDL person config providerDL imageId1 imageId2 nameOnTheCard dateOfIssue vehicleCategory =
  onVerifyDLHandler person (Just providerDL.licenseNumber) providerDL.expiry providerDL.covs providerDL.driverName providerDL.dob config imageId1 imageId2 nameOnTheCard dateOfIssue vehicleCategory

-- | From expiry and vehicle classes when the city verifies strictly, else manual review.
dlStatusFor :: DocumentVerificationConfig -> UTCTime -> [Text] -> UTCTime -> Documents.VerificationStatus
dlStatusFor config expiry classOfVehicles now =
  if config.doStrictVerifcation
    then validateDLStatus config expiry classOfVehicles now
    else Documents.MANUAL_VERIFICATION_REQUIRED

-- | The status a provider's answer will be saved with; Nothing when its expiry can't be read (nothing is saved then).
licenseStatus :: DocumentVerificationConfig -> Maybe Text -> Maybe [Idfy.CovDetail] -> UTCTime -> Maybe Documents.VerificationStatus
licenseStatus config dlExpiry covDetails now =
  convertTextToUTC dlExpiry <&> \expiry -> dlStatusFor config expiry (maybe [] (map (.cov)) covDetails) now

mkIdfyVerificationEntity :: OnboardingFlow m r => Person.Person -> Id Image.Image -> Maybe (Id Image.Image) -> Maybe VehicleCategory -> UTCTime -> Maybe UTCTime -> Maybe Text -> Text -> UTCTime -> Domain.ImageExtractionValidation -> EncryptedHashedField 'AsEncrypted Text -> m Domain.IdfyVerification
mkIdfyVerificationEntity person imageId1 imageId2 mbVehicleCategory driverDateOfBirth dateOfIssue nameOnTheCard requestId now imageExtractionValidation encryptedDL = do
  id <- generateGUID
  return $
    Domain.IdfyVerification
      { id,
        driverId = person.id,
        documentImageId1 = imageId1,
        documentImageId2 = imageId2,
        requestId,
        imageExtractionValidation = imageExtractionValidation,
        documentNumber = encryptedDL,
        issueDateOnDoc = dateOfIssue,
        driverDateOfBirth = Just driverDateOfBirth,
        docType = docTypeToText DTO.DriverLicense,
        status = "pending",
        idfyResponse = Nothing,
        retryCount = Just 0,
        nameOnCard = nameOnTheCard,
        vehicleCategory = mbVehicleCategory,
        merchantId = Just person.merchantId,
        merchantOperatingCityId = Just person.merchantOperatingCityId,
        airConditioned = Nothing,
        oxygen = Nothing,
        ventilator = Nothing,
        createdAt = now,
        updatedAt = now
      }

mkHyperVergeVerificationEntity :: OnboardingFlow m r => Person.Person -> Id Image.Image -> Maybe (Id Image.Image) -> Maybe VehicleCategory -> UTCTime -> Maybe UTCTime -> Maybe Text -> Text -> UTCTime -> Domain.ImageExtractionValidation -> EncryptedHashedField 'AsEncrypted Text -> Maybe Text -> m Domain.HyperVergeVerification
mkHyperVergeVerificationEntity person imageId1 imageId2 mbVehicleCategory driverDateOfBirth dateOfIssue nameOnTheCard requestId now imageExtractionValidation encryptedDL transactionId = do
  id <- generateGUID
  return $
    Domain.HyperVergeVerification
      { id,
        driverId = person.id,
        documentImageId1 = imageId1,
        documentImageId2 = imageId2,
        requestId,
        docType = DTO.DriverLicense,
        documentNumber = encryptedDL,
        driverDateOfBirth = Just driverDateOfBirth,
        imageExtractionValidation = imageExtractionValidation,
        issueDateOnDoc = dateOfIssue,
        status = "pending",
        hypervergeResponse = Nothing,
        vehicleCategory = mbVehicleCategory,
        airConditioned = Nothing,
        oxygen = Nothing,
        ventilator = Nothing,
        retryCount = Just 0,
        nameOnCard = nameOnTheCard,
        merchantId = Just person.merchantId,
        merchantOperatingCityId = Just person.merchantOperatingCityId,
        createdAt = now,
        updatedAt = now,
        ..
      }

onVerifyDL :: OnboardingFlow m r => VerificationReqRecord -> VerificationIntTypes.DLVerificationOutputInterface -> VT.VerificationService -> m AckResponse
onVerifyDL verificationReq output serviceName = do
  person <- Person.findById verificationReq.driverId >>= fromMaybeM (PersonNotFound verificationReq.driverId.getId)
  let key = dlCacheKey person.id
  extractedDlAndOperatingCity <- Redis.safeGet key
  void $ Redis.del key
  case (output.status, verificationReq.issueDateOnDoc, extractedDlAndOperatingCity, verificationReq.driverDateOfBirth) of
    (Just status, Just issueDate, Just (extractedDL, operatingCity), Just dob) | status == "id_not_found" -> dlNotFoundFallback issueDate (extractedDL, operatingCity) dob verificationReq person
    _ -> linkDl person
  where
    linkDl person = do
      if verificationReq.imageExtractionValidation == Domain.Skipped
        && isJust verificationReq.issueDateOnDoc
        && ( (convertUTCTimetoDate <$> verificationReq.issueDateOnDoc)
               /= (convertUTCTimetoDate <$> convertTextToUTC output.dateOfIssue)
           )
        then do
          case serviceName of
            VT.Idfy -> IVQuery.updateExtractValidationStatus Domain.Failed verificationReq.requestId
            VT.HyperVergeRCDL -> HVQuery.updateExtractValidationStatus Domain.Failed verificationReq.requestId
            _ -> throwError $ InternalError ("Unknown Service provider webhook encopuntered in onVerifyDL. Name of provider : " <> show serviceName)
          pure Ack
        else do
          documentVerificationConfig <-
            listToMaybe
              <$> DocConfigs.findDocConfigs
                DocConfigs.DocConfigContext
                  { merchantOperatingCityId = person.merchantOperatingCityId,
                    requestorId = person.id,
                    docsRequired = DocConfigs.Driver,
                    documentType = Just DTO.DriverLicense,
                    vehicleCategory = Just (fromMaybe CAR verificationReq.vehicleCategory)
                  }
              >>= fromMaybeM (DocumentVerificationConfigNotFound person.merchantOperatingCityId.getId (show DTO.DriverLicense))
          onVerifyDLHandler person output.licenseNumber (output.t_validity_to <|> output.nt_validity_to) output.covs output.driverName output.dob documentVerificationConfig verificationReq.documentImageId1 verificationReq.documentImageId2 verificationReq.nameOnCard Nothing verificationReq.vehicleCategory
          pure Ack

onVerifyDLHandler :: OnboardingFlow m r => Person.Person -> Maybe Text -> Maybe Text -> Maybe [Idfy.CovDetail] -> Maybe Text -> Maybe Text -> DocumentVerificationConfig -> Id Image.Image -> Maybe (Id Image.Image) -> Maybe Text -> Maybe UTCTime -> Maybe VehicleCategory -> m ()
onVerifyDLHandler person dlNumber dlExpiry covDetails name dob documentVerificationConfig imageId1 imageId2 nameOnTheCard dateOfIssue vehicleCategory = do
  now <- getCurrentTime
  id <- generateGUID
  mEncryptedDL <- encrypt `mapM` dlNumber
  let mLicenseExpiry = convertTextToUTC dlExpiry
  let mDriverLicense = createDL person.merchantId documentVerificationConfig person.id covDetails name dob id imageId1 imageId2 nameOnTheCard dateOfIssue vehicleCategory now <$> mEncryptedDL <*> mLicenseExpiry

  case mDriverLicense of
    Just driverLicense -> do
      (image1, image2) <- uncurry (liftA2 (,)) $ both (maybe (return Nothing) ImageQuery.findById) (Just imageId1, imageId2)
      -- Promote non-terminal images before resolution so MANUAL_VERIFICATION_REQUIRED doesn't read as FMDeferred.
      -- With no verifier and no face match nothing has checked the images: they stay pending until an admin decides.
      when (documentVerificationConfig.doStrictVerifcation || isJust documentVerificationConfig.faceMatchSourceDoc) $
        forM_ [(image1, Just imageId1), (image2, imageId2)] $ \(mbImg, mbImgId) ->
          when ((mbImg >>= (.verificationStatus)) `notElem` [Just Documents.VALID, Just Documents.INVALID]) $
            whenJust mbImgId $ ImageQuery.updateVerificationStatusAndFailureReason Documents.VALID (ImageNotValid "verificationStatus updated to VALID by dashboard.")
      -- Record stays PENDING until the face match passes; reuses a recorded result when the match already ran.
      finalStatus <-
        if driverLicense.verificationStatus == Documents.VALID
          then resolveFaceMatchVerificationStatus person documentVerificationConfig imageId1 Nothing dlNumber
          else pure driverLicense.verificationStatus
      let docImageInvalid = any (\mbImg -> (mbImg >>= (.verificationStatus)) == Just Documents.INVALID) [image1, image2]
      storage <- SVerifiedDoc.documentStorageFor person.merchantOperatingCityId person.id DTO.DriverLicense (Just (fromMaybe CAR vehicleCategory))
      isCommonImage <- SDocRead.isCommonDocumentImage imageId1
      let savesCommon = storage == CommonDocumentStorage || isCommonImage
      if savesCommon
        then SCommonDocWrite.saveVerifiedCommonDocumentWithBack person person.merchantOperatingCityId imageId1 imageId2 DTO.DriverLicense (SCommonDocWrite.driverLicenseDocumentData driverLicense) (if docImageInvalid then Documents.INVALID else finalStatus)
        else do
          Query.upsert driverLicense {Domain.verificationStatus = finalStatus}
          saveDLVersionMetadata driverLicense
          when docImageInvalid $ Query.updateVerificationStatus Documents.INVALID imageId1
      -- Runs in a fork, whichever provider verified the DL.
      when (person.role == Person.DRIVER && finalStatus == Documents.VALID && not docImageInvalid) $
        whenJust image1 $ setProfilePhotoFromDL person
      void $ withTryCatch "onVerifyDLHandler:dropImagesProcessingAccess" $ dropImagesProcessingAccess (imageId1 : maybeToList imageId2)
      case person.role of
        Person.DRIVER -> do
          DriverInfo.updateDlNumber mEncryptedDL person.id
        _ -> pure ()
      case driverLicense.driverName of
        Just name_ -> void $ Person.updateName name_ person.id
        Nothing -> pure ()
      -- Create reminders for DL when it's updated
      unless savesCommon $
        createReminder
          DVC.DriverLicense
          person.id
          person.merchantId
          person.merchantOperatingCityId
          (Just $ driverLicense.id.getId)
          (Just driverLicense.licenseExpiry)
          Nothing
      pure ()
    Nothing -> do
      mbPendingCommon <- mfilter ((== Documents.PENDING) . DCommonDoc.verificationStatus) <$> QCommonDocExtra.findByAnyImageId imageId1
      whenJust mbPendingCommon $ \_ -> SCommonDocWrite.updateCommonDocumentStatus person imageId1 DTO.DriverLicense Documents.INVALID

dlCacheKey :: Id Person.Person -> Text
dlCacheKey personId =
  "providerPlatform:dlCacheKey:" <> personId.getId

createDL ::
  Id DM.Merchant ->
  DTO.DocumentVerificationConfig ->
  Id Person.Person ->
  Maybe [Idfy.CovDetail] ->
  Maybe Text ->
  Maybe Text ->
  Id Domain.DriverLicense ->
  Id Image.Image ->
  Maybe (Id Image.Image) ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe VehicleCategory ->
  UTCTime ->
  EncryptedHashedField 'AsEncrypted Text ->
  UTCTime ->
  Domain.DriverLicense
createDL merchantId configs driverId covDetails name dob id imageId1 imageId2 nameOnTheCard dateOfIssue vehicleCategory now edl expiry = do
  let classOfVehicles = maybe [] (map (.cov)) covDetails
  let verificationStatus = dlStatusFor configs expiry classOfVehicles now
  let verifiedName = (\n -> if '*' `T.elem` n then Nothing else Just n) =<< name
  let driverName = verifiedName <|> nameOnTheCard
  Domain.DriverLicense
    { id,
      driverId,
      documentImageId1 = imageId1,
      documentImageId2 = imageId2,
      merchantId = Just merchantId,
      driverDob = convertTextToUTC dob,
      driverName,
      licenseNumber = edl,
      licenseExpiry = expiry,
      classOfVehicles,
      verificationStatus,
      failedRules = [],
      dateOfIssue,
      rejectReason = Nothing,
      rejectReasonKey = Nothing,
      vehicleCategory,
      consent = True,
      createdAt = now,
      updatedAt = now,
      consentTimestamp = now
    }

validateDLStatus :: DTO.DocumentVerificationConfig -> UTCTime -> [Text] -> UTCTime -> Documents.VerificationStatus
validateDLStatus configs expiry cov now = do
  case configs.supportedVehicleClasses of
    DTO.DLValidClasses [] -> Documents.INVALID
    DTO.DLValidClasses validCOVs -> do
      let validCOVsCheck = configs.vehicleClassCheckType
      let isCOVValid = foldr' (\x acc -> isValidCOVDL validCOVs validCOVsCheck x || acc) False cov
      if ((not configs.checkExpiry) || now < expiry) && isCOVValid then Documents.VALID else Documents.INVALID
    _ -> Documents.INVALID

isValidCOVDL :: [Text] -> DTO.VehicleClassCheckType -> Text -> Bool
isValidCOVDL validCOVs validCOVsCheck cov =
  checkForClass
  where
    checkForClass = foldr' (\x acc -> classCheckFunction validCOVsCheck (T.toUpper x) (T.toUpper cov) || acc) False validCOVs

cacheExtractedDl :: OnboardingFlow m r => Id Person.Person -> Maybe Text -> Text -> m ()
cacheExtractedDl _ Nothing _ = return ()
cacheExtractedDl personId extractedDL operatingCity = do
  let key = dlCacheKey personId
  authTokenCacheExpiry <- getSeconds <$> asks (.authTokenCacheExpiry)
  Redis.setExp key (extractedDL, operatingCity) authTokenCacheExpiry

dlNameCacheKey :: Id Person.Person -> Text
dlNameCacheKey personId =
  "providerPlatform:dlNameCacheKey:" <> personId.getId

cacheExtractedDlName :: OnboardingFlow m r => Id Person.Person -> Maybe Text -> m ()
cacheExtractedDlName personId (Just name) | not (T.null name) = do
  authTokenCacheExpiry <- getSeconds <$> asks (.authTokenCacheExpiry)
  Redis.setExp (dlNameCacheKey personId) name authTokenCacheExpiry
cacheExtractedDlName _ _ = return ()

getCachedExtractedDlName :: OnboardingFlow m r => Id Person.Person -> m (Maybe Text)
getCachedExtractedDlName personId = Redis.safeGet (dlNameCacheKey personId)

-- | The name read from the DL photo, else the one cached from the driver's earlier DL photo read.
nameOnCardOrCached :: OnboardingFlow m r => Id Person.Person -> Maybe Text -> m (Maybe Text)
nameOnCardOrCached personId = \case
  Just name | not (T.null name) -> pure (Just name)
  _ -> getCachedExtractedDlName personId

dlNotFoundFallback :: OnboardingFlow m r => UTCTime -> (Text, Text) -> UTCTime -> VerificationReqRecord -> Person.Person -> m AckResponse
dlNotFoundFallback issueDate (extractedDL, operatingCity) dob verificationReq person = do
  let dlreq =
        DriverDLReq
          { driverLicenseNumber = extractedDL,
            operatingCity = operatingCity,
            driverDateOfBirth = dob,
            imageId1 = verificationReq.documentImageId1,
            imageId2 = verificationReq.documentImageId2,
            vehicleCategory = verificationReq.vehicleCategory,
            dateOfIssue = Just issueDate,
            dateOfExpiry = Nothing,
            nameOnCardFromSdk = Nothing,
            nameOnCard = verificationReq.nameOnCard,
            requestId = Nothing,
            sdkTransactionId = Nothing,
            isDLImageValidated = Nothing
          }
  void $ verifyDL DPan.FRONTEND_SDK False Nothing (person.id, person.merchantId, person.merchantOperatingCityId) dlreq
  return Ack
