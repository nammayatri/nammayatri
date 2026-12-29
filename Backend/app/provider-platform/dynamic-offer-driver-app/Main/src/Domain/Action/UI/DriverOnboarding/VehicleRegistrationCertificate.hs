{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE ApplicativeDo #-}

module Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate
  ( DriverVehicleDetails (..),
    DriverRCReq (..),
    DriverRCRes,
    RCStatusReq (..),
    RCValidationReq (..),
    verifyRC,
    parseDateTime,
    onVerifyRC,
    convertUTCTimetoDate,
    deactivateCurrentRC,
    linkRCStatus,
    RCActivationSource (..),
    removeVehicle,
    deactivateRC,
    endRCAssociationsAndRemoveVehicle,
    RCScope (..),
    deleteRC,
    getAllLinkedRCs,
    LinkedRC (..),
    DeleteRCReq (..),
    convertTextToUTC,
    defaultAssociationEnd,
    mkHyperVergeVerificationEntity,
    mkMorthVerificationEntity,
    saveRCProviderAnswer,
    validateRCResponse,
    VerificationReqRecord (..),
  )
where

import Control.Applicative ((<|>))
import Control.Monad.Extra (maybeM)
import Data.Aeson hiding (Success)
import qualified Data.HashMap.Strict as HM
import qualified Data.List as DL
import qualified Data.Text as T hiding (elem, find, map, zip)
import Data.Time (Day)
import Domain.Action.Internal.ProcessingChangeOnline (processingChangeOffline, processingChangeOnline)
import qualified Domain.Types.Common as DCommon
import qualified Domain.Types.DocStatus as DocStatus
import qualified Domain.Types.DocumentVerificationConfig as ODC
import qualified Domain.Types.DriverFlowStatus as DDFS
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverRCAssociation as Fields
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.HyperVergeVerification as Domain
import qualified Domain.Types.IdfyVerification as Domain
import qualified Domain.Types.Image as Image
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MorthVerification as MorthDomain
import qualified Domain.Types.Person as Person
import Domain.Types.RCValidationRules
import Domain.Types.TranslationKey (storedText)
import Domain.Types.TranslationKeys (DocumentRejectReason (..), RcRuleFailure (..), TranslationKey (..), documentRejectReasonText)
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.Vehicle as DVeh
import qualified Domain.Types.VehicleCategory as DVC
import qualified Domain.Types.VehicleDetails as Fields
import qualified Domain.Types.VehicleRegistrationCertificate as DVRC
import qualified Domain.Types.VehicleRegistrationCertificate as Domain
import qualified Domain.Types.VehicleVariant as DV
import Environment
import Kernel.Beam.Functions
import Kernel.Beam.Lib.UtilsTH (HasSchemaName)
import Kernel.External.Encryption
import Kernel.External.Types (Language (..), SchedulerFlow, ServiceFlow, VerificationFlow)
import qualified Kernel.External.Verification.Types as VT
import Kernel.Prelude hiding (find)
import qualified Kernel.Storage.ClickhouseV2 as CH
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.APISuccess
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Predicate
import Kernel.Utils.Common
import qualified Kernel.Utils.Predicates as P
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Kernel.Utils.Validation
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.IncentiveJourney.Storage.Beam.BeamFlow (BeamFlow)
import Lib.Scheduler.JobStorageType.DB.Table (SchedulerJobT)
import qualified SharedLogic.Analytics as Analytics
import SharedLogic.DriverOnboarding
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import SharedLogic.DriverOnboarding.DocumentProtection (dropImagesProcessingAccess, readDocument)
import qualified SharedLogic.DriverOnboarding.MorthRetry as MorthRetry
import SharedLogic.DriverOnboarding.OnboardingFlags.Types (OnboardingFlow)
import SharedLogic.DriverOnboardingDocumentVersion (saveRCVersionMetadata)
import qualified SharedLogic.FleetDriverSettings as FDS
import qualified SharedLogic.RCTakeoverVerification as RCTakeover
import qualified SharedLogic.RCTransferNotice as RCTransferNotice
import SharedLogic.Reminder.Helper (createReminder)
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.Driver.OnBoarding as CQO
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Storage.DocumentVault (DocumentVault)
import qualified Storage.Queries.DriverInformation as DIQuery
import Storage.Queries.DriverRCAssociation (buildRcHM)
import qualified Storage.Queries.DriverRCAssociation as DAQuery
import qualified Storage.Queries.FleetDriverAssociationExtra as FDA
import qualified Storage.Queries.FleetRCAssociation as FRCAssoc
import qualified Storage.Queries.HyperVergeVerification as HVQuery
import qualified Storage.Queries.IdfyVerification as IVQuery
import qualified Storage.Queries.Image as ImageQuery
import qualified Storage.Queries.MorthVerification as MorthQuery
import qualified Storage.Queries.Person as Person
import Storage.Queries.RCValidationRules
import qualified Storage.Queries.Vehicle as VQuery
import qualified Storage.Queries.VehicleDetails as CQVD
import qualified Storage.Queries.VehicleRegistrationCertificate as RCQuery
import qualified Storage.Queries.VehicleRegistrationCertificateExtra as VRCExtra
import Tools.Error
import qualified Tools.Verification as Verification

data DriverVehicleDetails = DriverVehicleDetails
  { vehicleManufacturer :: Text,
    vehicleModel :: Text,
    vehicleColour :: Text,
    vehicleDoors :: Maybe Int,
    vehicleSeatBelts :: Maybe Int,
    vehicleModelYear :: Maybe Int
  }
  deriving (Generic, ToSchema, Show, ToJSON, FromJSON)

data DriverRCReq = DriverRCReq
  { vehicleRegistrationCertNumber :: Text,
    imageId :: Id Image.Image,
    imageId2 :: Maybe (Id Image.Image), -- backside of RC document
    udinNumber :: Maybe Text, -- For TTEN certificate validation (TOTO)
    operatingCity :: Text,
    dateOfRegistration :: Maybe UTCTime, -- updatable
    vehicleCategory :: Maybe DVC.VehicleCategory,
    vehicleClass :: Maybe Text,
    airConditioned :: Maybe Bool,
    oxygen :: Maybe Bool,
    ventilator :: Maybe Bool,
    vehicleDetails :: Maybe DriverVehicleDetails,
    isRCImageValidated :: Maybe Bool, -- updatable
    engineNumber :: Maybe Text,
    chassisNumber :: Maybe Text,
    previousRcNumber :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

type DriverRCRes = APISuccess

data LinkedRC = LinkedRC
  { rcDetails :: VehicleRegistrationCertificateAPIEntity,
    rcActive :: Bool,
    isFleetRC :: Bool,
    isValid :: Maybe Bool
  }
  deriving (Generic, ToSchema, ToJSON, FromJSON)

newtype DeleteRCReq = DeleteRCReq
  { rcNo :: Text
  }
  deriving (Generic, ToSchema, ToJSON, FromJSON)

data RCStatusReq = RCStatusReq
  { rcNo :: Text,
    isActivate :: Bool,
    -- | Sent as true by driver app builds that have the RC takeover photo screen. Older builds send nothing,
    --   so a takeover that needs a photo tells them to update the app instead of asking for a photo.
    supportsTakeoverPhoto :: Maybe Bool
  }
  deriving (Generic, ToSchema, ToJSON, FromJSON)

data RCValidationReq = RCValidationReq
  { fuelType :: Maybe Text,
    vehicleClass :: Maybe Text,
    manufacturer :: Maybe Text,
    model :: Maybe Text,
    mYManufacturing :: Maybe Day
  }
  deriving (Generic, Show, ToJSON, FromJSON)

validateDriverRCReq :: Validate DriverRCReq
validateDriverRCReq DriverRCReq {..} =
  sequenceA_
    [validateField "vehicleRegistrationCertNumber" vehicleRegistrationCertNumber P.vehicleRegistrationCertNumberRule]

validateDriverRCReqRegexFlow :: Validate DriverRCReq
validateDriverRCReqRegexFlow DriverRCReq {..} =
  sequenceA_
    [validateField "vehicleRegistrationCertNumber" vehicleRegistrationCertNumber (MinLength 1)]

prefixMatchedResult :: Text -> [Text] -> Bool
prefixMatchedResult rcNumber = DL.any (`T.isPrefixOf` rcNumber)

isRCNumberFormatValid :: DTC.TransporterConfig -> ODC.DocumentVerificationConfig -> Text -> Flow Bool
isRCNumberFormatValid transporterConfig documentVerificationConfig normalizedRCNumber = do
  let normalizedPrefixList = normalizeDocumentIdentifier transporterConfig <$> documentVerificationConfig.rcNumberPrefixList
      rcLength = T.length normalizedRCNumber
      isLegacyCertNumFormatValid =
        rcLength >= 5
          && rcLength <= 12
          && T.all (\ch -> (ch >= 'A' && ch <= 'Z') || (ch >= '0' && ch <= '9') || ch == ',') normalizedRCNumber
      fallbackCheck =
        pure $
          (null normalizedPrefixList || prefixMatchedResult normalizedRCNumber normalizedPrefixList)
            && isLegacyCertNumFormatValid
  validateByRegex "RC" transporterConfig documentVerificationConfig normalizedRCNumber fallbackCheck

verifyRC ::
  Bool ->
  Bool ->
  Maybe DM.Merchant ->
  (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  DriverRCReq ->
  Bool ->
  Maybe (Id Person.Person) ->
  Flow DriverRCRes
verifyRC isDashboard autoApproved mbMerchant (personId, _, merchantOpCityId) req bulkUpload mbFleetOwnerId = do
  externalServiceRateLimitOptions <- asks (.externalServiceRateLimitOptions)
  checkSlidingWindowLimitWithOptions (makeVerifyRCHitsCountKey req.vehicleRegistrationCertNumber) externalServiceRateLimitOptions

  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)

  let isTtenCertificate = isJust req.udinNumber
  documentVerificationConfig <-
    listToMaybe
      <$> DocConfigs.findDocConfigs
        DocConfigs.DocConfigContext
          { merchantOperatingCityId = merchantOpCityId,
            requestorId = fromMaybe personId mbFleetOwnerId,
            docsRequired = DocConfigs.Vehicle,
            documentType = Just ODC.VehicleRegistrationCertificate,
            vehicleCategory = Just (fromMaybe DVC.CAR req.vehicleCategory)
          }
      >>= fromMaybeM (DocumentVerificationConfigNotFound merchantOpCityId.getId (show ODC.VehicleRegistrationCertificate))
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  unless isTtenCertificate $ do
    let regexRules = getRegexRulesFromDocumentConfig documentVerificationConfig
        hasRegexRules = not (null regexRules)
    if hasRegexRules
      then runRequestValidation validateDriverRCReqRegexFlow req
      else runRequestValidation validateDriverRCReq req
    let normalizedRCNumber = normalizeDocumentIdentifier transporterConfig req.vehicleRegistrationCertNumber
    checkRCFormat <- isRCNumberFormatValid transporterConfig documentVerificationConfig normalizedRCNumber
    unless checkRCFormat $ do
      if hasRegexRules
        then throwError (InvalidRequest "RC number format is not valid")
        else throwError (InvalidRequest "RC number prefix is not valid")

  (blocked, _) <- getDriverDocumentInfo person
  when blocked $ throwError AccountBlocked
  VRCExtra.findLastVehicleRCWrapper req.vehicleRegistrationCertNumber >>= \mbBlockedRC ->
    when ((mbBlockedRC >>= (.isBlocked)) == Just True) $ throwError RCBlocked
  whenJust mbMerchant $ \merchant -> do
    unless (merchant.id == person.merchantId) $ throwError (PersonNotFound personId.getId)
  when (person.role == Person.DRIVER) $ do
    allLinkedRCs <- DAQuery.findAllLinkedByDriverId personId
    rcs <- RCQuery.findAllById (map (.rcId) allLinkedRCs)
    -- Re-uploading a vehicle the driver is already linked to adds no link, so the limit does not apply to it.
    certNumberHash <- getDbHash req.vehicleRegistrationCertNumber
    let alreadyLinked = any (\rc -> (rc.certificateNumber & (.hash)) == certNumberHash) rcs
        validLinkedRCs = Kernel.Prelude.filter (\rc -> rc.verificationStatus /= Documents.INVALID) rcs
    unless (alreadyLinked || length validLinkedRCs < (transporterConfig.rcLimit + (if isDashboard then 1 else 0))) $ throwError (RCLimitReached transporterConfig.rcLimit)
  when
    ( person.role == Person.DRIVER && isNothing mbFleetOwnerId
        && transporterConfig.blockDriverOwnRCForFleetDrivers == Just True
    )
    $ do
      mbFleetAssoc <- FDA.findByDriverId personId True
      whenJust mbFleetAssoc $ \_ ->
        throwError (InvalidRequest "Fleet drivers cannot register their own vehicle. Use a fleet vehicle.")
  let mbAirConditioned = maybe req.airConditioned (\category -> if category `elem` [DVC.CAR, DVC.AMBULANCE, DVC.BUS] then req.airConditioned else Just False) req.vehicleCategory
      (mbOxygen, mbVentilator) = maybe (req.oxygen, req.ventilator) (\category -> if category == DVC.AMBULANCE then (req.oxygen, req.ventilator) else (Just False, Just False)) req.vehicleCategory

  let isDriverAppRequest = not isDashboard && not bulkUpload && isNothing mbMerchant && isNothing mbFleetOwnerId
      forceImageCheck = documentVerificationConfig.forceImageVerification == Just True && isDriverAppRequest
  when (isDriverAppRequest && not isTtenCertificate) $
    forM_ (req.imageId : maybeToList req.imageId2) ensureOwnRcImage
  unless isTtenCertificate $
    when
      ( isNothing req.vehicleDetails && (forceImageCheck || isNothing req.dateOfRegistration) && documentVerificationConfig.checkExtraction
          && (not isDashboard || transporterConfig.checkImageExtractionForDashboard)
          && (not bulkUpload)
          && (forceImageCheck || isNothing req.isRCImageValidated || req.isRCImageValidated == Just False)
      )
      $ do
        image <- getImage req.imageId
        image2 <- getImage `mapM` req.imageId2
        resp <-
          Verification.extractRCImage person.merchantId
            merchantOpCityId
            (Verification.ExtractImageReq {image1 = image, image2, driverId = person.id.getId})
            Nothing
        unless (resp.provider == Just VT.InternalOCR) $
          case resp.extractedRC of
            Just extractedRC -> do
              let extractRCNumber = preProcessDocumentIdentifier transporterConfig <$> extractedRC.rcNumber
              let rcNumber = preProcessDocumentIdentifier transporterConfig <$> Just req.vehicleRegistrationCertNumber
              -- disable this check for debugging with mock-idfy
              unless (extractRCNumber == rcNumber) $
                throwImageError req.imageId $ ImageDocumentNumberMismatch (maybe "null" maskText extractRCNumber) (maybe "null" maskText rcNumber)
            Nothing -> throwImageError req.imageId ImageExtractionFailed
  whenJust mbFleetOwnerId $ \fleetOwnerId -> do
    -- Reject cross-fleet hijacks: if the RC is already linked to a different
    -- fleet owner, fail rather than silently re-linking it to this fleet.
    mbExistingRC <- VRCExtra.findLastVehicleRCWrapper req.vehicleRegistrationCertNumber
    whenJust mbExistingRC $ \existingRC ->
      whenJust existingRC.fleetOwnerId $ \existingFleetId ->
        when (existingFleetId /= fleetOwnerId.getId) $
          throwError VehicleBelongsToAnotherFleet
    Redis.set (makeFleetOwnerKey transporterConfig req.vehicleRegistrationCertNumber) fleetOwnerId.getId
    -- Optionally update existing RC's fleetOwnerId in DB if enabled via transporterConfig
    updateExistingRCFleetOwnerIfEnabled transporterConfig req.vehicleRegistrationCertNumber fleetOwnerId
  whenJust req.previousRcNumber $ \prevRcNo ->
    when (transporterConfig.allowInvalidRcDeletionOnReplacement == Just True && prevRcNo /= req.vehicleRegistrationCertNumber) $
      fork "delete previous invalid RC and associations" $
        deleteVehicleWithAllAssociations personId mbFleetOwnerId prevRcNo
  encryptedRC <- encrypt req.vehicleRegistrationCertNumber
  let imageExtractionValidation = bool Domain.Skipped Domain.Success (isNothing req.dateOfRegistration && documentVerificationConfig.checkExtraction && not isTtenCertificate)
  -- Re-upload of an approved RC by someone already linked to the vehicle, without auto-approve: only a new pending
  -- version is added, and the approved RC stays as is until an admin approves this new version. Registering an approved
  -- RC one is not linked to still goes through the handler, which links the vehicle.
  mbPendingVersionRC <- withDocumentOperationLock "RC" personId.getId $ do
    mbApprovedLinkedRC <-
      if autoApproved || transporterConfig.unifiedOnboardingFlagsRecompute /= Just True
        then pure Nothing
        else do
          mbExistingRC <- VRCExtra.findLastVehicleRCWrapper req.vehicleRegistrationCertNumber
          now <- getCurrentTime
          case mbExistingRC of
            Just rc | rc.verificationStatus == Documents.VALID -> do
              linked <- case person.role of
                role | isFleetRole role -> isJust <$> FRCAssoc.findLinkedByRCIdAndFleetOwnerId person.id rc.id now
                _ -> isJust <$> DAQuery.findLinkedByRCIdAndDriverId person.id rc.id now
              pure (if linked then Just rc else Nothing)
            _ -> pure Nothing
    case mbApprovedLinkedRC of
      Just rc ->
        pure . Just $ case req.vehicleDetails of
          Just DriverVehicleDetails {..} -> rc {DVRC.documentImageId = req.imageId, DVRC.documentImageId2 = req.imageId2, DVRC.vehicleManufacturer = Just vehicleManufacturer, DVRC.vehicleModel = Just vehicleModel, DVRC.vehicleColor = Just vehicleColour, DVRC.vehicleModelYear = vehicleModelYear}
          Nothing -> rc {DVRC.documentImageId = req.imageId, DVRC.documentImageId2 = req.imageId2}
      Nothing ->
        Nothing <$ case req.vehicleDetails of
          Just vDetails@DriverVehicleDetails {..} -> do
            merchantOpCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
            let rcFleetOwnerId = mbFleetOwnerId <|> (if isFleetRole person.role then Just personId else Nothing)
            onboardingType <- FDA.findVehicleOnboardingType ((.getId) <$> rcFleetOwnerId) personId
            let vehicleType = Just (DFO.onboardingVehicleType onboardingType)
            makeModelRows <- CQVD.findAllByMakeAndModelForCity merchantOpCity.country merchantOpCity.id vehicleManufacturer vehicleModel
            let rowFor year rowVehicleType = DL.find (\row -> row.year == year && row.vehicleType == rowVehicleType) makeModelRows
                vehicleDetails = rowFor vehicleModelYear vehicleType <|> rowFor Nothing vehicleType <|> rowFor vehicleModelYear Nothing <|> rowFor Nothing Nothing
            let mbVehicleVariant =
                  (vehicleDetails <&> (.vehicleVariant)) <|> transporterConfig.missingMappingFallbackVariant
            void $ onVerifyRCHandler person (buildRCVerificationResponse vehicleDetails vehicleColour vehicleManufacturer vehicleModel req.vehicleCategory req.vehicleClass) req.vehicleCategory mbAirConditioned req.imageId req.imageId2 mbVehicleVariant vehicleDoors vehicleSeatBelts req.dateOfRegistration vDetails.vehicleModelYear mbOxygen mbVentilator Nothing (Just imageExtractionValidation) (Just encryptedRC) req.imageId Nothing Nothing (not autoApproved)
          Nothing -> verifyRCFlow person merchantOpCityId (fromMaybe True transporterConfig.useCategoryBasedVerificationPriorityList) req.vehicleRegistrationCertNumber req.imageId req.imageId2 req.dateOfRegistration req.vehicleCategory mbAirConditioned mbOxygen mbVentilator encryptedRC imageExtractionValidation req.udinNumber req.engineNumber req.chassisNumber
  -- Only an accepted submit becomes a version; a rejected one leaves its images unstamped.
  groupRegisteredImages (req.imageId : maybeToList req.imageId2)
  -- The handler was skipped, so the new photos get their vehicle tag here.
  whenJust mbPendingVersionRC $ \rc -> ImageQuery.updateRcIdByIds (Just rc.id.getId) (req.imageId : maybeToList req.imageId2)
  mbRegisteredRC <- maybe (RCQuery.findByImageId req.imageId) (pure . Just) mbPendingVersionRC
  whenJust mbRegisteredRC saveRCVersionMetadata
  return Success
  where
    getImage :: Id Image.Image -> Flow Text
    getImage imageId_ = do
      imageMetadata <- ImageQuery.findById imageId_ >>= fromMaybeM (ImageNotFound imageId_.getId)
      unless (imageMetadata.verificationStatus == Just Documents.VALID) $ throwError (ImageNotValid imageId_.getId)
      unless (imageMetadata.personId == personId) $ throwError (ImageNotFound imageId_.getId)
      unless (imageMetadata.imageType == ODC.VehicleRegistrationCertificate) $
        throwError (ImageInvalidType (show ODC.VehicleRegistrationCertificate) "")
      Redis.withWaitAndLockRedis (imageS3Lock (imageMetadata.s3Path)) 5 50000 $
        readDocument imageMetadata

    ensureOwnRcImage :: Id Image.Image -> Flow ()
    ensureOwnRcImage imageId_ = do
      imageMetadata <- ImageQuery.findById imageId_ >>= fromMaybeM (ImageNotFound imageId_.getId)
      unless (imageMetadata.personId == personId) $ throwError (ImageNotFound imageId_.getId)
      unless (imageMetadata.imageType == ODC.VehicleRegistrationCertificate) $
        throwError (ImageInvalidType (show ODC.VehicleRegistrationCertificate) "")
      fileContent <- readDocument imageMetadata
      when (T.null fileContent) $ throwError (ImageNotFound imageId_.getId)

    -- When enabled via transporterConfig, update any existing VehicleRegistrationCertificate
    -- row for this registration number with the new fleetOwnerId.
    updateExistingRCFleetOwnerIfEnabled ::
      DTC.TransporterConfig ->
      Text ->
      Id Person.Person ->
      Flow ()
    updateExistingRCFleetOwnerIfEnabled transporterConfig regNumber fleetOwnerId = do
      when (fromMaybe False transporterConfig.linkFleetToUnVerifiedExistingRC) $ do
        mbExistingRC <- VRCExtra.findLastVehicleRCWrapper regNumber
        whenJust mbExistingRC $ \existingRC -> linkRCToFleet transporterConfig fleetOwnerId existingRC

    buildRCVerificationResponse vehicleDetails vehicleColour vehicleManufacturer vehicleModel mbVehicleCategory mbVehicleClass =
      Verification.RCVerificationResponse
        { registrationDate = show <$> req.dateOfRegistration,
          registrationNumber = Just req.vehicleRegistrationCertNumber,
          fitnessUpto = Nothing,
          insuranceValidity = Nothing,
          vehicleClass = mbVehicleClass,
          vehicleCategory = show <$> mbVehicleCategory,
          seatingCapacity = Just . String . show <$> (.capacity) =<< vehicleDetails,
          manufacturer = Just vehicleManufacturer,
          permitValidityFrom = Nothing,
          permitValidityUpto = Nothing,
          pucValidityUpto = Nothing,
          manufacturerModel = Just vehicleModel,
          mYManufacturing = Nothing,
          color = Just vehicleColour,
          fuelType = Nothing,
          bodyType = Nothing,
          status = Nothing,
          grossVehicleWeight = Nothing,
          unladdenWeight = Nothing,
          rcVehicleType = Nothing
        }

    makeVerifyRCHitsCountKey :: Text -> Text
    makeVerifyRCHitsCountKey rcNumber = "VerifyRC:rcNumberHits:" <> rcNumber <> ":hitsCount"

verifyRCFlow :: Person.Person -> Id DMOC.MerchantOperatingCity -> Bool -> Text -> Id Image.Image -> Maybe (Id Image.Image) -> Maybe UTCTime -> Maybe DVC.VehicleCategory -> Maybe Bool -> Maybe Bool -> Maybe Bool -> EncryptedHashedField 'AsEncrypted Text -> Domain.ImageExtractionValidation -> Maybe Text -> Maybe Text -> Maybe Text -> Flow ()
verifyRCFlow person merchantOpCityId useCategoryBasedPriority rcNumber imageId mbImageId2 dateOfRegistration mbVehicleCategory mbAirConditioned mbOxygen mbVentilator encryptedRC imageExtractionValidation mbUdinNumber mbEngineNumber mbChassisNumber = do
  let submission =
        MorthRetry.DocSubmission
          { person,
            docType = ODC.VehicleRegistrationCertificate,
            documentNumber = encryptedRC,
            imageId1 = imageId,
            imageId2 = mbImageId2,
            imageExtractionValidation,
            issueDateOnDoc = dateOfRegistration,
            driverDateOfBirth = Nothing,
            vehicleCategory = mbVehicleCategory,
            nameOnCard = Nothing,
            airConditioned = mbAirConditioned,
            oxygen = mbOxygen,
            ventilator = mbVentilator
          }
  Verification.verifyRCOrMorthDown merchantOpCityId useCategoryBasedPriority mbVehicleCategory Verification.VerifyRCReq {rcNumber = rcNumber, driverId = person.id.getId, token = Nothing, udinNo = mbUdinNumber, engineNumber = mbEngineNumber, chassisNumber = mbChassisNumber, applicantMobile = Nothing} >>= \case
    Verification.MorthDown -> MorthRetry.startMorthRetry submission
    Verification.ProviderAnswered verifyRes -> saveRCProviderAnswer submission verifyRes

-- | Save what an RC provider said about a submitted RC: its answer, or the request it will answer later.
saveRCProviderAnswer :: (VerificationFlow m r, HasField "ttenTokenCacheExpiry" r Seconds, SchedulerFlow r, ServiceFlow m r, HasField "blackListedJobs" r [Text], HasSchemaName SchedulerJobT, EsqDBReplicaFlow m r, Redis.HedisLTSFlowEnv r, BeamFlow m r, Metrics.CoreMetrics m, CH.HasClickhouseEnv CH.ATLAS_KAFKA m, HasKafkaProducer r, HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg), HasField "documentVault" r (Maybe DocumentVault)) => MorthRetry.DocSubmission -> Verification.RCRespWithRemPriorityList -> m ()
saveRCProviderAnswer submission verifyRes = do
  now <- getCurrentTime
  let MorthRetry.DocSubmission {person, documentNumber = encryptedRC, imageId1 = imageId, imageId2 = mbImageId2, imageExtractionValidation, issueDateOnDoc = dateOfRegistration, vehicleCategory = mbVehicleCategory, airConditioned = mbAirConditioned, oxygen = mbOxygen, ventilator = mbVentilator} = submission
  case verifyRes.verifyRCResp of
    Verification.AsyncResp res -> do
      case res.requestor of
        VT.Idfy -> IVQuery.create =<< mkRCIdfyVerificationEntity person res.requestId now imageExtractionValidation encryptedRC dateOfRegistration mbVehicleCategory mbAirConditioned mbOxygen mbVentilator imageId mbImageId2 Nothing Nothing
        VT.HyperVergeRCDL -> HVQuery.create =<< mkHyperVergeVerificationEntity person res.requestId now imageExtractionValidation encryptedRC dateOfRegistration mbVehicleCategory mbAirConditioned mbOxygen mbVentilator imageId mbImageId2 Nothing Nothing res.transactionId
        _ -> throwError $ InternalError ("Service provider not configured to return async responses. Provider Name : " <> (show res.requestor))
      CQO.setVerificationPriorityList person.id verifyRes.remPriorityList
    Verification.SyncResp resp -> do
      when ((resp.requestor == VT.Morth || resp.requestor == VT.MorthV2) && isNothing mbVehicleCategory) $
        throwError (InvalidRequest "vehicleCategory is required when using Morth for RC verification")
      case resp.requestor of
        req | req == VT.Morth || req == VT.MorthV2 -> do
          let mbStatus = DocStatus.docStatusEnumToText $ if isJust resp.response.status then DocStatus.DOC_SUCCESS else DocStatus.DOC_FAILED
          morthEntity <- mkMorthVerificationEntity person Nothing ODC.VehicleRegistrationCertificate encryptedRC mbStatus dateOfRegistration Nothing mbVehicleCategory Nothing Nothing (Just $ show resp.response) now
          MorthQuery.create morthEntity
        _ -> logError $ "Handle this case if we want to store the response in the database for provider: " <> show resp.requestor
      void $ onVerifyRC person Nothing resp.response (Just verifyRes.remPriorityList) (Just imageExtractionValidation) (Just encryptedRC) imageId mbImageId2 Nothing Nothing (Just resp.requestor) mbVehicleCategory

mkHyperVergeVerificationEntity :: MonadFlow m => Person.Person -> Text -> UTCTime -> Domain.ImageExtractionValidation -> EncryptedHashedField 'AsEncrypted Text -> Maybe UTCTime -> Maybe DVC.VehicleCategory -> Maybe Bool -> Maybe Bool -> Maybe Bool -> Id Image.Image -> Maybe (Id Image.Image) -> Maybe Int -> Maybe Text -> Maybe Text -> m Domain.HyperVergeVerification
mkHyperVergeVerificationEntity person requestId now imageExtractionValidation encryptedRC dateOfRegistration mbVehicleCategory mbAirConditioned mbOxygen mbVentilator imageId mbImageId2 mbRetryCnt mbStatus transactionId = do
  id <- generateGUID
  return $
    Domain.HyperVergeVerification
      { id,
        driverId = person.id,
        documentImageId1 = imageId,
        documentImageId2 = mbImageId2,
        requestId,
        docType = ODC.VehicleRegistrationCertificate,
        documentNumber = encryptedRC,
        driverDateOfBirth = Nothing,
        imageExtractionValidation = imageExtractionValidation,
        issueDateOnDoc = dateOfRegistration,
        status = fromMaybe "pending" mbStatus,
        hypervergeResponse = Nothing,
        vehicleCategory = mbVehicleCategory,
        airConditioned = mbAirConditioned,
        oxygen = mbOxygen,
        ventilator = mbVentilator,
        retryCount = Just $ fromMaybe 0 mbRetryCnt,
        nameOnCard = Nothing,
        merchantId = Just person.merchantId,
        merchantOperatingCityId = Just person.merchantOperatingCityId,
        createdAt = now,
        updatedAt = now,
        ..
      }

mkMorthVerificationEntity ::
  MonadFlow m =>
  Person.Person ->
  Maybe Text ->
  ODC.DocumentType ->
  EncryptedHashedField 'AsEncrypted Text ->
  Text ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe DVC.VehicleCategory ->
  Maybe Text ->
  Maybe Int ->
  Maybe Text ->
  UTCTime ->
  m MorthDomain.MorthVerification
mkMorthVerificationEntity person requestId docType documentNumber status issueDateOnDoc driverDateOfBirth vehicleCategory message statusCode morthResponse now = do
  id <- generateGUID
  return $
    MorthDomain.MorthVerification
      { id,
        driverId = person.id,
        requestId,
        docType,
        documentNumber,
        status,
        issueDateOnDoc,
        driverDateOfBirth,
        vehicleCategory,
        message,
        statusCode,
        morthResponse,
        documentImageId1 = Nothing,
        documentImageId2 = Nothing,
        imageExtractionValidation = Nothing,
        retryCount = Nothing,
        airConditioned = Nothing,
        oxygen = Nothing,
        ventilator = Nothing,
        nameOnCard = Nothing,
        merchantId = Just person.merchantId,
        merchantOperatingCityId = Just person.merchantOperatingCityId,
        createdAt = now,
        updatedAt = now
      }

onVerifyRC :: (VerificationFlow m r, HasField "ttenTokenCacheExpiry" r Seconds, SchedulerFlow r, ServiceFlow m r, HasField "blackListedJobs" r [Text], HasSchemaName SchedulerJobT, EsqDBReplicaFlow m r, Redis.HedisLTSFlowEnv r, BeamFlow m r, Metrics.CoreMetrics m, CH.HasClickhouseEnv CH.ATLAS_KAFKA m, HasKafkaProducer r, HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg), HasField "documentVault" r (Maybe DocumentVault)) => Person.Person -> Maybe VerificationReqRecord -> VT.RCVerificationResponse -> Maybe [VT.VerificationService] -> Maybe Domain.ImageExtractionValidation -> Maybe (EncryptedHashedField 'AsEncrypted Text) -> Id Image.Image -> Maybe (Id Image.Image) -> Maybe Int -> Maybe Text -> Maybe VT.VerificationService -> Maybe DVC.VehicleCategory -> m AckResponse
onVerifyRC person mbVerificationReq rcVerificationResponse mbRemPriorityList mbImageExtractionValidation mbEncryptedRC imageId mbImageId2 mbRetryCnt mbReqStatus mbServiceName mbVehicleCategoryFromSyncRequest = do
  if maybe False (\req -> req.imageExtractionValidation == Domain.Skipped && compareRegistrationDates rcVerificationResponse.registrationDate req.issueDateOnDoc) mbVerificationReq
    then do
      case mbServiceName of
        Just VT.Idfy -> IVQuery.updateExtractValidationStatus Domain.Failed (maybe "" (.requestId) mbVerificationReq)
        Just VT.HyperVergeRCDL -> HVQuery.updateExtractValidationStatus Domain.Failed (maybe "" (.requestId) mbVerificationReq)
        Nothing -> logError "WARNING: Sync API call, this check is redundant still entered in this case!!!!!!"
        _ -> throwError $ InternalError ("Unknown Service provider webhook encountered in onVerifyRC. Name of provider : " <> show mbServiceName)
      return Ack
    else do
      let mbVehicleCategory = (mbVerificationReq >>= (.vehicleCategory)) <|> mbVehicleCategoryFromSyncRequest
          mbAirConditioned = mbVerificationReq >>= (.airConditioned)
          mbOxygen = mbVerificationReq >>= (.oxygen)
          mbVentilator = mbVerificationReq >>= (.ventilator)
          mbImageExtractionValidation' = mbImageExtractionValidation <|> (mbVerificationReq <&> (.imageExtractionValidation))
          mbEncryptedRC' = mbEncryptedRC <|> (mbVerificationReq <&> (.documentNumber))
          mbImageId2' = (mbVerificationReq >>= (.documentImageId2)) <|> mbImageId2
      void $ onVerifyRCHandler person rcVerificationResponse mbVehicleCategory mbAirConditioned (maybe imageId (.documentImageId1) mbVerificationReq) mbImageId2' Nothing Nothing Nothing Nothing Nothing mbOxygen mbVentilator mbRemPriorityList mbImageExtractionValidation' mbEncryptedRC' imageId mbRetryCnt mbReqStatus False
      return Ack

onVerifyRCHandler :: (VerificationFlow m r, HasField "ttenTokenCacheExpiry" r Seconds, SchedulerFlow r, ServiceFlow m r, HasField "blackListedJobs" r [Text], HasSchemaName SchedulerJobT, EsqDBReplicaFlow m r, Redis.HedisLTSFlowEnv r, BeamFlow m r, Metrics.CoreMetrics m, CH.HasClickhouseEnv CH.ATLAS_KAFKA m, HasKafkaProducer r, HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg), HasField "documentVault" r (Maybe DocumentVault)) => Person.Person -> VT.RCVerificationResponse -> Maybe DVC.VehicleCategory -> Maybe Bool -> Id Image.Image -> Maybe (Id Image.Image) -> Maybe DV.VehicleVariant -> Maybe Int -> Maybe Int -> Maybe UTCTime -> Maybe Int -> Maybe Bool -> Maybe Bool -> Maybe [VT.VerificationService] -> Maybe Domain.ImageExtractionValidation -> Maybe (EncryptedHashedField 'AsEncrypted Text) -> Id Image.Image -> Maybe Int -> Maybe Text -> Bool -> m ()
onVerifyRCHandler person rcVerificationResponse mbVehicleCategory mbAirConditioned mbDocumentImageId mbDocumentImageId2 mbVehicleVariant mbVehicleDoors mbVehicleSeatBelts mbDateOfRegistration mbVehicleModelYear mbOxygen mbVentilator mbRemPriorityList mbImageExtractionValidation mbEncryptedRC imageId mbRetryCnt mbReqStatus' isDriverProvidedVehicleDetails = do
  let mbGrossVehicleWeight = rcVerificationResponse.grossVehicleWeight
      mbUnladdenWeight = rcVerificationResponse.unladdenWeight
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
  mbFleetOwnerId <- maybe (pure Nothing) (Redis.runInMultiCloudRedisMaybeResult . Redis.safeGet . makeFleetOwnerKey transporterConfig) rcVerificationResponse.registrationNumber
  now <- getCurrentTime
  rcValidationRules <- findByCityId person.merchantOperatingCityId
  let rcValidationReq = RCValidationReq {mYManufacturing = convertTextToDay (rcVerificationResponse.mYManufacturing <> Just "-01"), fuelType = rcVerificationResponse.fuelType, vehicleClass = rcVerificationResponse.vehicleClass, manufacturer = rcVerificationResponse.manufacturer, model = rcVerificationResponse.manufacturerModel}
  let lang = fromMaybe ENGLISH person.language
  failures <- case rcValidationRules of
    Nothing -> pure []
    Just rules -> validateRCResponse person.merchantOperatingCityId rcValidationReq rules lang
  let mbReqStatus = if null failures then mbReqStatus' else Just "failed"
      rcInput = createRCInput mbVehicleCategory mbFleetOwnerId mbDocumentImageId mbDocumentImageId2 mbDateOfRegistration mbVehicleModelYear mbGrossVehicleWeight mbUnladdenWeight
      expiryFailures = getExpiryFailures transporterConfig rcInput now
      allFailures = failures <> expiryFailures
  rcDocumentVerificationConfig <-
    listToMaybe
      <$> DocConfigs.findDocConfigs
        DocConfigs.DocConfigContext
          { merchantOperatingCityId = person.merchantOperatingCityId,
            requestorId = maybe person.id Id mbFleetOwnerId,
            docsRequired = DocConfigs.Vehicle,
            documentType = Just ODC.VehicleRegistrationCertificate,
            vehicleCategory = Just (fromMaybe DVC.CAR mbVehicleCategory)
          }
      >>= fromMaybeM (DocumentVerificationConfigNotFound person.merchantOperatingCityId.getId (show ODC.VehicleRegistrationCertificate))
  let nonTransportRejected = rcDocumentVerificationConfig.allowNonTransportVehicle == Just False && rcInput.rcVehicleType == Just VT.NonTransport
  mVehicleRC <- do
    case mbVehicleVariant of
      Just vehicleVariant ->
        maybeM
          (return Nothing)
          ((Just <$>) . createVehicleRC nonTransportRejected person.merchantId person.merchantOperatingCityId rcInput vehicleVariant allFailures)
          (encrypt `mapM` rcVerificationResponse.registrationNumber)
      Nothing -> buildRC person.merchantId person.merchantOperatingCityId rcDocumentVerificationConfig rcInput allFailures
  if isNothing mbVehicleVariant && mbRemPriorityList /= Just [] && isJust mbRemPriorityList && (mVehicleRC <&> (.verificationStatus)) == Just Documents.MANUAL_VERIFICATION_REQUIRED
    then do
      flip (maybe (logError "imageExtrationValidation flag or encryptedRC or registrationNumber is null in onVerifyRCHandler. Not proceeding with alternate service providers !!!!!!!!!" >> initiateRCCreation transporterConfig mVehicleRC now mbFleetOwnerId allFailures)) ((,,,) <$> mbImageExtractionValidation <*> mbEncryptedRC <*> mbRemPriorityList <*> rcVerificationResponse.registrationNumber) $
        \(imageExtractionValidation, encryptedRC, remPriorityList, rcNum) -> do
          logDebug $ "Calling verify RC with another provider as current provider resulted in MANUAL_VERIFICATION_REQUIRED. Remaining providers in priorityList : " <> show remPriorityList
          resVerifyRes <- withTryCatch "verifyRC:onVerifyRCHandler" $ Verification.verifyRC person.merchantId person.merchantOperatingCityId True (Just remPriorityList) mbVehicleCategory (Verification.VerifyRCReq {rcNumber = rcNum, driverId = person.id.getId, token = Nothing, udinNo = Nothing, engineNumber = Nothing, chassisNumber = Nothing, applicantMobile = Nothing})
          case resVerifyRes of
            Left _ -> initiateRCCreation transporterConfig mVehicleRC now mbFleetOwnerId allFailures
            Right verifyRes -> do
              case verifyRes.verifyRCResp of
                Verification.AsyncResp res -> do
                  case res.requestor of
                    VT.Idfy -> IVQuery.create =<< mkRCIdfyVerificationEntity person res.requestId now imageExtractionValidation encryptedRC mbDateOfRegistration mbVehicleCategory mbAirConditioned mbOxygen mbVentilator imageId mbDocumentImageId2 mbRetryCnt mbReqStatus
                    VT.HyperVergeRCDL -> HVQuery.create =<< mkHyperVergeVerificationEntity person res.requestId now imageExtractionValidation encryptedRC mbDateOfRegistration mbVehicleCategory mbAirConditioned mbOxygen mbVentilator imageId mbDocumentImageId2 mbRetryCnt mbReqStatus res.transactionId
                    _ -> throwError $ InternalError ("Service provider not configured to return async responses. Provider Name : " <> T.pack (show res.requestor))
                  CQO.setVerificationPriorityList person.id verifyRes.remPriorityList
                Verification.SyncResp resp -> do
                  onVerifyRCHandler person resp.response mbVehicleCategory mbAirConditioned mbDocumentImageId mbDocumentImageId2 mbVehicleVariant mbVehicleDoors mbVehicleSeatBelts mbDateOfRegistration mbVehicleModelYear mbOxygen mbVentilator (Just verifyRes.remPriorityList) mbImageExtractionValidation mbEncryptedRC imageId mbRetryCnt mbReqStatus isDriverProvidedVehicleDetails
    else initiateRCCreation transporterConfig mVehicleRC now mbFleetOwnerId allFailures
  where
    createRCInput :: Maybe DVC.VehicleCategory -> Maybe Text -> Id Image.Image -> Maybe (Id Image.Image) -> Maybe UTCTime -> Maybe Int -> Maybe Float -> Maybe Float -> CreateRCInput
    createRCInput vehicleCategory fleetOwnerId documentImageId' documentImageId2' dateOfRegistration vehicleModelYear mbGrossVehicleWeight mbUnladdenWeight =
      CreateRCInput
        { registrationNumber = rcVerificationResponse.registrationNumber,
          fitnessUpto = convertTextToUTC rcVerificationResponse.fitnessUpto,
          fleetOwnerId,
          vehicleCategory,
          airConditioned = mbAirConditioned,
          oxygen = mbOxygen,
          ventilator = mbVentilator,
          documentImageId = documentImageId',
          documentImageId2 = documentImageId2',
          vehicleClass = rcVerificationResponse.vehicleClass,
          vehicleClassCategory = rcVerificationResponse.vehicleCategory,
          insuranceValidity = convertTextToUTC rcVerificationResponse.insuranceValidity,
          seatingCapacity = (readMaybe . T.unpack) =<< readFromJson =<< rcVerificationResponse.seatingCapacity,
          permitValidityUpto = convertTextToUTC rcVerificationResponse.permitValidityUpto,
          pucValidityUpto = convertTextToUTC rcVerificationResponse.pucValidityUpto,
          manufacturer = rcVerificationResponse.manufacturer,
          mYManufacturing = convertTextToDay (rcVerificationResponse.mYManufacturing <> Just "-01"), -- Appending date because we receive mYManufacturing in yyyy-mm format
          manufacturerModel = rcVerificationResponse.manufacturerModel,
          bodyType = rcVerificationResponse.bodyType,
          fuelType = rcVerificationResponse.fuelType,
          dateOfRegistration,
          vehicleModelYear,
          color = rcVerificationResponse.color,
          grossVehicleWeight = mbGrossVehicleWeight,
          unladdenWeight = mbUnladdenWeight,
          rcVehicleType = rcVerificationResponse.rcVehicleType
        }

    readFromJson (String val) = Just val
    readFromJson (Number val) = Just $ T.pack $ show (floor val :: Int)
    readFromJson _ = Nothing

    createVehicleRC :: (MonadFlow m, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => Bool -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> CreateRCInput -> DV.VehicleVariant -> [Text] -> EncryptedHashedField 'AsEncrypted Text -> m DVRC.VehicleRegistrationCertificate
    createVehicleRC nonTransportRejected merchantId merchantOperatingCityId input vehicleVariant failedRules certificateNumber = do
      now <- getCurrentTime
      id <- generateGUID
      let updatedVehicleVariant = case input.vehicleCategory of
            Just DVC.TRUCK -> DV.getTruckVehicleVariant input.grossVehicleWeight input.unladdenWeight vehicleVariant
            Just DVC.TOTO -> DV.E_RICKSHAW
            _ -> vehicleVariant
          verificationStatus
            | nonTransportRejected = Documents.INVALID
            | null failedRules = Documents.MANUAL_VERIFICATION_REQUIRED
            | otherwise = Documents.INVALID
          computedRejectReason = if nonTransportRejected then Just (documentRejectReasonText NonTransportVehicle) else Nothing
      logInfo $ "createVehicleRC: Creating RC with verificationStatus=" <> show verificationStatus <> ", vehicleVariant=" <> show vehicleVariant <> ", failedRules=" <> show failedRules <> ", rejectReason=" <> show computedRejectReason <> ", registrationNumber=" <> show input.registrationNumber
      return $
        DVRC.VehicleRegistrationCertificate
          { id,
            isNew = Nothing,
            documentImageId = input.documentImageId,
            documentImageId2 = input.documentImageId2,
            certificateNumber,
            fitnessExpiry = fromMaybe (addUTCTime (secondsToNominalDiffTime 788400000) now) input.fitnessUpto, -- TODO :: Please fix me, if my usage is critical. I am hardcoded for next 50 years.
            permitExpiry = input.permitValidityUpto,
            pucExpiry = input.pucValidityUpto,
            vehicleClass = input.vehicleClass,
            vehicleVariant = Just updatedVehicleVariant,
            vehicleManufacturer = input.manufacturer <|> input.manufacturerModel,
            vehicleCapacity = input.seatingCapacity,
            vehicleModel = input.manufacturerModel,
            vehicleColor = input.color,
            manufacturerModel = input.manufacturerModel,
            vehicleEnergyType = input.fuelType,
            reviewedAt = Nothing,
            reviewRequired = Nothing,
            insuranceValidity = input.insuranceValidity,
            verificationStatus = verificationStatus,
            fleetOwnerId = input.fleetOwnerId,
            merchantId = Just merchantId,
            mYManufacturing = input.mYManufacturing,
            merchantOperatingCityId = Just merchantOperatingCityId,
            userPassedVehicleCategory = input.vehicleCategory,
            airConditioned = input.airConditioned,
            oxygen = input.oxygen,
            ventilator = input.ventilator,
            luggageCapacity = Nothing,
            vehicleRating = Nothing,
            vehicleRatingRemark = Nothing,
            failedRules = failedRules,
            docsVerificationStatusUpdatedAt = Just now,
            dateOfRegistration = input.dateOfRegistration,
            vehicleModelYear = input.vehicleModelYear,
            vehicleDoors = mbVehicleDoors,
            vehicleSeatBelts = mbVehicleSeatBelts,
            rejectReason = computedRejectReason,
            rejectReasonKey = show (DocumentReason_Text NonTransportVehicle) <$ computedRejectReason,
            createdAt = now,
            unencryptedCertificateNumber = input.registrationNumber,
            approved = Nothing,
            updatedAt = now,
            vehicleImageId = Nothing,
            verified = Nothing,
            pendingChallan = Nothing,
            initiatedBy = Nothing,
            rcVehicleType = input.rcVehicleType,
            isBlocked = Nothing
          }
    initiateRCCreation transporterConfig mVehicleRC now mbFleetOwnerId allFailures = do
      case mVehicleRC of
        Just vehicleRC
          | vehicleRC.verificationStatus == Documents.INVALID && null vehicleRC.failedRules ->
            throwError $
              InvalidRequest $
                fromMaybe
                  ( "No valid mapping found for (vehicleClass: "
                      <> fromMaybe "null" rcVerificationResponse.vehicleClass
                      <> ", vehicleClassCategory: "
                      <> maybe "null" (T.pack . show) rcVerificationResponse.vehicleCategory
                      <> ", manufacturer: "
                      <> fromMaybe "null" rcVerificationResponse.manufacturer
                      <> ", model: "
                      <> fromMaybe "null" rcVerificationResponse.manufacturerModel
                      <> ")"
                  )
                  vehicleRC.rejectReason
        Just vehicleRC -> do
          let isInvalid = vehicleRC.verificationStatus == Documents.INVALID
          logInfo $ "initiateRCCreation: Upserting RC with verificationStatus=" <> show vehicleRC.verificationStatus <> ", failedRules=" <> show vehicleRC.failedRules <> ", registrationNumber=" <> show vehicleRC.unencryptedCertificateNumber <> ", vehicleVariant=" <> show vehicleRC.vehicleVariant <> ", vehicleClass=" <> show vehicleRC.vehicleClass
          when (isDriverProvidedVehicleDetails && not (isFleetRole person.role) && isNothing mbFleetOwnerId) $ guardApprovedRCDataUnchanged vehicleRC
          void $ RCQuery.upsert vehicleRC
          rc <- RCQuery.findByRCAndExpiry vehicleRC.certificateNumber vehicleRC.fitnessExpiry >>= fromMaybeM (RCNotFound (fromMaybe "" rcVerificationResponse.registrationNumber))
          -- RC images are uploaded before the RC exists; the vehicle link is written once the row is known.
          ImageQuery.updateRcIdByIds (Just rc.id.getId) (vehicleRC.documentImageId : maybeToList vehicleRC.documentImageId2)
          void $ withTryCatch "initiateRCCreation:dropImagesProcessingAccess" $ dropImagesProcessingAccess (vehicleRC.documentImageId : maybeToList vehicleRC.documentImageId2)
          saveRCVersionMetadata rc
          -- Create reminders only for non-INVALID RCs
          unless isInvalid $ do
            createReminder
              ODC.VehicleRegistrationCertificate
              person.id
              person.merchantId
              person.merchantOperatingCityId
              (Just $ rc.id.getId)
              (Just rc.fitnessExpiry)
              Nothing
            whenJust rc.pucExpiry $ \pucExpiry ->
              createReminder
                ODC.VehiclePUC
                person.id
                person.merchantId
                person.merchantOperatingCityId
                (Just $ rc.id.getId)
                (Just pucExpiry)
                Nothing
            whenJust rc.permitExpiry $ \permitExpiry ->
              createReminder
                ODC.VehiclePermit
                person.id
                person.merchantId
                person.merchantOperatingCityId
                (Just $ rc.id.getId)
                (Just permitExpiry)
                Nothing
            whenJust rc.insuranceValidity $ \insuranceValidity ->
              createReminder
                ODC.VehicleInsurance
                person.id
                person.merchantId
                person.merchantOperatingCityId
                (Just $ rc.id.getId)
                (Just insuranceValidity)
                Nothing
          -- Create associations always
          case person.role of
            role | isFleetRole role -> do
              mbFleetAssoc <- FRCAssoc.findLinkedByRCIdAndFleetOwnerId person.id rc.id now
              when (isNothing mbFleetAssoc) $ do
                createFleetRCAssociationIfPossible transporterConfig person.id rc
            _ -> do
              whenJust mbFleetOwnerId $ \fleetOwnerId -> do
                mbFleetAssoc <- FRCAssoc.findLinkedByRCIdAndFleetOwnerId (Id fleetOwnerId) rc.id now
                when (isNothing mbFleetAssoc) $ do
                  createFleetRCAssociationIfPossible transporterConfig (Id fleetOwnerId :: Id Person.Person) rc
              mbAssoc <- DAQuery.findLinkedByRCIdAndDriverId person.id rc.id now
              when (isNothing mbAssoc) $ do
                createDriverRCAssociationIfPossible transporterConfig person.id rc
              -- update vehicle details only for non-INVALID RCs
              unless isInvalid $ do
                mbVehicle <- VQuery.findByRegistrationNo =<< decrypt rc.certificateNumber
                whenJust mbVehicle $ \vehicle -> do
                  when (isJust rc.vehicleVariant && null allFailures) $ do
                    driverInfo <- DIQuery.findById vehicle.driverId >>= fromMaybeM DriverInfoNotFound
                    driver <- Person.findById vehicle.driverId >>= fromMaybeM (PersonNotFound vehicle.driverId.getId)
                    vehicleServiceTiers <- CQVST.findAllByMerchantOpCityId person.merchantOperatingCityId Nothing
                    let updatedVehicle = (makeFullVehicleFromRC vehicleServiceTiers driverInfo driver person.merchantId vehicle.registrationNo rc person.merchantOperatingCityId now Nothing) {DVeh.exemptParkingFee = vehicle.exemptParkingFee}
                    when (updatedVehicle.category /= vehicle.category) $
                      forceDriverOffline transporterConfig vehicle.driverId
                    VQuery.upsert updatedVehicle
                    fork "applyFleetSettings" $ FDS.applyFleetSettings False vehicleServiceTiers driver updatedVehicle
              whenJust rcVerificationResponse.registrationNumber $ \num -> Redis.del $ makeFleetOwnerKey transporterConfig num
        Nothing -> pure ()

    guardApprovedRCDataUnchanged incomingRC = do
      mbExistingRC <- VRCExtra.findLastVehicleRC (incomingRC.certificateNumber & (.hash))
      whenJust mbExistingRC $ \existingRC ->
        when (existingRC.approved == Just True) $ do
          let mismatchedColumns = VRCExtra.upsertedDataColumnDiff existingRC incomingRC
          unless (null mismatchedColumns) $ do
            logWarning $ "guardApprovedRCDataUnchanged: rejecting re-registration of approved RC " <> existingRC.id.getId <> " by driver " <> person.id.getId <> ", mismatched columns: " <> T.intercalate ", " mismatchedColumns
            throwError (RCDataMismatch $ T.intercalate ", " mismatchedColumns)

validateRCResponse :: forall r m. (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> RCValidationReq -> RCValidationRules -> Language -> m [Text]
validateRCResponse merchantOpCityId rc rule language = do
  now <- getCurrentTime
  let fuelValid = maybe True (\ft -> isNothing rule.fuelType || Kernel.Prelude.any (\ftRule -> ftRule `T.isInfixOf` ft) (map T.toLower $ fromMaybe [] rule.fuelType)) (T.toLower <$> rc.fuelType)
      vehicleClassValid = maybe True (\vc -> isNothing rule.vehicleClass || Kernel.Prelude.any (\vcRule -> vcRule `T.isInfixOf` vc) (map T.toLower $ fromMaybe [] rule.vehicleClass)) (T.toLower <$> rc.vehicleClass)

      manufacturerValid = case rule.vehicleOEM of
        Nothing -> True
        Just oems ->
          let lowerOems = map T.toLower oems
              matches val = Kernel.Prelude.any (`T.isInfixOf` T.toLower val) lowerOems
           in (maybe False matches rc.manufacturer)
                || (maybe False matches rc.model)

      vehicleAge = getVehicleAge rc.mYManufacturing now
      vehicleAgeValid = ((.getMonths) <$> vehicleAge) <= rule.maxVehicleAge
      failureKeysWithValues =
        catMaybes
          [ if not fuelValid then Just (InvalidFuelType, fromMaybe "" rc.fuelType) else Nothing,
            if not vehicleClassValid then Just (InvalidVehicleClass, fromMaybe "" rc.vehicleClass) else Nothing,
            if not manufacturerValid then Just (InvalidOEM, fromMaybe "" (rc.manufacturer <|> rc.model)) else Nothing,
            if not vehicleAgeValid then Just (InvalidManufacturingYear, maybe "" (T.take 7 . T.pack . show) rc.mYManufacturing) else Nothing
          ]
  forM failureKeysWithValues $ \(messageKey, value) ->
    resolveTranslations merchantOpCityId language messageKey value

resolveTranslations :: forall r m. (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Language -> RcRuleFailure -> Text -> m Text
resolveTranslations merchantOpCityId language messageKey value = do
  mbTranslation <- storedText <$> CQTranslations.findTextByKey (Just merchantOpCityId) language (RcRule_Failure messageKey)
  let translatedMessage = fromMaybe (show messageKey) mbTranslation
      placeholder = failureValuePlaceholder messageKey
      renderedMessage = maybe translatedMessage (\ph -> T.replace ph value translatedMessage) placeholder
  pure $
    if T.null value
      then maybe translatedMessage (\ph -> T.replace ph "" translatedMessage) placeholder
      else case placeholder of
        Just ph | ph `T.isInfixOf` translatedMessage -> renderedMessage
        _ -> translatedMessage <> ": " <> value

failureValuePlaceholder :: RcRuleFailure -> Maybe Text
failureValuePlaceholder = \case
  InvalidFuelType -> Just "{#fuelType#}"
  InvalidVehicleClass -> Just "{#vehicleClass#}"
  InvalidOEM -> Just "{#manufacturer#}"
  InvalidManufacturingYear -> Just "{#year#}"
  FitnessCertificateExpired -> Nothing
  InsuranceExpired -> Nothing
  PermitExpired -> Nothing
  PUCExpired -> Nothing

compareRegistrationDates :: Maybe Text -> Maybe UTCTime -> Bool
compareRegistrationDates actualDate providedDate =
  isJust providedDate
    && ((convertUTCTimetoDate <$> providedDate) /= (convertUTCTimetoDate <$> convertTextToUTC actualDate))

-- | Who is activating the RC. Decides both the taxi-booth behaviour and the takeover photo rule, so call sites
--   pass one value instead of positional Bools.
data RCActivationSource = DriverApp | TaxiBooth | DashboardOps | Fleet | WMB | OperatorHub | AutoOnboarding
  deriving (Eq, Show)

-- | What a case 1 clash (RC active for another driver) needs, per source. Applies only while
--   transporterConfig.requireRcTakeoverPhoto is on; when off, every source behaves as before.
data TakeoverRule = RequirePhoto | RefuseTakeover | Exempt
  deriving (Eq)

takeoverRule :: RCActivationSource -> TakeoverRule
takeoverRule = \case
  DriverApp -> RequirePhoto
  AutoOnboarding -> RefuseTakeover -- never take over a clashed RC automatically
  TaxiBooth -> Exempt
  -- (to build later) an audit row with source and actor, no photo.
  DashboardOps -> Exempt
  Fleet -> Exempt
  WMB -> Exempt
  -- an operator approving a hub inspection: the vehicle was checked in person
  OperatorHub -> Exempt

-- | takeoverRule for this clash: a same-fleet shift handover (both drivers in the RC's fleet) needs neither a
--   photo nor a refusal, as the transfer push skips it too. The one place the rule is decided.
clashTakeoverRule :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => RCActivationSource -> Domain.VehicleRegistrationCertificate -> Id Person.Person -> Id Person.Person -> m TakeoverRule
clashTakeoverRule source rc holderId driverId = case takeoverRule source of
  Exempt -> pure Exempt
  rule -> do
    handover <- RCTransferNotice.isFleetHandover rc holderId driverId
    pure $ if handover then Exempt else rule

-- | The message already on the driver's link, if known, saves a repeated write.
refuseAutoTakeover :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe Text -> Id Person.Person -> Domain.VehicleRegistrationCertificate -> m a
refuseAutoTakeover storedMessage driverId rc = do
  let message = "Vehicle is active on another driver account and was not switched automatically"
  unless (storedMessage == Just message) $ DAQuery.updateRcErrorMessage driverId rc.id message
  throwError RCActivationAutoTakeoverRefused

linkRCStatus :: OnboardingFlow m r => (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> RCActivationSource -> RCStatusReq -> m APISuccess
linkRCStatus (driverId, merchantId, merchantOpCityId) source req@RCStatusReq {..} = runInMasterDbAndRedis $ do
  let isTaxiBoothRequest = source == TaxiBooth
  driverInfo <- DIQuery.findById (cast driverId) >>= fromMaybeM (PersonNotFound driverId.getId)
  rc <- RCQuery.findLastVehicleRCWrapper rcNo >>= fromMaybeM (RCNotFound rcNo)
  when (req.isActivate && rc.isBlocked == Just True) $ throwError RCBlocked
  -- Activation gets its specific code; deactivation keeps the neutral error so clients never show activation copy for it.
  unless (rc.verificationStatus == Documents.VALID) $ do
    DAQuery.updateRcErrorMessage driverId rc.id "Vehicle is not ready to be linked"
    if req.isActivate then throwError RCActivationRCNotValid else throwError (InvalidRequest "Vehicle is not ready to be linked")
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let takeoverGateOn = transporterConfig.requireRcTakeoverPhoto == Just True
  -- A source that never takes over (AutoOnboarding) is refused here, before the lock and the holder checks:
  -- the status poll retries auto-activation on every call. Only for a driver already linked to the RC with
  -- no blocker of their own, so the fleet-RC link is still created and the driver's own blocker still
  -- reported by the full path. takeoverGate's refusal still covers a clash that appears after this read.
  -- The clash read comes first: with no clash (the common case) this costs one read.
  when (req.isActivate && takeoverGateOn && takeoverRule source == RefuseTakeover) $
    DAQuery.findActiveAssociationByRC rc.id True >>= \case
      Just holder | holder.driverId /= driverId -> do
        now <- getCurrentTime
        DAQuery.findLinkedByRCIdAndDriverId driverId rc.id now >>= mapM_ \link -> do
          ownBlocker <- RCTakeover.driverActivationBlocker driverInfo transporterConfig rc
          rule <- clashTakeoverRule source rc holder.driverId driverId
          when (isNothing ownBlocker && rule == RefuseTakeover) $ refuseAutoTakeover link.errorMessage driverId rc
      _ -> pure ()
  let withActivationLock
        | takeoverGateOn = Redis.withWaitAndLockRedis ("RCActivation:" <> rc.id.getId) 60 100000
        | otherwise = identity
  if req.isActivate
    then -- With the takeover gate on, one activation per RC at a time: two drivers verified against the same
    -- holder can't both win; the second sees the new holder and gets RCTakeoverVerificationStale. The lock
    -- expires after 60s, well past a normal activation. With the gate off, no lock: activation as before.
    withActivationLock $ do
      -- With the lock, read again after it: a request that waited must not use driver or RC state from before
      -- the wait (the RC may have been invalidated meanwhile). Without it, the reads above, as before.
      (lockedDriverInfo, lockedRc) <-
        if takeoverGateOn
          then do
            di <- DIQuery.findById (cast driverId) >>= fromMaybeM (PersonNotFound driverId.getId)
            r <- RCQuery.findById rc.id >>= fromMaybeM (RCNotFound rcNo)
            unless (r.verificationStatus == Documents.VALID) $ do
              DAQuery.updateRcErrorMessage driverId r.id "Vehicle is not ready to be linked"
              throwError RCActivationRCNotValid
            pure (di, r)
          else pure (driverInfo, rc)
      now <- getCurrentTime
      activationCheck <- validateRCActivation source (supportsTakeoverPhoto == Just True) lockedDriverInfo transporterConfig lockedRc
      case activationCheck of
        RCAlreadyActive -> pure ()
        RCCanBeActivated mbPreviousHolderId mbStagedFromGate -> do
          activateRC lockedDriverInfo merchantId merchantOpCityId transporterConfig now lockedRc
          -- The holder is unlinked in validateRCActivation before activateRC, with no rollback. If activateRC
          -- threw, the retry finds no clash and the gate doesn't run, so use the staged check, if any.
          -- Only a driver-app activation that found no clash can be that retry; a clash means the gate ran
          -- (or the source is exempt), so a staged check from earlier must not be used up or misattributed.
          mbStaged <- case mbStagedFromGate of
            Just staged -> pure (Just staged)
            Nothing
              | takeoverGateOn && source == DriverApp && isNothing mbPreviousHolderId ->
                RCTakeover.findStagedTakeoverVerification driverId lockedRc.id
              | otherwise -> pure Nothing
          let holderUnlinkedEarlier = isNothing mbStagedFromGate && isJust mbStaged
              stagedHolder = (.holder.holderDriverId) <$> mbStaged
              -- On a no-clash retry, the staged holder lost the RC to this driver only if the earlier attempt
              -- unlinked them; one who gave the RC up themselves gets no push (still in the audit log).
              unlinkedByThisTakeover = (.holder.holderDriverId) <$> mfilter (isJust . (.holderUnlinkedAt)) mbStaged
              pushTo = mbPreviousHolderId <|> unlinkedByThisTakeover
          whenJust mbStaged $ RCTakeover.persistTakeoverAudit lockedRc (mbPreviousHolderId <|> stagedHolder) holderUnlinkedEarlier
          -- Only once the new driver's activation has succeeded. One best-effort push in the background,
          -- so it never fails the activation. No push for taxi-booth requests: the booth assigns vehicles to
          -- drivers per booking (normal rotation, possibly mid-ride), not a lost vehicle.
          unless isTaxiBoothRequest $
            whenJust pushTo $ \previousHolderId ->
              fork "notifyRCTransfer" $ RCTransferNotice.notifyRCTransfer previousHolderId driverId lockedRc
    else do
      deactivateRC isTaxiBoothRequest transporterConfig rc driverId
  return Success

deactivateRC :: OnboardingFlow m r => Bool -> DTC.TransporterConfig -> Domain.VehicleRegistrationCertificate -> Id Person.Person -> m ()
deactivateRC isTaxiBoothRequest transporterConfig rc driverId = do
  activeAssociation <- DAQuery.findActiveAssociationByRC rc.id True >>= fromMaybeM ActiveRCNotFound
  unless (activeAssociation.driverId == driverId) $ do
    DAQuery.updateRcErrorMessage driverId rc.id "Driver can't deactivate RC which is not active with them"
    throwError (InvalidRequest "Driver can't deactivate RC which is not active with them")
  removeVehicle isTaxiBoothRequest driverId
  DAQuery.deactivateRCForDriver False driverId rc.id
  now <- getCurrentTime
  processingChangeOffline driverId transporterConfig
  DIQuery.updateActivityWithDriverFlowStatus False (Just DCommon.OFFLINE) (Just DDFS.OFFLINE) Nothing (Just now) (cast driverId)
  when transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics $ Analytics.decrementFleetOwnerAnalyticsActiveVehicleCount transporterConfig rc.fleetOwnerId driverId
  return ()

data RCScope = DriverOwnRC | FleetRC Text | All
  deriving (Eq, Show)

endRCAssociationsAndRemoveVehicle :: OnboardingFlow m r => DTC.TransporterConfig -> RCScope -> Id Person.Person -> m ()
endRCAssociationsAndRemoveVehicle transporterConfig rcScope driverId = do
  linkedAssocs <- DAQuery.findAllLinkedByDriverId driverId
  linkedRcs <- RCQuery.findAllById (map (.rcId) linkedAssocs)
  let inScope rc = case rcScope of
        DriverOwnRC -> isNothing rc.fleetOwnerId
        FleetRC fleetOwnerId -> rc.fleetOwnerId == Just fleetOwnerId
        All -> True
      scopedRcIds = map (.id) (filter inScope linkedRcs)
      scopedAssocs = filter (\assoc -> rcScope == All || assoc.rcId `elem` scopedRcIds) linkedAssocs
      activeScopedRcs = filter (\rc -> any (\assoc -> assoc.rcId == rc.id && assoc.isRcActive) scopedAssocs) linkedRcs
      removesVehicle = rcScope == All || not (null activeScopedRcs)
  when removesVehicle $ removeVehicle False driverId
  forM_ scopedAssocs $ \assoc -> DAQuery.endAssociationForRC driverId assoc.rcId
  when removesVehicle $ do
    now <- getCurrentTime
    processingChangeOffline driverId transporterConfig
    DIQuery.updateActivityWithDriverFlowStatus False (Just DCommon.OFFLINE) (Just DDFS.OFFLINE) Nothing (Just now) (cast driverId)
  when transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics $
    forM_ activeScopedRcs $ \rc -> Analytics.decrementFleetOwnerAnalyticsActiveVehicleCount transporterConfig rc.fleetOwnerId driverId

removeVehicle :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisLTSFlowEnv r) => Bool -> Id Person.Person -> m ()
removeVehicle isTaxiBoothRequest driverId = do
  isOnRide <- DIQuery.findByDriverIdActiveRide (cast driverId)
  when ((not isTaxiBoothRequest) && isJust isOnRide) $ throwError RCVehicleOnRide
  VQuery.deleteById driverId -- delete the vehicle entry too for the driver

-- | Put the driver OFFLINE when the linked vehicle/variant changes so they cannot
-- keep taking rides on a plan that no longer matches. Throws RCVehicleOnRide if
-- they currently have an active ride. No-ops if already offline.
-- Uses 'processingChangeOnline' (same as DriverMode offline) and emits session analytics.
forceDriverOffline ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    BeamFlow m r,
    Metrics.CoreMetrics m,
    CH.HasClickhouseEnv CH.ATLAS_KAFKA m,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg)
  ) =>
  DTC.TransporterConfig ->
  Id Person.Person ->
  m ()
forceDriverOffline transporterConfig driverId = do
  isOnRide <- DIQuery.findByDriverIdActiveRide (cast driverId)
  when (isJust isOnRide) $ throwError RCVehicleOnRide
  driverInfo <- DIQuery.findById (cast driverId) >>= fromMaybeM DriverInfoNotFound
  unless (not driverInfo.active && driverInfo.mode == Just DCommon.OFFLINE) $ do
    now <- getCurrentTime
    logInfo $ "Forcing driver offline due to vehicle/variant change: " <> driverId.getId
    DIQuery.updateActivityWithDriverFlowStatus False (Just DCommon.OFFLINE) (Just DDFS.OFFLINE) Nothing (Just now) (cast driverId)
    processingChangeOnline driverId transporterConfig (Just DCommon.OFFLINE) driverInfo.mode

data RCActivationCheck
  = RCAlreadyActive
  | -- | Carries the driver the RC (or its vehicle) was taken away from, if any, and the staged photo check
    --   the takeover gate used, if any.
    RCCanBeActivated (Maybe (Id Person.Person)) (Maybe RCTakeover.StagedTakeoverVerification)

validateRCActivation :: OnboardingFlow m r => RCActivationSource -> Bool -> DI.DriverInformation -> DTC.TransporterConfig -> Domain.VehicleRegistrationCertificate -> m RCActivationCheck
validateRCActivation source appSupportsTakeoverPhoto driverInfo transporterConfig rc = do
  let driverId = driverInfo.driverId
  now <- getCurrentTime
  -- Same link check verify runs, from one place; only activation records the reason and creates the link.
  RCTakeover.rcLinkCheck transporterConfig driverId rc now >>= \case
    Right RCTakeover.Linked -> pure ()
    Right RCTakeover.UsableFleetRc -> createDriverRCAssociationIfPossible transporterConfig driverId rc
    Left (err, mbMessage) -> do
      whenJust mbMessage $ DAQuery.updateRcErrorMessage driverId rc.id
      throwError err

  -- check if rc is already active to other driver
  mActiveAssociation <- DAQuery.findActiveAssociationByRC rc.id True
  case mActiveAssociation of
    Just activeAssociation -> do
      if activeAssociation.driverId == driverId
        then return RCAlreadyActive
        else do
          ensureDriverCanActivateRC driverInfo transporterConfig rc
          mbStaged <- deactivateIfWeCanDeactivate activeAssociation.driverId now (takeoverGate activeAssociation.driverId) (deactivateRC isTaxiBoothRequest transporterConfig rc)
          return $ RCCanBeActivated (Just activeAssociation.driverId) mbStaged
    Nothing -> do
      ensureDriverCanActivateRC driverInfo transporterConfig rc
      -- check if vehicle of that rc number is already with other driver
      mVehicle <- VQuery.findByRegistrationNo =<< decrypt rc.certificateNumber
      case mVehicle of
        Just vehicle -> do
          if vehicle.driverId /= driverId
            then do
              -- clash case 2 (only the vehicle row is with another driver): no photo, as before
              void $ deactivateIfWeCanDeactivate vehicle.driverId now (pure Nothing) removeVehicleAndGoOffline
              return $ RCCanBeActivated (Just vehicle.driverId) Nothing
            else do
              removeVehicle isTaxiBoothRequest driverId
              return $ RCCanBeActivated Nothing Nothing
        Nothing -> return $ RCCanBeActivated Nothing Nothing
  where
    isTaxiBoothRequest = source == TaxiBooth

    -- Clash case 1 only. Runs after every existing holder check and right before the holder is unlinked, so a
    -- photo never skips a check and a refused photo never strips the holder.
    takeoverGate holderId
      | transporterConfig.requireRcTakeoverPhoto /= Just True = pure Nothing
      | otherwise =
        clashTakeoverRule source rc holderId driverInfo.driverId >>= \case
          Exempt -> pure Nothing
          RequirePhoto
            -- A vehicle type Grid can't check (TOTO, AMBULANCE, BUS, ..., or no variant): no photo is possible,
            -- so none is required until Grid supports it. Logged, so these takeovers stay visible.
            | isNothing (RCTakeover.expectedGridVehicleType rc) -> do
              logInfo $ "RC takeover without photo, vehicle type not checkable: rcId=" <> rc.id.getId <> ", driverId=" <> driverInfo.driverId.getId <> ", variant=" <> show rc.vehicleVariant
              pure Nothing
            -- An app build without the photo screen can't take one: tell the driver to update the app, in the
            -- errorMessage older builds already show for a reasonCode they don't know.
            | not appSupportsTakeoverPhoto -> do
              DAQuery.updateRcErrorMessage driverInfo.driverId rc.id "App update required to take over this RC"
              throwError RCTakeoverAppUpdateRequired
            | otherwise -> Just <$> RCTakeover.requireFreshTakeoverVerification driverInfo.driverId rc
          RefuseTakeover -> refuseAutoTakeover Nothing driverInfo.driverId rc

    deactivateIfWeCanDeactivate oldDriverId now gate deactivateFunc
      | isTaxiBoothRequest = Nothing <$ deactivateFunc oldDriverId
      | otherwise = do
        -- Holder on a ride, a recent ride within the cutoff (unless offline and allowed), or a new account.
        -- The same checks verify runs, from one place.
        RCTakeover.holderUnlinkBlocker transporterConfig now oldDriverId >>= mapM_ \(err, message) -> do
          -- The failed attempt is the activating driver's, so the readable text goes on their link.
          DAQuery.updateRcErrorMessage driverInfo.driverId rc.id message
          throwError err
        mbStaged <- gate
        RCTakeover.withHolderUnlinkMark mbStaged . void $ deactivateFunc oldDriverId
        pure mbStaged

    -- Same end state as deactivateRC: a previous holder left without a vehicle must not stay online,
    -- and must not keep an active RC link either. Deleting the vehicle row while the holder's link
    -- stays active strands them: activating that RC is a no-op (RCAlreadyActive), so the vehicle is
    -- never recreated, and deleting it is refused ("Deactivate Vehicle first to delete!").
    -- Taxi-booth requests skip removeVehicle's ride check, so a holder on a ride is not set OFFLINE here.
    removeVehicleAndGoOffline oldDriverId = do
      -- Read the links before the vehicle goes: the analytics decrement needs each RC's fleet owner.
      activeAssocs <- DAQuery.findAllActiveByDriverIds [oldDriverId]
      removeVehicle isTaxiBoothRequest oldDriverId
      forM_ activeAssocs $ \assoc -> do
        DAQuery.deactivateRCForDriver False oldDriverId assoc.rcId
        logInfo $ "Deactivated RC link of previous vehicle holder: driverId=" <> oldDriverId.getId <> ", rcId=" <> assoc.rcId.getId <> ", takenForRcId=" <> rc.id.getId
      when (transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics && not (null activeAssocs)) $ do
        holderRcs <- RCQuery.findAllById (map (.rcId) activeAssocs)
        forM_ holderRcs $ \holderRc ->
          Analytics.decrementFleetOwnerAnalyticsActiveVehicleCount transporterConfig holderRc.fleetOwnerId oldDriverId
      isOnRide <- DIQuery.findByDriverIdActiveRide (cast oldDriverId)
      when (isNothing isOnRide) $ do
        offlineAt <- getCurrentTime
        DIQuery.updateActivityWithDriverFlowStatus False (Just DCommon.OFFLINE) (Just DDFS.OFFLINE) Nothing (Just offlineAt) (cast oldDriverId)

-- | Everything that can stop the activating driver from taking the RC. Runs before the RC (or its
--   vehicle) is taken away from its current holder, so a rejected activation never strips them.
ensureDriverCanActivateRC :: OnboardingFlow m r => DI.DriverInformation -> DTC.TransporterConfig -> Domain.VehicleRegistrationCertificate -> m ()
ensureDriverCanActivateRC driverInfo transporterConfig rc =
  -- Same checks verify runs, from one place; only activation records the reason on the driver's link.
  RCTakeover.driverActivationBlocker driverInfo transporterConfig rc >>= mapM_ \(err, message) -> do
    DAQuery.updateRcErrorMessage driverInfo.driverId rc.id message
    throwError err

activateRC :: OnboardingFlow m r => DI.DriverInformation -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> DTC.TransporterConfig -> UTCTime -> Domain.VehicleRegistrationCertificate -> m ()
activateRC driverInfo merchantId merchantOpCityId transporterConfig now rc = do
  mbOldVehicle <- VQuery.findById driverInfo.driverId
  deactivateCurrentRC transporterConfig driverInfo.driverId
  newVehicle <- addVehicleToDriver
  DAQuery.activateRCForDriver driverInfo.driverId rc.id now
  when (maybe False (\oldVehicle -> oldVehicle.category /= newVehicle.category) mbOldVehicle) $
    forceDriverOffline transporterConfig driverInfo.driverId
  when transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics $ Analytics.incrementFleetOwnerAnalyticsActiveVehicleCount transporterConfig rc.fleetOwnerId driverInfo.driverId
  return ()
  where
    addVehicleToDriver = do
      rcNumber <- decrypt rc.certificateNumber
      whenJust rc.vehicleVariant $ \variant -> do
        when (variant == DV.SUV) $
          DIQuery.updateDriverDowngradeForSuv transporterConfig.canSuvDowngradeToHatchback transporterConfig.canSuvDowngradeToTaxi driverInfo.driverId
      cityVehicleServiceTiers <- CQVST.findAllByMerchantOpCityId merchantOpCityId Nothing
      person <- Person.findById driverInfo.driverId >>= fromMaybeM (PersonNotFound driverInfo.driverId.getId)
      -- driverStats <- runInReplica $ QDriverStats.findById driverInfo.driverId >>= fromMaybeM DriverInfoNotFound
      let vehicle = makeFullVehicleFromRC cityVehicleServiceTiers driverInfo person merchantId rcNumber rc merchantOpCityId now Nothing
      VQuery.create vehicle
      fork "applyFleetSettings" $ FDS.applyFleetSettings False cityVehicleServiceTiers person vehicle
      pure vehicle

deactivateCurrentRC :: OnboardingFlow m r => DTC.TransporterConfig -> Id Person.Person -> m ()
deactivateCurrentRC transporterConfig driverId = do
  mActiveAssociation <- DAQuery.findActiveAssociationByDriver driverId True
  case mActiveAssociation of
    Just association -> do
      rc <- RCQuery.findById association.rcId >>= fromMaybeM (RCNotFound "")
      deactivateRC False transporterConfig rc driverId -- call deativate RC flow
    Nothing -> do
      removeVehicle False driverId
      return ()

deleteRC :: (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> DeleteRCReq -> Bool -> Flow APISuccess
deleteRC (driverId, _, merchantOpCityId) DeleteRCReq {..} isOldFlow = do
  rc <- RCQuery.findLastVehicleRCWrapper rcNo >>= fromMaybeM (RCNotFound rcNo)
  mAssoc <- DAQuery.findActiveAssociationByRC rc.id True
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  case (mAssoc, isOldFlow) of
    (Just assoc, False) -> do
      when (assoc.driverId == driverId) $ do
        DAQuery.updateRcErrorMessage driverId rc.id "Deactivate Vehicle first to delete!"
        throwError (InvalidRequest "Deactivate Vehicle first to delete!")
    (Just _, True) -> deactivateRC False transporterConfig rc driverId
    (_, _) -> return ()
  DAQuery.endAssociationForRC driverId rc.id
  return Success

getAllLinkedRCs :: (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Flow [LinkedRC]
getAllLinkedRCs (driverId, _, _) = do
  driverRCs <- DAQuery.findAllLinkedByDriverId driverId
  rcs <- RCQuery.findAllById (map (.rcId) driverRCs)
  let activeRcs = buildRcHM driverRCs
  mapM (getCombinedRcData activeRcs) rcs
  where
    getCombinedRcData activeRcs rc = do
      rcNo <- decrypt rc.certificateNumber
      ownership <- rcDims driverId rc
      return $
        LinkedRC
          { rcActive = fromMaybe False $ HM.lookup rc.id.getId activeRcs <&> (.isRcActive),
            rcDetails = makeRCAPIEntity ownership rc rcNo,
            isFleetRC = isJust rc.fleetOwnerId,
            isValid = Nothing
          }

makeFleetOwnerKey :: DTC.TransporterConfig -> Text -> Text
makeFleetOwnerKey transporterConfig vehicleNo = "FleetOwnerId:PersonId-" <> preProcessDocumentIdentifier transporterConfig vehicleNo
