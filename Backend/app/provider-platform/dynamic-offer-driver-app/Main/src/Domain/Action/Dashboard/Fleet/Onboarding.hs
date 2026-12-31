module Domain.Action.Dashboard.Fleet.Onboarding
  ( getOnboardingDocumentConfigs,
    getOnboardingDocumentFlows,
    getOnboardingFleetTypes,
    getOnboardingRegisterStatus,
    getOnboardingRegisterVehicleStatus,
    getOnboardingVehicleDocuments,
    castStatusRes,
    postOnboardingVerify,
    getOnboardingGetReferralDetails,
  )
where

import qualified API.Types.ProviderPlatform.Fleet.Endpoints.OnboardingExtra as OnboardingExtra
import qualified API.Types.ProviderPlatform.Fleet.Onboarding as CommonOnboarding
import qualified API.Types.ProviderPlatform.Management.Account as Common
import qualified API.Types.ProviderPlatform.Management.DriverRegistration as CommonDriverRegistration
import qualified API.Types.UI.DriverOnboardingV2 as DOVT
import qualified API.Types.UI.DriverOnboardingV2 as Onboarding
import Control.Applicative ((<|>))
import qualified Dashboard.Common
import qualified Dashboard.Common.Driver as CommonDriver
import qualified Data.Text as Text
import qualified Domain.Action.Dashboard.Common as DCommon
import qualified Domain.Action.Dashboard.Management.Driver as DDriver
import qualified Domain.Action.UI.DriverOnboarding.AadhaarVerification as DAV
import qualified Domain.Action.UI.DriverOnboarding.GstVerification as DGV
import qualified Domain.Action.UI.DriverOnboarding.PanVerification as DPV
import Domain.Action.UI.DriverOnboarding.Referral
import qualified Domain.Action.UI.DriverOnboarding.Status as UIStatus
import qualified Domain.Action.UI.DriverOnboarding.UdyamVerification as UDYAM
import qualified Domain.Action.UI.DriverOnboardingV2 as DOnboarding
import qualified Domain.Types.DocumentVerificationConfig
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverPanCard as DPan
import qualified Domain.Types.DriverReferral as Fields
import qualified Domain.Types.FleetOwnerDocumentVerificationConfig
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.Merchant as DM
import Domain.Types.Person
import Domain.Types.TranslationKey (optionalTranslatedText, translatedTextWithFallback)
import Domain.Types.TranslationKeys (TranslationKey (..))
import qualified Domain.Types.VehicleCategory as DVC
import qualified Domain.Types.VehicleRegistrationCertificate as Fields
import qualified Environment
import Kernel.Beam.Functions
import Kernel.External.Encryption (decrypt)
import Kernel.External.Types (Language (ENGLISH))
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error hiding (Unauthorized)
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified SharedLogic.DriverOnboarding as SDO
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import qualified SharedLogic.DriverOnboarding.DocumentRead as SDocRead
import qualified SharedLogic.DriverOnboarding.Status as SStatus
import qualified SharedLogic.DriverOnboarding.VehicleDocs as SVehicleDocs
import qualified SharedLogic.DriverOnboarding.VehicleDocs as VehicleDocs
import SharedLogic.Merchant (findMerchantByShortId)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.FleetOwnerDocumentVerificationConfig (FleetOwnerDocumentVerificationConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Image as IQuery
import qualified Storage.Queries.Person as PersonQuery
import qualified Storage.Queries.VehicleRegistrationCertificate as RCQuery
import qualified Tools.Fields as Fields

getOnboardingDocumentConfigs ::
  ShortId DM.Merchant ->
  Context.City ->
  -- | The dashboard user's language
  Maybe Language ->
  Text ->
  Maybe (Id Dashboard.Common.Driver) ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe CommonOnboarding.Role ->
  Maybe OnboardingExtra.DocumentOnboardingStage ->
  Environment.Flow CommonOnboarding.DocumentVerificationConfigList
getOnboardingDocumentConfigs merchantShortId opCity mbDashboardLanguage fleetOwnerId mbDriverId makeSelfieAadhaarPanMandatory mbOnlyVehicle role documentOnboardingStage = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let requestorId = maybe (Id fleetOwnerId) cast mbDriverId
  mbPerson <- runInReplica $ PersonQuery.findById requestorId
  let personLanguage = fromMaybe ENGLISH (mbDashboardLanguage <|> (mbPerson >>= language))

  -- Same rule as the fleet status/flags: a rental fleet gets its own rows (business agreement) once
  -- configured, the existing rows until then; other fleets keep the existing rows.
  let fleetConfigsFor personRole fleetType =
        SVehicleDocs.fleetConfigsForFleetType fleetType
          <$> getConfig (FleetOwnerDocumentVerificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, documentType = Nothing, role = Just [personRole]}) Nothing
  fleetConfigsRaw <- case role of
    Just fleetRole -> fleetConfigsFor (castFleetRoleToPersonRole fleetRole) (castFleetRoleToFleetType fleetRole)
    Nothing -> pure []
  let requestorRole
        | isJust mbDriverId = (.role) <$> mbPerson
        | otherwise = (castFleetRoleToPersonRole <$> role) <|> ((.role) <$> mbPerson)

  (Onboarding.DocumentVerificationConfigList {..}, onboardingStages) <- DOnboarding.getOnboardingConfigs' personLanguage merchantOpCityId (cast <$> mbDriverId) makeSelfieAadhaarPanMandatory mbOnlyVehicle requestorRole
  let fleetStages = map castOnboardingStageAPIEntity onboardingStages
  fleetConfigs <- filterByStage documentOnboardingStage . SDO.filterInCompatibleFlows makeSelfieAadhaarPanMandatory <$> mapM (mkFleetOwnerDocumentVerificationConfigAPIEntity personLanguage fleetStages) fleetConfigsRaw
  let castConfigs = fmap castDocumentVerificationConfigAPIEntity
  return $
    CommonOnboarding.DocumentVerificationConfigList
      { fleet = SDO.toMaybe fleetConfigs,
        ambulances = fmap castConfigs ambulances,
        autos = fmap castConfigs autos,
        bikes = fmap castConfigs bikes,
        bus = fmap castConfigs bus,
        cabs = fmap castConfigs cabs,
        trucks = fmap castConfigs trucks,
        boat = fmap castConfigs boat,
        toto = fmap castConfigs toto
      }

getOnboardingDocumentFlows ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Language ->
  Text ->
  Environment.Flow [CommonOnboarding.OnboardingFlowAPIEntity]
getOnboardingDocumentFlows merchantShortId opCity mbDashboardLanguage fleetOwnerId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  mbPerson <- runInReplica $ PersonQuery.findById (Id fleetOwnerId)
  map castOnboardingFlowAPIEntity <$> DOnboarding.getOnboardingFlows' (fromMaybe ENGLISH (mbDashboardLanguage <|> (mbPerson >>= language))) merchantOpCityId

getOnboardingFleetTypes ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Language ->
  Environment.Flow [CommonOnboarding.FleetTypeAPIEntity]
getOnboardingFleetTypes merchantShortId opCity mbDashboardLanguage = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  configuredFleetTypes <- map (.fleetType) <$> getConfig (FleetOwnerDocumentVerificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, documentType = Nothing, role = Nothing}) Nothing
  let isAvailable fleetType = DFO.AnyFleet `elem` configuredFleetTypes || DFO.Fleet fleetType `elem` configuredFleetTypes
      fleetTypes = filter isAvailable [minBound .. maxBound]
  texts <- CQTranslations.findTextsByKeysInBatch merchantOpCityId (fromMaybe ENGLISH mbDashboardLanguage) (concatMap (\fleetType -> [FleetType_Title fleetType, FleetType_Description fleetType]) fleetTypes)
  pure $ map (mkFleetTypeAPIEntity (\key fallback -> translatedTextWithFallback fallback (texts key))) fleetTypes
  where
    mkFleetTypeAPIEntity textOf fleetType =
      let (fleetVehicleType, fleetVehicleOwnership, fleetCompanyOwnership) = DFO.fleetTypeDims fleetType
          (englishTitle, englishDescription) = fleetTypeEnglishText fleetType
       in CommonOnboarding.FleetTypeAPIEntity
            { fleetType = fleetType,
              title = textOf (FleetType_Title fleetType) englishTitle,
              description = textOf (FleetType_Description fleetType) englishDescription,
              vehicleType = fleetVehicleType,
              vehicleOwnership = fleetVehicleOwnership,
              companyOwnership = fleetCompanyOwnership
            }
    fleetTypeEnglishText = \case
      DFO.RENTAL_FLEET -> ("Rental Fleet", "The fleet owns commercial vehicles and rents them to drivers who each run their own company. Rides are driven and invoiced under the driver's company, so each driver submits personal and company documents. The fleet provides the vehicles and their documents.")
      DFO.BUSINESS_FLEET -> ("Business Fleet", "The fleet is a company that owns commercial vehicles and has drivers drive them for it. Rides are invoiced under the fleet's company, so the fleet submits its company, tax and bank documents along with the vehicle documents. Drivers submit only personal documents.")
      DFO.NORMAL_FLEET -> ("Fleet", "The fleet owns commercial vehicles and assigns drivers to them. No company is involved, so rides are not invoiced under a company. The fleet submits the vehicle documents and drivers submit only personal documents.")
      DFO.DRIVER_PAID_FLEET -> ("Driver-paid Fleet", "The fleet manages commercial vehicles that its drivers own and assigns drivers to them. Each driver receives their own ride money, so rides, payouts and invoices are under the driver. The fleet submits the vehicle documents and drivers submit only personal documents.")
      DFO.NORMAL_PRIVATE_VEHICLE_FLEET -> ("Private Vehicle Fleet", "The fleet owns private (non-commercial) vehicles and assigns drivers to them. No company is involved, so rides are not invoiced under a company. The fleet submits the vehicle documents and drivers submit only personal documents.")

castOnboardingFlowAPIEntity :: Onboarding.OnboardingFlowAPIEntity -> CommonOnboarding.OnboardingFlowAPIEntity
castOnboardingFlowAPIEntity Onboarding.OnboardingFlowAPIEntity {..} = CommonOnboarding.OnboardingFlowAPIEntity {onboardingType = show onboardingType, ..}

castFleetRoleToPersonRole :: CommonOnboarding.Role -> Role
castFleetRoleToPersonRole = \case
  CommonOnboarding.NORMAL_FLEET -> FLEET_OWNER
  CommonOnboarding.BUSINESS_FLEET -> FLEET_BUSINESS
  CommonOnboarding.RENTAL_FLEET -> FLEET_OWNER
  CommonOnboarding.NORMAL_PRIVATE_VEHICLE_FLEET -> FLEET_OWNER
  CommonOnboarding.DRIVER_PAID_FLEET -> FLEET_OWNER

castFleetRoleToFleetType :: CommonOnboarding.Role -> DFO.FleetType
castFleetRoleToFleetType = \case
  CommonOnboarding.NORMAL_FLEET -> DFO.NORMAL_FLEET
  CommonOnboarding.BUSINESS_FLEET -> DFO.BUSINESS_FLEET
  CommonOnboarding.RENTAL_FLEET -> DFO.RENTAL_FLEET
  CommonOnboarding.NORMAL_PRIVATE_VEHICLE_FLEET -> DFO.NORMAL_PRIVATE_VEHICLE_FLEET
  CommonOnboarding.DRIVER_PAID_FLEET -> DFO.DRIVER_PAID_FLEET

filterByStage ::
  Maybe OnboardingExtra.DocumentOnboardingStage ->
  [CommonOnboarding.DocumentVerificationConfigAPIEntity] ->
  [CommonOnboarding.DocumentVerificationConfigAPIEntity]
filterByStage mbStage =
  filter (\doc -> maybe True (\stage -> doc.documentOnboardingStage == Just stage) mbStage)

castDocumentVerificationConfigAPIEntity :: Onboarding.DocumentVerificationConfigAPIEntity -> CommonOnboarding.DocumentVerificationConfigAPIEntity
castDocumentVerificationConfigAPIEntity Onboarding.DocumentVerificationConfigAPIEntity {..} =
  CommonOnboarding.DocumentVerificationConfigAPIEntity
    { title = title,
      description = description,
      checkExpiry = checkExpiry,
      checkExtraction = checkExtraction,
      dependencyDocumentType = SDO.castDocumentType <$> dependencyDocumentType,
      disableWarning = disableWarning,
      documentCategory = SDO.castDocumentCategory <$> documentCategory,
      documentType = SDO.castDocumentType documentType,
      filterForOldApks = filterForOldApks,
      isDisabled = isDisabled,
      isHidden = isHidden,
      isMandatory = isMandatory,
      isMandatoryForEnabling = isMandatoryForEnabling,
      rcNumberPrefixList = rcNumberPrefixList,
      applicableTo = SDO.castDocumentApplicableType applicableTo,
      onboardingType = show onboardingType,
      documentFields = fmap (map castDocumentFieldInfo) documentFields,
      documentFlowGrouping = SDO.castDocumentFlowGrouping documentFlowGrouping,
      documentOnboardingStage = SDO.castDocumentOnboardingStage <$> documentOnboardingStage,
      isReminderSupported = isReminderSupported,
      isApprovalSupported = isApprovalSupported,
      rolesAllowedToUploadDocument = fmap (mapMaybe SDO.castPersonRoleToDashboardAccessType) rolesAllowedToUploadDocument,
      doNotValidateDuringOnboarding = doNotValidateDuringOnboarding,
      doStrictVerification = doStrictVerification,
      onboardingStage = castOnboardingStageAPIEntity <$> onboardingStage
    }

castOnboardingStageAPIEntity :: Onboarding.DocumentOnboardingStageAPIEntity -> CommonOnboarding.DocumentOnboardingStageAPIEntity
castOnboardingStageAPIEntity Onboarding.DocumentOnboardingStageAPIEntity {..} =
  CommonOnboarding.DocumentOnboardingStageAPIEntity
    { stage = SDO.castDocumentOnboardingStage stage,
      stageDependency = map SDO.castDocumentOnboardingStage stageDependency,
      applicableTo = SDO.castDocumentApplicableType applicableTo,
      media = fmap (map castMediaInfo) media,
      guidelines = fmap (map castImageInfo) guidelines,
      ..
    }

mkFleetOwnerDocumentVerificationConfigAPIEntity :: Language -> [CommonOnboarding.DocumentOnboardingStageAPIEntity] -> Domain.Types.FleetOwnerDocumentVerificationConfig.FleetOwnerDocumentVerificationConfig -> Environment.Flow CommonOnboarding.DocumentVerificationConfigAPIEntity
mkFleetOwnerDocumentVerificationConfigAPIEntity language onboardingStages Domain.Types.FleetOwnerDocumentVerificationConfig.FleetOwnerDocumentVerificationConfig {..} = do
  translatedFields <- traverse (DOnboarding.translateDocumentFields merchantOperatingCityId language documentType) documentFields
  translatedTitle <- translatedTextWithFallback title <$> CQTranslations.findTextByKey (Just merchantOperatingCityId) language (FleetOwnerDocument_Title documentType)
  translatedDescription <- optionalTranslatedText description <$> CQTranslations.findTextByKey (Just merchantOperatingCityId) language (FleetOwnerDocument_Description documentType)
  translatedDisableWarning <- forM disableWarning $ \fallback -> translatedTextWithFallback fallback <$> CQTranslations.findTextByKey (Just merchantOperatingCityId) language (FleetOwnerDocument_DisableWarning documentType)
  return $
    CommonOnboarding.DocumentVerificationConfigAPIEntity
      { title = translatedTitle,
        description = translatedDescription,
        disableWarning = translatedDisableWarning,
        applicableTo = CommonOnboarding.FLEET,
        onboardingType = show fleetType,
        filterForOldApks = Nothing,
        rcNumberPrefixList = [],
        documentType = SDO.castDocumentType documentType,
        dependencyDocumentType = map SDO.castDocumentType dependencyDocumentType,
        documentCategory = SDO.castDocumentCategory <$> documentCategory,
        isMandatoryForEnabling = fromMaybe isMandatory isMandatoryForEnabling,
        documentFields = fmap (map castDocumentFieldInfo) translatedFields,
        documentFlowGrouping = SDO.castDocumentFlowGrouping Domain.Types.DocumentVerificationConfig.STANDARD,
        documentOnboardingStage = SDO.castDocumentOnboardingStage <$> documentOnboardingStage,
        isReminderSupported = Nothing,
        isApprovalSupported = Nothing,
        rolesAllowedToUploadDocument = fmap (mapMaybe SDO.castPersonRoleToDashboardAccessType) rolesAllowedToUploadDocument,
        doNotValidateDuringOnboarding = Nothing,
        doStrictVerification = doStrictVerifcation,
        onboardingStage = find (\stage -> Just stage.stage == (SDO.castDocumentOnboardingStage <$> documentOnboardingStage)) onboardingStages,
        ..
      }

castDocumentFieldInfo :: Onboarding.FieldInfo -> CommonOnboarding.FieldInfo
castDocumentFieldInfo Onboarding.FieldInfo {..} =
  CommonOnboarding.FieldInfo
    { name = name,
      _type = SDO.castDocumentFieldType _type,
      isMandatory = isMandatory,
      regexValidation = regexValidation,
      description = description,
      placeholder = placeholder,
      hint = hint,
      dropdownValues = dropdownValues,
      fieldConstraints = fieldConstraints,
      requestKey = requestKey,
      descriptionUrl = descriptionUrl,
      fields = fmap (map castDocumentFieldInfo) fields,
      images = fmap (map castImageInfo) images
    }

castImageInfo :: Onboarding.ImageInfo -> CommonOnboarding.ImageInfo
castImageInfo Onboarding.ImageInfo {..} =
  CommonOnboarding.ImageInfo
    { title = title,
      text = text,
      imageUrl = imageUrl
    }

castMediaInfo :: Onboarding.MediaInfo -> CommonOnboarding.MediaInfo
castMediaInfo Onboarding.MediaInfo {..} = CommonOnboarding.MediaInfo {..}

getOnboardingGetReferralDetails ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Text ->
  Environment.Flow CommonOnboarding.ReferralInfoRes
getOnboardingGetReferralDetails merchantShortId opCity requestorId referralCode = do
  when (Text.length referralCode < 6) $ throwError (InvalidRequest "Referral code should be at least 6 digits long")
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  dr <- validateReferralCodeAndRole transporterConfig (Id requestorId) referralCode (Just OPERATOR)
  person <- PersonQuery.findById dr.driverId >>= fromMaybeM (PersonNotFound dr.driverId.getId)
  return $
    CommonOnboarding.ReferralInfoRes
      { personId = cast dr.driverId,
        name = person.firstName <> " " <> (fromMaybe "" person.middleName) <> " " <> (fromMaybe "" person.lastName)
      }

getOnboardingRegisterStatus ::
  ShortId DM.Merchant ->
  Context.City ->
  -- | The dashboard user's language
  Maybe Language ->
  Text ->
  Maybe (Id Dashboard.Common.Driver) ->
  Maybe Bool ->
  Maybe DVC.VehicleCategory ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Text ->
  Environment.Flow CommonOnboarding.StatusRes
getOnboardingRegisterStatus merchantShortId opCity mbDashboardLanguage fleetOwnerId mbPersonId makeSelfieAadhaarPanMandatory onboardingVehicleCategory prefillData onlyMandatoryDocs enableDocumentMetadata mbRcNo = do
  let personId = fromMaybe fleetOwnerId ((.getId) <$> mbPersonId)
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  mDL <- SDocRead.findDriverLicense (Id personId)
  person <- runInReplica $ PersonQuery.findById (Id personId) >>= fromMaybeM (PersonNotFound personId)
  let entity = IQuery.PersonEntity person
  entityImages <- IQuery.findAllByEntityId transporterConfig entity
  now <- getCurrentTime
  let entityImagesInfo = IQuery.EntityImagesInfo {entity, merchantOperatingCity = merchantOpCity, entityImages, transporterConfig, now, enableDocumentMetadata = fromMaybe False enableDocumentMetadata}
  let shouldActivateRc = True
      skipMessages = False -- Need translations for API response
  statusRes <- SStatus.statusHandler' mbDashboardLanguage person entityImagesInfo makeSelfieAadhaarPanMandatory prefillData onboardingVehicleCategory mDL (Just True) shouldActivateRc onlyMandatoryDocs skipMessages mbRcNo
  -- Re-pull stuck doc verifications; fleet-owner GST/UDYAM are reachable only via this endpoint.
  UIStatus.pullPendingDocStatuses transporterConfig person statusRes.driverDocuments statusRes.vehicleDocuments
  pure $ castStatusRes statusRes

-- | Dashboard vehicle-only RC verify-status. Delegates to the shared @rcVerifyStatus@ with @isDashboard =
--   True@ (and no caller), which skips the per-person RC-ownership gate — dashboard callers are already
--   merchant/city-scoped by ApiAuthV2. The RC is resolved from @registrationNo@/@rcId@, but its resolved
--   city must match this dashboard user's operating city (else the RC belongs to a different city).
getOnboardingRegisterVehicleStatus ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe Bool ->
  Environment.Flow CommonOnboarding.RcVerifyStatusResp
getOnboardingRegisterVehicleStatus merchantShortId opCity mbRegistrationNo mbRcId enableDocumentMetadata = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  (registrationNo, verified, approved, documents) <- DOnboarding.rcVerifyStatus (DOnboarding.DashboardCaller merchantOpCity.id) mbRegistrationNo mbRcId (fromMaybe False enableDocumentMetadata)
  pure $
    CommonOnboarding.RcVerifyStatusResp
      { registrationNo,
        verified,
        approved,
        documents = map castDocumentStatusItem documents
      }

postOnboardingVerify ::
  ShortId DM.Merchant ->
  Context.City ->
  CommonOnboarding.VerifyType ->
  Maybe Common.DashboardAccessType ->
  Maybe Bool ->
  CommonOnboarding.VerifyReq ->
  Environment.Flow CommonOnboarding.VerifyDocumentRes
postOnboardingVerify merchantShortId opCity reqType mbAccessType adminApprovalRequired req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let verifyBy = case mbAccessType of
        Just accessTypeValue -> case accessTypeValue of
          Common.DASHBOARD_ADMIN -> DPan.DASHBOARD_ADMIN
          Common.DASHBOARD_USER -> DPan.DASHBOARD_USER
          _ -> DPan.DASHBOARD
        Nothing -> DPan.DASHBOARD
  enable <- case reqType of
    CommonOnboarding.VERIFY_PAN -> DPV.verifyPan verifyBy (Just merchant) (Id req.driverId, merchant.id, merchantOpCity.id) (DPV.DriverPanReq {panNumber = req.identifierNumber, imageId = req.imageId, driverId = req.driverId}) adminApprovalRequired req.identifierName True
    CommonOnboarding.VERIFY_GST -> DGV.verifyGstin verifyBy (Just merchant) (Id req.driverId, merchant.id, merchantOpCity.id) (DGV.DriverGstinReq {gstin = req.identifierNumber, imageId = req.imageId, driverId = req.driverId}) adminApprovalRequired True
    CommonOnboarding.VERIFY_AADHAAR -> DAV.verifyAadhaar verifyBy (Just merchant) (Id req.driverId, merchant.id, merchantOpCity.id) (DAV.DriverAadhaarReq {aadhaarNumber = Just req.identifierNumber, aadhaarFrontImageId = req.imageId, aadhaarBackImageId = req.optionalImageId, consent = True, driverId = req.driverId, aadhaarName = Nothing}) adminApprovalRequired
    CommonOnboarding.VERIFY_UDYAM -> UDYAM.verifyUdyam (Id req.driverId, merchantOpCity.id) (UDYAM.DriverUdyamReq {uamNumber = req.identifierNumber, imageId1 = Id req.imageId})
  return
    CommonOnboarding.VerifyDocumentRes
      { enableFleetOwner = enable
      }

castStatusRes :: SStatus.StatusRes' -> CommonOnboarding.StatusRes
castStatusRes SStatus.StatusRes' {..} =
  CommonOnboarding.StatusRes
    { driverDocuments = castDocumentStatusItem <$> driverDocuments,
      driverLicenseDetails = fmap (castDLDetails <$>) driverLicenseDetails,
      vehicleDocuments = castVehicleDocumentItem <$> vehicleDocuments,
      vehicleRegistrationCertificateDetails = fmap (castRCDetails <$>) vehicleRegistrationCertificateDetails,
      onboardingAs = castOnboardingAs <$> onboardingAs,
      disabledReasonFlag = castDisabledReasonFlag <$> disabledReasonFlag,
      recentFleetInfo = castFleetInfoToAssociationInfo <$> recentFleetInfo,
      ..
    }

castOnboardingAs :: DI.OnboardingAs -> CommonDriver.OnboardingAs
castOnboardingAs DI.FLEET_DRIVER = CommonDriver.FLEET_DRIVER
castOnboardingAs DI.INDIVIDUAL = CommonDriver.INDIVIDUAL

castDisabledReasonFlag :: DI.DisabledReasonFlag -> CommonDriver.DisabledReasonFlag
castDisabledReasonFlag DI.FleetDisabled = CommonDriver.FleetDisabled
castDisabledReasonFlag DI.AdminDisabled = CommonDriver.AdminDisabled
castDisabledReasonFlag DI.DriverDisabled = CommonDriver.DriverDisabled

castFleetInfoToAssociationInfo :: DOVT.FleetInfo -> CommonDriver.DriverAssociationInfo
castFleetInfoToAssociationInfo f =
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

castDocumentStatusItem :: SStatus.DocumentStatusItem -> CommonOnboarding.DocumentStatusItem
castDocumentStatusItem SStatus.DocumentStatusItem {..} =
  CommonOnboarding.DocumentStatusItem
    { documentType = SDO.castDocumentType documentType,
      verificationStatus = castResponseStatus verificationStatus,
      expiryDate = documentExpiry,
      metadata = castDocumentMetadata <$> metadata,
      ..
    }

castDocumentMetadata :: VehicleDocs.DocumentMetadata -> CommonOnboarding.DocumentMetadata
castDocumentMetadata = \case
  VehicleDocs.DLMetadata dl ->
    CommonOnboarding.DLMetadata
      CommonOnboarding.DLDocumentMetadata
        { driverLicenseNumber = dl.driverLicenseNumber,
          driverDateOfBirth = dl.driverDateOfBirth,
          dateOfExpiry = dl.dateOfExpiry
        }
  VehicleDocs.AadhaarMetadata a ->
    CommonOnboarding.AadhaarMetadata
      CommonOnboarding.AadhaarDocumentMetadata
        { aadhaarNumber = a.aadhaarNumber,
          nameOnCard = a.nameOnCard,
          dateOfBirth = a.dateOfBirth,
          address = a.address
        }
  VehicleDocs.PanMetadata p ->
    CommonOnboarding.PanMetadata
      CommonOnboarding.PanDocumentMetadata
        { panNumber = p.panNumber,
          panDocType = castPanType <$> p.panDocType,
          driverDob = p.driverDob
        }
  VehicleDocs.LocalAddressProofMetadata l ->
    CommonOnboarding.LocalAddressProofMetadata
      CommonOnboarding.LocalAddressProofDocumentMetadata
        { state = l.state,
          proofDocumentType = DDriver.castToCommon <$> l.proofDocumentType,
          address = l.address
        }
  VehicleDocs.GSTMetadata g ->
    CommonOnboarding.GSTMetadata
      CommonOnboarding.GSTDocumentMetadata
        { gstNumber = g.gstNumber
        }
  VehicleDocs.RCMetadata r ->
    CommonOnboarding.RCMetadata
      CommonOnboarding.RCDocumentMetadata
        { fitnessExpiry = r.fitnessExpiry,
          vehicleNumberPlate = r.vehicleNumberPlate,
          vehicleVariant = r.vehicleVariant,
          vehicleManufacturer = r.vehicleManufacturer,
          vehicleModel = r.vehicleModel,
          vehicleModelYear = r.vehicleModelYear,
          vehicleColor = r.vehicleColor
        }
  VehicleDocs.VehiclePUCMetadata p ->
    CommonOnboarding.VehiclePUCMetadata
      CommonOnboarding.VehiclePUCDocumentMetadata
        { pucNumber = p.pucNumber,
          pucExpiry = p.pucExpiry
        }
  VehicleDocs.VehicleFitnessMetadata f ->
    CommonOnboarding.VehicleFitnessMetadata
      CommonOnboarding.VehicleFitnessCertificateDocumentMetadata
        { fitnessExpiry = f.fitnessExpiry,
          applicationNumber = f.applicationNumber,
          rcNumber = f.rcNumber
        }
  VehicleDocs.VehicleInsuranceMetadata i ->
    CommonOnboarding.VehicleInsuranceMetadata
      CommonOnboarding.VehicleInsuranceDocumentMetadata
        { policyNumber = i.policyNumber,
          insuranceExpiry = i.insuranceExpiry,
          insuranceProvider = i.insuranceProvider,
          rcNumber = i.rcNumber
        }
  VehicleDocs.VehiclePermitMetadata p ->
    CommonOnboarding.VehiclePermitMetadata
      CommonOnboarding.VehiclePermitDocumentMetadata
        { permitNumber = p.permitNumber,
          permitExpiry = p.permitExpiry,
          regionCovered = p.regionCovered,
          rcNumber = p.rcNumber
        }
  VehicleDocs.VehicleNOCMetadata n ->
    CommonOnboarding.VehicleNOCMetadata
      CommonOnboarding.VehicleNOCDocumentMetadata
        { nocNumber = n.nocNumber,
          nocExpiry = n.nocExpiry,
          rcNumber = n.rcNumber
        }
  VehicleDocs.UDYAMMetadata u ->
    CommonOnboarding.UDYAMMetadata
      CommonOnboarding.UDYAMDocumentMetadata
        { udyamNumber = u.udyamNumber,
          tdsRate = u.tdsRate
        }
  VehicleDocs.TANMetadata t ->
    CommonOnboarding.TANMetadata
      CommonOnboarding.TANDocumentMetadata
        { tdsRate = t.tdsRate
        }
  VehicleDocs.LDCMetadata l ->
    CommonOnboarding.LDCMetadata
      CommonOnboarding.LDCDocumentMetadata
        { tdsRate = l.tdsRate
        }
  VehicleDocs.NomineeDetailsMetadata n ->
    CommonOnboarding.NomineeDetailsMetadata
      CommonOnboarding.NomineeDetailsDocumentMetadata
        { nomineeName = n.nomineeName,
          nomineeDob = n.nomineeDob,
          nomineeRelationship = n.nomineeRelationship
        }
  VehicleDocs.BankingDetailsMetadata b ->
    CommonOnboarding.BankingDetailsMetadata
      CommonOnboarding.BankingDetailsDocumentMetadata
        { accountNumber = b.accountNumber,
          ifscCode = b.ifscCode,
          nameAtBank = b.nameAtBank,
          upiId = b.upiId,
          chargesEnabled = b.chargesEnabled,
          payoutsEnabled = b.payoutsEnabled,
          detailsSubmitted = b.detailsSubmitted
        }

castPanType :: DPan.PanType -> CommonDriverRegistration.PanType
castPanType DPan.INDIVIDUAL = CommonDriverRegistration.INDIVIDUAL
castPanType DPan.BUSINESS = CommonDriverRegistration.BUSINESS

castDLDetails :: SStatus.DLDetails -> CommonDriverRegistration.DLDetails
castDLDetails SStatus.DLDetails {..} = CommonDriverRegistration.DLDetails {..}

castRCDetails :: SStatus.RCDetails -> CommonDriverRegistration.RCDetails
castRCDetails SStatus.RCDetails {..} =
  CommonDriverRegistration.RCDetails
    { verificationStatus = DCommon.castVerificationStatus <$> verificationStatus,
      ..
    }

castVehicleDocumentItem :: SStatus.VehicleDocumentItem -> CommonOnboarding.VehicleDocumentItem
castVehicleDocumentItem SStatus.VehicleDocumentItem {..} =
  CommonOnboarding.VehicleDocumentItem
    { documents = castDocumentStatusItem <$> documents,
      expiryDate = documentExpiry,
      isApproved = fromMaybe False isApproved,
      isApprovedV2 = isApproved,
      ..
    }

getOnboardingVehicleDocuments ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe Bool ->
  Environment.Flow CommonOnboarding.VehicleDocumentStatusRes
getOnboardingVehicleDocuments merchantShortId opCity mbRcNo mbRcId enableDocumentMetadata = do
  when (isNothing mbRcNo && isNothing mbRcId) $ throwError (InvalidRequest "Either rcNo or rcId must be provided")
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  rc <- case mbRcId of
    Just rcId -> RCQuery.findById (Id rcId) >>= fromMaybeM (InvalidRequest $ "RC not found by id: " <> rcId)
    Nothing -> case mbRcNo of
      Just rcNo -> do
        RCQuery.findLastVehicleRCWrapper rcNo >>= fromMaybeM (InvalidRequest $ "RC not found for number: " <> rcNo)
      Nothing -> throwError (InvalidRequest "Either rcNo or rcId must be provided")
  -- Dashboard callers are merchant/city-scoped by ApiAuthV2; the resolved RC must belong to the same operating city.
  whenJust rc.merchantOperatingCityId $ \rcOpCityId ->
    when (rcOpCityId /= merchantOpCity.id) $
      throwError (InvalidRequest "RC does not belong to the requested operating city")
  let entity = IQuery.VehicleRCEntity rc
  entityImages <- IQuery.findAllByEntityId transporterConfig entity
  now <- getCurrentTime
  let entityImagesInfo = IQuery.EntityImagesInfo {entity, merchantOperatingCity = merchantOpCity, entityImages, transporterConfig, now, enableDocumentMetadata = fromMaybe False enableDocumentMetadata}
  vehicleRequestorId <- SStatus.rcRequestorId rc
  allDocumentVerificationConfigs <-
    DocConfigs.findDocConfigs
      DocConfigs.DocConfigContext
        { merchantOperatingCityId = merchantOpCity.id,
          requestorId = vehicleRequestorId,
          docsRequired = DocConfigs.Vehicle,
          documentType = Nothing,
          vehicleCategory = Nothing
        }
  registrationNo <- decrypt rc.certificateNumber
  let skipMessages = True
  vehicleDocuments <- VehicleDocs.fetchVehicleDocuments entityImagesInfo allDocumentVerificationConfigs ENGLISH (Just registrationNo) Nothing skipMessages
  let mbVehicleDoc = find (\doc -> doc.registrationNo == registrationNo) vehicleDocuments
  return CommonOnboarding.VehicleDocumentStatusRes {vehicleDocument = castVehicleDocumentItem <$> mbVehicleDoc}

castResponseStatus :: SStatus.ResponseStatus -> CommonOnboarding.ResponseStatus
castResponseStatus = \case
  SStatus.NO_DOC_AVAILABLE -> CommonOnboarding.NO_DOC_AVAILABLE
  SStatus.PENDING -> CommonOnboarding.PENDING
  SStatus.VALID -> CommonOnboarding.VALID
  SStatus.FAILED -> CommonOnboarding.FAILED
  SStatus.INVALID -> CommonOnboarding.INVALID
  SStatus.LIMIT_EXCEED -> CommonOnboarding.LIMIT_EXCEED
  SStatus.MANUAL_VERIFICATION_REQUIRED -> CommonOnboarding.MANUAL_VERIFICATION_REQUIRED
  SStatus.UNAUTHORIZED -> CommonOnboarding.UNAUTHORIZED
  SStatus.PULL_REQUIRED -> CommonOnboarding.PULL_REQUIRED
  SStatus.CONSENT_DENIED -> CommonOnboarding.CONSENT_DENIED
