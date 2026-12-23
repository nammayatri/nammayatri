module Domain.Action.Dashboard.Fleet.RegistrationV2
  ( postRegistrationV2LoginOtp,
    postRegistrationV2VerifyOtp,
    fleetOwnerVerifyBoundPerson,
    postRegistrationV2CreateFleet,
    createFleetAsPerson,
    acceptFleetAssignmentAsPerson,
    postRegistrationV2Register,
    castFleetTypeToDomain,
    buildFleetOwnerAuthReq,
    createFleetOwnerDetails,
    createFleetOwnerInfo,
    fleetOwnerLogin,
    enableFleetIfPossible,
    castRoleToFleetType,
    castFleetTypeToRole,
    postRegistrationV2RegisterBankAccountLink,
    getRegistrationV2RegisterBankAccountStatus,
    checkRequestorAccessToFleet,
    castFleetType,
    sendFleetOnboardingSms,
    putRegistrationV2ProfileLanguage,
    getRegistrationV2ProfileLanguage,
    getFleetContact,
    updateFleetContact,
    contactCountryCodeOrMerchants,
    validContactNumber,
    nonBlank,
    getRegistrationV2Contact,
    postRegistrationV2Contact,
  )
where

import qualified API.Types.ProviderPlatform.Fleet.RegistrationV2 as Common
import qualified API.Types.UI.DriverOnboardingV2 as Onboarding
import qualified Data.Text as T
import qualified Domain.Action.Dashboard.Common.AddressDocumentType as AddrCast
import qualified Domain.Action.Dashboard.Fleet.Access as FleetAccess
import Domain.Action.Dashboard.Fleet.Referral
import qualified Domain.Action.Dashboard.Fleet.Registration as DRegistration
import qualified "lib-dashboard" Domain.Action.Dashboard.FleetAssignment as DFleetAssignment
import qualified Domain.Action.Internal.DriverMode as DriverMode
import qualified Domain.Action.UI.DriverOnboarding.Image as Image
import qualified Domain.Action.UI.DriverOnboarding.Referral as DOR
import qualified Domain.Action.UI.DriverReferral as DR
import qualified Domain.Action.UI.Registration as Registration
import qualified Domain.Types.AadhaarCard as Fields
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.DriverGstin as Fields
import qualified Domain.Types.DriverLicense as Fields
import qualified Domain.Types.DriverPanCard as Fields
import qualified Domain.Types.FleetOwnerDocumentVerificationConfig as Fields
import Domain.Types.FleetOwnerInformation as FOI
import Domain.Types.FleetOwnership as FOI
import qualified "lib-dashboard" Domain.Types.FleetScopeMode as DFSM
import qualified Domain.Types.InitiatedBy as DIB
import qualified "beckn-spec" Domain.Types.Invoice as BeckInvoice
import qualified Domain.Types.Merchant as DMerchant
import qualified "lib-dashboard" Domain.Types.Merchant as DDashMerchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Person as DP
import qualified "lib-dashboard" Domain.Types.Person as DDashPerson
import qualified "lib-dashboard" Domain.Types.PersonRoleAssignment as DPRA
import qualified "lib-dashboard" Domain.Types.Role as DDashRole
import qualified Domain.Types.TransporterConfig as DTC
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions as B
import Kernel.External.Encryption (decrypt, encrypt, getDbHash)
import Kernel.Sms.Config
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Fields
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.City as City
import Kernel.Types.Common
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Kernel.Utils.Validation
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import SMS.OtpCountryRestriction (validateSmsOtpCountryCode)
import qualified SharedLogic.Allocator.Jobs.AggregatedCommissionInvoiceCreation.AggregatedCommissionInvoiceCreation as AggCommSched
import qualified SharedLogic.Analytics as Analytics
import qualified SharedLogic.DriverFleetOperatorAssociation as SA
import qualified SharedLogic.DriverOnboarding as DomainRC
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Flow as SFlags
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Guard as SGuard
import qualified SharedLogic.DriverOnboarding.Status as SStatus
import qualified SharedLogic.FleetContact as FleetContact
import qualified SharedLogic.MessageBuilder as MessageBuilder
import qualified SharedLogic.MobileNumberValidation as MobileValidation
import qualified SharedLogic.PersonBankAccount as SPBA
import qualified SharedLogic.SocialLogin as SSL
import "lib-dashboard" Storage.Beam.SchemaInstances ()
import Storage.CachedQueries.Merchant as QMerchant
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.FleetOwnerDocumentVerificationConfig (FleetOwnerDocumentVerificationConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.AadhaarCard as QAadhaarCard
import qualified Storage.Queries.DriverGstin as QGST
import qualified Storage.Queries.DriverLicense as QDL
import qualified Storage.Queries.DriverPanCard as QPanCard
import Storage.Queries.DriverReferral as QDR
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDAExtra
import qualified Storage.Queries.FleetOperatorAssociation as QFOA
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified "lib-dashboard" Storage.Queries.Merchant as QDashMerchant
import qualified Storage.Queries.Person as QP
import qualified "lib-dashboard" Storage.Queries.Person as QDashPerson
import qualified Storage.Queries.PersonExtra as QPExtra
import qualified "lib-dashboard" Storage.Queries.PersonRoleAssignment as QDashAssignment
import qualified "lib-dashboard" Storage.Queries.Role as QDashRole
import qualified "lib-dashboard" Tools.Auth.Dashboard as DashAuth
import qualified Tools.Encryption
import Tools.Error
import Tools.SMS as Sms hiding (Success)
import Tools.Utils (emailBasedonEmailVerificationMandate)

postRegistrationV2LoginOtp ::
  ShortId DMerchant.Merchant ->
  City.City ->
  Maybe Text ->
  Bool ->
  Common.FleetOwnerLoginReqV2 ->
  Flow Common.FleetOwnerLoginResV2
postRegistrationV2LoginOtp merchantShortId opCity mbDashboardPersonId enabled req = do
  fleetOwnerLogin merchantShortId opCity Nothing (Just enabled) (Id <$> mbDashboardPersonId) req

postRegistrationV2VerifyOtp ::
  ShortId DMerchant.Merchant ->
  City.City ->
  Common.FleetOwnerVerifyReqV2 ->
  Flow Common.FleetOwnerVerifiedRes
postRegistrationV2VerifyOtp merchantShortId opCity req = do
  mbBoundPersonId <- fleetOwnerVerifyBoundPerson merchantShortId opCity req
  pure Common.FleetOwnerVerifiedRes {result = "Success", personId = mbBoundPersonId}

postRegistrationV2Register ::
  ShortId DMerchant.Merchant ->
  City.City ->
  Text ->
  Common.FleetOwnerRegisterReqV2 ->
  Flow Common.FleetOwnerRegisterResV2
postRegistrationV2Register merchantShortId opCity requestorId req =
  fleetOwnerRegister merchantShortId opCity (Just requestorId) req

fleetOwnerRegister ::
  ShortId DMerchant.Merchant ->
  City.City ->
  Maybe Text ->
  Common.FleetOwnerRegisterReqV2 ->
  Flow Common.FleetOwnerRegisterResV2
fleetOwnerRegister merchantShortId opCity mbRequestorId req = do
  runRequestValidation Common.validateRegisterReqV2 req
  merchant <- QMerchant.findByShortId merchantShortId >>= fromMaybeM (MerchantNotFound merchantShortId.getShortId)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  -- Validate requestor belongs to the same merchant and city
  whenJust mbRequestorId $ \requestorId -> do
    requestor <- B.runInReplica $ QP.findById (Id requestorId :: Id DP.Person) >>= fromMaybeM (PersonNotFound requestorId)
    unless (requestor.merchantId == merchant.id && requestor.merchantOperatingCityId == merchantOpCityId) $
      throwError (InvalidRequest "Requestor does not belong to this merchant and city")
  let mbPersonId = cast @Common.Person @DP.Person <$> req.personId
  fleetOwnerId <- (mbPersonId <|> (Id <$> mbRequestorId)) & fromMaybeM (InvalidRequest "personId required")

  person <- QP.findById fleetOwnerId >>= fromMaybeM (PersonDoesNotExist fleetOwnerId.getId)
  unless (DomainRC.isFleetRole person.role) $
    throwError (InvalidRequest "personId should be fleet owner")
  -- Validate fleet owner also belongs to the same merchant and city
  unless (person.merchantId == merchant.id && person.merchantOperatingCityId == merchantOpCityId) $
    throwError (InvalidRequest "Fleet owner does not belong to this merchant and city")
  fleetOwnerInfo <- QFOI.findByPrimaryKey fleetOwnerId >>= fromMaybeM (PersonDoesNotExist fleetOwnerId.getId)
  -- TODO: Refactor later --
  case fleetOwnerInfo.panImageId of
    Nothing -> throwError $ InvalidRequest "PAN not uploaded"
    Just imageId -> do
      panCard <- QPanCard.findByImageId (Id imageId) >>= fromMaybeM (InvalidRequest ("PAN not uploaded " <> imageId))
      unless (panCard.verificationStatus == Documents.VALID) $ throwError $ InvalidRequest "PAN not validated"
  when (req.fleetType == Just Common.BUSINESS_FLEET) $ do
    case fleetOwnerInfo.gstImageId of
      Nothing -> throwError $ InvalidRequest "GST not uploaded"
      Just imageId -> do
        gstIn <- QGST.findByImageId (Id imageId) >>= fromMaybeM (InvalidRequest ("GST not uploaded " <> imageId))
        unless (gstIn.verificationStatus == Documents.VALID) $ throwError $ InvalidRequest "GST not validated"
  case fleetOwnerInfo.aadhaarFrontImageId of
    Nothing -> throwError $ InvalidRequest "Aadhaar front image not uploaded"
    Just imageId -> do
      aadhaarCard <- QAadhaarCard.findByFrontImageId (Just $ Id imageId) >>= fromMaybeM (InvalidRequest ("Aadhaar front image not uploaded " <> imageId))
      unless (aadhaarCard.verificationStatus == Documents.VALID) $ throwError $ InvalidRequest "Aadhaar front image not validated"
  case fleetOwnerInfo.aadhaarBackImageId of
    Nothing -> throwError $ InvalidRequest "Aadhaar back image not uploaded"
    Just imageId -> do
      aadhaarCard <- QAadhaarCard.findByBackImageId (Just $ Id imageId) >>= fromMaybeM (InvalidRequest ("Aadhaar back image not uploaded " <> imageId))
      unless (aadhaarCard.verificationStatus == Documents.VALID) $ throwError $ InvalidRequest "Aadhaar back image not validated"

  mbRequestedOperatorId <- case mbRequestorId of
    Just requestorId -> do
      requestor <- B.runInReplica $ QP.findById (Id requestorId :: Id DP.Person) >>= fromMaybeM (PersonNotFound requestorId)
      when (DomainRC.isFleetRole requestor.role) $
        unless (requestor.id == fleetOwnerId) $ throwError AccessDenied
      if requestor.role == DP.OPERATOR then pure (Just requestor.id.getId) else pure Nothing
    Nothing -> pure Nothing

  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
  updEmail <- emailBasedonEmailVerificationMandate req.email person (fromMaybe False transporterConfig.mandateEmailVerification)

  let newRole = case req.fleetType of
        Just Common.BUSINESS_FLEET -> DP.FLEET_BUSINESS
        Just Common.NORMAL_FLEET -> DP.FLEET_OWNER
        Just Common.DRIVER_PAID_FLEET -> DP.FLEET_OWNER
        _ -> person.role
  let emailChanged = (SSL.normalizeEmail <$> updEmail) /= (SSL.normalizeEmail <$> person.email)
      updPerson =
        person
          { DP.firstName = req.firstName,
            DP.lastName = Just req.lastName,
            DP.email = updEmail,
            DP.emailVerified = if emailChanged then Just False else person.emailVerified,
            DP.emailSource = if emailChanged then Nothing else person.emailSource,
            DP.role = newRole
          }
  SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.Add (SGuard.TargetFleetOwner fleetOwnerId) $ do
    void $ QP.updateByPrimaryKey updPerson
    when emailChanged $ SSL.unlinkIdentitiesWithOtherEmail person.id updEmail
    void $ updateFleetOwnerInfo fleetOwnerInfo req
    -- FleetRegistration is treated as a mandatory doc — fire the funnel so recompute picks up the fresh
    -- registeredAt / role and re-derives verified/approved/enabled.
    unless (transporterConfig.unifiedOnboardingFlagsRecompute == Just True) $
      void $ SStatus.runRefreshOnboardingFlagsFleet (Just updPerson) (Just transporterConfig) fleetOwnerId

    mbReferredOperatorId <- getOperatorIdFromReferralCode req.operatorReferralCode
    whenJust (mbReferredOperatorId <|> mbRequestedOperatorId) $ linkOnboardedFleet transporterConfig person
    when (transporterConfig.generateReferralCodeForFleet == Just True) $ do
      fleetReferral <- QDR.findById person.id
      when (isNothing fleetReferral) $ void $ DR.generateReferralCode (Just DP.FLEET_OWNER) (fleetOwnerId, person.merchantId, person.merchantOperatingCityId)
  fork "Uploading Business License Image" $ do
    whenJust req.businessLicenseImage $ \businessLicenseImage -> do
      let req' = Image.ImageValidateRequest {imageType = DVC.BusinessLicense, image = businessLicenseImage, rcNumber = Nothing, validationStatus = Nothing, workflowTransactionId = Nothing, vehicleCategory = Nothing, sdkFailureReason = Nothing, fileExtension = Nothing}
      image <- Image.validateImage True Nothing Nothing (fleetOwnerId, person.merchantId, person.merchantOperatingCityId) req'
      businessLicenseNumber <- forM req.businessLicenseNumber Tools.Encryption.encryptWithFallback
      SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.Add (SGuard.TargetFleetOwner fleetOwnerId) $
        QFOI.updateBusinessLicenseImageAndNumber (Just image.imageId.getId) businessLicenseNumber fleetOwnerId
  enabled <-
    case req.setIsEnabled of -- Required for fleets where docs are not mandatory
      Just True -> pure True
      _ -> enableFleetIfPossible fleetOwnerId req.adminApprovalRequired (castFleetType <$> req.fleetType) person.merchantOperatingCityId (Just transporterConfig)
  return $ Common.FleetOwnerRegisterResV2 enabled

sendFleetOnboardingSms :: Id DP.Person -> Id DMOC.MerchantOperatingCity -> Flow ()
sendFleetOnboardingSms fleetOwnerId merchantOperatingCityId = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
  when (transporterConfig.sendSmsOnEnablement == Just True) $ do
    merchantOpCity <- CQMOC.findById merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOperatingCityId.getId)
    merchant <- QMerchant.findById merchantOpCity.merchantId >>= fromMaybeM (MerchantNotFound merchantOpCity.merchantId.getId)
    fork "sending sms - fleet onboarding" $ do
      fleetOwner <- B.runInReplica $ QP.findById fleetOwnerId >>= fromMaybeM (PersonNotFound fleetOwnerId.getId)
      smsCfg <- asks (.smsCfg)
      -- The fleet is told on its own contact, which a fleet made the new way has instead of an owner's phone.
      contact <- FleetContact.contactOf fleetOwner
      mobileNumber <- contact.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber")
      let countryCode = fromMaybe "+91" contact.mobileCountryCode
          phoneNumber = countryCode <> mobileNumber
          sender = smsCfg.sender
      (mbSender, message, templateId, messageType) <-
        MessageBuilder.buildOnboardingMessage merchantOperatingCityId fleetOwner.language $
          MessageBuilder.BuildOnboardingMessageReq {}
      Sms.sendSMS merchant.id merchantOperatingCityId (Sms.SendSMSReq message phoneNumber (fromMaybe sender mbSender) templateId messageType) >>= Sms.checkSmsResult

enableFleetIfPossible :: Id DP.Person -> Maybe Bool -> Maybe FOI.FleetType -> Id DMOC.MerchantOperatingCity -> Maybe DTC.TransporterConfig -> Flow Bool
enableFleetIfPossible fleetOwnerId adminApprovalRequired mbfleetType merchantOperatingCityId mbTransporterConfig = do
  transporterConfig <- case mbTransporterConfig of
    Just tc -> pure tc
    Nothing -> getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
  registrationPending <-
    if transporterConfig.requireFleetOwnerRegistrationForEnablement == Just True
      then do
        mbFleetOwnerInfo <- QFOI.findByPrimaryKey fleetOwnerId
        pure $ isNothing (mbFleetOwnerInfo >>= (.registeredAt))
      else pure False
  -- Under BOT flow, fleet enablement is owned by the BOT review (submit/review/request →
  -- recomputeFleetVerifiedAndEnabled), so don't enable here at registration/finalize.
  let enableBotFlow = transporterConfig.enableBotFlow == Just True || transporterConfig.unifiedOnboardingFlagsRecompute == Just True
  if registrationPending || adminApprovalRequired == Just True || enableBotFlow
    then pure False
    else do
      let role = case mbfleetType of
            Just FOI.NORMAL_FLEET -> DP.FLEET_OWNER
            Just FOI.BUSINESS_FLEET -> DP.FLEET_BUSINESS
            _ -> DP.FLEET_OWNER

      mandatoryConfigs <- filter (.isMandatory) <$> getConfig (FleetOwnerDocumentVerificationConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, documentType = Nothing, role = Just [role]}) Nothing

      let isAadhaarMandatory = any (\cfg -> cfg.documentType == DVC.AadhaarCard) mandatoryConfigs
      let isPanMandatory = any (\cfg -> cfg.documentType == DVC.PanCard) mandatoryConfigs
      let isGstMandatory = any (\cfg -> cfg.documentType == DVC.GSTCertificate) mandatoryConfigs

      aadhaarCard <-
        if isAadhaarMandatory
          then QAadhaarCard.findByPrimaryKey fleetOwnerId
          else pure Nothing

      panCard <-
        if isPanMandatory
          then QPanCard.findByDriverId fleetOwnerId
          else pure Nothing

      gstIn <-
        if isGstMandatory
          then QGST.findByDriverId fleetOwnerId
          else pure Nothing

      let isValid mDoc isMandatory = case mDoc of
            Just doc -> doc.verificationStatus == Documents.VALID
            Nothing -> not isMandatory

          panValid = isValid panCard isPanMandatory
          aadhaarValid = isValid aadhaarCard isAadhaarMandatory
          gstValid = isValid gstIn isGstMandatory

      case mbfleetType of
        Just FOI.NORMAL_FLEET
          | panValid && aadhaarValid -> do
            mbFleetOwnerInfo <- QFOI.findByPrimaryKey fleetOwnerId
            let wasDisabled = maybe True (\foi -> maybe (not foi.enabled) (const True) foi.disabledReasonFlag) mbFleetOwnerInfo
            mbEnabled <- enableFleetOwnerOnDocsValid fleetOwnerId
            case mbEnabled of
              Just True -> do
                when wasDisabled $ sendFleetOnboardingSms fleetOwnerId merchantOperatingCityId
                pure True
              _ -> pure False
          | otherwise -> pure False
        Just FOI.DRIVER_PAID_FLEET
          | panValid && aadhaarValid -> do
            mbFleetOwnerInfo <- QFOI.findByPrimaryKey fleetOwnerId
            let wasDisabled = maybe True (\foi -> maybe (not foi.enabled) (const True) foi.disabledReasonFlag) mbFleetOwnerInfo
            mbEnabled <- enableFleetOwnerOnDocsValid fleetOwnerId
            case mbEnabled of
              Just True -> do
                when wasDisabled $ sendFleetOnboardingSms fleetOwnerId merchantOperatingCityId
                pure True
              _ -> pure False
          | otherwise -> pure False
        Just FOI.BUSINESS_FLEET
          | panValid && aadhaarValid && gstValid -> do
            mbFleetOwnerInfo <- QFOI.findByPrimaryKey fleetOwnerId
            let wasDisabled = maybe True (\foi -> maybe (not foi.enabled) (const True) foi.disabledReasonFlag) mbFleetOwnerInfo
            mbEnabled <- enableFleetOwnerOnDocsValid fleetOwnerId
            case mbEnabled of
              Just True -> do
                when wasDisabled $ sendFleetOnboardingSms fleetOwnerId merchantOperatingCityId
                pure True
              _ -> pure False
          | otherwise -> pure False
        _ -> pure False

enableFleetOwnerOnDocsValid :: Id DP.Person -> Flow (Maybe Bool)
enableFleetOwnerOnDocsValid fleetOwnerId = do
  fleetPersonForEnable <- QP.findById fleetOwnerId >>= fromMaybeM (PersonDoesNotExist fleetOwnerId.getId)
  tcForEnable <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = fleetPersonForEnable.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound fleetPersonForEnable.merchantOperatingCityId.getId)
  if tcForEnable.unifiedOnboardingFlagsRecompute == Just True
    then void $ SStatus.runRefreshOnboardingFlagsFleet Nothing (Just tcForEnable) fleetOwnerId
    else SFlags.markEnableDisableReasonFlags False fleetPersonForEnable SFlags.AdminEnable
  fmap (.enabled) <$> QFOI.findByPrimaryKey fleetOwnerId

castFleetType :: Common.FleetType -> FOI.FleetType
castFleetType = \case
  Common.RENTAL_FLEET -> FOI.RENTAL_FLEET
  Common.NORMAL_FLEET -> FOI.NORMAL_FLEET
  Common.BUSINESS_FLEET -> FOI.BUSINESS_FLEET
  Common.NORMAL_PRIVATE_VEHICLE_FLEET -> FOI.NORMAL_PRIVATE_VEHICLE_FLEET
  Common.DRIVER_PAID_FLEET -> FOI.DRIVER_PAID_FLEET

castRoleToFleetType :: DP.Role -> Maybe FOI.FleetType
castRoleToFleetType = \case
  DP.FLEET_OWNER -> Just FOI.NORMAL_FLEET
  DP.FLEET_BUSINESS -> Just FOI.BUSINESS_FLEET
  _ -> Nothing

castFleetTypeToRole :: FOI.FleetType -> DP.Role
castFleetTypeToRole = \case
  FOI.NORMAL_FLEET -> DP.FLEET_OWNER
  FOI.BUSINESS_FLEET -> DP.FLEET_BUSINESS
  FOI.RENTAL_FLEET -> DP.FLEET_OWNER
  FOI.NORMAL_PRIVATE_VEHICLE_FLEET -> DP.FLEET_OWNER
  FOI.DRIVER_PAID_FLEET -> DP.FLEET_OWNER

-- | Link a newly onboarded fleet to the operator who brought it on, unless the fleet has had an operator before.
linkOnboardedFleet :: DTC.TransporterConfig -> DP.Person -> Text -> Flow ()
linkOnboardedFleet transporterConfig fleet operatorId = do
  fleetAssocs <- QFOA.findAllFleetAssociations fleet.id.getId
  when (null fleetAssocs) $ do
    fleetOperatorAssocData <- SA.makeFleetOperatorAssociation fleet.merchantId fleet.merchantOperatingCityId fleet.id.getId operatorId DomainRC.defaultAssociationEnd
    QFOA.create fleetOperatorAssocData
    when transporterConfig.analyticsConfig.allowCacheDriverFlowStatus $
      DriverMode.incrementOperatorStatusKeyForFleetOwner operatorId fleet.id.getId
    DOR.incrementOnboardedCount DOR.FleetReferral (Id operatorId) transporterConfig

castFleetTypeToDomain :: FOI.FleetType -> Common.FleetType
castFleetTypeToDomain = \case
  FOI.RENTAL_FLEET -> Common.RENTAL_FLEET
  FOI.NORMAL_FLEET -> Common.NORMAL_FLEET
  FOI.BUSINESS_FLEET -> Common.BUSINESS_FLEET
  FOI.NORMAL_PRIVATE_VEHICLE_FLEET -> Common.NORMAL_PRIVATE_VEHICLE_FLEET
  FOI.DRIVER_PAID_FLEET -> Common.DRIVER_PAID_FLEET

getOperatorIdFromReferralCode :: Maybe Text -> Flow (Maybe Text)
getOperatorIdFromReferralCode Nothing = return Nothing
getOperatorIdFromReferralCode (Just refCode) = do
  let referralReq = FleetReferralReq {value = refCode}
  result <- isValidReferralForRole referralReq DP.OPERATOR
  case result of
    SuccessCode val -> return $ Just val

createFleetOwnerDetails :: Registration.AuthReq -> Id DMerchant.Merchant -> Id DMOC.MerchantOperatingCity -> Bool -> Text -> Maybe Bool -> Maybe (Id DP.Person) -> Maybe FOI.FleetType -> Flow DP.Person
createFleetOwnerDetails authReq merchantId merchantOpCityId isDashboard deploymentVersion enabled mbDashboardPersonId mbFleetType = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  cloudType <- asks (.cloudType)
  let fleetRole = castFleetTypeToRole $ fromMaybe FOI.NORMAL_FLEET mbFleetType
  person' <- Registration.makePerson authReq transporterConfig Nothing Nothing Nothing Nothing Nothing (Just deploymentVersion) cloudType merchantId merchantOpCityId isDashboard (Just fleetRole)
  isDashboardPersonIdTaken <- maybe (pure False) (fmap isJust . QP.findById) mbDashboardPersonId
  let person = case mbDashboardPersonId of
        Just dashboardPersonId | not isDashboardPersonIdTaken -> person' {DP.id = dashboardPersonId}
        _ -> person'
  merchantOperatingCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityDoesNotExist merchantOpCityId.getId)
  SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.Add (SGuard.TargetFleetOwner person.id) $ do
    void $ QP.create person
    QDriverStats.createInitialDriverStats merchantOperatingCity.currency merchantOperatingCity.distanceUnit person.id
    -- initialize fleet analytics counters to zero (best-effort, don't block fleet owner creation)
    when transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics $
      fork "initializing fleet analytics keys" $
        Analytics.updateFleetOwnerAnalyticsKeys person.id.getId (Just 0) (Just 0) (Just 0)
    createFleetOwnerInfo person.id merchantId enabled merchantOpCityId ((.rate) <$> transporterConfig.taxConfig.defaultTdsRate) mbFleetType
  pure person

createFleetOwnerInfo :: Id DP.Person -> Id DMerchant.Merchant -> Maybe Bool -> Id DMOC.MerchantOperatingCity -> Maybe Double -> Maybe FOI.FleetType -> Flow ()
createFleetOwnerInfo personId merchantId enabled merchantOperatingCityId mbTdsRate mbFleetType = do
  now <- getCurrentTime
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
  let useUnifiedOnboardingFlagsRecompute = maybe False (\transporterConfig -> transporterConfig.unifiedOnboardingFlagsRecompute == Just True) mbTransporterConfig
      fleetOwnerInfo =
        FOI.FleetOwnerInformation
          { fleetOwnerPersonId = personId,
            isNew = Nothing,
            merchantId = merchantId,
            fleetType = fromMaybe NORMAL_FLEET mbFleetType, -- overwrite in register
            fleetName = Nothing,
            enabled = not useUnifiedOnboardingFlagsRecompute && fromMaybe True enabled,
            blocked = False,
            verified = False,
            gstNumber = Nothing,
            vatNumber = Nothing,
            gstImageId = Nothing,
            businessLicenseImageId = Nothing,
            businessLicenseNumber = Nothing,
            referredByOperatorId = Nothing,
            aadhaarBackImageId = Nothing,
            aadhaarFrontImageId = Nothing,
            aadhaarNumber = Nothing,
            panImageId = Nothing,
            panNumber = Nothing,
            tdsRate = mbTdsRate,
            stripeIdNumber = Nothing,
            autoPayStatus = Nothing,
            blockReasonFlag = Nothing,
            dailyCancellationRateBlockingCooldown = Nothing,
            isBlockedForReferralPayout = Nothing,
            paymentPending = Nothing,
            payoutRegAmountRefunded = Nothing,
            payoutVpa = Nothing,
            payoutVpaBankAccount = Nothing,
            payoutVpaStatus = Nothing,
            createdAt = now,
            updatedAt = now,
            enableCashRide = Just True,
            registeredAt = Nothing,
            isEligibleForSubscription = True,
            ticketPlaceId = Nothing,
            fleetDob = Nothing,
            stripeAddress = Nothing,
            merchantOperatingCityId = Just merchantOperatingCityId,
            isBlockedForScheduledPayout = Nothing,
            subscribed = Nothing,
            tollRouteBlockedTill = Nothing,
            weeklyCancellationRateBlockingCooldown = Nothing,
            payoutRegistrationOrderId = Nothing,
            docsVerificationStatusUpdatedAt = Just now,
            address = Nothing,
            addressState = Nothing,
            addressDocumentType = Nothing,
            approved = Nothing,
            disabledReasonFlag = Nothing,
            enabledReasonFlag = Nothing,
            initiatedBy = Nothing,
            latestScheduledCommissionAggregationPeriodEnd = Nothing,
            -- No contact of its own yet: until one is set the fleet is reached on the owner's phone and email.
            contactMobileCountryCode = Nothing,
            contactMobileNumber = Nothing,
            contactEmail = Nothing
          }
  QFOI.create fleetOwnerInfo
  -- Bootstrap the AggregatedCommission scheduler chain for this fleet owner.
  fork ("BootstrapAggCommChain:" <> personId.getId) $
    AggCommSched.bootstrapAggregatedCommissionChain merchantId merchantOperatingCityId personId.getId BeckInvoice.FLEET_OWNER

fleetOwnerLogin ::
  ShortId DMerchant.Merchant ->
  City.City ->
  Maybe Text ->
  Maybe Bool ->
  Maybe (Id DP.Person) ->
  Common.FleetOwnerLoginReqV2 ->
  Flow Common.FleetOwnerLoginResV2
fleetOwnerLogin merchantShortId opCity _mbRequestorId enabled mbDashboardPersonId req = do
  merchant <- QMerchant.findByShortId merchantShortId >>= fromMaybeM (MerchantNotFound merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let mobileNumber = req.mobileNumber
      countryCode = req.mobileCountryCode
  sendOtpRateLimitOptions <- asks (.sendOtpRateLimitOptions)
  checkSlidingWindowLimitWithOptions (makeMobileNumberHitsCountKey mobileNumber) sendOtpRateLimitOptions
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  MobileValidation.validateMobileNumber transporterConfig mobileNumber countryCode merchantOpCity.country

  smsCfg <- asks (.smsCfg)
  let merchantOpCityId = merchantOpCity.id
  mobileNumberHash <- getDbHash mobileNumber
  mbPerson <- QP.findByMobileNumberAndMerchantAndRoles req.mobileCountryCode mobileNumberHash merchant.id [DP.FLEET_OWNER, DP.FLEET_BUSINESS, DP.OPERATOR]
  when (isNothing (mbPerson >>= (.useFakeOtp))) $
    validateSmsOtpCountryCode transporterConfig.smsOtpAllowedCountryCodes countryCode
  fleetOwnerPerson <- case mbPerson of
    Just existingPerson -> pure existingPerson
    Nothing -> do
      -- Operator won't reach here as it has separate sign up flow --
      let personAuth = buildFleetOwnerAuthReq merchant.id opCity req
      deploymentVersion <- asks (.version)
      createFleetOwnerDetails personAuth merchant.id merchantOpCityId True deploymentVersion.getDeploymentVersion enabled mbDashboardPersonId (castFleetType <$> req.fleetType)
  let personId = fleetOwnerPerson.id
  let useFakeOtpM = (show <$> useFakeSms smsCfg) <|> fleetOwnerPerson.useFakeOtp
  otp <- maybe generateOTPCode return useFakeOtpM
  whenNothing_ useFakeOtpM $ do
    let otpHash = smsCfg.credConfig.otpHash
    let otpCode = otp
        phoneNumber = countryCode <> mobileNumber
    withLogTag ("mobileNumber" <> req.mobileNumber) $
      do
        (mbSender, message, templateId, messageType) <-
          MessageBuilder.buildSendOTPMessage merchantOpCityId fleetOwnerPerson.language $
            MessageBuilder.BuildSendOTPMessageReq
              { otp = otpCode,
                hash = otpHash
              }
        let sender = fromMaybe smsCfg.sender mbSender
        Sms.sendSMS merchant.id merchantOpCityId (Sms.SendSMSReq message phoneNumber sender templateId messageType)
          >>= Sms.checkSmsResult
  -- The OTP is only good for the person it was sent to.
  DRegistration.storeFleetOwnerOtp fleetOwnerOtpKeysV2 countryCode mobileNumber personId.getId otp
  pure $ Common.FleetOwnerLoginResV2 {personId = cast @DP.Person @Common.Person personId}

buildFleetOwnerAuthReq ::
  Id DMerchant.Merchant ->
  City.City ->
  Common.FleetOwnerLoginReqV2 ->
  Registration.AuthReq
buildFleetOwnerAuthReq merchantId' opCity Common.FleetOwnerLoginReqV2 {..} =
  Registration.AuthReq
    { name = Just "Fleet Owner", -- to be updated in register
      mobileNumber = Just mobileNumber,
      mobileCountryCode = Just mobileCountryCode,
      merchantId = merchantId'.getId,
      merchantOperatingCity = Just opCity,
      identifierType = Just DP.MOBILENUMBER,
      email = Nothing,
      registrationLat = Nothing,
      registrationLon = Nothing,
      otpChannel = Nothing,
      password = Nothing,
      employeeId = Nothing,
      isOperatorReq = Nothing
    }

updateFleetOwnerInfo ::
  FOI.FleetOwnerInformation ->
  Common.FleetOwnerRegisterReqV2 ->
  Flow ()
updateFleetOwnerInfo fleetOwnerInfo Common.FleetOwnerRegisterReqV2 {..} = do
  now <- getCurrentTime
  let newFleetType = fromMaybe fleetOwnerInfo.fleetType (castFleetType <$> fleetType)
      updFleetOwnerInfo =
        fleetOwnerInfo
          { FOI.fleetType = newFleetType,
            FOI.registeredAt = Just now,
            FOI.fleetName = fleetName,
            FOI.address = address <|> fleetOwnerInfo.address,
            FOI.addressState = addressState <|> fleetOwnerInfo.addressState,
            FOI.addressDocumentType = (AddrCast.castFromCommon <$> addressDocumentType) <|> fleetOwnerInfo.addressDocumentType
          }
  void $ QFOI.updateFleetOwnerOnboarding updFleetOwnerInfo -- this update will backfill encrypted docs numbers
  -- Keep person.role in sync with fleet_type so role-based config lookups don't drift.
  when (newFleetType /= fleetOwnerInfo.fleetType) $ do
    QP.updatePersonRole fleetOwnerInfo.fleetOwnerPersonId (castFleetTypeToRole newFleetType)
    fork "resyncFleetDriversToLTS" $ QFDAExtra.resyncFleetDriversToLTS fleetOwnerInfo.fleetOwnerPersonId

mkFleetOwnerVerifyReq ::
  ShortId DMerchant.Merchant ->
  City.City ->
  Common.FleetOwnerVerifyReqV2 ->
  DRegistration.FleetOwnerLoginReq
mkFleetOwnerVerifyReq merchantShortId opCity Common.FleetOwnerVerifyReqV2 {..} =
  DRegistration.FleetOwnerLoginReq
    { merchantId = merchantShortId.getShortId,
      city = opCity,
      ..
    }

-- | The V2 verify, which also says which person the OTP was issued to.
fleetOwnerVerifyBoundPerson ::
  ShortId DMerchant.Merchant ->
  City.City ->
  Common.FleetOwnerVerifyReqV2 ->
  Flow (Maybe Text)
fleetOwnerVerifyBoundPerson merchantShortId opCity req =
  DRegistration.fleetOwnerVerifyBound fleetOwnerOtpKeysV2 $ mkFleetOwnerVerifyReq merchantShortId opCity req

fleetOwnerOtpKeysV2 :: DRegistration.FleetOwnerOtpKeys
fleetOwnerOtpKeysV2 =
  DRegistration.FleetOwnerOtpKeys
    { DRegistration.mkMobileNumberOtpKey = makeMobileNumberOtpKey,
      DRegistration.mkLegacyMobileNumberOtpKey = makeLegacyMobileNumberOtpKey
    }

makeMobileNumberOtpKey :: Text -> Text -> Text
makeMobileNumberOtpKey countryCode mobileNumber = "MobileNumberOtp:V2:mobileNumber-" <> DRegistration.normalizeCountryCode countryCode <> "-" <> mobileNumber

makeLegacyMobileNumberOtpKey :: Text -> Text
makeLegacyMobileNumberOtpKey mobileNumber = "MobileNumberOtp:V2:mobileNumber-" <> mobileNumber

makeMobileNumberHitsCountKey :: Text -> Text
makeMobileNumberHitsCountKey mobileNumber = "MobileNumberOtp:V2:mobileNumberHits-" <> mobileNumber <> ":hitsCount"

postRegistrationV2RegisterBankAccountLink ::
  ShortId DMerchant.Merchant ->
  City.City ->
  Maybe Text ->
  Maybe DMPM.PaymentMode ->
  Maybe DIB.InitiatedBy ->
  Maybe Text ->
  Text ->
  Flow Common.FleetBankAccountLinkResp
-- NOTE: `fleetOwnerId` in this API can also be used as a driverId when the requestor is an Admin.
postRegistrationV2RegisterBankAccountLink _merchantShortId _opCity mbFleetOwnerId _paymentMode mbInitiatedBy mbReturnUrlHost requestorId = do
  let personId = fromMaybe requestorId mbFleetOwnerId
  person <-
    FleetAccess.checkRequestorAccessToBankAccountPerson (Just requestorId) personId
      >>= fromMaybeM (PersonDoesNotExist personId)
  let fetchPersonStripeInfo
        | person.role == DP.DRIVER = do
          mbDriverLicense <- runInReplica (QDL.findByDriverId person.id)
          pure
            SPBA.PersonStripeInfo
              { personDob = mbDriverLicense >>= (.driverDob),
                address = Nothing,
                idNumber = Nothing,
                companyName = Nothing,
                fleetType = Nothing,
                vatNumber = Nothing,
                businessRegistrationNumber = Nothing
              }
        | otherwise = do
          fleetOwnerInfo <- runInReplica (QFOI.findByPrimaryKey person.id) >>= fromMaybeM (InvalidRequest "Fleet owner information does not exist")
          stripeAddress <- fleetOwnerInfo.stripeAddress & fromMaybeM (InvalidRequest "Stripe address is required for opening a bank account")
          businessRegistrationNumber <- mapM Tools.Encryption.encryptedHashedValueFromFallback fleetOwnerInfo.businessLicenseNumber
          pure
            SPBA.PersonStripeInfo
              { personDob = fleetOwnerInfo.fleetDob,
                address = Just stripeAddress,
                idNumber = fleetOwnerInfo.stripeIdNumber,
                companyName = fleetOwnerInfo.fleetName,
                fleetType = Just fleetOwnerInfo.fleetType,
                vatNumber = fleetOwnerInfo.vatNumber,
                businessRegistrationNumber
              }
  let fleetRegisterBankAccountLinkHandle = SPBA.PersonRegisterBankAccountLinkHandle {fetchPersonStripeInfo}
  castFleetBankAccountLinkResp <$> SPBA.getPersonRegisterBankAccountLink fleetRegisterBankAccountLinkHandle (Just $ fromMaybe DIB.FleetDashboard mbInitiatedBy) mbReturnUrlHost person

castFleetBankAccountLinkResp :: Onboarding.BankAccountLinkResp -> Common.FleetBankAccountLinkResp
castFleetBankAccountLinkResp Onboarding.BankAccountLinkResp {..} = Common.FleetBankAccountLinkResp {..}

getRegistrationV2RegisterBankAccountStatus ::
  ShortId DMerchant.Merchant ->
  City.City ->
  Maybe Text ->
  Maybe Bool ->
  Text ->
  Flow Common.FleetBankAccountResp
-- NOTE: `fleetOwnerId` in this API can also be used as a driverId when the requestor is an Admin.
getRegistrationV2RegisterBankAccountStatus merchantShortId opCity mbFleetOwnerId mbForceRefresh requestorId = do
  let personId = fromMaybe requestorId mbFleetOwnerId
  mbPerson <- FleetAccess.checkRequestorAccessToBankAccountPerson (Just requestorId) personId
  merchantOpCityId <- case mbPerson of
    Just person -> pure person.merchantOperatingCityId
    Nothing -> do
      merchant <- QMerchant.findByShortId merchantShortId >>= fromMaybeM (MerchantNotFound merchantShortId.getShortId)
      CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  castFleetBankAccountResp <$> SPBA.getPersonRegisterBankAccountStatus mbForceRefresh (maybe (Id personId) (.id) mbPerson) merchantOpCityId

castFleetBankAccountResp :: Onboarding.BankAccountResp -> Common.FleetBankAccountResp
castFleetBankAccountResp Onboarding.BankAccountResp {..} = Common.FleetBankAccountResp {..}

checkRequestorAccessToFleet :: Maybe Text -> Text -> Flow DP.Person
checkRequestorAccessToFleet mbFleetOwnerId requestorId = do
  requestor <- runInReplica $ QP.findById (Id @DP.Person requestorId) >>= fromMaybeM (PersonNotFound requestorId)
  case requestor.role of
    DP.ADMIN -> do
      fleetOwnerId <- mbFleetOwnerId & fromMaybeM (InvalidRequest "Fleet owner required")
      runInReplica $ QP.findById (Id @DP.Person fleetOwnerId) >>= fromMaybeM (PersonNotFound fleetOwnerId)
    role | DomainRC.isFleetRole role -> do
      whenJust mbFleetOwnerId $ \fleetOwnerId -> do
        unless (fleetOwnerId == requestorId) $ throwError AccessDenied
      pure requestor
    _ -> throwError AccessDenied

putRegistrationV2ProfileLanguage ::
  ShortId DMerchant.Merchant ->
  City.City ->
  Text ->
  Common.FleetOwnerUpdateLanguageReq ->
  Flow APISuccess
putRegistrationV2ProfileLanguage _merchantShortId _opCity requestorId req = do
  QPExtra.updateLanguage (Id requestorId) req.language
  pure Success

getRegistrationV2ProfileLanguage ::
  ShortId DMerchant.Merchant ->
  City.City ->
  Text ->
  Flow Common.FleetOwnerLanguageRes
getRegistrationV2ProfileLanguage _merchantShortId _opCity requestorId = do
  mbPerson <- QP.findById (Id requestorId)
  pure $ Common.FleetOwnerLanguageRes {language = mbPerson >>= (.language)}

-- | The proxied route: provider-dashboard has authenticated the requestor and passes their id.
postRegistrationV2CreateFleet :: ShortId DMerchant.Merchant -> City.City -> Text -> Common.FleetCreateReqV2 -> Flow Common.FleetCreateResV2
postRegistrationV2CreateFleet merchantShortId opCity requestorId req = do
  (creator, dashboardMerchant) <- runInDashboardDb $ do
    creator <- QDashPerson.findById (Id requestorId) >>= fromMaybeM (InvalidRequest "Unknown requestor")
    dashboardMerchant <- QDashMerchant.findByShortId (ShortId merchantShortId.getShortId) >>= fromMaybeM (InvalidRequest "Unknown merchant")
    pure (creator, dashboardMerchant)
  createFleetAsPerson merchantShortId opCity creator dashboardMerchant req

-- | Create a fleet for a signed-in person. The fleet is a scope, not a login: it gets a driver-app
-- record with no phone of its own, and the person who creates it is made its admin by an assignment on
-- that fleet. Everyone else who works on it is invited later; an admin or operator onboarding a fleet for
-- someone invites them and hands it over. The fleet's contact is the one on the
-- form, and any part left blank is the creator's, so a fleet always has one.
--
-- Both the direct-dashboard route and the proxied one end here.
createFleetAsPerson ::
  ShortId DMerchant.Merchant ->
  City.City ->
  DDashPerson.Person ->
  DDashMerchant.Merchant ->
  Common.FleetCreateReqV2 ->
  Flow Common.FleetCreateResV2
createFleetAsPerson merchantShortId opCity creator dashboardMerchant req = do
  when (null (words req.fleetName)) $ throwError (InvalidRequest "A fleet needs a name")
  sentMobileNumber <- validContactNumber req.contactMobileNumber
  -- A fleet without a login of its own is a fleet scope feature, and only in ENFORCE do its assignments give anyone
  -- access to it: in OFF or SHADOW the fleet would exist with nobody able to run it. So it is created only in ENFORCE,
  -- which also keeps a merchant as it was before fleet scope until it is enforced, with no NO_LOGIN person in it.
  -- Enforce a merchant only after every server runs a version that can read such a person.
  unless (dashboardMerchant.fleetScopeMode == DFSM.ENFORCE) $
    throwError (InvalidRequest "Enforce fleet scope for this merchant to create a fleet this way")
  merchant <- QMerchant.findByShortId merchantShortId >>= fromMaybeM (MerchantNotFound merchantShortId.getShortId)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  -- The reads that can refuse the request (the role, the operator's transporter config, the creator's contact) come
  -- before the fleet is written, so a request they refuse leaves nothing behind.
  let fleetType = castFleetType <$> req.fleetType
      fleetRoleType = case fleetType of
        Just RENTAL_FLEET -> DDashRole.RENTAL_FLEET_OWNER
        _ -> DDashRole.FLEET_OWNER
      byOperator = creator.dashboardAccessType == Just DDashRole.DASHBOARD_OPERATOR
  fleetRole <- runInDashboardDb $ QDashRole.findByDashboardAccessType fleetRoleType >>= fromMaybeM (InvalidRequest "No role for this kind of fleet")
  when (fleetRole.isDisabled == Just True) $ throwError (InvalidRequest "The role for this kind of fleet is disabled")
  mbTransporterConfig <-
    if byOperator
      then Just <$> (getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId))
      else pure Nothing
  decCreator <- decrypt creator
  -- A number sent without its country code takes the creator's, as the fleet's contact falls back to the owner's
  -- ('SharedLogic.FleetContact'); the merchant's is the last resort. No number sent: the creator's number and code.
  contactMobileCountryCode <- case sentMobileNumber of
    Just _ -> Just <$> contactCountryCodeOrMerchants merchant (nonBlank req.contactMobileCountryCode <|> nonBlank (Just decCreator.mobileCountryCode))
    Nothing -> pure (Just decCreator.mobileCountryCode)
  deploymentVersion <- asks (.version)
  let enabled = not $ fromMaybe False dashboardMerchant.requireAdminApprovalForFleetOnboarding
      -- A placeholder person with no phone and no e-mail (NO_LOGIN): the fleet cannot be logged into, and nothing
      -- looks it up by phone. The row exists only because the existing code treats a fleet as a person: tables
      -- reference it by foreign key (payment_order, driver_fee, vehicle_registration_certificate, ...), and role
      -- checks and name, phone and e-mail reads go through it. Its contact lives on fleet_owner_information.
      -- Version 2 of the fleet scope plan (fleets without a person row) removes it.
      authReq =
        Registration.AuthReq
          { mobileNumber = Nothing,
            mobileCountryCode = Nothing,
            merchantId = merchant.id.getId,
            merchantOperatingCity = Just opCity,
            email = Nothing,
            employeeId = Nothing,
            password = Nothing,
            name = Just req.fleetName,
            identifierType = Just DP.NO_LOGIN,
            registrationLat = Nothing,
            registrationLon = Nothing,
            otpChannel = Nothing,
            isOperatorReq = Nothing
          }
  fleet <- createFleetOwnerDetails authReq merchant.id merchantOpCityId True deploymentVersion.getDeploymentVersion (Just enabled) Nothing fleetType
  -- The creator is the fleet's first admin, written straight after the fleet so that they can always reach it,
  -- and finish anything below that fails.
  assignmentId <- generateGUID
  now <- getCurrentTime
  runInDashboardDb $
    QDashAssignment.create
      DPRA.PersonRoleAssignment
        { id = assignmentId,
          personId = creator.id,
          roleId = fleetRole.id,
          scopeType = DPRA.FLEET,
          scopeId = fleet.id.getId,
          merchantId = dashboardMerchant.id,
          status = DPRA.ACTIVE,
          grantedBy = Just creator.id,
          manuallyGranted = False,
          handoverFrom = Nothing,
          createdAt = now,
          updatedAt = now
        }
  let contactMobileNumber = sentMobileNumber <|> Just decCreator.mobileNumber
      contactEmail = req.contactEmail <|> decCreator.email
  encMobileNumber <- mapM encrypt contactMobileNumber
  encEmail <- mapM encrypt contactEmail
  QFOI.updateFleetNameAndContact (Just req.fleetName) contactMobileCountryCode encMobileNumber encEmail fleet.id
  -- An operator reaches a fleet through the operator link, never through a role on it. So a fleet an operator
  -- onboards is linked to them, as one they register is. The role assigned above is what lets them invite its owner.
  whenJust mbTransporterConfig $ \transporterConfig ->
    SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.Add (SGuard.TargetFleetOwner fleet.id) $
      linkOnboardedFleet transporterConfig fleet creator.id.getId
  pure Common.FleetCreateResV2 {fleetId = fleet.id.getId}

-- | Accept an offer to work on a fleet. When the offer is a handover and the person asks for it, the
-- fleet's contact becomes theirs, so payments, payouts and alerts follow the new admin and not the one
-- who left. The assignment itself lives in the dashboard database and is changed there.
acceptFleetAssignmentAsPerson ::
  RegToken ->
  DDashPerson.Person ->
  Common.AcceptFleetAssignmentReqV2 ->
  Flow APISuccess
acceptFleetAssignmentAsPerson sessionToken accepter req = do
  let assignmentId = Id req.assignmentId
  -- The contact is decrypted and encrypted before the offer is accepted, so that once it is accepted only the write
  -- below is left to fail. An offer accepted with its contact not moved can be fixed from the fleet's contact card.
  mbContact <-
    if req.useMyContact == Just True
      then do
        decAccepter <- decrypt accepter
        encMobileNumber <- encrypt decAccepter.mobileNumber
        encEmail <- mapM encrypt decAccepter.email
        pure $ Just (decAccepter.mobileCountryCode, encMobileNumber, encEmail)
      else pure Nothing
  void . runInDashboardDb $ DFleetAssignment.acceptFleetAssignment (DashAuth.TokenInfo accepter.id sessionToken) assignmentId
  -- Whether this was a handover is read from the offer as it was accepted (under the fleet's lock), not from a read
  -- taken before: a re-offer made in between changes it.
  accepted <- runInDashboardDb $ QDashAssignment.findById assignmentId >>= fromMaybeM (InvalidRequest "No such offer")
  whenJust mbContact $ \(countryCode, encMobileNumber, encEmail) ->
    when (isJust accepted.handoverFrom && accepted.status == DPRA.ACTIVE && accepted.personId == accepter.id) $
      QFOI.updateContact (Just countryCode) (Just encMobileNumber) encEmail (Id accepted.scopeId)
  pure Success

-- | The contact a fleet is reached on: its own when one is set, else the owner's phone and e-mail.
getFleetContact :: Text -> Flow Common.FleetContactRes
getFleetContact fleetOwnerId = do
  fleet <- QFOI.findByPrimaryKey (Id fleetOwnerId) >>= fromMaybeM (InvalidRequest "No such fleet")
  person <- QP.findById fleet.fleetOwnerPersonId >>= fromMaybeM (PersonDoesNotExist fleetOwnerId)
  contact <- FleetContact.contactOf person
  pure
    Common.FleetContactRes
      { contactMobileCountryCode = contact.mobileCountryCode,
        contactMobileNumber = contact.mobileNumber,
        contactEmail = contact.email,
        contactSetOnFleet = isJust fleet.contactMobileNumber || isJust fleet.contactEmail,
        fleetName = fleet.fleetName
      }

-- | Set the fleet's own contact, which payments, payouts and alerts read. What the request leaves out is cleared,
-- and a fleet with no contact of its own falls back to the owner's.
updateFleetContact :: Text -> Common.UpdateFleetContactReq -> Flow APISuccess
updateFleetContact fleetOwnerId req = do
  fleet <- QFOI.findByPrimaryKey (Id fleetOwnerId) >>= fromMaybeM (InvalidRequest "No such fleet")
  sentMobileNumber <- validContactNumber req.contactMobileNumber
  -- A fleet is reached on a phone: the one given, or else its owner's own. A fleet made the new way has an owner with
  -- none, so for it a request without a phone would leave nobody to call.
  owner <- QP.findById fleet.fleetOwnerPersonId >>= fromMaybeM (PersonDoesNotExist fleetOwnerId)
  when (isNothing sentMobileNumber && isNothing owner.mobileNumber) $
    throwError $ InvalidRequest "A fleet needs a phone number to be reached on"
  merchant <- QMerchant.findById owner.merchantId >>= fromMaybeM (MerchantNotFound owner.merchantId.getId)
  -- The country code is the one sent, else the fleet's own stored code (a blank one counts as missing). A number sent
  -- with neither takes the owner's own code, as the fleet's contact falls back to the owner's
  -- ('SharedLogic.FleetContact'), and the merchant's last.
  let sentOrStoredCode = nonBlank req.contactMobileCountryCode <|> nonBlank fleet.contactMobileCountryCode
  mobileCountryCode <- case sentMobileNumber of
    Just _ -> Just <$> contactCountryCodeOrMerchants merchant (sentOrStoredCode <|> nonBlank owner.mobileCountryCode)
    Nothing -> pure sentOrStoredCode
  encMobileNumber <- mapM encrypt sentMobileNumber
  encEmail <- mapM encrypt req.contactEmail
  QFOI.updateContact mobileCountryCode encMobileNumber encEmail fleet.fleetOwnerPersonId
  pure Success

-- | The country code to store with a fleet's contact number: the one given with it, else the merchant's. A blank one
-- counts as missing. A number is never stored without one: where the merchant has none either, the request is refused.
contactCountryCodeOrMerchants :: DMerchant.Merchant -> Maybe Text -> Flow Text
contactCountryCodeOrMerchants merchant mbCountryCode =
  fromMaybeM (InvalidRequest "Give the country code of the contact number") (given mbCountryCode <|> given merchant.mobileCountryCode)
  where
    given = mfilter (not . T.null) . fmap T.strip

-- | A text that is given and not blank, trimmed.
nonBlank :: Maybe Text -> Maybe Text
nonBlank = mfilter (not . T.null) . fmap T.strip

-- | The contact number a request gives, trimmed. Left out, it is Nothing; given blank, the request is refused, so a
-- fleet never stores an empty number that payments and alerts would then try to reach.
validContactNumber :: Maybe Text -> Flow (Maybe Text)
validContactNumber = \case
  Nothing -> pure Nothing
  Just number
    | T.null (T.strip number) -> throwError $ InvalidRequest "The contact number is blank: give a number, or leave it out"
    | otherwise -> pure (Just (T.strip number))

-- | The contact a fleet is reached on, for the proxied (provider-dashboard) route: the caller's own fleet, or the
-- one an admin names.
getRegistrationV2Contact :: ShortId DMerchant.Merchant -> City.City -> Maybe Text -> Text -> Flow Common.FleetContactRes
getRegistrationV2Contact _merchantShortId _opCity mbFleetOwnerId requestorId = do
  fleetOwner <- checkRequestorAccessToFleet mbFleetOwnerId requestorId
  getFleetContact fleetOwner.id.getId

-- | Set the contact a fleet is reached on, for the proxied route; same access rule as the read.
postRegistrationV2Contact :: ShortId DMerchant.Merchant -> City.City -> Text -> Common.UpdateFleetContactReq -> Flow APISuccess
postRegistrationV2Contact _merchantShortId _opCity requestorId req = do
  fleetOwner <- checkRequestorAccessToFleet req.fleetOwnerId requestorId
  updateFleetContact fleetOwner.id.getId req
