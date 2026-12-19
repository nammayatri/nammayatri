{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Fleet.Registration
  ( fleetOwnerRegister,
    fleetOwnerLogin,
    FleetOwnerLoginReq (..),
    FleetOwnerRegisterReq (..),
    FleetOwnerRegisterRes (..),
    fleetOwnerVerify,
    FleetOwnerOtpKeys (..),
    fleetOwnerOtpKeys,
    storeFleetOwnerOtp,
    normalizeCountryCode,
    fleetOwnerVerifyBoundPerson,
    FleetOwnerVerifyRes (..),
    fleetOwnerVerifyHandler,
    fleetOwnerVerifyBound,
    otpAttemptsKey,
    otpPersonIdKey,
    constantTimeEqText,
    FleetOwnerUpdateLanguageReq (..),
    fleetOwnerUpdateLanguage,
  )
where

import API.Types.ProviderPlatform.Fleet.Endpoints.RegistrationV2 (FleetOwnerVerifiedRes (..))
import qualified API.Types.UI.DriverOnboardingV2 as DO
import Data.OpenApi (ToSchema)
import qualified Data.Text as T
import qualified Domain.Action.Dashboard.Common as DCommon
import Domain.Action.Dashboard.Fleet.Referral
import qualified Domain.Action.Internal.DriverMode as DriverMode
import qualified Domain.Action.UI.DriverOnboarding.Image as Image
import qualified Domain.Action.UI.DriverOnboarding.Referral as DOR
import qualified Domain.Action.UI.DriverOnboardingV2 as Registration
import qualified Domain.Action.UI.DriverReferral as DR
import qualified Domain.Action.UI.Registration as Registration
import qualified Domain.Types.DocumentVerificationConfig as DVC
import Domain.Types.FleetOwnerInformation as FOI
import Domain.Types.FleetOwnership as FOI
import qualified "beckn-spec" Domain.Types.Invoice as BeckInvoice
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Domain.Types.TransporterConfig (TransporterConfig (..))
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Encryption (encrypt, getDbHash)
import qualified Kernel.External.Types as KET
import Kernel.Sms.Config
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Fields
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.City as City
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Kernel.Utils.Predicates as P
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Kernel.Utils.Validation
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import SMS.OtpCountryRestriction (validateSmsOtpCountryCode)
import qualified SharedLogic.Allocator.Jobs.AggregatedCommissionInvoiceCreation.AggregatedCommissionInvoiceCreation as AggCommSched
import qualified SharedLogic.DriverFleetOperatorAssociation as SA
import qualified SharedLogic.DriverOnboarding as DomainRC
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Guard as SGuard
import qualified SharedLogic.MessageBuilder as MessageBuilder
import Storage.CachedQueries.Merchant as QMerchant
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.FleetOperatorAssociation as QFOA
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PersonExtra as QPExtra
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.SMS as Sms hiding (Success)

---------------------------------------------------------------------
data FleetOwnerLoginReq = FleetOwnerLoginReq
  { mobileNumber :: Text,
    mobileCountryCode :: Text,
    merchantId :: Text,
    otp :: Maybe Text,
    city :: Context.City
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON, ToSchema)

data FleetOwnerRegisterReq = FleetOwnerRegisterReq
  { firstName :: Text,
    lastName :: Text,
    mobileNumber :: Text,
    mobileCountryCode :: Text,
    merchantId :: Text,
    email :: Maybe Text,
    city :: City.City,
    fleetType :: Maybe FOI.FleetType,
    fleetName :: Maybe Text,
    panNumber :: Maybe Text,
    gstNumber :: Maybe Text,
    businessLicenseNumber :: Maybe Text,
    panImageId1 :: Maybe Text,
    panImageId2 :: Maybe Text,
    gstCertificateImage :: Maybe Text,
    businessLicenseImage :: Maybe Text,
    operatorReferralCode :: Maybe Text,
    adminApprovalRequired :: Maybe Bool,
    ticketPlaceId :: Maybe Text
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON, ToSchema)

newtype FleetOwnerRegisterRes = FleetOwnerRegisterRes
  { personId :: Text
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON, ToSchema)

newtype FleetOwnerVerifyRes = FleetOwnerVerifyRes
  { authToken :: Text
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON, ToSchema)

fleetOwnerRegister :: FleetOwnerRegisterReq -> Maybe Bool -> Flow FleetOwnerRegisterRes
fleetOwnerRegister req mbEnabled = do
  let merchantId = ShortId req.merchantId
  mobileNumberHash <- getDbHash req.mobileNumber
  deploymentVersion <- asks (.version)
  merchant <-
    QMerchant.findByShortId merchantId
      >>= fromMaybeM (MerchantNotFound merchantId.getShortId)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just req.city)
  let personAuth = buildFleetOwnerAuthReq merchant.id req
  personOpt <- QP.findByMobileNumberAndMerchantAndRoles req.mobileCountryCode mobileNumberHash merchant.id [DP.FLEET_OWNER, DP.FLEET_BUSINESS]
  case personOpt of
    Just pData -> throwError $ UserAlreadyExists pData.id.getId
    Nothing -> do
      maybeOperatorId <- getOperatorIdFromReferralCode req.operatorReferralCode
      person <- createFleetOwnerDetails personAuth merchant.id merchantOpCityId True deploymentVersion.getDeploymentVersion req.fleetType req.fleetName mbEnabled req.gstNumber maybeOperatorId req.ticketPlaceId
      fork "Creating Pan Info for Fleet Owner" $ do
        createPanInfo person.id merchant.id merchantOpCityId req.panImageId1 req.panImageId2 req.panNumber
      fork "Uploading GST Image" $ do
        whenJust req.gstCertificateImage $ \gstImage -> do
          let req' = Image.ImageValidateRequest {imageType = DVC.GSTCertificate, image = gstImage, rcNumber = Nothing, validationStatus = Nothing, workflowTransactionId = Nothing, vehicleCategory = Nothing, sdkFailureReason = Nothing, fileExtension = Nothing}
          image <- Image.validateImage True Nothing Nothing (person.id, merchant.id, merchantOpCityId) req'
          gstNumber <- forM req.gstNumber encrypt
          transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
          SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.Add (SGuard.TargetFleetOwner person.id) $
            QFOI.updateGstImage gstNumber (Just image.imageId.getId) person.id
      return $ FleetOwnerRegisterRes {personId = person.id.getId}

getOperatorIdFromReferralCode :: Maybe Text -> Flow (Maybe Text)
getOperatorIdFromReferralCode Nothing = return Nothing
getOperatorIdFromReferralCode (Just refCode) = do
  let referralReq = FleetReferralReq {value = refCode}
  result <- isValidReferralForRole referralReq DP.OPERATOR
  case result of
    SuccessCode val -> return $ Just val

createFleetOwnerDetails :: Registration.AuthReq -> Id DMerchant.Merchant -> Id DMOC.MerchantOperatingCity -> Bool -> Text -> Maybe FOI.FleetType -> Maybe Text -> Maybe Bool -> Maybe Text -> Maybe Text -> Maybe Text -> Flow DP.Person
createFleetOwnerDetails authReq merchantId merchantOpCityId isDashboard deploymentVersion mbfleetType mbFleetName mbEnabled mbgstNumber mbReferredOperatorId mbTicketPlaceId = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  cloudType <- asks (.cloudType)
  person <- Registration.makePerson authReq transporterConfig Nothing Nothing Nothing Nothing Nothing (Just deploymentVersion) cloudType merchantId merchantOpCityId isDashboard (Just DP.FLEET_OWNER)
  merchantOperatingCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityDoesNotExist merchantOpCityId.getId)
  SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.Add (SGuard.TargetFleetOwner person.id) $ do
    void $ QP.create person
    QDriverStats.createInitialDriverStats merchantOperatingCity.currency merchantOperatingCity.distanceUnit person.id
    let -- Under BOT flow the fleet owner is enabled only via the BOT review (submit/review/request →
        -- recomputeFleetVerifiedAndEnabled), so register as not-enabled. Legacy (non-BOT) keeps the
        -- existing default-enabled behavior.
        mbEnabled' = if transporterConfig.enableBotFlow == Just True || transporterConfig.unifiedOnboardingFlagsRecompute == Just True then Just False else mbEnabled
    createFleetOwnerInfo person.id merchantId mbfleetType mbFleetName mbEnabled' mbgstNumber mbReferredOperatorId mbTicketPlaceId merchantOperatingCity.id ((.rate) <$> transporterConfig.taxConfig.defaultTdsRate)
    whenJust mbReferredOperatorId $ \referredOperatorId -> do
      fleetOperatorAssData <- SA.makeFleetOperatorAssociation merchantId merchantOpCityId (person.id.getId) referredOperatorId DomainRC.defaultAssociationEnd
      QFOA.create fleetOperatorAssData
      let allowCacheDriverFlowStatus = transporterConfig.analyticsConfig.allowCacheDriverFlowStatus
      when allowCacheDriverFlowStatus $ do
        DriverMode.incrementOperatorStatusKeyForFleetOwner referredOperatorId person.id.getId
      DOR.incrementOnboardedCount DOR.FleetReferral (Id referredOperatorId) transporterConfig
    when (transporterConfig.generateReferralCodeForFleet == Just True) $ do
      void $ DR.generateReferralCode (Just DP.FLEET_OWNER) (person.id, merchantId, merchantOpCityId)
  pure person

createPanInfo :: Id DP.Person -> Id DMerchant.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe Text -> Maybe Text -> Maybe Text -> Flow ()
createPanInfo personId merchantId merchantOperatingCityId (Just img1) _ (Just panNo) = do
  let req' = Image.ImageValidateRequest {imageType = DVC.PanCard, image = img1, rcNumber = Nothing, validationStatus = Nothing, workflowTransactionId = Nothing, vehicleCategory = Nothing, sdkFailureReason = Nothing, fileExtension = Nothing}
  image <- Image.validateImage True Nothing Nothing (personId, merchantId, merchantOperatingCityId) req'
  let panReq = DO.DriverPanReq {panNumber = panNo, imageId1 = image.imageId, imageId2 = Nothing, consent = True, nameOnCard = Nothing, dateOfBirth = Nothing, consentTimestamp = Nothing, validationStatus = Nothing, verifiedBy = Nothing, transactionId = Nothing, nameOnGovtDB = Nothing, docType = Nothing}
  void $ Registration.postDriverRegisterPancardHelper (Just personId, merchantId, merchantOperatingCityId) True False panReq
createPanInfo _ _ _ _ _ _ = pure () --------- currently we can have it like this as Pan info is optional

createFleetOwnerInfo :: Id DP.Person -> Id DMerchant.Merchant -> Maybe FOI.FleetType -> Maybe Text -> Maybe Bool -> Maybe Text -> Maybe Text -> Maybe Text -> Id DMOC.MerchantOperatingCity -> Maybe Double -> Flow ()
createFleetOwnerInfo personId merchantId mbFleetType mbFleetName mbEnabled mbGstNumber mbReferredByOperatorId mbTicketPlaceId merchantOperatingCityId mbTdsRate = do
  now <- getCurrentTime
  mbGstNumberEnc <- forM mbGstNumber encrypt
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
  let useUnifiedOnboardingFlagsRecompute = maybe False (\transporterConfig -> transporterConfig.unifiedOnboardingFlagsRecompute == Just True) mbTransporterConfig
      fleetType = fromMaybe NORMAL_FLEET mbFleetType
      enabled = not useUnifiedOnboardingFlagsRecompute && fromMaybe True mbEnabled
      fleetOwnerInfo =
        FOI.FleetOwnerInformation
          { fleetOwnerPersonId = personId,
            isNew = Nothing,
            merchantId = merchantId,
            fleetType = fleetType,
            fleetName = mbFleetName,
            enabled = enabled, ------ currently we are not validating any fleet owner Document there fore marking it as true
            blocked = False,
            verified = False,
            autoPayStatus = Nothing,
            blockReasonFlag = Nothing,
            dailyCancellationRateBlockingCooldown = Nothing,
            weeklyCancellationRateBlockingCooldown = Nothing,
            tollRouteBlockedTill = Nothing,
            isBlockedForReferralPayout = Nothing,
            isBlockedForScheduledPayout = Nothing,
            paymentPending = Nothing,
            payoutRegAmountRefunded = Nothing,
            payoutVpa = Nothing,
            payoutVpaBankAccount = Nothing,
            payoutVpaStatus = Nothing,
            subscribed = Nothing,
            businessLicenseImageId = Nothing,
            businessLicenseNumber = Nothing,
            businessLicenseNumberDec = Nothing,
            referredByOperatorId = mbReferredByOperatorId,
            panImageId = Nothing,
            panNumber = Nothing,
            panNumberDec = Nothing,
            tdsRate = mbTdsRate,
            aadhaarBackImageId = Nothing,
            aadhaarFrontImageId = Nothing,
            aadhaarNumber = Nothing,
            aadhaarNumberDec = Nothing,
            stripeIdNumber = Nothing,
            stripeAddress = Nothing,
            fleetDob = Nothing,
            gstNumber = mbGstNumberEnc,
            enableCashRide = Just True,
            gstNumberDec = Nothing,
            vatNumber = Nothing,
            gstImageId = Nothing,
            createdAt = now,
            updatedAt = now,
            registeredAt = Nothing,
            isEligibleForSubscription = True,
            ticketPlaceId = mbTicketPlaceId,
            merchantOperatingCityId = Just merchantOperatingCityId,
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
  FleetOwnerLoginReq ->
  Flow APISuccess
fleetOwnerLogin req = do
  runRequestValidation validateInitiateLoginReq req
  smsCfg <- asks (.smsCfg)
  let mobileNumber = req.mobileNumber
      countryCode = req.mobileCountryCode
      merchantId = ShortId req.merchantId

  sendOtpRateLimitOptions <- asks (.sendOtpRateLimitOptions)
  checkSlidingWindowLimitWithOptions (makeMobileNumberHitsCountKey mobileNumber) sendOtpRateLimitOptions

  merchant <-
    QMerchant.findByShortId merchantId
      >>= fromMaybeM (MerchantNotFound merchantId.getShortId)
  mobileNumberHash <- getDbHash mobileNumber
  person <-
    QP.findByMobileNumberAndMerchantAndRoles req.mobileCountryCode mobileNumberHash merchant.id [DP.FLEET_OWNER, DP.FLEET_BUSINESS, DP.OPERATOR]
      >>= fromMaybeM (PersonNotFound mobileNumber)
  when (DCommon.checkFleetOwnerRole person.role) $ do
    fleetOwnerInfo <- QFOI.findByPrimaryKey person.id >>= fromMaybeM (PersonNotFound person.id.getId)
    unless fleetOwnerInfo.enabled (throwError $ InvalidRequest "fleetOwner is not enabled")
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just req.city)
  when (isNothing person.useFakeOtp) $ do
    transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
    validateSmsOtpCountryCode transporterConfig.smsOtpAllowedCountryCodes countryCode
  let useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp
  otp <- maybe generateOTPCode return useFakeOtpM
  whenNothing_ useFakeOtpM $ do
    let otpHash = smsCfg.credConfig.otpHash
    let otpCode = otp
        phoneNumber = countryCode <> mobileNumber
    withLogTag ("mobileNumber" <> req.mobileNumber) $
      do
        (mbSender, message, templateId, messageType) <-
          MessageBuilder.buildSendOTPMessage merchantOpCityId person.language $
            MessageBuilder.BuildSendOTPMessageReq
              { otp = otpCode,
                hash = otpHash
              }
        let sender = fromMaybe smsCfg.sender mbSender
        Sms.sendSMS merchant.id merchantOpCityId (Sms.SendSMSReq message phoneNumber sender templateId messageType)
          >>= Sms.checkSmsResult
  -- The OTP is only good for the person it was sent to.
  storeFleetOwnerOtp fleetOwnerOtpKeys countryCode mobileNumber person.id.getId otp
  pure Success

data FleetOwnerOtpKeys = FleetOwnerOtpKeys
  { mkMobileNumberOtpKey :: Text -> Text -> Text,
    mkLegacyMobileNumberOtpKey :: Text -> Text
  }

fleetOwnerOtpKeys :: FleetOwnerOtpKeys
fleetOwnerOtpKeys =
  FleetOwnerOtpKeys
    { mkMobileNumberOtpKey = makeMobileNumberOtpKey,
      mkLegacyMobileNumberOtpKey = makeLegacyMobileNumberOtpKey
    }

-- | Store an OTP for a number, with the id of the person it was issued to beside it: the session the
-- OTP opens is for that person only.
storeFleetOwnerOtp :: FleetOwnerOtpKeys -> Text -> Text -> Text -> Text -> Flow ()
storeFleetOwnerOtp otpKeys countryCode mobileNumber personId otp = do
  let key = otpKeys.mkMobileNumberOtpKey countryCode mobileNumber
      legacyKey = otpKeys.mkLegacyMobileNumberOtpKey mobileNumber
  expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
  allowLegacy <- asks (.allowLegacyFleetOtpKey)
  void $ Redis.setExp key otp expTime
  void $ Redis.setExp (otpPersonIdKey key) personId expTime
  when allowLegacy $ do
    void $ Redis.setExp legacyKey otp expTime
    void $ Redis.setExp (otpPersonIdKey legacyKey) personId expTime

buildFleetOwnerAuthReq ::
  Id DMerchant.Merchant ->
  FleetOwnerRegisterReq ->
  Registration.AuthReq
buildFleetOwnerAuthReq merchantId' FleetOwnerRegisterReq {..} =
  Registration.AuthReq
    { name = Just (firstName <> " " <> lastName),
      mobileNumber = Just mobileNumber,
      mobileCountryCode = Just mobileCountryCode,
      merchantId = merchantId'.getId,
      merchantOperatingCity = Just city,
      identifierType = Just DP.MOBILENUMBER,
      email = Nothing,
      registrationLat = Nothing,
      registrationLon = Nothing,
      otpChannel = Nothing,
      password = Nothing,
      employeeId = Nothing,
      isOperatorReq = Nothing
    }

fleetOwnerVerify ::
  FleetOwnerLoginReq ->
  Flow FleetOwnerVerifiedRes
fleetOwnerVerify req = do
  mbBoundPersonId <- fleetOwnerVerifyBoundPerson req
  pure FleetOwnerVerifiedRes {result = "Success", personId = mbBoundPersonId}

-- | The V1 verify that also says which person the OTP was issued to. 'Nothing' for an OTP issued
-- before the person id was stored; the caller then falls back to looking the person up by phone.
fleetOwnerVerifyBoundPerson ::
  FleetOwnerLoginReq ->
  Flow (Maybe Text)
fleetOwnerVerifyBoundPerson = fleetOwnerVerifyBound fleetOwnerOtpKeys

fleetOwnerVerifyHandler ::
  FleetOwnerOtpKeys ->
  FleetOwnerLoginReq ->
  Flow APISuccess
fleetOwnerVerifyHandler otpKeys req = do
  void $ fleetOwnerVerifyBound otpKeys req
  pure Success

-- | Check the OTP and burn it, and say which person it was issued to ('Nothing' for an OTP stored
-- before the person id was).
fleetOwnerVerifyBound ::
  FleetOwnerOtpKeys ->
  FleetOwnerLoginReq ->
  Flow (Maybe Text)
fleetOwnerVerifyBound otpKeys req = do
  otp <- req.otp & fromMaybeM InvalidAuthData
  let otpKey = otpKeys.mkMobileNumberOtpKey req.mobileCountryCode req.mobileNumber
      legacyKey = otpKeys.mkLegacyMobileNumberOtpKey req.mobileNumber
      attemptsKey = otpAttemptsKey otpKey
      blockKey = otpBlockKey otpKey
      strikesKey = otpStrikesKey otpKey
      burnOtp = do
        Redis.del otpKey
        Redis.del legacyKey
        Redis.del $ otpPersonIdKey otpKey
        Redis.del $ otpPersonIdKey legacyKey
        Redis.del attemptsKey
        Redis.del $ otpAttemptsKey legacyKey
  expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
  -- Checked before anything else, a correct OTP included, and kept when a new OTP is requested,
  -- so cycling OTPs cannot outrun it.
  mbBlockedFor :: Maybe Int <- Redis.safeGet blockKey
  whenJust mbBlockedFor $ \blockSeconds ->
    throwError $ AuthBlocked $ "Too many incorrect OTP attempts. Please try again after " <> show (blockSeconds `div` 60) <> " minutes."
  (storedOtp :: Text, personIdKey) <-
    Redis.safeGet otpKey >>= \case
      Just stored -> pure (stored, otpPersonIdKey otpKey)
      Nothing -> (,otpPersonIdKey legacyKey) <$> legacyStoredOtp legacyKey req
  boundPersonId :: Maybe Text <- Redis.safeGet personIdKey
  -- Count the attempt with INCR rather than read-modify-write. INCR is atomic and returns the
  -- post-increment value, so a parallel burst of guesses observes distinct counts; a get-then-set
  -- counter loses updates under exactly the concurrency a brute-force attempt produces, which is
  -- what the budget exists to stop. Every attempt is counted, including a correct one, so no
  -- branch below can return without having paid for itself.
  attempts <- Redis.incr attemptsKey
  -- INCR creates a key with no TTL. Refreshing on every attempt keeps the counter from outliving
  -- its OTP and means a crash between the two commands cannot strand the key permanently.
  Redis.expire attemptsKey expTime
  when (attempts > maxOtpVerifyAttempts) $ do
    -- Budget exhausted: burn the OTP so it cannot be guessed by requesting a fresh window, and
    -- block the number for a period that doubles with every exhaustion inside the strike window.
    burnOtp
    strikes <- Redis.incr strikesKey
    Redis.expire strikesKey otpStrikeWindowSeconds
    let blockSeconds = min otpMaxBlockSeconds (otpBaseBlockSeconds * 2 ^ min 10 (fromIntegral strikes - 1 :: Int))
    Redis.setExp blockKey blockSeconds blockSeconds
    throwError $ AuthBlocked $ "Too many incorrect OTP attempts. Please try again after " <> show (blockSeconds `div` 60) <> " minutes."
  unless (constantTimeEqText storedOtp otp) $ throwError InvalidAuthData
  -- OTP is single use: drop it so the same verified request cannot be replayed.
  burnOtp
  pure boundPersonId

legacyStoredOtp :: Text -> FleetOwnerLoginReq -> Flow Text
legacyStoredOtp legacyKey req = do
  allowLegacy <- asks (.allowLegacyFleetOtpKey)
  unless allowLegacy $ throwError InvalidAuthData
  storedOtp :: Text <- Redis.safeGet legacyKey >>= fromMaybeM InvalidAuthData
  let merchantShortId = ShortId req.merchantId
  merchant <- QMerchant.findByShortId merchantShortId >>= fromMaybeM (MerchantNotFound merchantShortId.getShortId)
  mobileNumberHash <- getDbHash req.mobileNumber
  persons <- QPExtra.findAllByMobileNumberAndMerchant mobileNumberHash merchant.id
  let requestedCode = normalizeCountryCode req.mobileCountryCode
      otherCodes = filter (/= requestedCode) $ map (normalizeCountryCode . fromMaybe "" . (.mobileCountryCode)) persons
  unless (null otherCodes) $ do
    logError $ "LegacyFleetOtpKeyRejected: mobile number is registered under other country codes " <> show otherCodes
    throwError InvalidAuthData
  logInfo $ "LegacyFleetOtpKeyUsed for country code " <> req.mobileCountryCode
  pure storedOtp

-- | Incorrect OTP submissions allowed per number before it is blocked. Issuing a new OTP does
-- not reset the count; only a successful verify or the counter's expiry does.
maxOtpVerifyAttempts :: Integer
maxOtpVerifyAttempts = 5

-- | The attempt counter is derived from the OTP key itself rather than rebuilt from the mobile
-- number, so it always lands in the same namespace as the OTP it guards. The V1 and V2 fleet
-- flows use different OTP namespaces; deriving keeps their budgets independent.
otpAttemptsKey :: Text -> Text
otpAttemptsKey otpKey = otpKey <> ":verifyAttempts"

-- | Set while the number is blocked from verifying; the value is the block length in seconds.
otpBlockKey :: Text -> Text
otpBlockKey otpKey = otpKey <> ":verifyBlock"

-- | How many times the attempt budget has been exhausted within 'otpStrikeWindowSeconds'.
otpStrikesKey :: Text -> Text
otpStrikesKey otpKey = otpKey <> ":verifyStrikes"

-- | First block is 15 minutes, then 30, 60, ... capped at a day.
otpBaseBlockSeconds :: Int
otpBaseBlockSeconds = 15 * 60

otpMaxBlockSeconds :: Int
otpMaxBlockSeconds = 24 * 60 * 60

-- | Strikes are forgotten after a day without another exhaustion.
otpStrikeWindowSeconds :: Int
otpStrikeWindowSeconds = 24 * 60 * 60

-- | The id of the person an OTP was issued to, stored beside the OTP itself.
otpPersonIdKey :: Text -> Text
otpPersonIdKey otpKey = otpKey <> ":personId"

-- | Compare in time independent of how many leading characters match. Length is not secret for a
-- fixed-width OTP, so an early length check is fine.
constantTimeEqText :: Text -> Text -> Bool
constantTimeEqText a b =
  T.length a == T.length b
    && foldl' (\acc (x, y) -> acc + fromEnum (x /= y)) (0 :: Int) (T.zip a b) == 0

makeMobileNumberOtpKey :: Text -> Text -> Text
makeMobileNumberOtpKey countryCode mobileNumber = "MobileNumberOtp:mobileNumber-" <> normalizeCountryCode countryCode <> "-" <> mobileNumber

makeLegacyMobileNumberOtpKey :: Text -> Text
makeLegacyMobileNumberOtpKey mobileNumber = "MobileNumberOtp:mobileNumber-" <> mobileNumber

normalizeCountryCode :: Text -> Text
normalizeCountryCode = T.dropWhile (== '+') . T.strip

makeMobileNumberHitsCountKey :: Text -> Text
makeMobileNumberHitsCountKey mobileNumber = "MobileNumberOtp:mobileNumberHits-" <> mobileNumber <> ":hitsCount"

validateInitiateLoginReq :: Validate FleetOwnerLoginReq
validateInitiateLoginReq FleetOwnerLoginReq {..} =
  sequenceA_
    [ validateField "mobileNumber" mobileNumber P.mobileNumber,
      validateField "mobileCountryCode" mobileCountryCode P.mobileCountryCode
    ]

---------------------------------------------------------------------
data FleetOwnerUpdateLanguageReq = FleetOwnerUpdateLanguageReq
  { language :: KET.Language
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON, ToSchema)

fleetOwnerUpdateLanguage :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> FleetOwnerUpdateLanguageReq -> m APISuccess
fleetOwnerUpdateLanguage requestorId req = do
  QPExtra.updateLanguage (Id requestorId :: Id DP.Person) req.language
  pure Success
