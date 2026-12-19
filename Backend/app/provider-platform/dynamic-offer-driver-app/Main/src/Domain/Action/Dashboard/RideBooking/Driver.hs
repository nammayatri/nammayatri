{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.RideBooking.Driver
  ( getDriverPaymentDue,
    postDriverV2CollectCash,
    postDriverCollectCash,
    postDriverV2ExemptCash,
    postDriverExemptCash,
    postDriverEnable,
    getDriverInfo,
    getDriverFeedbackList,
    postDriverUnlinkVehicle,
    postDriverEndRCAssociation,
    postDriverDeleteAadhaar,
    postDriverDeletePanCard,
    postDriverSetRCStatus,
    postDriverAddVehicle,
    postDriverExemptDriverFee,
  )
where

import qualified "this" API.Types.Dashboard.RideBooking.Driver as Common
import qualified "this" API.Types.ProviderPlatform.Fleet.Driver as Common
import Control.Applicative ((<|>))
import qualified Dashboard.Common
import qualified Dashboard.Common.VehicleOwnership as DVO
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Domain.Action.Dashboard.Common as DCommon
import qualified Domain.Action.Dashboard.Fleet.Driver as Driver
import qualified Domain.Action.Dashboard.Fleet.RegistrationV2 as DRegV2
import qualified Domain.Action.Internal.DriverMode as DDriverMode
import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as DomainRC
import Domain.Types.AadhaarCard
import qualified Domain.Types.DocumentVerificationConfig as ODC
import qualified Domain.Types.DriverBankAccount as Fields
import qualified Domain.Types.DriverBlockTransactions as DTDBT
import Domain.Types.DriverFee as DDF
import qualified Domain.Types.DriverGstin as Fields
import qualified Domain.Types.DriverIdentityInfo as Fields
import Domain.Types.DriverInformation
import qualified Domain.Types.DriverInformation as DI
import Domain.Types.DriverLicense
import qualified Domain.Types.DriverOperatorAssociation as Fields
import Domain.Types.DriverPanCard
import qualified Domain.Types.DriverPanCard as DPanCard
import Domain.Types.DriverRCAssociation
import qualified Domain.Types.DriverStats as Fields
import qualified Domain.Types.Feedback as DFeedback
import qualified Domain.Types.FleetDriverAssociation as FDA
import qualified Domain.Types.FleetOwnerInformation as DFOI
import qualified Domain.Types.FleetOwnership as DFO
import Domain.Types.Image (Image)
import qualified Domain.Types.Invoice as INV
import Domain.Types.Lockable (ownValue)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import Domain.Types.Plan
import qualified Domain.Types.Rating as DRating
import Domain.Types.TranslationKey (textAsReceived)
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleCategory as DVCategory
import Domain.Types.VehicleRegistrationCertificate
import qualified Domain.Types.VehicleRegistrationCertificate as DVehicleRegistrationCertificate (VehicleRegistrationCertificateE (..))
import qualified Domain.Types.VehicleServiceTier as DVST
import qualified Domain.Types.VehicleVariant as DV
import Environment
import Kernel.Beam.Functions as B
import Kernel.External.Encryption
import Kernel.External.Types (Language (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Kernel.Utils.Predicates as P
import Kernel.Utils.Validation (runRequestValidation)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance.Domain.Types.Account (CounterpartyType (..))
import qualified Lib.Finance.Domain.Types.Account as FinanceAccount
import qualified Lib.Finance.Storage.Queries.Account as QFinanceAccount
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified SharedLogic.Analytics as Analytics
import qualified SharedLogic.AnalyticsExtra as AnalyticsExtra
import qualified SharedLogic.BehaviourManagement.CancellationRate as SCR
import qualified SharedLogic.DriverFee as SLDriverFee
import SharedLogic.DriverOnboarding
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Flow as SFlags
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Guard as SGuard
import qualified SharedLogic.DriverPreferenceLocks as DPLocks
import qualified SharedLogic.Finance.PostpaidFeeInvoice as PostpaidFeeInvoice
import qualified SharedLogic.Finance.Wallet as FWallet
import qualified SharedLogic.FleetDriverSettings as FDS
import SharedLogic.Merchant (findMerchantByShortId)
import SharedLogic.Payout.Bulk.Eligibility (mkBankVerificationStatus)
import SharedLogic.Reminder.Helper (createReminder)
import qualified SharedLogic.VehicleServiceTier as VST
import Storage.Beam.Yudhishthira ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.AadhaarCard as QAadhaarCard
import qualified Storage.Queries.DriverBankAccount as QDBA
import qualified Storage.Queries.DriverBlockTransactions as QDBT
import Storage.Queries.DriverFee (findPendingFeesByDriverIdAndServiceName)
import qualified Storage.Queries.DriverFee as QDF
import qualified Storage.Queries.DriverGstinExtra as QDGExtra
import qualified Storage.Queries.DriverIdentityInfo as QDII
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverInformation as QDriverInfo
import qualified Storage.Queries.DriverLicense as QDriverLicense
import qualified Storage.Queries.DriverOperatorAssociation as QDriverOperator
import qualified Storage.Queries.DriverPanCard as QDriverPanCard
import qualified Storage.Queries.DriverRCAssociation as QRCAssociation
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.FeedbackExtra as QFeedback
import qualified Storage.Queries.FleetDriverAssociation as QFleetDriver
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.FleetRCAssociation as FRCAssoc
import qualified Storage.Queries.Invoice as QINV
import qualified Storage.Queries.Person as QPerson
import Storage.Queries.RCValidationRules
import qualified Storage.Queries.Rating as QRating
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VehicleRegistrationCertificate as RCQuery
import qualified Storage.Queries.Volunteer as QVF
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.SMS as Sms

getDriverPaymentDue ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Text ->
  Flow [Common.DriverOutstandingBalanceResp] -- add mig and totalFee
getDriverPaymentDue merchantShortId _ mbMobileCountryCode phone = do
  let mobileCountryCode = fromMaybe "+91" mbMobileCountryCode
  merchant <- findMerchantByShortId merchantShortId
  mobileNumber <- getDbHash phone
  driver <- B.runInReplica $ QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode mobileNumber merchant.id DP.DRIVER >>= fromMaybeM (InvalidRequest "Person not found")
  driverFees <- findPendingFeesByDriverIdAndServiceName (cast driver.id) Nothing YATRI_SUBSCRIPTION
  driverFeeByInvoices <- case driverFees of
    [] -> pure []
    driverFee : _ -> SLDriverFee.groupDriverFeeByInvoices driverFee.currency driverFees
  return $ map (mkPaymentDueResp driver.id) driverFeeByInvoices
  where
    mkPaymentDueResp driverId SLDriverFee.DriverFeeByInvoice {..} = do
      let platformFee_ = mkPlatformFee platformFee
          status_ = DCommon.castStatus status
          driverFeeId = cast invoiceId
          driverId_ = cast driverId
      Common.DriverOutstandingBalanceResp
        { govtCharges = round govtCharges,
          govtChargesWithCurrency = PriceAPIEntity govtCharges currency,
          platformFee = platformFee_,
          status = status_,
          driverId = driverId_,
          totalFee = roundToIntegral totalFee,
          totalEarnings = roundToIntegral totalEarnings,
          totalFeeWithCurrency = PriceAPIEntity totalFee currency,
          totalEarningsWithCurrency = PriceAPIEntity totalEarnings currency,
          ..
        }

    mkPlatformFee SLDriverFee.PlatformFee {..} =
      Common.PlatformFee
        { feeWithCurrency = PriceAPIEntity fee currency,
          cgstWithCurrency = PriceAPIEntity cgst currency,
          sgstWithCurrency = PriceAPIEntity sgst currency,
          ..
        }

---------------------------------------------------------------------
postDriverEnable ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Flow APISuccess
postDriverEnable merchantShortId opCity reqDriverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let driverId = cast @Common.Driver @DP.Driver reqDriverId
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <-
    QPerson.findById personId
      >>= fromMaybeM (PersonDoesNotExist personId.getId)

  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)

  -- Check driver inspection approval if required (similar to RC approval check in activateRC)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest "TransporterConfig not found")
  when (transporterConfig.requiresDriverOnboardingInspection == Just True) $ do
    driverInfo <- QDriverInfo.findById driverId >>= fromMaybeM (PersonDoesNotExist personId.getId)
    unless (fromMaybe False driverInfo.approved) $
      throwError (InvalidRequest "Driver is not approved")

  mVehicle <- QVehicle.findById personId
  linkedRCs <- QRCAssociation.findAllLinkedByDriverId personId
  rcs <- RCQuery.findAllById (map (.rcId) linkedRCs)
  let hasValidRC = any (\rc -> rc.verificationStatus == Documents.VALID) rcs

  when (transporterConfig.separateDriverVehicleEnablement /= Just True && isNothing mVehicle && not hasValidRC) $
    throwError (InvalidRequest "Can't enable driver if no vehicle or no valid RCs are linked to them")

  let enableTarget = if DCommon.checkFleetOwnerRole driver.role then SGuard.TargetFleetOwner personId else SGuard.TargetDriver personId
  SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.Enable enableTarget $
    if transporterConfig.unifiedOnboardingFlagsRecompute == Just True
      then SFlags.markEnableDisableReasonFlags True driver SFlags.AdminEnable
      else enableAndTriggerOnboardingAlertsAndMessages merchantOpCityId driverId False
  logTagInfo "dashboard -> enableDriver : " (show personId)
  fork "sending dashboard sms - onboarding" $ do
    Sms.sendDashboardSms merchant.id merchantOpCityId Sms.ONBOARDING Nothing personId Nothing 0
  pure Success

---------------------------------------------------------------------
postDriverCollectCash ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Maybe Text ->
  Text ->
  Flow APISuccess
postDriverCollectCash mId city driver mbVendorId requestorId =
  recordPayment False mId city driver requestorId YATRI_SUBSCRIPTION Nothing mbVendorId True

---------------------------------------------------------------------
postDriverV2CollectCash ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Text ->
  Common.ServiceNames ->
  Maybe Text ->
  Flow APISuccess
postDriverV2CollectCash mId city driver requestorId serviceName mbVendorId = collectCashV2 mId city driver requestorId serviceName Nothing mbVendorId True

collectCashV2 :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Text -> Common.ServiceNames -> Maybe Common.ExemptionAndCashCollectionDriverFeeReq -> Maybe Text -> Bool -> Flow APISuccess
collectCashV2 mId city driver requestorId serviceName mbExemptionAndCashCollectionDriverFeeReq mbVendorId isVolunteerReq = recordPayment False mId city driver requestorId (DCommon.mapServiceName serviceName) mbExemptionAndCashCollectionDriverFeeReq mbVendorId isVolunteerReq

---------------------------------------------------------------------
postDriverExemptCash ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Text ->
  Flow APISuccess
postDriverExemptCash mId city driver requestorId = recordPayment True mId city driver requestorId YATRI_SUBSCRIPTION Nothing Nothing False

paymentStatus :: Bool -> DriverFeeStatus
paymentStatus isExempted
  | isExempted = EXEMPTED
  | otherwise = COLLECTED_CASH

recordPaymentLockKey :: Id Common.Driver -> Text
recordPaymentLockKey driverId = "RP:LK:DId:-" <> driverId.getId

recordPayment :: Bool -> ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Text -> ServiceNames -> Maybe Common.ExemptionAndCashCollectionDriverFeeReq -> Maybe Text -> Bool -> Flow APISuccess
recordPayment isExempted merchantShortId opCity reqDriverId requestorId serviceName mbExemptionAndCashCollectionDriverFeeReq mbVendorId isVolunteerReq = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let driverId = cast @Common.Driver @DP.Driver reqDriverId
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <- B.runInReplica (QPerson.findById personId) >>= fromMaybeM (PersonDoesNotExist personId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let isVendorValidationRequired = fromMaybe False transporterConfig.enableVendorCheckForCollectingDues && not isExempted && isVolunteerReq
  when isVendorValidationRequired $ do
    case mbVendorId of
      Nothing -> throwError $ InvalidRequest "vendorId is required."
      Just vendorId -> do
        volunteer <- QVF.findActiveVolunteerByIdAndVendorId (Id requestorId) vendorId
        when (isNothing volunteer) $ throwError $ InvalidRequest "You do not have access to collect cash at this booth"
  Redis.whenWithLockRedis (recordPaymentLockKey reqDriverId) 30 $ do
    -- merchant access checking
    let merchantId = driver.merchantId
    unless (merchant.id == merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
    driverFees <-
      case mbExemptionAndCashCollectionDriverFeeReq of
        Nothing -> findPendingFeesByDriverIdAndServiceName driverId Nothing serviceName
        Just req -> do
          duePaymentIds <- findPendingFeesByDriverIdAndServiceName driverId (Just $ map Id req.paymentIds) serviceName
          let len = length duePaymentIds
          let paymentIdLength = length req.paymentIds
          unless (len == paymentIdLength) $
            throwError $ InvalidRequest "Status of some id is not PAYMENT_OVERDUE."
          return duePaymentIds
    let totalFee = sum $ map (\fee -> fee.govtCharges + fee.platformFee.fee + fee.platformFee.cgst + fee.platformFee.sgst) driverFees
    now <- getCurrentTime
    QDriverInfo.updatePendingPayment False driverId
    QDriverInfo.updateSubscription True driverId
    mapM_ (QDF.updateCollectedPaymentStatus (paymentStatus isExempted) (Just requestorId) now mbVendorId) ((.id) <$> driverFees)
    invoices <- (B.runInReplica . QINV.findActiveManualOrMandateSetupInvoiceByFeeId . (.id)) `mapM` driverFees
    mapM_ (QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE . (.id)) (concat invoices)
    unless isExempted $ do
      mapM_
        ( \dFee -> do
            invoice <- mkInvoice dFee
            QINV.create invoice
        )
        driverFees
      cashCollectionId <- generateGUID
      PostpaidFeeInvoice.createPostpaidFeeInvoice transporterConfig driver cashCollectionId Nothing PostpaidFeeInvoice.PostpaidCash driverFees
    fork "sending dashboard sms - collected cash" $ do
      Sms.sendDashboardSms merchantId merchantOpCityId Sms.CASH_COLLECTED Nothing personId Nothing totalFee
  pure Success
  where
    mkInvoice driverFee = do
      id <- generateGUID
      shortId <- generateShortId
      now <- getCurrentTime
      return $
        INV.Invoice
          { id = Id id,
            invoiceShortId = shortId.getShortId,
            driverFeeId = driverFee.id,
            invoiceStatus = INV.SUCCESS,
            driverId = driverFee.driverId,
            maxMandateAmount = Nothing,
            paymentMode = INV.CASH_COLLECTED_INVOICE,
            bankErrorCode = Nothing,
            bankErrorMessage = Nothing,
            bankErrorUpdatedAt = Nothing,
            lastStatusCheckedAt = Nothing,
            serviceName = driverFee.serviceName,
            merchantId = Just driverFee.merchantId,
            merchantOperatingCityId = driverFee.merchantOperatingCityId,
            updatedAt = now,
            createdAt = now
          }

---------------------------------------------------------------------
postDriverV2ExemptCash ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Text ->
  Common.ServiceNames ->
  Flow APISuccess
postDriverV2ExemptCash mId city driver requestorId serviceName = exemptCashV2 mId city driver requestorId serviceName Nothing

exemptCashV2 :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Text -> Common.ServiceNames -> Maybe Common.ExemptionAndCashCollectionDriverFeeReq -> Flow APISuccess
exemptCashV2 mId city driver requestorId serviceName mbExemptionAndCashCollectionDriverFeeReq = recordPayment True mId city driver requestorId (DCommon.mapServiceName serviceName) mbExemptionAndCashCollectionDriverFeeReq Nothing False

---------------------------------------------------------------------
getDriverInfo ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Bool ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe (Id Common.Driver) ->
  Maybe Text ->
  Maybe Text ->
  Flow Common.DriverInfoRes
getDriverInfo merchantShortId opCity fleetOwnerId mbFleet mbMobileNumber mbMobileCountryCode mbVehicleNumber mbDlNumber mbRcNumber mbEmail mbPersonId mbWalletId mbOperatorBadgeToken = do
  when (isJust mbMobileCountryCode && isNothing mbMobileNumber) $
    throwError $ InvalidRequest "\"mobileCountryCode\" can be used only with \"mobileNumber\""
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  mbPersonIdFromWallet <- forM mbWalletId $ \walletId -> do
    account <- QFinanceAccount.findById (Id walletId) >>= fromMaybeM (InvalidRequest $ "Wallet account not found: " <> walletId)
    unless (account.counterpartyType == Just FinanceAccount.DRIVER && account.accountType == FinanceAccount.Liability) $
      throwError (InvalidRequest $ "WalletId does not belong to a DRIVER Liability account: " <> walletId)
    counterpartyId <- fromMaybeM (InvalidRequest $ "Wallet account missing counterpartyId: " <> walletId) account.counterpartyId
    pure (Id counterpartyId)

  let mbPersonId' = cast @Common.Driver @DP.Person <$> mbPersonId <|> mbPersonIdFromWallet
  when mbFleet $ do
    transporterConfig <-
      getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing
        >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
    target <- case (mbPersonId', mbVehicleNumber, mbMobileNumber) of
      (Just personId, _, _) -> pure $ SGuard.TargetDriver personId
      (_, Just vehicleNumber, _) -> pure $ SGuard.TargetVehicle vehicleNumber
      (_, _, Just mobileNumber) -> do
        mobileNumberDbHash <- getDbHash mobileNumber
        let mobileCountryCode = fromMaybe (P.getCountryMobileCode merchantOpCity.country) (DCommon.appendPlusInMobileCountryCode mbMobileCountryCode)
        person <-
          B.runInReplica $
            QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode mobileNumberDbHash merchant.id DP.DRIVER
              >>= fromMaybeM (PersonDoesNotExist $ mobileCountryCode <> mobileNumber)
        pure $ SGuard.TargetDriver person.id
      _ -> throwError FleetSearchParamNotSupported
    SGuard.guardOnboardingAction transporterConfig (SGuard.ActorFleet (Id fleetOwnerId)) SGuard.View target
  driverWithRidesCount <- case (mbMobileNumber, mbVehicleNumber, mbDlNumber, mbRcNumber, mbEmail, mbPersonId', mbOperatorBadgeToken) of
    (Just mobileNumber, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing) -> do
      mobileNumberDbHash <- getDbHash mobileNumber
      let mobileCountryCode = fromMaybe (P.getCountryMobileCode merchantOpCity.country) (DCommon.appendPlusInMobileCountryCode mbMobileCountryCode)
      B.runInReplica $
        QDriverStats.fetchDriverInfoWithRidesCount merchant merchantOpCity (Just (mobileNumberDbHash, mobileCountryCode)) Nothing Nothing Nothing Nothing Nothing Nothing
          >>= fromMaybeM (PersonDoesNotExist $ mobileCountryCode <> mobileNumber)
    (Nothing, Just vehicleNumber, Nothing, Nothing, Nothing, Nothing, Nothing) -> do
      B.runInReplica $
        QDriverStats.fetchDriverInfoWithRidesCount merchant merchantOpCity Nothing (Just vehicleNumber) Nothing Nothing Nothing Nothing Nothing
          >>= fromMaybeM (VehicleDoesNotExist vehicleNumber)
    (Nothing, Nothing, Just driverLicenseNumber, Nothing, Nothing, Nothing, Nothing) -> do
      dlNumberHash <- getDbHash driverLicenseNumber
      B.runInReplica $
        QDriverStats.fetchDriverInfoWithRidesCount merchant merchantOpCity Nothing Nothing (Just dlNumberHash) Nothing Nothing Nothing Nothing
          >>= fromMaybeM (InvalidRequest "License does not exist.")
    (Nothing, Nothing, Nothing, Just rcNumber, Nothing, Nothing, Nothing) -> do
      rcNumberHash <- getDbHash rcNumber
      B.runInReplica $
        QDriverStats.fetchDriverInfoWithRidesCount merchant merchantOpCity Nothing Nothing Nothing (Just rcNumberHash) Nothing Nothing Nothing
          >>= fromMaybeM (InvalidRequest "Registration certificate does not exist.")
    (Nothing, Nothing, Nothing, Nothing, Just email, Nothing, Nothing) -> do
      B.runInReplica $
        QDriverStats.fetchDriverInfoWithRidesCount merchant merchantOpCity Nothing Nothing Nothing Nothing (Just email) Nothing Nothing
          >>= fromMaybeM (InvalidRequest "Email does not exist.")
    (Nothing, Nothing, Nothing, Nothing, Nothing, Just personId, Nothing) -> do
      B.runInReplica $
        QDriverStats.fetchDriverInfoWithRidesCount merchant merchantOpCity Nothing Nothing Nothing Nothing Nothing (Just personId) Nothing
          >>= fromMaybeM (PersonDoesNotExist $ personId.getId)
    (Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Just operatorBadgeToken) -> do
      B.runInReplica $
        QDriverStats.fetchDriverInfoWithRidesCount merchant merchantOpCity Nothing Nothing Nothing Nothing Nothing Nothing (Just operatorBadgeToken)
          >>= fromMaybeM (PersonDoesNotExist operatorBadgeToken)
    _ -> throwError $ InvalidRequest "Exactly one of query parameters \"mobileNumber\", \"vehicleNumber\", \"dlNumber\", \"rcNumber\", \"email\", \"personId\", \"walletId\", \"operatorBadgeToken\" is required"
  let driverId = driverWithRidesCount.person.id
  mbDriverLicense <- B.runInReplica $ QDriverLicense.findByDriverId driverId
  rcAssociationHistory <- B.runInReplica $ QRCAssociation.findAllByDriverId driverId
  mbAadharAssociationHistory <- B.runInReplica $ QAadhaarCard.findByPrimaryKey driverId
  mbPanCardAssociationHistory <- B.runInReplica $ QDriverPanCard.findByDriverId driverId
  blockHistory <- B.runInReplica $ QDBT.findByDriverId driverId
  driverInfo <- QDI.findById driverId >>= fromMaybeM DriverInfoNotFound

  buildDriverInfoRes driverWithRidesCount mbDriverLicense rcAssociationHistory mbAadharAssociationHistory mbPanCardAssociationHistory blockHistory (fromMaybe 0 driverInfo.drunkAndDriveViolationCount) driverInfo

getDriverFeedbackList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe (Id Common.Driver) ->
  Maybe Text ->
  Maybe Text ->
  Flow Common.GetFeedbackListRes
getDriverFeedbackList merchantShortId opCity mbPersonId mbMobileNumber mbMobileCountryCode = do
  when (isJust mbMobileCountryCode && isNothing mbMobileNumber) $
    throwError $ InvalidRequest "\"mobileCountryCode\" can be used only with \"mobileNumber\""
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let mbPersonId' = cast @Common.Driver @DP.Person <$> mbPersonId
  driverId <- case (mbPersonId', mbMobileNumber) of
    (Just personId, _) -> do
      person <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist $ personId.getId)
      unless (person.merchantId == merchant.id) $ throwError (PersonDoesNotExist $ personId.getId)
      pure personId
    (Nothing, Just mobileNumber) -> do
      mobileNumberDbHash <- getDbHash mobileNumber
      let mobileCountryCode = fromMaybe (P.getCountryMobileCode merchantOpCity.country) (DCommon.appendPlusInMobileCountryCode (T.strip <$> mbMobileCountryCode))
      person <-
        B.runInReplica $
          QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode mobileNumberDbHash merchant.id DP.DRIVER
            >>= fromMaybeM (PersonDoesNotExist $ mobileCountryCode <> mobileNumber)
      pure person.id
    _ -> throwError $ InvalidRequest "Either \"personId\" or \"mobileNumber\" is required"

  feedbacks <- QFeedback.findOtherFeedbacks [] driverId (Just 500)
  ratings <- QRating.findAllRatingsForPersonWithLimitOffset driverId (Just 500)

  let combinedFeedbacks = buildDriverFeedbackAPIEntity feedbacks ratings

  pure $
    Common.GetFeedbackListRes
      { feedbacks = combinedFeedbacks
      }

buildDriverInfoRes ::
  forall m r.
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  QPerson.DriverWithRidesCount ->
  Maybe DriverLicense ->
  [(DriverRCAssociation, VehicleRegistrationCertificate)] ->
  Maybe AadhaarCard ->
  Maybe DriverPanCard ->
  [DTDBT.DriverBlockTransactions] ->
  Int ->
  DriverInformation ->
  m Common.DriverInfoRes
buildDriverInfoRes QPerson.DriverWithRidesCount {..} mbDriverLicense rcAssociationHistory mbAadharAssociationHistory mbPanCardAssociationHistory blockHistory drunkAndDriveViolationCount driverInfo = do
  mobileNumber <- traverse decrypt person.mobileNumber
  let email = person.email
  driverLicenseDetails <- traverse buildDriverLicenseAPIEntity mbDriverLicense
  aadharAssociationDetails <- traverse (buildAadhaarAssociationAPIEntity driverInfo) mbAadharAssociationHistory
  panCardDetails <- traverse (buildPanCardAPIEntity driverInfo) mbPanCardAssociationHistory
  let blockDetails = map buildBlockedListAPIEntity blockHistory
  blockedCount <- B.runInReplica $ QDBT.blockCountByDriverId person.id (Just DTDBT.BLOCK)
  vehicleRegistrationDetails <- traverse buildRCAssociationAPIEntity rcAssociationHistory
  unencryptedMobileNumber <- mapM decrypt person.mobileNumber
  unencryptedAlternateMobileNumber <- mapM decrypt person.alternateMobileNumber
  availableMerchants <- case unencryptedMobileNumber of
    Just mbNumber -> do
      let mobileCountryCode = fromMaybe "+91" person.mobileCountryCode
      mobileNumberHash <- getDbHash mbNumber
      availablePersonWithNumber <- QPerson.findAllMerchantIdByPhoneNo mobileCountryCode mobileNumberHash
      let availableMerchantsId = map (.merchantId) availablePersonWithNumber
      availableMerchantsShortId <- CQM.findAllShortIdById availableMerchantsId
      pure $ map getShortId availableMerchantsShortId
    Nothing -> pure []
  merchantOperatingCity <- CQMOC.findById person.merchantOperatingCityId
  cityVehicleServiceTiers <- CQVST.findAllByMerchantOpCityId person.merchantOperatingCityId Nothing
  driverStats <- runInReplica $ QDriverStats.findById person.id >>= fromMaybeM DriverInfoNotFound
  -- What ops see: the driver's rows with the fleet's and campaigns' locks applied.
  mbWithLocks <- forM vehicle $ \v -> DPLocks.withPreferenceLocks person.merchantOperatingCityId (DPLocks.DriverRecords person info v)
  let mbLocked = snd <$> mbWithLocks
      mbLocks = fst <$> mbWithLocks
  selectedServiceTiers <-
    forM (maybe [] (.selectedServiceTiers) mbLocked) $ \serviceTierType -> do
      let mbServiceTier = find (\vst -> vst.serviceTierType == serviceTierType) cityVehicleServiceTiers
      return $ maybe (show serviceTierType) (.name) mbServiceTier
  whenJust vehicle $ \v -> do
    transporterConfig <-
      getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
        >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
    fork "backfillSelectedServiceTiers" $
      VST.backfillSelectedServiceTiers (ownValue v.selectedServiceTiers) v info transporterConfig person.merchantOperatingCityId
  let serviceTierACThresholds =
        map
          (\DVST.VehicleServiceTier {..} -> airConditionedThreshold)
          (filter (\v -> maybe False (\veh -> veh.variant `elem` v.allowedVehicleVariant) vehicle) cityVehicleServiceTiers)
  let isACAllowedForDriver = checkIfACAllowedForDriver info (catMaybes serviceTierACThresholds)
  let isVehicleACWorking = maybe False (\locked -> locked.airConditioned /= Just False) mbLocked
  cancellationData <- SCR.getCancellationRateData person.merchantOperatingCityId person.id
  -- The locks already read a fleet driver's link and their fleet's lock row: reuse them.
  mbActiveFda <- maybe (B.runInReplica $ QFleetDriver.findByDriverId person.id True) (pure . Just) (mbLocks >>= (.fleetAssociation))
  mbLockedFda <- maybe (DPLocks.lockCashRide info mbActiveFda) (\locks -> pure (DPLocks.withLockedCashRide locks <$> mbActiveFda)) mbLocks
  now <- getCurrentTime
  mbActiveFleetOwnerInfo <- maybe (pure Nothing) (\fda -> B.runInReplica $ QFOI.findByPrimaryKey (Id fda.fleetOwnerId)) mbActiveFda
  driverFleetType <- QFleetDriver.findDriverFleetType info
  activeFleetInfo <- case mbActiveFda of
    Nothing -> pure Nothing
    Just fda -> do
      fleetOwner <- B.runInReplica $ QPerson.findById (Id fda.fleetOwnerId) >>= fromMaybeM (PersonDoesNotExist fda.fleetOwnerId)
      Just <$> buildDriverAssociationInfoFromPerson fleetOwner mbActiveFleetOwnerInfo (Just fda) now
  recentFleetInfo <- case activeFleetInfo of
    Just _ -> pure activeFleetInfo
    Nothing -> do
      allFdas <- B.runInReplica $ QFleetDriver.findAllByDriverIdWithStatus person.id
      mbFda <- maybe (B.runInReplica $ QFleetDriver.findLastEndedByDriverId person.id) (pure . Just) (listToMaybe allFdas)
      case mbFda of
        Nothing -> pure Nothing
        Just fda -> do
          fleetOwner <- B.runInReplica $ QPerson.findById (Id fda.fleetOwnerId) >>= fromMaybeM (PersonDoesNotExist fda.fleetOwnerId)
          fleetOwnerInfo <- B.runInReplica $ QFOI.findByPrimaryKey (Id fda.fleetOwnerId)
          Just <$> buildDriverAssociationInfoFromPerson fleetOwner fleetOwnerInfo (Just fda) now
  operatorInfo <-
    B.runInReplica (QDriverOperator.findByDriverId person.id True) >>= \case
      Nothing -> pure Nothing
      Just doa -> do
        op <- B.runInReplica $ QPerson.findById (Id doa.operatorId) >>= fromMaybeM (PersonDoesNotExist doa.operatorId)
        Just <$> buildDriverAssociationInfoFromPerson op Nothing Nothing now
  mbBankAccount <- QDBA.findByPrimaryKey person.id
  mbGstin <- QDGExtra.findGSTInByDriverId person.id
  mbWalletAccount <- FWallet.getWalletAccountByOwner DRIVER person.id.getId
  let panAadhaarLinkedFlag' = (== DPanCard.PAN_AADHAAR_LINKED) <$> (mbPanCardAssociationHistory >>= (.panAadhaarLinkage))
  let gstinApplicableFlag' = mbGstin <&> \gstin -> gstin.verificationStatus == Documents.VALID
  let bankAccountNumber' = mbBankAccount <&> (.accountId)
  let bankIfsc' = mbBankAccount >>= (.ifscCode)
  let bankVerificationStatus' = mbBankAccount <&> mkBankVerificationStatus
  mbIdentityInfo <- B.runInReplica $ QDII.findByDriverId person.id
  let mbCompanyOwnership = QFleetDriver.companyOwnershipWith info mbActiveFda mbActiveFleetOwnerInfo
  let courtRecord' = (mbIdentityInfo >>= (.courtRecord)) <&> \cr -> Common.CourtRecordResult {result = cr.result, errorMessage = textAsReceived <$> cr.errorMessage}
  let tdsApplicableFlag' = case mbActiveFda of
        Just _ -> isJust (mbActiveFleetOwnerInfo >>= (.tdsRate))
        Nothing -> isJust driverInfo.tdsRate
  pure
    Common.DriverInfoRes
      { driverId = cast @DP.Person @Common.Driver person.id,
        firstName = person.firstName,
        middleName = person.middleName,
        lastName = person.lastName,
        gender = Just $ show person.gender,
        numberOfRides = fromMaybe 0 ridesCount,
        mobileNumber,
        mobileCountryCode = person.mobileCountryCode,
        bundleVersion = person.clientBundleVersion,
        clientVersion = person.clientSdkVersion,
        enabled = info.enabled,
        blocked = info.blocked,
        blockedReason = textAsReceived <$> info.blockedReason,
        blockLiftTime = info.blockExpiryTime,
        verified = info.verified,
        subscribed = info.subscribed,
        onboardingDate = info.lastEnabledOn,
        canDowngradeToSedan = info.canDowngradeToSedan,
        canDowngradeToHatchback = info.canDowngradeToHatchback,
        canDowngradeToTaxi = info.canDowngradeToTaxi,
        canSwitchToRental = maybe (ownValue info.canSwitchToRental) (.canSwitchToRental) mbLocked,
        canSwitchToInterCity = maybe (ownValue info.canSwitchToInterCity) (.canSwitchToInterCity) mbLocked,
        canSwitchToIntraCity = maybe (ownValue info.canSwitchToIntraCity) (.canSwitchToIntraCity) mbLocked,
        isPetModeEnabled = Just info.isPetModeEnabled,
        tripDistanceMinThreshold = info.tripDistanceMinThreshold,
        tripDistanceMaxThreshold = info.tripDistanceMaxThreshold,
        maxPickupRadius = info.maxPickupRadius,
        isSilentModeEnabled = info.isSilentModeEnabled,
        vehicleNumber = vehicle <&> (.registrationNo),
        selectedServiceTiers,
        driverLicenseDetails,
        vehicleRegistrationDetails,
        aadharAssociationDetails,
        panCardDetails,
        rating = driverStats.rating,
        alternateNumber = unencryptedAlternateMobileNumber,
        availableMerchants = availableMerchants,
        merchantOperatingCity = merchantOperatingCity <&> (.city),
        blockStateModifier = info.blockStateModifier,
        currentAcOffReportCount = maybe 0 round info.airConditionScore,
        totalAcRestrictionUnblockCount = info.acRestrictionLiftCount,
        lastACStatusCheckedAt = info.lastACStatusCheckedAt,
        currentACStatus = isACAllowedForDriver && isVehicleACWorking,
        downgradeReason = textAsReceived <$> (vehicle >>= (.downgradeReason)),
        assignedCount = (.assignedCount) <$> cancellationData,
        cancelledCount = (.cancelledCount) <$> cancellationData,
        cancellationRate = (.cancellationRate) <$> cancellationData,
        windowSize = (.windowSize) <$> cancellationData,
        lifetimeRidesCancelled = driverStats.ridesCancelled,
        lifetimeRidesAssigned = driverStats.totalRidesAssigned,
        lifetimeCancellationRate = do
          cancelled <- driverStats.ridesCancelled
          assigned <- driverStats.totalRidesAssigned
          guard (assigned > 0)
          pure (div (cancelled * 100) assigned),
        blockedDueToRiderComplains = not isACAllowedForDriver,
        driverTag = fmap Yudhishthira.removeTagExpiry <$> person.driverTag,
        driverTagObject = fmap Yudhishthira.convertToTagObject <$> person.driverTag,
        blockedInfo = blockDetails,
        blockCount = Just (length blockedCount),
        email,
        softBlockStiers = info.softBlockStiers >>= (pure . map show),
        softBlockExpiryTime = info.softBlockExpiryTime,
        softBlockReasonFlag = info.softBlockReasonFlag,
        lastActivityDate = Just info.updatedAt,
        createdAt = Just info.createdAt,
        reactVersion = person.reactBundleVersion,
        driverMode = info.mode,
        lastOfflineTime = info.lastOfflineTime,
        drunkAndDriveViolationCount,
        onboardingAs = castOnboardingAs <$> info.onboardingAs,
        onboardingType = Just (show (QFleetDriver.driverOnboardingType info driverFleetType)),
        fleetType = DRegV2.castFleetTypeToDomain <$> driverFleetType,
        companyOwnership = DCommon.castDriverCompanyOwnership <$> mbCompanyOwnership,
        activeFleetInfo,
        recentFleetInfo,
        operatorInfo,
        panAadhaarLinkedFlag = panAadhaarLinkedFlag',
        gstinApplicableFlag = gstinApplicableFlag',
        tdsApplicableFlag = Just tdsApplicableFlag',
        walletId = (\acc -> acc.id.getId) <$> mbWalletAccount,
        bankAccountNumber = bankAccountNumber',
        bankIfsc = bankIfsc',
        bankVerificationStatus = bankVerificationStatus',
        upiId = driverInfo.payoutVpa,
        courtRecord = courtRecord',
        approved = driverInfo.approved,
        disabledReasonFlag = castDisabledReasonFlag <$> driverInfo.disabledReasonFlag,
        enableCashRide = Just $ QFleetDriver.effectiveEnableCashRide now (ownValue info.enableCashRide) mbLockedFda (mbActiveFleetOwnerInfo >>= (.enableCashRide)),
        specialLocWarriorInfo =
          Common.SpecialLocWarriorInfo
            { isSpecialLocWarrior = driverInfo.isSpecialLocWarrior,
              preferredPrimarySpecialLocId = driverInfo.preferredPrimarySpecialLocId,
              preferredSecondarySpecialLocIds = driverInfo.preferredSecondarySpecialLocIds
            }
      }
  where
    buildDriverAssociationInfoFromPerson :: DP.Person -> Maybe DFOI.FleetOwnerInformation -> Maybe FDA.FleetDriverAssociation -> UTCTime -> m Common.DriverAssociationInfo
    buildDriverAssociationInfoFromPerson p mbFoi mbFda now = do
      mob <- traverse decrypt p.mobileNumber
      pure
        Common.DriverAssociationInfo
          { personId = cast @DP.Person @Dashboard.Common.Person p.id,
            name = Just $ p.firstName <> maybe "" (" " <>) p.lastName,
            mobileCountryCode = p.mobileCountryCode,
            mobileNumber = mob,
            fleetName = mbFoi >>= (.fleetName),
            verified = (.verified) <$> mbFoi,
            enabled = (.enabled) <$> mbFoi,
            isActive = maybe False (.isActive) mbFda,
            isAssociated = maybe False (\fda -> maybe False (> now) fda.associatedTill) mbFda,
            associatedTill = mbFda >>= (.associatedTill),
            requestReason = mbFda >>= (.requestReason),
            responseReason = mbFda >>= (.responseReason),
            requestedBy = DCommon.castRequestedBy . QFleetDriver.fleetLinkRequestedBy <$> mbFda,
            consentGiven = mbFda >>= QFleetDriver.fleetConsentGiven
          }

    castOnboardingAs :: DI.OnboardingAs -> Common.OnboardingAs
    castOnboardingAs = \case
      DI.FLEET_DRIVER -> Common.FLEET_DRIVER
      DI.INDIVIDUAL -> Common.INDIVIDUAL

    castDisabledReasonFlag :: DI.DisabledReasonFlag -> Common.DisabledReasonFlag
    castDisabledReasonFlag = \case
      DI.FleetDisabled -> Common.FleetDisabled
      DI.AdminDisabled -> Common.AdminDisabled
      DI.DriverDisabled -> Common.DriverDisabled

buildAadhaarAssociationAPIEntity :: EncFlow m r => DriverInformation -> AadhaarCard -> m Common.AadhaarAssociationAPIEntity
buildAadhaarAssociationAPIEntity driverInfo AadhaarCard {..} = do
  decryptedAadhaarNumber <- traverse decrypt driverInfo.aadhaarNumber
  pure
    Common.AadhaarAssociationAPIEntity
      { nameOnCard = nameOnCard,
        driverGender = driverGender,
        driverDob = dateOfBirth,
        aadharNumber = decryptedAadhaarNumber,
        address = address,
        verificationStatus = castVerificationStatus verificationStatus,
        createdAt = createdAt,
        updatedAt = updatedAt
      }

buildPanCardAPIEntity :: EncFlow m r => DriverInformation -> DriverPanCard -> m Common.PanCardAPIEntity
buildPanCardAPIEntity _driverInfo DriverPanCard {..} = do
  decryptedPanCardNumber <- decrypt panCardNumber
  pure
    Common.PanCardAPIEntity
      { panCardNumber = Just decryptedPanCardNumber,
        verificationStatus = castVerificationStatus verificationStatus,
        driverDob = driverDob,
        driverName = driverName,
        driverNameOnGovtDB = driverNameOnGovtDB,
        verifiedBy = verifiedBy
      }

buildDriverFeedbackAPIEntity :: [DFeedback.Feedback] -> [DRating.Rating] -> [Common.DriverFeedbackAPIEntity]
buildDriverFeedbackAPIEntity feedbacks ratings =
  let feedbacksByRide = M.fromListWith (++) [(DFeedback.rideId fb, [fb]) | fb <- feedbacks]
      ratingMap = M.fromList [(DRating.rideId rating, rating) | rating <- ratings]
      hasContent mbText mbDetails =
        (isJust mbText && mbText /= Just "") || (isJust mbDetails && mbDetails /= Just "")
      fromFeedbacks =
        mapMaybe
          ( \(rideId, fbs) ->
              case fbs of
                [] -> Nothing
                (firstFb : _) ->
                  let badges = filter (not . T.null) $ map (\fb -> getField @"badge" (fb :: DFeedback.Feedback)) fbs
                      combinedBadges = T.intercalate ", " badges
                      mbRatingDetails = M.lookup rideId ratingMap >>= DRating.feedbackDetails
                      feedbackText = if T.null combinedBadges then Nothing else Just combinedBadges
                      entity =
                        Common.DriverFeedbackAPIEntity
                          { rideId = cast rideId,
                            createdAt = getField @"createdAt" (firstFb :: DFeedback.Feedback),
                            feedbackText = textAsReceived <$> feedbackText,
                            feedbackDetails = textAsReceived <$> mbRatingDetails
                          }
                   in if hasContent feedbackText mbRatingDetails
                        then Just entity
                        else Nothing
          )
          (M.toList feedbacksByRide)

      fromRatingsOnly =
        mapMaybe
          ( \rating ->
              case (M.lookup (DRating.rideId rating) feedbacksByRide, DRating.feedbackDetails rating) of
                (Nothing, Just details)
                  | details /= "" ->
                    Just $
                      Common.DriverFeedbackAPIEntity
                        { rideId = cast (DRating.rideId rating),
                          createdAt = DRating.createdAt rating,
                          feedbackText = Nothing,
                          feedbackDetails = Just (textAsReceived details)
                        }
                _ -> Nothing
          )
          ratings
   in fromFeedbacks ++ fromRatingsOnly

buildDriverLicenseAPIEntity :: EncFlow m r => DriverLicense -> m Common.DriverLicenseAPIEntity
buildDriverLicenseAPIEntity DriverLicense {..} = do
  licenseNumber' <- decrypt licenseNumber
  pure
    Common.DriverLicenseAPIEntity
      { driverLicenseId = cast @DriverLicense @Common.DriverLicense id,
        documentImageId1 = cast @Image @Common.Image documentImageId1,
        documentImageId2 = (cast @Image @Common.Image) <$> documentImageId2,
        licenseNumber = licenseNumber',
        verificationStatus = castVerificationStatus verificationStatus,
        ..
      }

buildBlockedListAPIEntity :: DTDBT.DriverBlockTransactions -> Common.DriverBlockTransactions
buildBlockedListAPIEntity DTDBT.DriverBlockTransactions {..} =
  Common.DriverBlockTransactions
    { blockedBy = show blockedBy,
      blockReasonFlag = show <$> blockReasonFlag,
      blockReason = textAsReceived <$> blockReason,
      actionType = toCommonActionType <$> actionType,
      ..
    }

toCommonActionType :: DTDBT.ActionType -> Common.ActionType
toCommonActionType = \case
  DTDBT.BLOCK -> Common.BLOCK
  DTDBT.UNBLOCK -> Common.UNBLOCK

buildRCAssociationAPIEntity ::
  (EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  (DriverRCAssociation, VehicleRegistrationCertificate) ->
  m Common.DriverRCAssociationAPIEntity
buildRCAssociationAPIEntity (dra, vehicleRC) = do
  dims <- rcDims dra.driverId vehicleRC
  details <- buildVehicleRCAPIEntity dims vehicleRC
  pure Common.DriverRCAssociationAPIEntity {associatedOn = dra.associatedOn, associatedTill = dra.associatedTill, isRcActive = dra.isRcActive, details}

buildVehicleRCAPIEntity :: EncFlow m r => (Maybe DVO.VehicleOwnership, Maybe DFO.VehicleType) -> VehicleRegistrationCertificate -> m Common.VehicleRegistrationCertificateAPIEntity
buildVehicleRCAPIEntity (ownership, rcVehicleTypeDim) VehicleRegistrationCertificate {..} = do
  certificateNumber' <- decrypt certificateNumber
  pure
    Common.VehicleRegistrationCertificateAPIEntity
      { registrationCertificateId = cast @VehicleRegistrationCertificate @Common.VehicleRegistrationCertificate id,
        documentImageId = cast @Image @Common.Image documentImageId,
        certificateNumber = certificateNumber',
        verificationStatus = castVerificationStatus verificationStatus,
        vehicleVariant = DCommon.castVehicleVariantDashboard vehicleVariant,
        vehicleOwnership = ownership,
        vehicleType = DCommon.castDriverVehicleType <$> rcVehicleTypeDim,
        ..
      }

castVerificationStatus :: Documents.VerificationStatus -> Common.VerificationStatus
castVerificationStatus = \case
  Documents.PENDING -> Common.PENDING
  Documents.VALID -> Common.VALID
  Documents.MANUAL_VERIFICATION_REQUIRED -> Common.MANUAL_VERIFICATION_REQUIRED
  Documents.INVALID -> Common.INVALID
  Documents.UNAUTHORIZED -> Common.UNAUTHORIZED
  Documents.PULL_REQUIRED -> Common.PENDING

---------------------------------------------------------------------
postDriverUnlinkVehicle ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Flow APISuccess
postDriverUnlinkVehicle merchantShortId opCity reqDriverId = do
  merchant <- findMerchantByShortId merchantShortId

  let driverId = cast @Common.Driver @DP.Driver reqDriverId
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <-
    QPerson.findById personId
      >>= fromMaybeM (PersonDoesNotExist personId.getId)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)

  SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.UnlinkVehicle (SGuard.TargetDriver personId) $ do
    DomainRC.deactivateCurrentRC transporterConfig personId
    unless (transporterConfig.unifiedOnboardingFlagsRecompute == Just True) $
      Analytics.updateEnabledVerifiedStateWithAnalytics Nothing transporterConfig driverId False Nothing
  logTagInfo "dashboard -> unlinkVehicle : " (show personId)
  pure Success

---------------------------------------------------------------------
postDriverEndRCAssociation ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Flow APISuccess
postDriverEndRCAssociation merchantShortId opCity reqDriverId = do
  -- API should be deprecated
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let driverId = cast @Common.Driver @DP.Driver reqDriverId
  let personId = cast @Common.Driver @DP.Person reqDriverId

  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)

  associations <- QRCAssociation.findAllLinkedByDriverId personId
  mVehicleRCs <- RCQuery.findById `mapM` ((.rcId) <$> associations)
  let mVehicleRC = listToMaybe (catMaybes mVehicleRCs)

  SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.UnlinkVehicle (SGuard.TargetDriver personId) $ do
    case mVehicleRC of
      Just vehicleRC -> do
        rcNo <- decrypt vehicleRC.certificateNumber
        void $ DomainRC.deleteRC (personId, merchant.id, merchantOpCityId) (DomainRC.DeleteRCReq {rcNo}) True
      Nothing -> throwError (InvalidRequest "No linked RC  to driver")
    unless (transporterConfig.unifiedOnboardingFlagsRecompute == Just True) $
      Analytics.updateEnabledVerifiedStateWithAnalytics Nothing transporterConfig driverId False Nothing
  logTagInfo "dashboard -> endRCAssociation : " (show personId)
  pure Success

---------------------------------------------------------------------
postDriverDeleteAadhaar ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Flow APISuccess
postDriverDeleteAadhaar merchantShortId opCity reqDriverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let driverId = cast @Common.Driver @DP.Driver reqDriverId
  let personId = cast @Common.Driver @DP.Person reqDriverId

  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)

  -- Check if Aadhaar Card exists
  mbAadhaarCard <- B.runInReplica $ QAadhaarCard.findByPrimaryKey personId
  unless (isJust mbAadhaarCard) $ throwError (InvalidRequest "Aadhaar Card does not exist for this driver")

  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.UnlinkDocument (SGuard.TargetDriver personId) $ do
    QAadhaarCard.deleteByPersonId personId
    QDriverInfo.updateAadhaarNumber Nothing driverId
    unless (transporterConfig.unifiedOnboardingFlagsRecompute == Just True) $
      Analytics.updateEnabledVerifiedStateWithAnalytics Nothing transporterConfig driverId False (Just False)
  logTagInfo "dashboard -> deleteAadhaar : " (show personId)
  pure Success

---------------------------------------------------------------------
postDriverDeletePanCard ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Flow APISuccess
postDriverDeletePanCard merchantShortId opCity reqDriverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let driverId = cast @Common.Driver @DP.Driver reqDriverId
  let personId = cast @Common.Driver @DP.Person reqDriverId

  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)

  -- Check if Pan Card exists
  mbPanCard <- B.runInReplica $ QDriverPanCard.findByDriverId personId
  unless (isJust mbPanCard) $ throwError (InvalidRequest "Pan Card does not exist for this driver")

  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.UnlinkDocument (SGuard.TargetDriver personId) $ do
    QDriverPanCard.deleteByDriverId personId
    QDriverInfo.updatePanNumber Nothing driverId
    unless (transporterConfig.unifiedOnboardingFlagsRecompute == Just True) $
      Analytics.updateEnabledVerifiedStateWithAnalytics Nothing transporterConfig driverId False (Just False)
  logTagInfo "dashboard -> deletePanCard : " (show personId)
  pure Success

---------------------------------------------------------------------
postDriverAddVehicle ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Common.AddVehicleReq ->
  Flow APISuccess
postDriverAddVehicle merchantShortId opCity reqDriverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person reqDriverId
  requestor <-
    QPerson.findById personId
      >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- driverStats <- runInReplica $ QDriverStats.findById personId >>= fromMaybeM DriverInfoNotFound

  -- merchant access checking
  let merchantId = requestor.merchantId
  unless (merchant.id == merchantId && merchantOpCityId == requestor.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  runRequestValidation (Common.validateAddVehicleReq transporterConfig.preProcessDocumentIdentifiers) req

  let skipVehicleCreationAndOffline = transporterConfig.requiresOnboardingInspection == Just True || DCommon.checkFleetOwnerRole requestor.role
  unless skipVehicleCreationAndOffline $ do
    isOnRide <- QDriverInfo.findByDriverIdActiveRide (cast personId)
    when (isJust isOnRide) $ throwError RCVehicleOnRide

  when (requestor.role == DP.DRIVER) $ do
    mbLinkedVehicle <- QVehicle.findById personId
    whenJust mbLinkedVehicle $ \_ -> throwError VehicleAlreadyLinked

    allLinkedRCs <- QRCAssociation.findAllLinkedByDriverId personId
    rcs <- RCQuery.findAllById (map (.rcId) allLinkedRCs)
    let validLinkedRCs = filter (\rc -> rc.verificationStatus /= Documents.INVALID) rcs
    unless (length validLinkedRCs < transporterConfig.rcLimit) $ throwError (RCLimitReached transporterConfig.rcLimit)

  whenJust req.driverName $ \driverName -> do
    let updDriver = requestor {DP.firstName = driverName} :: DP.Person
    QPerson.updatePersonRec personId updDriver

  -- Validate request --
  rcValidationRules <- findByCityId requestor.merchantOperatingCityId
  failures <- case rcValidationRules of
    Nothing -> pure []
    Just rules -> do
      let rcValidationReq = DomainRC.RCValidationReq {mYManufacturing = req.mYManufacturing, fuelType = req.fuelType, vehicleClass = Just req.vehicleClass, manufacturer = Just req.make, model = Just req.model}
      DomainRC.validateRCResponse requestor.merchantOperatingCityId rcValidationReq rules (fromMaybe ENGLISH requestor.language)
  -- Create RC for vehicle before verifying it
  let mbFleetOwnerId = bool Nothing (Just $ requestor.id.getId) (DCommon.checkFleetOwnerRole requestor.role)

  now <- getCurrentTime
  mbRC <- RCQuery.findLastVehicleRCWrapper req.registrationNo
  whenJust mbRC $ \rc -> do
    when (rc.isBlocked == Just True) $ throwError RCBlocked
    when (DCommon.checkFleetOwnerRole requestor.role) $ do
      Driver.checkRCAssociationForFleet personId.getId rc
      RCQuery.updateFleetOwnerId mbFleetOwnerId rc.id
      when (isNothing rc.fleetOwnerId && transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics) $ do
        keyExists <- isJust <$> Redis.get @Int (AnalyticsExtra.makeFleetAnalyticsKey requestor.id.getId AnalyticsExtra.ACTIVE_VEHICLE_COUNT)
        when keyExists $
          QRCAssociation.findActiveAssociationByRC rc.id True >>= mapM_ \activeAssoc ->
            Analytics.incrementFleetOwnerAnalyticsActiveVehicleCount transporterConfig mbFleetOwnerId activeAssoc.driverId
    createRCAssociationIfNotExists personId requestor.role rc transporterConfig now
    throwError $ InvalidRequest "RC already exists for this vehicle number, please activate."

  let createRCInput = createRCInputFromVehicle req mbFleetOwnerId
      expiryFailures = getExpiryFailures transporterConfig createRCInput now
      allFailures = failures <> expiryFailures
  rcConfig <-
    listToMaybe
      <$> DocConfigs.findDocConfigs
        DocConfigs.DocConfigContext
          { merchantOperatingCityId = merchantOpCityId,
            requestorId = maybe personId Id mbFleetOwnerId,
            docsRequired = DocConfigs.Vehicle,
            documentType = Just ODC.VehicleRegistrationCertificate,
            vehicleCategory = Just (fromMaybe DVCategory.CAR createRCInput.vehicleCategory)
          }
      >>= fromMaybeM (DocumentVerificationConfigNotFound merchantOpCityId.getId (show ODC.VehicleRegistrationCertificate))
  mbNewRC <- buildRC merchant.id merchantOpCityId rcConfig createRCInput allFailures
  case mbNewRC of
    Just builtRC -> do
      let newRC = builtRC {DVehicleRegistrationCertificate.verified = Just True, DVehicleRegistrationCertificate.approved = Just True} :: VehicleRegistrationCertificate
      let isInvalid = newRC.verificationStatus == Documents.INVALID
      when (isInvalid && null newRC.failedRules) $
        throwError
          ( InvalidRequest $
              fromMaybe
                ("No valid mapping found for (vehicleClass: " <> req.vehicleClass <> ", manufacturer: " <> req.make <> " and model: " <> req.model <> ")")
                newRC.rejectReason
          )
      RCQuery.upsert newRC
      createRCAssociationIfNotExists personId requestor.role newRC transporterConfig now

      unless isInvalid $ do
        createReminder ODC.VehicleRegistrationCertificate personId merchant.id merchantOpCityId (Just newRC.id.getId) (Just newRC.fitnessExpiry) Nothing
        whenJust newRC.pucExpiry $ \pucExpiry ->
          createReminder ODC.VehiclePUC personId merchant.id merchantOpCityId (Just newRC.id.getId) (Just pucExpiry) Nothing
        whenJust newRC.permitExpiry $ \permitExpiry ->
          createReminder ODC.VehiclePermit personId merchant.id merchantOpCityId (Just newRC.id.getId) (Just permitExpiry) Nothing
        whenJust newRC.insuranceValidity $ \insuranceValidity ->
          createReminder ODC.VehicleInsurance personId merchant.id merchantOpCityId (Just newRC.id.getId) (Just insuranceValidity) Nothing
        cityVehicleServiceTiers <- CQVST.findAllByMerchantOpCityId merchantOpCityId Nothing
        -- as we create new rc, need to pass onboard inspection before activate rc and create vehicle
        unless skipVehicleCreationAndOffline $ do
          driverInfo' <- QDriverInfo.findById personId >>= fromMaybeM DriverInfoNotFound
          let vehicle = makeFullVehicleFromRC cityVehicleServiceTiers driverInfo' requestor merchant.id req.registrationNo newRC merchantOpCityId now req.vehicleTags
          QVehicle.create vehicle
          fork "applyFleetSettings" $ FDS.applyFleetSettings False cityVehicleServiceTiers requestor vehicle
          DDriverMode.forceDriverOfflineOnVehicleChange personId transporterConfig driverInfo'
          when (vehicle.variant == DV.SUV) $
            QDriverInfo.updateDriverDowngradeForSuv transporterConfig.canSuvDowngradeToHatchback transporterConfig.canSuvDowngradeToTaxi personId
      logTagInfo "dashboard -> addVehicle : " (show personId)
    Nothing -> throwError $ InvalidRequest "Registration Number is empty"
  pure Success
  where
    createRCAssociationIfNotExists :: Id DP.Person -> DP.Role -> VehicleRegistrationCertificate -> DTC.TransporterConfig -> UTCTime -> Flow ()
    createRCAssociationIfNotExists personId requestorRole rc transporterConfig now = do
      case requestorRole of
        DP.DRIVER -> do
          mbAssoc <- QRCAssociation.findLinkedByRCIdAndDriverId personId rc.id now
          when (isNothing mbAssoc) $ do
            SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.LinkVehicle (SGuard.TargetVehicleById rc.id) $
              createDriverRCAssociationIfPossible transporterConfig personId rc
        role | DCommon.checkFleetOwnerRole role -> do
          Driver.checkRCAssociationForFleet personId.getId rc
          mbFleetAssoc <- FRCAssoc.findLinkedByRCIdAndFleetOwnerId personId rc.id now
          when (isNothing mbFleetAssoc) $ do
            SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.LinkVehicle (SGuard.TargetFleetVehicleById rc.id) $
              createFleetRCAssociationIfPossible transporterConfig personId rc
        _ -> pure ()

createRCInputFromVehicle :: Common.AddVehicleReq -> Maybe Text -> CreateRCInput
createRCInputFromVehicle req@Common.AddVehicleReq {..} mbFleetOwnerId =
  CreateRCInput
    { registrationNumber = Just registrationNo,
      fitnessUpto = Nothing,
      fleetOwnerId = mbFleetOwnerId,
      vehicleCategory = req.vehicleCategory,
      airConditioned,
      oxygen,
      ventilator,
      documentImageId = "",
      documentImageId2 = Nothing,
      vehicleClass = Just vehicleClass,
      vehicleClassCategory = Nothing,
      insuranceValidity = Nothing,
      seatingCapacity = capacity,
      permitValidityUpto = Nothing,
      pucValidityUpto = Nothing,
      manufacturer = Just make,
      manufacturerModel = Just model,
      bodyType = Nothing,
      fuelType = energyType,
      mYManufacturing = mYManufacturing,
      color = Just colour,
      dateOfRegistration = req.dateOfRegistration,
      vehicleModelYear = req.vehicleModelYear,
      grossVehicleWeight = Nothing,
      unladdenWeight = Nothing,
      rcVehicleType = Nothing
    }

---------------------------------------------------------------------
postDriverSetRCStatus ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Common.RCStatusReq ->
  Flow APISuccess
postDriverSetRCStatus merchantShortId opCity reqDriverId Common.RCStatusReq {..} = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  SGuard.withOnboardingAction transporterConfig SGuard.None (if isActivate then SGuard.ActivateVehicle else SGuard.DeactivateVehicle) (SGuard.TargetDriverVehicle personId rcNo) $
    DomainRC.linkRCStatus (personId, merchant.id, merchantOpCityId) DomainRC.DashboardOps (DomainRC.RCStatusReq {supportsTakeoverPhoto = Nothing, ..})

---------------------------------------------------------------------
postDriverExemptDriverFee ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Text ->
  Common.ServiceNames ->
  Common.ExemptionAndCashCollectionDriverFeeReq ->
  Flow APISuccess
postDriverExemptDriverFee mId city driver requestorId serviceName req = do
  if req.isExempt
    then exemptCashV2 mId city driver requestorId serviceName (Just req)
    else collectCashV2 mId city driver requestorId serviceName (Just req) Nothing False
