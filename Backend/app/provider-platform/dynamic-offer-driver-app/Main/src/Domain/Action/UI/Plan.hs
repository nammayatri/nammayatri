{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Plan where

import Data.List (intersect, nub, nubBy)
import qualified Data.List as DL
import qualified Data.Map as M
import Data.Maybe (fromJust, listToMaybe)
import Data.OpenApi (ToSchema (..))
import qualified Data.Text as T
import qualified Data.Time as DT
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Domain.Action.Dashboard.Common as DCommon
import qualified Domain.Types.Common as DTC
import qualified Domain.Types.ConditionalCharges as Fields
import qualified Domain.Types.DriverFee as DF
import qualified Domain.Types.DriverInformation as DI
import Domain.Types.DriverPlan
import qualified Domain.Types.DriverStats as Fields
import qualified Domain.Types.Extra.ConditionalCharges as DCCE
import qualified Domain.Types.FarePolicy as DFP
import qualified Domain.Types.FareProduct as Fields
import qualified Domain.Types.Invoice as Domain
import qualified Domain.Types.Invoice as INV
import qualified Domain.Types.Mandate as DM
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantMessage as MessageKey
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as SP
import Domain.Types.Plan as P
import qualified Domain.Types.PlanTranslation as Fields
import qualified Domain.Types.PlatformFeeSlab as Fields
import Domain.Types.SubscriptionConfig
import qualified Domain.Types.SubscriptionConfig as SubsConfig
import qualified Domain.Types.SubscriptionPurchase as DSP
import Domain.Types.TransporterConfig (OldDuesDiscount, TransporterConfig)
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleCategory as DVC
import qualified Domain.Types.VehicleVariant as Vehicle
import qualified Domain.Types.VendorFee as Fields
import Environment
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Beam.Functions as B
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Payment.Interface.Types as Payment
import Kernel.External.Types (Language (ENGLISH))
import qualified Kernel.Storage.Clickhouse.Config as CH
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common hiding (id)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Storage.Queries.PaymentOrder as SOrder
import qualified Lib.Queries.SpecialLocation as QSpecialLocation
import qualified Lib.Types.SpecialLocation as SL
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.DriverFee (calcNumRides, calculatePlatformFeeAttr, getPaymentModeAndVehicleCategoryKey, getStartTimeAndEndTimeRange, mkCachedKeyTotalRidesByDriverId, roundToHalf)
import qualified SharedLogic.DriverPreferenceLocks as DPLocks
import qualified SharedLogic.Finance.ApplyOldDuesDiscount as OldDuesDiscount
import SharedLogic.Finance.OldDuesDiscount (activeOldDuesDiscount)
import SharedLogic.Finance.Prepaid (counterpartyDriver, counterpartyFleetOwner, getPrepaidBalanceByOwner, handleSubscriptionExpiry)
import qualified SharedLogic.Finance.SubscriptionPurchase as SubscriptionPurchaseSvc
import SharedLogic.Finance.WalletAccount (isDriverWalletSubscriptionCity, isFleetWalletSubscriptionCity)
import qualified SharedLogic.Merchant as SMerchant
import SharedLogic.Payment
import qualified SharedLogic.Payment as SPayment
import qualified Storage.CachedQueries.FarePolicy as CQFP
import qualified Storage.CachedQueries.FareProduct as CQFareProduct
import qualified Storage.CachedQueries.Plan as QPD
import qualified Storage.CachedQueries.PlanExtra as QPDE
import qualified Storage.CachedQueries.PlanTranslation as CQPTD
import qualified Storage.CachedQueries.PlatformFeeSlab as CQPlatformFeeSlab
import qualified Storage.CachedQueries.SubscriptionConfig as CQSC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.ConditionalCharges as QConditionalCharges
import Storage.Queries.DriverFee as QDF
import qualified Storage.Queries.DriverInformation as DI
import qualified Storage.Queries.DriverPlan as QDPlan
import qualified Storage.Queries.DriverStats as QDS
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.Invoice as QINV
import qualified Storage.Queries.Mandate as QM
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PlanExtra as QPlanExtra
import qualified Storage.Queries.SubscriptionPurchase as QSP
import qualified Storage.Queries.SubscriptionPurchaseExtra as QSPE
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VendorFee as QVF
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Notifications
import Tools.Payment as Payment

---------------------------------------------------------------------------------------------------------
--------------------------------------- Request & Response Types ----------------------------------------
---------------------------------------------------------------------------------------------------------

data PlanListAPIRes = PlanListAPIRes
  { list :: [PlanEntity],
    subscriptionStartTime :: UTCTime,
    isLocalized :: Maybe Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data PlanEntity = PlanEntity
  { id :: Text,
    name :: Text,
    description :: Text,
    planFareBreakup :: [PlanFareBreakup],
    freeRideCount :: Int,
    frequency :: Text,
    offers :: [OfferEntity],
    paymentMode :: PaymentMode,
    totalPlanCreditLimit :: Money,
    currentDues :: HighPrecMoney,
    autopayDues :: HighPrecMoney,
    dueBoothCharges :: HighPrecMoney,
    totalPlanCreditLimitWithCurrency :: PriceAPIEntity,
    currentDuesWithCurrency :: PriceAPIEntity,
    autopayDuesWithCurrency :: PriceAPIEntity,
    dueBoothChargesWithCurrency :: PriceAPIEntity,
    validInDays :: Int,
    dues :: [DriverDuesEntity],
    coinEntity :: Maybe CoinEntity,
    bankErrors :: [ErrorEntity],
    cancellationPenalties :: [CancellationPenaltyInformation],
    airportRideSubscription :: Maybe HighPrecMoney,
    airportRideSubscriptionByTier :: Maybe [ServiceTierRideSubscription],
    mahilaShaktiRideSubscription :: Maybe HighPrecMoney,
    remainingPlanCreditLimit :: Maybe HighPrecMoney,
    planBaseAmount :: HighPrecMoney,
    -- | Payments and dues live on the Wallet page (the subscription is collected from the wallet).
    isSubscriptionWalletManaged :: Maybe Bool,
    -- | The city's old-dues discount campaign (percentage, dues before which date, clear by which date), when it
    --   is running and the driver has dues it discounted; for the app's "clear your old dues before …" offer.
    oldDuesDiscountOffer :: Maybe OldDuesDiscount
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data ErrorEntity = ErrorEntity
  { message :: Text,
    code :: Text,
    amount :: HighPrecMoney,
    amountWithCurrency :: PriceAPIEntity
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data PlanFareBreakup = PlanFareBreakup
  { component :: Text,
    amount :: HighPrecMoney,
    amountWithCurrency :: PriceAPIEntity
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data OfferEntity = OfferEntity
  { title :: Maybe Text,
    description :: Maybe Text,
    tnc :: Maybe Text,
    offerId :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data CurrentPlanRes = CurrentPlanRes
  { currentPlanDetails :: Maybe PlanEntity,
    mandateDetails :: Maybe MandateDetailsEntity,
    orderId :: Maybe (Id DOrder.PaymentOrder),
    lastPaymentType :: Maybe PaymentType,
    autoPayStatus :: Maybe DI.DriverAutoPayStatus,
    subscribed :: Bool,
    planRegistrationDate :: Maybe UTCTime,
    latestAutopayPaymentDate :: Maybe UTCTime,
    latestManualPaymentDate :: Maybe UTCTime,
    validity :: Maybe UTCTime,
    subscriptionPurchaseStatus :: Maybe DSP.SubscriptionPurchaseStatus,
    isEligibleForCharge :: Maybe Bool,
    isLocalized :: Maybe Bool,
    payoutVpa :: Maybe Text,
    askForPlanSwitchByCity :: Bool,
    askForPlanSwitchByVehicle :: Bool,
    safetyPlusData :: Maybe SafetyPlusData
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data CoinEntity = CoinEntity
  { coinDiscountUpto :: HighPrecMoney,
    coinDiscountUptoWithCurrency :: PriceAPIEntity
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data PaymentType = CLEAR_DUE | AUTOPAY_REGISTRATION deriving (Generic, ToJSON, FromJSON, ToSchema)

data PlanSubscribeRes = PlanSubscribeRes
  { orderId :: Id DOrder.PaymentOrder,
    orderResp :: Payment.CreateOrderResp
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data MandateDetailsEntity = MandateDetails
  { status :: DM.MandateStatus,
    startDate :: UTCTime,
    endDate :: UTCTime,
    mandateId :: Text,
    payerVpa :: Maybe Text,
    payerApp :: Maybe Text,
    frequency :: Text,
    maxAmount :: Money,
    maxAmountWithCurrency :: PriceAPIEntity,
    autopaySetupDate :: UTCTime
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data DriverDuesEntity = DriverDuesEntity
  { createdAt :: Maybe UTCTime,
    executionAt :: Maybe UTCTime,
    feeType :: DF.FeeType,
    autoPayStage :: Maybe DF.AutopayPaymentStage,
    paymentStatus :: Maybe INV.InvoiceStatus,
    totalEarnings :: HighPrecMoney,
    totalEarningsWithCurrency :: PriceAPIEntity,
    rideTakenOn :: UTCTime,
    driverFeeAmount :: HighPrecMoney,
    driverFeeAmountWithCurrency :: PriceAPIEntity,
    totalRides :: Int,
    planAmount :: HighPrecMoney,
    planAmountWithCurrency :: PriceAPIEntity,
    isSplit :: Bool,
    offerAndPlanDetails :: Maybe Text,
    isCoinCleared :: Bool,
    maxRidesEligibleForCharge :: Maybe Int,
    coinDiscountAmount :: Maybe HighPrecMoney,
    coinDiscountAmountWithCurrency :: Maybe PriceAPIEntity,
    -- What the old-dues discount took off this due (fee + GST); driverFeeAmount is already after it.
    oldDuesDiscountAmount :: Maybe HighPrecMoney,
    oldDuesDiscountAmountWithCurrency :: Maybe PriceAPIEntity,
    specialZoneRideCount :: Int,
    totalSpecialZoneCharges :: HighPrecMoney,
    totalSpecialZoneChargesWithCurrency :: PriceAPIEntity,
    specialZoneRideCharges :: Maybe [DF.SpecialZoneRideCharge],
    driverFeeId :: Text,
    status :: DF.DriverFeeStatus
  }
  deriving (Generic, ToJSON, ToSchema, FromJSON)

data ServicesEntity = ServicesEntity
  { services :: [ServiceNames]
  }
  deriving (Generic, ToJSON, ToSchema, FromJSON)

data SubscriptionPurchaseListRes = SubscriptionPurchaseListRes
  { list :: [CurrentPlanRes]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data SafetyPlusData = SafetyPlusData
  { safetyPlusTrips :: Int,
    safetyPlusEarnings :: PriceAPIEntity
  }
  deriving (Generic, ToJSON, ToSchema, FromJSON)

data CancellationPenaltyInformation = CancellationPenaltyInformation
  { id :: Text,
    startTime :: UTCTime,
    endTime :: UTCTime,
    paymentMode :: Maybe PaymentMode,
    numRideCancelled :: Int,
    amount :: HighPrecMoney,
    gst :: HighPrecMoney,
    isBilled :: Bool
  }
  deriving (Generic, ToJSON, ToSchema, FromJSON)

data CancellationChargeState = PENDING | BILLED_UNPAID | PAID | WAIVED
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

-- | One row of the cancellation-charge history log (incurred -> billed -> paid),
-- driven off the canonical CANCELLATION_PENALTY rows so paid charges are never dropped.
data CancellationChargeHistoryItem = CancellationChargeHistoryItem
  { id :: Text,
    incurredAt :: UTCTime,
    startTime :: UTCTime,
    endTime :: UTCTime,
    numRideCancelled :: Int,
    amount :: HighPrecMoney,
    currency :: Currency,
    gst :: HighPrecMoney,
    state :: CancellationChargeState,
    paymentMode :: Maybe PaymentMode,
    paidAt :: Maybe UTCTime,
    parentFeeId :: Maybe Text,
    planOfferTitle :: Maybe Text
  }
  deriving (Generic, ToJSON, ToSchema, FromJSON)

newtype CancellationChargeHistoryRes = CancellationChargeHistoryRes
  { charges :: [CancellationChargeHistoryItem]
  }
  deriving (Generic, ToJSON, ToSchema, FromJSON)

planServiceLists ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  m ServicesEntity
planServiceLists (driverId, _, merchantOpCityId) = do
  subscriptionConfigs <- CQSC.findAllServicesUIEnabledByCity merchantOpCityId True Nothing
  driverInfo <- DI.findById (cast driverId)
  let driverEnabledForServices = maybe [] (.servicesEnabledForSubscription) driverInfo
  let commonServices = DL.intersect driverEnabledForServices (map (.serviceName) subscriptionConfigs)
  return $ ServicesEntity {services = commonServices}

subscriptionPurchaseList ::
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe Int ->
  Maybe Int ->
  Maybe DSP.SubscriptionPurchaseStatus ->
  Flow SubscriptionPurchaseListRes
subscriptionPurchaseList (driverId, _merchantId, merchantOperatingCityId) mbLimit mbOffset mbStatus = do
  person <- B.runInReplica $ QP.findById driverId >>= fromMaybeM (PersonDoesNotExist driverId.getId)
  let (ownerType, ownerId) = if DCommon.checkFleetOwnerRole person.role then (DSP.FLEET_OWNER, person.id.getId) else (DSP.DRIVER, person.id.getId)
  let limit = Just $ fromMaybe 10 mbLimit
      offset = Just $ fromMaybe 0 mbOffset
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
  let isolationEnabled = fromMaybe False transporterConfig.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled
  mbVehicleCategory <-
    if isolationEnabled
      then do
        subscriptionConfig <- CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOperatingCityId Nothing PREPAID_SUBSCRIPTION
        case subscriptionConfig of
          Just cfg -> Just <$> getVehicleCategory (cast driverId) cfg
          Nothing -> pure Nothing
      else pure Nothing
  purchases <-
    B.runInReplica $
      QSPE.findAllByOwnerAndServiceNameWithPagination ownerId ownerType PREPAID_SUBSCRIPTION mbStatus mbVehicleCategory limit offset
  let counterparty = case ownerType of
        DSP.DRIVER -> counterpartyDriver
        DSP.FLEET_OWNER -> counterpartyFleetOwner
  allActivePlans <- QSPE.findAllActiveByOwnerAndServiceName ownerId ownerType PREPAID_SUBSCRIPTION mbVehicleCategory
  mbBalance <- getPrepaidBalanceByOwner counterparty ownerId mbVehicleCategory
  let queuedCredits = sum . map (.planRideCredit) $ filter (\p -> isNothing p.expiryDate) allActivePlans
  logInfo $
    "subscriptionPurchaseList ownerId=" <> ownerId
      <> " totalBalance="
      <> show mbBalance
      <> " queuedCredits="
      <> show queuedCredits
  currentPlanResList <- mapM (buildCurrentPlanResFromPurchase driverId merchantOperatingCityId mbBalance queuedCredits) purchases
  return $ SubscriptionPurchaseListRes {list = currentPlanResList}

buildCurrentPlanResFromPurchase ::
  Id SP.Person ->
  Id DMOC.MerchantOperatingCity ->
  Maybe HighPrecMoney ->
  HighPrecMoney ->
  DSP.SubscriptionPurchase ->
  Flow CurrentPlanRes
buildCurrentPlanResFromPurchase driverId merchantOperatingCityId mbBalance queuedCredits purchase = do
  let syntheticDriverPlan = mkSyntheticDriverPlanFromPurchase purchase
  mPlan <- QPD.findByIdAndPaymentModeWithServiceName purchase.planId MANUAL PREPAID_SUBSCRIPTION
  subscriptionConfig <-
    CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName
      merchantOperatingCityId
      Nothing
      PREPAID_SUBSCRIPTION
      >>= fromMaybeM (NoSubscriptionConfigForService merchantOperatingCityId.getId $ show PREPAID_SUBSCRIPTION)
  now <- getCurrentTime
  mbDriverServiceTiers <- getDriverServiceTiersIfNeeded driverId (maybeToList mPlan)
  currentPlanEntity <-
    maybe
      (pure Nothing)
      (convertPlanToPlanEntity driverId now True (Just syntheticDriverPlan) (Just subscriptionConfig) PREPAID_SUBSCRIPTION mbDriverServiceTiers >=> (pure . Just))
      mPlan
  (orderId, lastPaymentType) <-
    if purchase.status == DSP.PENDING
      then do
        mbOrder <- SOrder.findById (cast purchase.paymentOrderId)
        maybe (pure (Nothing, Nothing)) orderBasedCheck mbOrder
      else return (Nothing, Nothing)
  let remainingPlanCreditLimit =
        if isJust purchase.expiryDate
          then Just $ max 0 (fromMaybe 0 mbBalance - queuedCredits)
          else Just purchase.planRideCredit
  return $
    CurrentPlanRes
      { currentPlanDetails = currentPlanEntity <&> \e -> e {remainingPlanCreditLimit},
        mandateDetails = Nothing,
        autoPayStatus = Nothing,
        subscribed = True,
        orderId,
        lastPaymentType,
        latestManualPaymentDate = Just purchase.updatedAt,
        latestAutopayPaymentDate = Nothing,
        planRegistrationDate = Just purchase.createdAt,
        validity = purchase.expiryDate,
        subscriptionPurchaseStatus = Just purchase.status,
        isLocalized = Just True,
        isEligibleForCharge = Just syntheticDriverPlan.enableServiceUsageCharge,
        payoutVpa = Nothing,
        askForPlanSwitchByCity = False,
        askForPlanSwitchByVehicle = False,
        safetyPlusData = Nothing
      }
  where
    orderBasedCheck order = do
      if order.status `elem` [Payment.NEW, Payment.PENDING_VBV, Payment.AUTHORIZING, Payment.STARTED]
        then return (Just order.id, Just CLEAR_DUE)
        else return (Nothing, Nothing)

class Subscription a where
  getSubcriptionStatusWithPlan ::
    ( BeamFlow m r,
      MonadFlow m,
      CacheFlow m r,
      EsqDBFlow m r,
      Redis.HedisFlow m r,
      HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
      HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
      Finance.HasActorInfo m r
    ) =>
    a ->
    Id SP.Person ->
    m (Maybe DI.DriverAutoPayStatus, Maybe DriverPlan)
  updateSubscriptionStatus :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => a -> (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Maybe DI.DriverAutoPayStatus -> Maybe Text -> m ()
  createDriverPlan :: a -> (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Plan -> SubscriptionServiceRelatedData -> SubscriptionConfig -> Flow ()
  planSubscribe :: a -> Id Plan -> (Bool, Maybe MessageKey.MediaChannel) -> (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> SubscriptionServiceRelatedData -> Flow PlanSubscribeRes
  planSwitch :: a -> Id Plan -> (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Flow APISuccess
  planSuspend :: a -> Bool -> (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Flow APISuccess
  planResume :: a -> (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Flow APISuccess
  getSubscriptionConfigAndPlan :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => a -> (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Maybe DriverPlan -> m (SubscriptionConfig, [Plan])

instance Subscription ServiceNames where
  getSubcriptionStatusWithPlan serviceName driverId = do
    case serviceName of
      YATRI_SUBSCRIPTION -> getSubcriptionStatusWithPlanGeneric YATRI_SUBSCRIPTION driverId
      YATRI_RENTAL -> getSubcriptionStatusWithPlanGeneric YATRI_RENTAL driverId
      DASHCAM_RENTAL _ -> getSubcriptionStatusWithPlanGeneric serviceName driverId
      PREPAID_SUBSCRIPTION -> getSubcriptionStatusWithPlanPrepaid driverId
  createDriverPlan serviceName (driverId, merchantId, opCity) plan subscriptionServiceRelatedData subscriptionConfig = do
    case serviceName of
      YATRI_SUBSCRIPTION -> createDriverPlanGeneric YATRI_SUBSCRIPTION (driverId, merchantId, opCity) plan subscriptionServiceRelatedData subscriptionConfig
      YATRI_RENTAL -> createDriverPlanGeneric YATRI_RENTAL (driverId, merchantId, opCity) plan subscriptionServiceRelatedData subscriptionConfig
      DASHCAM_RENTAL _ -> createDriverPlanGeneric serviceName (driverId, merchantId, opCity) plan subscriptionServiceRelatedData subscriptionConfig
      PREPAID_SUBSCRIPTION -> pure () -- No need to create driver plan for prepaid subscription
  planSubscribe serviceName = do
    case serviceName of
      YATRI_SUBSCRIPTION -> planSubscribeGeneric YATRI_SUBSCRIPTION
      YATRI_RENTAL -> planSubscribeGeneric YATRI_RENTAL
      DASHCAM_RENTAL _ -> planSubscribeGeneric serviceName
      PREPAID_SUBSCRIPTION -> prepaidPlanSubscribe serviceName
  planSwitch serviceName = do
    case serviceName of
      YATRI_SUBSCRIPTION -> planSwitchGeneric YATRI_SUBSCRIPTION
      YATRI_RENTAL -> planSwitchGeneric YATRI_RENTAL
      DASHCAM_RENTAL _ -> planSwitchGeneric serviceName
      PREPAID_SUBSCRIPTION -> \_ _ -> throwError (InternalError "Not implemented")
  planSuspend serviceName = do
    case serviceName of
      YATRI_SUBSCRIPTION -> planSuspendGeneric YATRI_SUBSCRIPTION
      YATRI_RENTAL -> planSuspendGeneric YATRI_RENTAL
      DASHCAM_RENTAL _ -> planSuspendGeneric serviceName
      PREPAID_SUBSCRIPTION -> \_ _ -> throwError (InternalError "Not implemented")
  planResume serviceName = do
    case serviceName of
      YATRI_SUBSCRIPTION -> planResumeGeneric YATRI_SUBSCRIPTION
      YATRI_RENTAL -> planResumeGeneric YATRI_RENTAL
      DASHCAM_RENTAL _ -> planResumeGeneric serviceName
      PREPAID_SUBSCRIPTION -> \_ -> throwError (InternalError "Not implemented")
  updateSubscriptionStatus serviceName (driverId, merchantId, opCity) autoPayStatus mbPayerVpa = do
    case serviceName of
      YATRI_SUBSCRIPTION -> updateSubscriptionStatusGeneric YATRI_SUBSCRIPTION (driverId, merchantId, opCity) autoPayStatus mbPayerVpa
      YATRI_RENTAL -> updateSubscriptionStatusGeneric YATRI_RENTAL (driverId, merchantId, opCity) autoPayStatus mbPayerVpa
      DASHCAM_RENTAL _ -> updateSubscriptionStatusGeneric serviceName (driverId, merchantId, opCity) autoPayStatus mbPayerVpa
      PREPAID_SUBSCRIPTION -> throwError (InternalError "Not implemented")
  getSubscriptionConfigAndPlan serviceName (driverId, merchantId, opCity) mbDPlan = do
    case serviceName of
      YATRI_SUBSCRIPTION -> getSubsriptionConfigAndPlanSubscription YATRI_SUBSCRIPTION (driverId, merchantId, opCity) mbDPlan
      YATRI_RENTAL -> getSubsriptionConfigAndPlanGeneric YATRI_RENTAL (driverId, merchantId, opCity) mbDPlan
      DASHCAM_RENTAL _ -> getSubsriptionConfigAndPlanGeneric serviceName (driverId, merchantId, opCity) mbDPlan
      PREPAID_SUBSCRIPTION -> getSubsriptionConfigAndPlanPrepaid PREPAID_SUBSCRIPTION (driverId, merchantId, opCity) mbDPlan

---------------------------------------------------------------------------------------------------------
--------------------------------------------- Controllers -----------------------------------------------
---------------------------------------------------------------------------------------------------------

getSubcriptionStatusWithPlanGeneric ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  ServiceNames ->
  Id SP.Person ->
  m (Maybe DI.DriverAutoPayStatus, Maybe DriverPlan)
getSubcriptionStatusWithPlanGeneric serviceName driverId = do
  driverPlan <- QDPlan.findByDriverIdWithServiceName driverId serviceName
  let autoPayStatusFromDPlan = driverPlan >>= (.autoPayStatus)
  autoPayStatus <- do
    case (driverPlan, autoPayStatusFromDPlan, serviceName) of
      (Just _, Nothing, YATRI_SUBSCRIPTION) -> do
        driverInfo <- DI.findById (cast driverId)
        return $ driverInfo >>= (.autoPayStatus)
      (_, _, _) -> return autoPayStatusFromDPlan
  return (autoPayStatus, driverPlan)

getSubcriptionStatusWithPlanPrepaid ::
  ( BeamFlow m r,
    MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    Redis.HedisFlow m r,
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    Finance.HasActorInfo m r
  ) =>
  Id SP.Person ->
  m (Maybe DI.DriverAutoPayStatus, Maybe DriverPlan)
getSubcriptionStatusWithPlanPrepaid driverId = do
  person <- QPerson.findById (cast driverId) >>= fromMaybeM (PersonNotFound driverId.getId)
  let isFleetOwner = DCommon.checkFleetOwnerRole person.role
      (ownerType, ownerId) = if isFleetOwner then (DSP.FLEET_OWNER, person.id.getId) else (DSP.DRIVER, person.id.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
  let isolationEnabled = fromMaybe False transporterConfig.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled
  mbVehicleCategory <-
    if isolationEnabled
      then do
        subscriptionConfig <- CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName person.merchantOperatingCityId Nothing PREPAID_SUBSCRIPTION >>= fromMaybeM (NoSubscriptionConfigForService person.merchantOperatingCityId.getId (show PREPAID_SUBSCRIPTION))
        Just <$> getVehicleCategory (cast driverId) subscriptionConfig
      else pure Nothing
  mbPurchase <- QSPE.findLatestActiveByOwnerAndServiceName (void . handleSubscriptionExpiry) ownerId ownerType PREPAID_SUBSCRIPTION mbVehicleCategory
  pure (Nothing, mkSyntheticDriverPlanFromPurchase <$> mbPurchase)

updateSubscriptionStatusGeneric ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  ServiceNames ->
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe DI.DriverAutoPayStatus ->
  Maybe Text ->
  m ()
updateSubscriptionStatusGeneric serviceName (driverId, _, _) stage mbPayerVpa = do
  QDPlan.updateAutoPayStatusAndPayerVpaByDriverIdAndServiceName driverId serviceName stage mbPayerVpa

createDriverPlanGeneric ::
  ServiceNames ->
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Plan ->
  SubscriptionServiceRelatedData ->
  SubscriptionConfig ->
  Flow ()
createDriverPlanGeneric serviceName (driverId, merchantId, merchantOpCityId) plan subscriptionServiceRelatedData subsConfig = do
  now <- getCurrentTime
  let dPlan =
        DriverPlan
          { driverId = cast driverId,
            planId = plan.id,
            planType = plan.paymentMode,
            mandateId = Nothing,
            createdAt = now,
            updatedAt = now,
            mandateSetupDate = Nothing,
            coinCovertedToCashLeft = 0.0,
            totalCoinsConvertedCash = 0.0,
            serviceName = serviceName,
            autoPayStatus = Just DI.PENDING,
            enableServiceUsageCharge = subsConfig.enableServiceUsageChargeDefault,
            subscriptionServiceRelatedData = subscriptionServiceRelatedData,
            payerVpa = Nothing,
            lastPaymentLinkSentAtIstDate = Just now,
            vehicleCategory = Just plan.vehicleCategory,
            isOnFreeTrial = True,
            isCategoryLevelSubscriptionEnabled = Nothing,
            lastBillGeneratedAt = Nothing,
            totalAmountChargedForService = 0,
            waiveOfMode = NO_WAIVE_OFF,
            waiverOffPercentage = 0.0,
            waiveOffEnabledOn = Nothing,
            waiveOffValidTill = Nothing,
            ..
          }
  QDPlan.create dPlan

getSubsriptionConfigAndPlanGeneric ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  ServiceNames ->
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe DriverPlan ->
  m (SubscriptionConfig, [Plan])
getSubsriptionConfigAndPlanGeneric serviceName (personId, _, merchantOpCityId) mbDPlan = do
  subscriptionConfig <- CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOpCityId Nothing serviceName >>= fromMaybeM (NoSubscriptionConfigForService merchantOpCityId.getId $ show serviceName)
  person <- QPerson.findById (cast personId) >>= fromMaybeM (InvalidRequest ("Person id " <> personId.getId <> " is not found"))
  let isFleetOwner = DCommon.checkFleetOwnerRole person.role
  let mbIsFleetOwnerPlan = if isFleetOwner then Just True else Nothing
  plans <- if subscriptionConfig.showManualPlansInUI == Just True then QPDE.findByMerchantOpCityIdAndServiceName merchantOpCityId serviceName (Just False) mbIsFleetOwnerPlan else QPD.findByMerchantOpCityIdAndPaymentModeWithServiceName merchantOpCityId (maybe AUTOPAY (.planType) mbDPlan) serviceName (Just False) mbIsFleetOwnerPlan
  return (subscriptionConfig, plans)

filterPlansByFleetOwnerFlag :: Maybe Bool -> [Plan] -> [Plan]
filterPlansByFleetOwnerFlag (Just True) = filter (\p -> p.isFleetOwnerPlan == Just True)
filterPlansByFleetOwnerFlag _ = filter (\p -> p.isFleetOwnerPlan /= Just True)

-- | Prepaid plan listing.
-- When vehicleCategoryScopedPrepaidEnabled is True (e.g. Bharat Taxi), plans are filtered
-- by the driver's registered vehicle category so a CAR driver only sees CAB plans.
-- When False (e.g. MSIL pooled wallet), all plans are returned without category filter.
getSubsriptionConfigAndPlanPrepaid ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  ServiceNames ->
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe DriverPlan ->
  m (SubscriptionConfig, [Plan])
getSubsriptionConfigAndPlanPrepaid serviceName (personId, _, merchantOpCityId) mbDPlan = do
  subscriptionConfig <- CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOpCityId Nothing serviceName >>= fromMaybeM (NoSubscriptionConfigForService merchantOpCityId.getId $ show serviceName)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  person <- QPerson.findById (cast personId) >>= fromMaybeM (InvalidRequest ("Person id " <> personId.getId <> " is not found"))
  let mbIsFleetOwnerPlan = if DCommon.checkFleetOwnerRole person.role then Just True else Nothing
      isolationEnabled = fromMaybe False transporterConfig.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled
  if isolationEnabled
    then do
      vehicleCategory <- getVehicleCategory (cast personId) subscriptionConfig
      allPlans <- QPD.findByCityServiceAndVehicle merchantOpCityId serviceName vehicleCategory False
      return (subscriptionConfig, filterPlansByFleetOwnerFlag mbIsFleetOwnerPlan allPlans)
    else do
      plans <-
        if subscriptionConfig.showManualPlansInUI == Just True
          then QPDE.findByMerchantOpCityIdAndServiceName merchantOpCityId serviceName (Just False) mbIsFleetOwnerPlan
          else QPD.findByMerchantOpCityIdAndPaymentModeWithServiceName merchantOpCityId (maybe MANUAL (.planType) mbDPlan) serviceName (Just False) mbIsFleetOwnerPlan
      return (subscriptionConfig, plans)

getSubsriptionConfigAndPlanSubscription ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  ServiceNames ->
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe DriverPlan ->
  m (SubscriptionConfig, [Plan])
getSubsriptionConfigAndPlanSubscription serviceName (driverId, _, merchantOpCityId) mbDPlan = do
  subscriptionConfig <- CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOpCityId Nothing serviceName >>= fromMaybeM (NoSubscriptionConfigForService merchantOpCityId.getId $ show serviceName)
  vehicleCategory <- getVehicleCategory driverId subscriptionConfig
  person <- QPerson.findById (cast driverId) >>= fromMaybeM (PersonNotFound driverId.getId)
  let mbIsFleetOwnerPlan = if DCommon.checkFleetOwnerRole person.role then Just True else Nothing
  let planModeToList = maybe AUTOPAY (.planType) mbDPlan
  plans <- if subscriptionConfig.showManualPlansInUI == Just True then QPD.findByCityServiceAndVehicle merchantOpCityId serviceName vehicleCategory False else QPD.findByMerchantOpCityIdTypeServiceNameVehicle merchantOpCityId planModeToList serviceName vehicleCategory False
  return (subscriptionConfig, filterPlansByFleetOwnerFlag mbIsFleetOwnerPlan plans)

-- This API is for listing all the AUTO PAY plans
planList ::
  (BeamFlow Flow AppEnv) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  ServiceNames ->
  Maybe Int ->
  Maybe Int ->
  Maybe Vehicle.VehicleVariant ->
  Flow PlanListAPIRes
planList (personId, merchantId, merchantOpCityId) serviceName _mbLimit _mbOffset _mbVariant = do
  person <- QPerson.findById (cast personId) >>= fromMaybeM (PersonNotFound personId.getId)
  isAutoPayActive <-
    if DCommon.checkFleetOwnerRole person.role
      then pure False -- prepaid subscription is only for fleet owners
      else do
        driverInfo <-
          DI.findById (cast personId)
            >>= fromMaybeM (PersonNotFound personId.getId)
        pure (driverInfo.autoPayStatus == Just DI.ACTIVE)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let isolationEnabled = fromMaybe False transporterConfig.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled
  mDriverPlan <- case serviceName of
    PREPAID_SUBSCRIPTION -> do
      let isFleetOwner = DCommon.checkFleetOwnerRole person.role
          (ownerType, ownerId) = if isFleetOwner then (DSP.FLEET_OWNER, person.id.getId) else (DSP.DRIVER, person.id.getId)
      -- When isolation is enabled, use getVehicleCategory so a driver with no vehicle record
      mbVehicleCategory <-
        if isolationEnabled
          then do
            subscriptionConfig <- CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOpCityId Nothing PREPAID_SUBSCRIPTION >>= fromMaybeM (NoSubscriptionConfigForService merchantOpCityId.getId (show PREPAID_SUBSCRIPTION))
            Just <$> getVehicleCategory (cast personId) subscriptionConfig
          else pure Nothing
      mbPurchase <- B.runInReplica $ QSPE.findLatestActiveByOwnerAndServiceName (void . handleSubscriptionExpiry) ownerId ownerType PREPAID_SUBSCRIPTION mbVehicleCategory
      pure $ mkSyntheticDriverPlanFromPurchase <$> mbPurchase
    _ -> B.runInReplica $ QDPlan.findByDriverIdWithServiceName personId serviceName
  (_, plans) <- getSubscriptionConfigAndPlan serviceName (personId, merchantId, merchantOpCityId) mDriverPlan
  now <- getCurrentTime
  let mandateSetupDate = fromMaybe now ((.mandateSetupDate) =<< mDriverPlan)
  mbDriverServiceTiers <- getDriverServiceTiersIfNeeded personId plans
  plansList <-
    mapM
      ( \plan' ->
          if isAutoPayActive
            then do convertPlanToPlanEntity personId mandateSetupDate False Nothing Nothing serviceName mbDriverServiceTiers plan'
            else do convertPlanToPlanEntity personId now False Nothing Nothing serviceName mbDriverServiceTiers plan'
      )
      $ sortOn (.listingPriority) plans
  return $
    PlanListAPIRes
      { list = plansList,
        subscriptionStartTime = transporterConfig.subscriptionStartTime,
        isLocalized = Just True
      }

-- This API is for listing current driver plan
currentPlan ::
  ServiceNames ->
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Flow CurrentPlanRes
currentPlan serviceName (driverId, _merchantId, merchantOperatingCityId) = do
  mbDriverInfo <- DI.findById (cast driverId)
  mbDriverStats <- QDS.findById (cast driverId)
  person <- B.runInReplica $ QP.findById driverId >>= fromMaybeM (PersonDoesNotExist driverId.getId)
  currency <- SMerchant.getCurrencyByMerchantOpCity merchantOperatingCityId
  subscriptionConfig <- CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOperatingCityId Nothing serviceName >>= fromMaybeM (NoSubscriptionConfigForService merchantOperatingCityId.getId $ show serviceName)
  (autoPayStatus, mDriverPlan) <- getSubcriptionStatusWithPlan serviceName driverId
  mPlan <- maybe (pure Nothing) (\p -> QPD.findByIdAndPaymentModeWithServiceName p.planId (maybe AUTOPAY (.planType) mDriverPlan) serviceName) mDriverPlan
  mandateDetailsEntity <- mkMandateDetailEntity (join (mDriverPlan <&> (.mandateId)))
  let isEligibleForCharge = mDriverPlan <&> (.enableServiceUsageCharge)
  let (ownerType, ownerId) = if DCommon.checkFleetOwnerRole person.role then (DSP.FLEET_OWNER, person.id.getId) else (DSP.DRIVER, person.id.getId)
  -- For PREPAID_SUBSCRIPTION, vehicle category scoping only applies when isolation is enabled
  -- (Bharat Taxi). MSIL uses a pooled wallet so purchases must not be filtered by category.
  prepaidIsolationEnabled <- case serviceName of
    PREPAID_SUBSCRIPTION -> do
      tc <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
      pure $ fromMaybe False tc.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled
    _ -> pure False
  latestManualPaymentDate <- case serviceName of
    PREPAID_SUBSCRIPTION -> do
      purchases <- QSP.findAllByOwnerAndStatus ownerId ownerType DSP.ACTIVE
      let scopedPurchases =
            if prepaidIsolationEnabled
              then maybe purchases (\vc -> filter (\p -> p.vehicleCategory == Just vc) purchases) (mDriverPlan >>= (.vehicleCategory))
              else purchases
      pure $ listToMaybe (sortOn (Down . (.updatedAt)) scopedPurchases) <&> (.updatedAt)
    _ -> do
      latestManualPayment <- QDF.findLatestByFeeTypeAndStatusWithServiceName DF.RECURRING_INVOICE [DF.CLEARED, DF.COLLECTED_CASH] driverId serviceName
      pure $ latestManualPayment <&> (.updatedAt)
  latestAutopayPayment <- case serviceName of
    PREPAID_SUBSCRIPTION -> pure Nothing
    _ -> QDF.findLatestByFeeTypeAndStatusWithServiceName DF.RECURRING_EXECUTION_INVOICE [DF.CLEARED] driverId serviceName
  vehicleCategory <- QVehicle.findById driverId
  mbServiceTiers <- fmap (\locked -> locked.selectedServiceTiers) <$> DPLocks.findWithPreferenceLocks driverId
  now <- getCurrentTime
  let mbMandateSetupDate = mDriverPlan >>= (.mandateSetupDate)
  let mandateSetupDate = maybe now (\date -> if checkIFActiveStatus autoPayStatus then date else now) mbMandateSetupDate
  currentPlanEntity <- maybe (pure Nothing) (convertPlanToPlanEntity driverId mandateSetupDate True mDriverPlan (Just subscriptionConfig) serviceName mbServiceTiers >=> (pure . Just)) mPlan
  (orderId, lastPaymentType) <-
    case serviceName of
      PREPAID_SUBSCRIPTION -> do
        pendingPurchases <- QSP.findAllByOwnerAndStatus ownerId ownerType DSP.PENDING
        let scopedPending =
              if prepaidIsolationEnabled
                then maybe pendingPurchases (\vc -> filter (\p -> p.vehicleCategory == Just vc) pendingPurchases) (mDriverPlan >>= (.vehicleCategory))
                else pendingPurchases
            mbPendingPurchase = listToMaybe $ sortOn (Down . (.purchaseTimestamp)) scopedPending
        case mbPendingPurchase of
          Just purchase -> do
            mbOrder <- SOrder.findById (cast purchase.paymentOrderId)
            maybe (pure (Nothing, Nothing)) orderBasedCheck mbOrder
          Nothing -> return (Nothing, Nothing)
      _ -> do
        mbInvoice <- listToMaybe <$> QINV.findLatestNonAutopayActiveByDriverId driverId serviceName
        case mbInvoice of
          Just invoice -> do
            mbOrder <- if invoice.invoiceStatus == INV.ACTIVE_INVOICE then SOrder.findById (cast invoice.id) else return Nothing
            maybe (pure (Nothing, Nothing)) orderBasedCheck mbOrder
          Nothing -> return (Nothing, Nothing)
  let askForPlanSwitchByCity = maybe False (merchantOperatingCityId /=) (mDriverPlan <&> (.merchantOpCityId))
  let askForPlanSwitchByVehicle = (vehicleCategory >>= (.category)) /= (mDriverPlan >>= (.vehicleCategory)) && isJust mDriverPlan
  safetyPlusData <- do
    if (SubsConfig.SAFETY_PLUS `elem` subscriptionConfig.dataEntityToSend)
      then do
        case mbDriverStats of
          Just driverStats ->
            return
              ( Just $
                  SafetyPlusData
                    { safetyPlusTrips = driverStats.safetyPlusRideCount,
                      safetyPlusEarnings = PriceAPIEntity driverStats.safetyPlusEarnings currency
                    }
              )
          Nothing -> return Nothing
      else return Nothing
  let validity = Nothing
  let subscriptionPurchaseStatus = Nothing
  return $
    CurrentPlanRes
      { currentPlanDetails = currentPlanEntity,
        mandateDetails = mandateDetailsEntity,
        autoPayStatus = autoPayStatus,
        subscribed = maybe False (.subscribed) mbDriverInfo,
        orderId,
        lastPaymentType,
        latestManualPaymentDate = latestManualPaymentDate,
        latestAutopayPaymentDate = latestAutopayPayment <&> (.updatedAt),
        planRegistrationDate = mDriverPlan <&> (.createdAt),
        isLocalized = Just True,
        isEligibleForCharge,
        payoutVpa = mbDriverInfo >>= (.payoutVpa),
        safetyPlusData = safetyPlusData,
        ..
      }
  where
    checkIFActiveStatus (Just DI.ACTIVE) = True
    checkIFActiveStatus _ = False
    orderBasedCheck order = do
      if order.status `elem` [Payment.NEW, Payment.PENDING_VBV, Payment.AUTHORIZING, Payment.STARTED]
        then return (Just order.id, if isJust order.createMandate then Just AUTOPAY_REGISTRATION else Just CLEAR_DUE)
        else return (Nothing, Nothing)

prepaidPlanSubscribe ::
  ServiceNames ->
  Id Plan ->
  (Bool, Maybe MessageKey.MediaChannel) ->
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  SubscriptionServiceRelatedData ->
  Flow PlanSubscribeRes
prepaidPlanSubscribe serviceName planId (isDashboard, channel) (driverId, merchantId, merchantOpCityId) _subscriptionServiceRelatedData = do
  (_subscriptionConfig, plan, mbDeepLinkData) <- prepareSubscriptionData merchantOpCityId serviceName planId isDashboard
  (createOrderResp, orderId) <- createPrepaidSubscriptionOrder serviceName driverId merchantId merchantOpCityId plan mbDeepLinkData
  when isDashboard $ sendSubscriptionLink createOrderResp driverId channel (isJust mbDeepLinkData)
  return $
    PlanSubscribeRes
      { orderId = orderId,
        orderResp = createOrderResp
      }

-- This API is to create a mandate order if the driver has not subscribed to Mandate even once or has Cancelled Mandate from PSP App.
planSubscribeGeneric ::
  ServiceNames ->
  Id Plan ->
  (Bool, Maybe MessageKey.MediaChannel) ->
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  SubscriptionServiceRelatedData ->
  Flow PlanSubscribeRes
planSubscribeGeneric serviceName planId (isDashboard, channel) (driverId, merchantId, merchantOpCityId) subscriptionServiceRelatedData = do
  (subscriptionConfig, plan, mbDeepLinkData) <- prepareSubscriptionData merchantOpCityId serviceName planId isDashboard
  void $ QPD.findByIdAndPaymentModeWithServiceName planId AUTOPAY serviceName >>= fromMaybeM (InvalidRequest "Autopay is not available for this plan")
  driver <- B.runInReplica $ QP.findById driverId >>= fromMaybeM (PersonDoesNotExist driverId.getId)
  (autoPayStatus, driverPlan) <- getSubcriptionStatusWithPlan serviceName driverId
  paymentServiceName <- Payment.decidePaymentService subscriptionConfig.paymentServiceName driver.clientSdkVersion driver.merchantOperatingCityId
  when (autoPayStatus == Just DI.ACTIVE) $ throwError InvalidAutoPayStatus
  let isSamePlan = maybe False (\dp -> dp.planId == planId) driverPlan
  when (autoPayStatus == Just DI.PAUSED_PSP) $ do
    let mbMandateId = (.mandateId) =<< driverPlan
    whenJust mbMandateId $ \mandateId -> do
      fork "Cancelling paused Mandate" $ do
        void $ Payment.mandateRevoke merchantId merchantOpCityId paymentServiceName (Just driver.id.getId) (Payment.MandateRevokeReq {mandateId = mandateId.getId})
  unless (autoPayStatus == Just DI.PENDING) $ do
    updateSubscriptionStatus serviceName (driverId, merchantId, merchantOpCityId) (Just DI.PENDING) Nothing
  when (isNothing driverPlan) $ do
    createDriverPlan serviceName (driverId, merchantId, merchantOpCityId) plan subscriptionServiceRelatedData subscriptionConfig
  when (isJust driverPlan) $ do
    unless (autoPayStatus == Just DI.PENDING && isSamePlan) $ do
      QDF.updateRegisterationFeeStatusByDriverIdForServiceName DF.INACTIVE driverId serviceName
    QDPlan.updatePlanIdByDriverIdAndServiceName driverId planId serviceName (Just plan.vehicleCategory) plan.merchantOpCityId
  (createOrderResp, orderId) <- createMandateInvoiceAndOrder serviceName driverId merchantId merchantOpCityId plan mbDeepLinkData
  when isDashboard $ sendSubscriptionLink createOrderResp driverId channel (isJust mbDeepLinkData)
  return $
    PlanSubscribeRes
      { orderId = orderId,
        orderResp = createOrderResp
      }

mkDriverPlan :: (MonadFlow m) => Plan -> (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> m DriverPlan
mkDriverPlan plan (driverId, merchantId, merchantOpCityId) = do
  now <- getCurrentTime
  return $
    DriverPlan
      { driverId = cast driverId,
        planId = plan.id,
        planType = plan.paymentMode,
        mandateId = Nothing,
        createdAt = now,
        updatedAt = now,
        mandateSetupDate = Nothing,
        coinCovertedToCashLeft = 0.0,
        totalCoinsConvertedCash = 0.0,
        enableServiceUsageCharge = True,
        payerVpa = Nothing,
        serviceName = plan.serviceName,
        autoPayStatus = Just DI.PENDING,
        merchantOpCityId = merchantOpCityId,
        subscriptionServiceRelatedData = NoData,
        lastPaymentLinkSentAtIstDate = Just now,
        vehicleCategory = Just plan.vehicleCategory,
        isOnFreeTrial = True,
        isCategoryLevelSubscriptionEnabled = Nothing,
        lastBillGeneratedAt = Nothing,
        totalAmountChargedForService = 0,
        waiveOfMode = NO_WAIVE_OFF,
        waiverOffPercentage = 0.0,
        waiveOffEnabledOn = Nothing,
        waiveOffValidTill = Nothing,
        ..
      }

mkSyntheticDriverPlanFromPurchase :: DSP.SubscriptionPurchase -> DriverPlan
mkSyntheticDriverPlanFromPurchase purchase =
  DriverPlan
    { driverId = Id purchase.ownerId,
      planId = purchase.planId,
      planType = MANUAL,
      mandateId = Nothing,
      mandateSetupDate = Nothing,
      createdAt = purchase.createdAt,
      updatedAt = purchase.updatedAt,
      coinCovertedToCashLeft = 0.0,
      totalCoinsConvertedCash = 0.0,
      serviceName = purchase.serviceName,
      autoPayStatus = Nothing,
      enableServiceUsageCharge = purchase.enableServiceUsageCharge,
      subscriptionServiceRelatedData = NoData,
      payerVpa = Nothing,
      lastPaymentLinkSentAtIstDate = Nothing,
      vehicleCategory = purchase.vehicleCategory,
      isOnFreeTrial = False,
      isCategoryLevelSubscriptionEnabled = Nothing,
      lastBillGeneratedAt = Nothing,
      totalAmountChargedForService = 0,
      merchantOpCityId = purchase.merchantOperatingCityId,
      merchantId = purchase.merchantId,
      waiveOfMode = purchase.waiveOfMode,
      waiverOffPercentage = purchase.waiverOffPercentage,
      waiveOffEnabledOn = purchase.waiveOffEnabledOn,
      waiveOffValidTill = purchase.waiveOffValidTill
    }

-- This API is to switch between plans of current Payment Method Preference, or to join a first plan without
-- setting up Autopay (subscribe is the way to join with Autopay).
planSwitchGeneric :: ServiceNames -> Id Plan -> (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Flow APISuccess
planSwitchGeneric serviceName planId (driverId, merchantId, merchantOpCityId) = do
  when (serviceName == YATRI_SUBSCRIPTION) $ do
    transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
    fleetPaysSubscription <- isFleetPayingSubscription driverId transporterConfig
    when fleetPaysSubscription $ throwError (InvalidRequest "Your fleet owner pays your subscription, so you cannot select a plan yourself.")
  mbDriverPlan <- B.runInReplica $ QDPlan.findByDriverIdWithServiceName driverId serviceName
  (autoPayStatus, _) <- getSubcriptionStatusWithPlan serviceName driverId
  plan <- QPD.findByIdAndPaymentModeWithServiceName planId (getDriverPaymentMode autoPayStatus) serviceName >>= fromMaybeM (PlanNotFound planId.getId)
  subscriptionConfig <-
    CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOpCityId Nothing serviceName
  let isSubscriptionEnabledAtCategoryLevel = fromMaybe False (subscriptionConfig <&> (.enableCityBasedFeeSwitch))
  case mbDriverPlan of
    Nothing -> do
      subscriptionConfig' <- fromMaybeM (NoSubscriptionConfigForService merchantOpCityId.getId $ show serviceName) subscriptionConfig
      createDriverPlan serviceName (driverId, merchantId, merchantOpCityId) plan NoData subscriptionConfig'
    Just _ -> QDPlan.updatePlanIdByDriverIdAndServiceName driverId planId serviceName (Just plan.vehicleCategory) plan.merchantOpCityId
  when (serviceName == YATRI_SUBSCRIPTION) $ do
    driverManualDuesFees <- QDF.findAllByStatusAndDriverIdWithServiceName driverId [DF.PAYMENT_OVERDUE] Nothing serviceName
    let currentDues = calculateDues driverManualDuesFees
    when plan.subscribedFlagToggleAllowed $ DI.updateSubscription (currentDues < plan.maxCreditLimit) driverId
  (from, to) <- getStartTimeAndEndTimeRange merchantOpCityId driverId Nothing
  fork "update driver fee in plan switch" $ do
    QDF.updateDfeeByOperatingCityAndVehicleCategory merchantOpCityId driverId serviceName DF.ONGOING from to plan.vehicleCategory plan.id.getId isSubscriptionEnabledAtCategoryLevel
  return Success
  where
    getDriverPaymentMode = \case
      Just DI.ACTIVE -> AUTOPAY
      Just DI.SUSPENDED -> MANUAL
      Just DI.PAUSED_PSP -> MANUAL
      Just DI.CANCELLED_PSP -> MANUAL
      _ -> MANUAL
    calculateDues driverFees = sum $ map (\dueInvoice -> roundToHalf dueInvoice.currency (dueInvoice.govtCharges + dueInvoice.platformFee.fee + dueInvoice.platformFee.cgst + dueInvoice.platformFee.sgst)) driverFees

isFleetPayingSubscription :: (BeamFlow m r, EsqDBFlow m r, CacheFlow m r) => Id SP.Person -> TransporterConfig -> m Bool
isFleetPayingSubscription driverId transporterConfig = do
  fleetPays <- isFleetWalletSubscriptionCity transporterConfig
  mbFleetOwnerId <- if fleetPays then QFDA.findFinanceFleetOwnerIdByDriverId driverId else pure Nothing
  case mbFleetOwnerId of
    Nothing -> pure False
    Just fleetOwnerId -> maybe True (.isEligibleForSubscription) <$> QFOI.findByPrimaryKey (Id fleetOwnerId)

-- This API is to make Mandate Inactive and switch to Manual plan type from Autopay.
planSuspendGeneric :: ServiceNames -> Bool -> (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Flow APISuccess
planSuspendGeneric serviceName isDashboard (driverId, _merchantId, merchantOpCityId) = do
  driver <- B.runInReplica $ QP.findById driverId >>= fromMaybeM (PersonDoesNotExist driverId.getId)
  autoPayStatusAndDplan <- getSubcriptionStatusWithPlan serviceName driverId
  case autoPayStatusAndDplan of
    (Just DI.ACTIVE, Just driverPlan) -> do
      mandate <- validateActiveMandateExists driverId driverPlan
      Redis.whenWithLockRedis (DF.mandateProcessingLockKey mandate.id.getId) 60 $ do
        QM.updateStatus DM.INACTIVE mandate.id
        QDPlan.updatePaymentModeByDriverIdAndServiceName MANUAL (cast driverPlan.driverId) serviceName
        updateSubscriptionStatus serviceName (driverId, _merchantId, merchantOpCityId) (Just DI.SUSPENDED) Nothing
        QDF.updateAllExecutionPendingToManualOverdueByDriverIdForServiceName (cast driverId) serviceName
        QINV.inActivateAllAutopayActiveInvoices (cast driverId) serviceName
      when isDashboard $ notifyPaymentModeManualOnSuspend merchantOpCityId driver
    (Just _, Just _) -> throwError InvalidAutoPayStatus
    (_, _) -> throwError $ NoCurrentPlanForDriver driverId.getId
  return Success

-- This API is to make Mandate Active and switch to Autopay plan type. If an only if an Auto Pay plan was paused/cancelled by driver from App.
planResumeGeneric :: ServiceNames -> (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Flow APISuccess
planResumeGeneric serviceName (driverId, _merchantId, _merchantOpCityId) = do
  now <- getCurrentTime
  autoPayStatusAndDplan <- getSubcriptionStatusWithPlan serviceName driverId
  case autoPayStatusAndDplan of
    (Just DI.SUSPENDED, Just driverPlan) -> do
      mandate <- validateInActiveMandateExists driverId driverPlan
      Redis.whenWithLockRedis (DF.mandateProcessingLockKey mandate.id.getId) 60 $ do
        QM.updateStatus DM.ACTIVE mandate.id
        QDPlan.updateMandateSetupDateByDriverIdAndServiceName (Just now) (cast driverPlan.driverId) serviceName
        QDPlan.updatePaymentModeByDriverIdAndServiceName AUTOPAY (cast driverPlan.driverId) serviceName
        updateSubscriptionStatus serviceName (driverId, _merchantId, _merchantOpCityId) (Just DI.ACTIVE) Nothing
    (Just _, Just _) -> throwError InvalidAutoPayStatus
    (_, _) -> throwError $ NoCurrentPlanForDriver driverId.getId
  return Success

---------------------------------------------------------------------------------------------------------
------------------------------------------ Helper Functions ---------------------------------------------
---------------------------------------------------------------------------------------------------------

prepareSubscriptionData ::
  Id DMOC.MerchantOperatingCity ->
  ServiceNames ->
  Id Plan ->
  Bool ->
  Flow (SubscriptionConfig, Plan, Maybe SPayment.DeepLinkData)
prepareSubscriptionData merchantOpCityId serviceName planId isDashboard = do
  subscriptionConfig <-
    CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOpCityId Nothing serviceName
      >>= fromMaybeM (NoSubscriptionConfigForService merchantOpCityId.getId $ show serviceName)
  plan <- QPD.findByIdAndPaymentModeWithServiceName planId MANUAL serviceName >>= fromMaybeM (PlanNotFound planId.getId)
  let isSubscriptionEnabledForCity = isJust $ find (plan.vehicleCategory ==) =<< subscriptionConfig.subscriptionEnabledForVehicleCategories
  unless isSubscriptionEnabledForCity $ throwError (InternalError $ "Subscription is not enabled for city :- " <> merchantOpCityId.getId <> " and vehicle category :- " <> show plan.vehicleCategory)
  let deepLinkExpiry = subscriptionConfig.deepLinkExpiryTimeInMinutes
  let allowDeepLink = subscriptionConfig.sendDeepLink
  let mbDeepLinkData = if isDashboard && allowDeepLink then Just $ SPayment.DeepLinkData {sendDeepLink = Just True, expiryTimeInMinutes = deepLinkExpiry} else Nothing
  return (subscriptionConfig, plan, mbDeepLinkData)

sendSubscriptionLink ::
  Payment.CreateOrderResp ->
  Id SP.Person ->
  Maybe MessageKey.MediaChannel ->
  Bool ->
  Flow ()
sendSubscriptionLink createOrderResp driverId channel allowDeepLink =
  fork "send link through dashboard" $ do
    SPayment.sendLinkTroughChannelProvided createOrderResp.payment_links driverId Nothing channel allowDeepLink MessageKey.WHATSAPP_SETUP_MANDATE_MESSAGE

getPlanAmount :: PlanBaseAmount -> HighPrecMoney
getPlanAmount planBaseAmount = case planBaseAmount of
  PERRIDE_BASE amount -> amount
  DAILY_BASE amount -> amount
  WEEKLY_BASE amount -> amount
  MONTHLY_BASE amount -> amount
  RECHARGE_BASE amount -> amount

mkDriverFee ::
  (MonadFlow m) =>
  Id SP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  ServiceNames ->
  Plan ->
  Currency ->
  Maybe HighPrecMoney ->
  m DF.DriverFee
mkDriverFee driverId merchantId merchantOpCityId serviceName plan currency mbCurrentDues = do
  let (platformFeeTuple, totalEarnings, feeType, validDays) =
        case serviceName of
          PREPAID_SUBSCRIPTION ->
            ( calculatePlatformFeeAttr plan.registrationAmount plan,
              getPlanAmount plan.planBaseAmount,
              DF.PREPAID_RECHARGE,
              plan.validityInDays
            )
          _ ->
            let currentDues = fromMaybe 0 mbCurrentDues
             in ( if currentDues > 0 then (0.0, 0.0, 0.0) else calculatePlatformFeeAttr plan.registrationAmount plan,
                  0,
                  DF.MANDATE_REGISTRATION,
                  Nothing
                )
  let (fee, cgst, sgst) = platformFeeTuple
  id <- generateGUID
  now <- getCurrentTime
  return $
    DF.DriverFee
      { id = id,
        merchantId = merchantId,
        payBy = now,
        status = DF.PAYMENT_PENDING,
        numRides = 0,
        createdAt = now,
        updatedAt = now,
        platformFee = DF.PlatformFee {fee, cgst, sgst, currency},
        totalEarnings = totalEarnings,
        feeType = feeType,
        govtCharges = 0,
        startTime = now,
        endTime = now,
        collectedBy = Nothing,
        driverId = cast driverId,
        offerId = Nothing,
        planOfferTitle = Nothing,
        autopayPaymentStage = Nothing,
        stageUpdatedAt = Nothing,
        billNumber = Nothing,
        feeWithoutDiscount = Nothing,
        oldDuesDiscountAmount = Nothing,
        schedulerTryCount = 0,
        collectedAt = Nothing,
        overlaySent = False,
        amountPaidByCoin = Nothing,
        specialZoneRideCount = 0,
        specialZoneAmount = 0,
        specialZoneRideCharges = Nothing,
        perRideBaseAmount = Nothing,
        dailyBaseCount = 0,
        dailyBaseAmount = Nothing,
        planId = Just $ plan.id,
        planMode = Just plan.paymentMode,
        notificationRetryCount = 0,
        badDebtDeclarationDate = Nothing,
        vehicleNumber = Nothing,
        badDebtRecoveryDate = Nothing,
        merchantOperatingCityId = merchantOpCityId,
        serviceName,
        currency,
        refundEntityId = Nothing,
        refundedAmount = Nothing,
        refundedAt = Nothing,
        refundedBy = Nothing,
        hasSibling = Just False,
        siblingFeeId = Nothing,
        splitOfDriverFeeId = Nothing,
        vehicleCategory = plan.vehicleCategory,
        validDays = validDays,
        cancellationPenaltyAmount = Nothing,
        addedToFeeId = Nothing,
        collectedAtVendorId = Nothing,
        fleetOwnerId = Nothing
      }

getLatestRegistrationFeeAndInvoice ::
  Id SP.Person ->
  ServiceNames ->
  INV.InvoicePaymentMode ->
  Flow (Maybe (DF.DriverFee, Maybe INV.Invoice))
getLatestRegistrationFeeAndInvoice driverId serviceName invoiceType = do
  mRegisterFee <- QDF.findLatestRegisterationFeeByDriverIdAndServiceName (cast driverId) serviceName
  case mRegisterFee of
    Just registerFee -> do
      invoices <- QINV.findByDriverFeePaymentModeAndInvoiceStatus registerFee.id invoiceType Domain.ACTIVE_INVOICE
      mbInvoiceToReuse <- case invoices of
        [] -> pure Nothing
        (inv : rest) -> do
          mapM_ (QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE . (.id)) rest
          pure $ Just inv
      pure $ Just (registerFee, mbInvoiceToReuse)
    Nothing -> pure Nothing

getLatestPrepaidRegistrationFee ::
  Id SP.Person ->
  ServiceNames ->
  UTCTime ->
  Flow (Maybe DF.DriverFee)
getLatestPrepaidRegistrationFee driverId serviceName now = do
  mResult <- getLatestRegistrationFeeAndInvoice driverId serviceName INV.PREPAID_INVOICE
  forM mResult $ \(registerFee, mbInvoiceToReuse) -> do
    let totalRegisFee = registerFee.platformFee.fee + registerFee.platformFee.cgst + registerFee.platformFee.sgst
    let newStatus = if totalRegisFee > 0 then DF.INACTIVE else DF.CLEARED
    QDF.updateStatus newStatus registerFee.id now
    whenJust mbInvoiceToReuse $ \invoiceToReuse ->
      QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE invoiceToReuse.id
    pure registerFee

getLatestMandateRegistrationFeeAndCheckIfEligible ::
  Id SP.Person ->
  ServiceNames ->
  HighPrecMoney ->
  UTCTime ->
  Flow (Maybe DF.DriverFee, Maybe INV.Invoice)
getLatestMandateRegistrationFeeAndCheckIfEligible driverId serviceName currentDues' now = do
  mResult <- getLatestRegistrationFeeAndInvoice driverId serviceName INV.MANDATE_SETUP_INVOICE
  case mResult of
    Just (registerFee, mbInvoiceToReuse) -> do
      let totalRegisFee = registerFee.platformFee.fee + registerFee.platformFee.cgst + registerFee.platformFee.sgst
      if (totalRegisFee > 0) == (currentDues' > 0)
        then do
          let newStatus = if totalRegisFee > 0 then DF.INACTIVE else DF.CLEARED
          QDF.updateStatus newStatus registerFee.id now
          whenJust mbInvoiceToReuse $ \invoiceToReuse ->
            QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE invoiceToReuse.id
          return (Nothing, Nothing)
        else return (Just registerFee, mbInvoiceToReuse)
    Nothing -> return (Nothing, Nothing)

validateActiveMandateExists :: Id SP.Person -> DriverPlan -> Flow DM.Mandate
validateActiveMandateExists driverId driverPlan = do
  case driverPlan.mandateId of
    Nothing -> throwError $ ActiveMandateDoNotExist driverId.getId
    Just mandateId -> do
      mandate <- B.runInReplica $ QM.findById mandateId >>= fromMaybeM (MandateNotFound mandateId.getId)
      unless (mandate.status == DM.ACTIVE) $ throwError (ActiveMandateDoNotExist driverId.getId)
      return mandate

validateInActiveMandateExists :: Id SP.Person -> DriverPlan -> Flow DM.Mandate
validateInActiveMandateExists driverId driverPlan = do
  case driverPlan.mandateId of
    Nothing -> throwError $ InActiveMandateDoNotExist driverId.getId
    Just mandateId -> do
      mandate <- QM.findById mandateId >>= fromMaybeM (MandateNotFound mandateId.getId)
      unless (mandate.status == DM.INACTIVE) $ throwError (InActiveMandateDoNotExist driverId.getId)
      return mandate

-- | Resolve the effective plan fee for a prepaid subscription purchase.
resolvePrepaidPlanFee ::
  Id SP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Plan ->
  SubscriptionConfig ->
  SP.Person ->
  Flow HighPrecMoney
resolvePrepaidPlanFee driverId merchantId merchantOpCityId plan subscriptionConfig driver = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  currency <- SMerchant.getCurrencyByMerchantOpCity merchantOpCityId
  now <- getCurrentTime
  isMember <- SPayment.checkDriverMembership driverId merchantOpCityId plan.serviceName (Just subscriptionConfig)
  let baseAmount = plan.registrationAmount
  offerBasket <- Payment.mkOfferBasket merchantOpCityId (Just subscriptionConfig.paymentServiceName) baseAmount
  let offerListReq =
        Payment.OfferListReq
          { order = Payment.OfferOrder {orderId = Nothing, amount = baseAmount, currency = currency, basket = offerBasket},
            customer = Just Payment.OfferCustomer {customerId = driverId.getId, email = driver.email, mobile = Nothing},
            planId = plan.id.getId,
            registrationDate = addUTCTime (fromIntegral transporterConfig.timeDiffFromUtc) now,
            dutyDate = addUTCTime (fromIntegral transporterConfig.timeDiffFromUtc) now,
            paymentMode = getPaymentModeAndVehicleCategoryKey plan,
            numOfRides = -1,
            offerListingMetric = if transporterConfig.enableUdfForOffers then Just Payment.IS_VISIBLE else Nothing,
            staticCustomerId = Nothing,
            deviceImei = Nothing,
            membershipStatus = Just (Payment.MembershipStatus (fromMaybe False isMember)),
            udf2Override = Nothing
          }
  offerListResp <- SPayment.offerListCache merchantId driverId merchantOpCityId plan.serviceName offerListReq
  let effectiveFee = case offerListResp.offerResp of
        [] -> plan.registrationAmount
        offers -> (.finalOrderAmount) $ DL.minimumBy (comparing (.finalOrderAmount)) offers
  logInfo $
    "resolvePrepaidPlanFee driverId=" <> driverId.getId
      <> " planId="
      <> plan.id.getId
      <> " vehicleCategory="
      <> show plan.vehicleCategory
      <> " isMember="
      <> show isMember
      <> " effectiveFee="
      <> show effectiveFee
  pure effectiveFee

createPrepaidSubscriptionOrder ::
  ServiceNames ->
  Id SP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Plan ->
  Maybe SPayment.DeepLinkData ->
  Flow (Payment.CreateOrderResp, Id DOrder.PaymentOrder)
createPrepaidSubscriptionOrder serviceName driverId merchantId merchantOpCityId plan mbDeepLinkData = do
  subscriptionConfig <-
    CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOpCityId Nothing serviceName
      >>= fromMaybeM (NoSubscriptionConfigForService merchantOpCityId.getId $ show serviceName)
  driver <- B.runInReplica $ QP.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  driverPhone <- driver.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
  effectivePlanFee <- resolvePrepaidPlanFee driverId merchantId merchantOpCityId plan subscriptionConfig driver
  orderId <- generateGUIDText
  orderShortId <- generateShortId
  nwAddress <- asks (.nwAddress)
  offerBasket <- Payment.mkOfferBasket merchantOpCityId (Just subscriptionConfig.paymentServiceName) effectivePlanFee
  let driverEmail = fromMaybe "test@juspay.in" driver.email
      amount = effectivePlanFee
      createOrderReq =
        Payment.CreateOrderReq
          { orderId = orderId,
            orderShortId = orderShortId.getShortId,
            amount = amount,
            customerId = driver.id.getId,
            customerEmail = driverEmail,
            customerPhone = driverPhone,
            customerFirstName = Just driver.firstName,
            customerLastName = driver.lastName,
            createMandate = Nothing,
            mandateMaxAmount = Nothing,
            mandateFrequency = Nothing,
            mandateStartDate = Nothing,
            mandateEndDate = Nothing,
            metadataGatewayReferenceId = Nothing,
            webhookUrl = Just nwAddress,
            optionsGetUpiDeepLinks = mbDeepLinkData >>= (.sendDeepLink),
            metadataExpiryInMins = mbDeepLinkData >>= (.expiryTimeInMinutes),
            splitSettlementDetails = Nothing,
            basket = offerBasket,
            paymentRules = Nothing,
            autoRefundPostSuccess = Nothing,
            paymentFilter = Nothing,
            udf1 = Nothing,
            udf2 = Nothing,
            udf3 = Nothing
          }
  paymentServiceName <- Payment.decidePaymentService subscriptionConfig.paymentServiceName driver.clientSdkVersion driver.merchantOperatingCityId
  (createOrderCall, pseudoClientId) <- Payment.createOrder merchantId merchantOpCityId paymentServiceName (Just driver.id.getId)
  let commonMerchantId = (cast merchantId :: Id DPayment.Merchant)
      commonPersonId = (cast driver.id :: Id DPayment.Person)
  mbCreateOrderResp <-
    DPayment.createOrderService
      commonMerchantId
      (Just $ cast merchantOpCityId)
      commonPersonId
      Nothing
      Nothing
      DOrder.Normal
      False
      createOrderReq
      createOrderCall
      False
      Nothing
      False -- skipCreateOrderCall
  createOrderResp <- mbCreateOrderResp & fromMaybeM (InternalError "Failed to create payment order")
  let createOrderResp' = SPayment.applyPseudoClientId pseudoClientId createOrderResp
  now <- getCurrentTime
  purchaseId <- generateGUID
  actorInfo <- asks (.actorInfo)
  let paymentOrderId = Id orderId
      planRideCredit = getPlanAmount plan.planBaseAmount
      expiryDate = Nothing
      (ownerType, ownerId) = if DCommon.checkFleetOwnerRole driver.role then (DSP.FLEET_OWNER, driver.id.getId) else (DSP.DRIVER, driver.id.getId)
      subscriptionPurchase =
        DSP.SubscriptionPurchase
          { id = Id purchaseId,
            ownerId = ownerId,
            ownerType = ownerType,
            planId = plan.id,
            planFrequency = plan.frequency,
            planRideCredit = planRideCredit,
            planFee = effectivePlanFee,
            purchaseTimestamp = now,
            paymentOrderId = paymentOrderId,
            financeInvoiceId = Nothing,
            status = DSP.PENDING,
            expiryDate = expiryDate,
            startDate = Nothing,
            vehicleCategory = Just plan.vehicleCategory,
            enableServiceUsageCharge = True,
            waiverOffPercentage = 0.0,
            waiveOfMode = NO_WAIVE_OFF,
            waiveOffEnabledOn = Nothing,
            waiveOffValidTill = Nothing,
            serviceName = PREPAID_SUBSCRIPTION,
            createdBy = Just actorInfo.actorType,
            createdById = actorInfo.actorId,
            updatedBy = Just actorInfo.actorType,
            updatedById = actorInfo.actorId,
            merchantId = merchantId,
            merchantOperatingCityId = merchantOpCityId,
            createdAt = now,
            updatedAt = now,
            reconciliationStatus = Nothing
          }
  SubscriptionPurchaseSvc.createSubscriptionPurchase subscriptionPurchase
  pure (createOrderResp', paymentOrderId)

createMandateInvoiceAndOrder ::
  ServiceNames ->
  Id SP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Plan ->
  Maybe SPayment.DeepLinkData ->
  Flow (Payment.CreateOrderResp, Id DOrder.PaymentOrder)
createMandateInvoiceAndOrder serviceName driverId merchantId merchantOpCityId plan mbDeepLinkData = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  currency <- SMerchant.getCurrencyByMerchantOpCity merchantOpCityId
  subscriptionConfig <-
    CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOpCityId Nothing serviceName
      >>= fromMaybeM (NoSubscriptionConfigForService merchantOpCityId.getId $ show serviceName)
  let allowDueAddition = subscriptionConfig.allowDueAddition
  let paymentServiceName = subscriptionConfig.paymentServiceName
  -- Overdue dues added to the mandate order are discounted first when the old-dues discount campaign covers them.
  driverManualDuesFees <- if allowDueAddition then QDF.findAllByStatusAndDriverIdWithServiceName driverId [DF.PAYMENT_OVERDUE] Nothing serviceName >>= OldDuesDiscount.applyOldDuesDiscount transporterConfig else return []
  let currentDues = calculateDues driverManualDuesFees
  now <- getCurrentTime
  (driverRegisterationFee, invoice) <- getLatestMandateRegistrationFeeAndCheckIfEligible driverId serviceName currentDues now
  let maxMandateAmount = max plan.maxMandateAmount currentDues
  case (driverRegisterationFee, invoice) of
    (Just registerFee, Just inv) -> do
      isReusableInvoice <- checkIfInvoiceIsReusable inv (registerFee : driverManualDuesFees)
      if inv.maxMandateAmount == Just maxMandateAmount && isReusableInvoice
        then do
          let invoiceReuseForOrderCreation = Just (inv.id, inv.invoiceShortId)
          createOrderForDriverFee driverManualDuesFees registerFee currentDues now transporterConfig.mandateValidity invoiceReuseForOrderCreation paymentServiceName subscriptionConfig
        else do
          QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE inv.id
          createOrderForDriverFee driverManualDuesFees registerFee currentDues now transporterConfig.mandateValidity Nothing paymentServiceName subscriptionConfig
    (Just registerFee, Nothing) -> do
      createOrderForDriverFee driverManualDuesFees registerFee currentDues now transporterConfig.mandateValidity Nothing paymentServiceName subscriptionConfig
    (Nothing, _) -> do
      driverFee <- mkDriverFee driverId merchantId merchantOpCityId serviceName plan currency (Just currentDues)
      QDF.create driverFee
      createOrderForDriverFee driverManualDuesFees driverFee currentDues now transporterConfig.mandateValidity Nothing paymentServiceName subscriptionConfig
  where
    mandateOrder currentDues now mandateValidity =
      SPayment.MandateOrder
        { maxAmount = max plan.maxMandateAmount currentDues,
          _type = Payment.REQUIRED,
          frequency = Payment.ASPRESENTED,
          mandateStartDate = T.pack $ show $ utcTimeToPOSIXSeconds now,
          mandateEndDate = T.pack $ show $ utcTimeToPOSIXSeconds $ addUTCTime (secondsToNominalDiffTime (fromIntegral (60 * 60 * 24 * 365 * mandateValidity))) now
        }
    createOrderForDriverFee driverManualDuesFees driverFee currentDues now mandateValidity mbInvoiceIdTuple paymentServiceName subscriptionConfig = do
      let mbMandateOrder = Just $ mandateOrder currentDues now mandateValidity
          splitEnabled = subscriptionConfig.isVendorSplitEnabled == Just True
      if not (null driverManualDuesFees)
        then do
          vendorFees' <- if splitEnabled then concat <$> mapM (QVF.findAllByDriverFeeId . DF.id) driverManualDuesFees else pure []
          let roundedVendorFees = map SPayment.roundVendorFee vendorFees'
          let (vendorFees, hasMigrations) = SPayment.applyVendorMigrations subscriptionConfig.vendorMigrationMappings roundedVendorFees
          when hasMigrations $
            forM_ vendorFees' $ \vf ->
              whenJust (subscriptionConfig.vendorMigrationMappings >>= find (\m -> m.oldVendorId == vf.vendorId)) $ \mapping ->
                QVF.updateVendorId vf.driverFeeId mapping.oldVendorId mapping.newVendorId
          finalInvoiceIdTuple <-
            if hasMigrations && isJust mbInvoiceIdTuple
              then do
                let (invoiceId, _) = fromJust mbInvoiceIdTuple
                QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE invoiceId
                return Nothing
              else return mbInvoiceIdTuple
          SPayment.createOrder (driverId, merchantId, merchantOpCityId) paymentServiceName (driverFee : driverManualDuesFees, []) mbMandateOrder INV.MANDATE_SETUP_INVOICE finalInvoiceIdTuple vendorFees mbDeepLinkData splitEnabled Nothing
        else do
          SPayment.createOrder (driverId, merchantId, merchantOpCityId) paymentServiceName ([driverFee], []) mbMandateOrder INV.MANDATE_SETUP_INVOICE mbInvoiceIdTuple [] mbDeepLinkData splitEnabled Nothing
    calculateDues driverFees = sum $ map (\dueInvoice -> roundToHalf dueInvoice.currency (dueInvoice.govtCharges + dueInvoice.platformFee.fee + dueInvoice.platformFee.cgst + dueInvoice.platformFee.sgst)) driverFees
    checkIfInvoiceIsReusable invoice newDriverFees = do
      allDriverFeeClubedToInvoice <- QINV.findById invoice.id
      let oldLinkedDriverFeeIds = allDriverFeeClubedToInvoice <&> (.driverFeeId)
      let newDriverFeeIds = newDriverFees <&> (.id)
      let intersectionOfDriverFeeIds = oldLinkedDriverFeeIds `intersect` newDriverFeeIds
      return $ length oldLinkedDriverFeeIds == length intersectionOfDriverFeeIds && length newDriverFeeIds == length intersectionOfDriverFeeIds

getDriverServiceTiersIfNeeded :: Id SP.Person -> [Plan] -> Flow (Maybe [DTC.ServiceTierType])
getDriverServiceTiersIfNeeded driverId plans
  | any (isJust . (.airportRideSubscriptionByTier)) plans = fmap (\locked -> locked.selectedServiceTiers) <$> DPLocks.findWithPreferenceLocks driverId
  | otherwise = pure Nothing

convertPlanToPlanEntity :: Id SP.Person -> UTCTime -> Bool -> Maybe DriverPlan -> Maybe SubscriptionConfig -> ServiceNames -> Maybe [DTC.ServiceTierType] -> Plan -> Flow PlanEntity
convertPlanToPlanEntity driverId applicationDate isCurrentPlanEntity driverPlan subscriptionConfig serviceNameParam mbDriverServiceTiers plan@Plan {..} = do
  (dueDriverFeesStored, pendingRegistrationDfee) <- case serviceNameParam of
    PREPAID_SUBSCRIPTION -> do
      pure ([], [])
    _ -> do
      dueDriverFees' <- B.runInReplica $ QDF.findAllFeeByTypeServiceStatusAndDriver serviceNameParam driverId [DF.RECURRING_INVOICE, DF.RECURRING_EXECUTION_INVOICE] [DF.PAYMENT_PENDING, DF.PAYMENT_OVERDUE]
      pendingRegistrationDfee' <- B.runInReplica $ QDF.findAllFeeByTypeServiceStatusAndDriver serviceNameParam driverId [DF.MANDATE_REGISTRATION] [DF.PAYMENT_PENDING]
      pure (dueDriverFees', pendingRegistrationDfee')
  transporterConfig_ <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  -- The driver's own dues are shown after the old-dues discount, which is taken here if they are old enough.
  dueDriverFees <- if isCurrentPlanEntity then OldDuesDiscount.applyOldDuesDiscount transporterConfig_ dueDriverFeesStored else pure dueDriverFeesStored
  walletSubscriptionCity <- isDriverWalletSubscriptionCity transporterConfig_
  currency <- SMerchant.getCurrencyByMerchantOpCity merchantOpCityId
  paymentCurrency <- case currency of
    INR -> pure INR
    EUR -> pure EUR
    _ -> throwError $ InvalidRequest "Invalid currency" -- is it correct?
  offers <- SPayment.offerListCache merchantId driverId merchantOpCityId plan.serviceName =<< makeOfferReq paymentCurrency applicationDate plan.paymentMode transporterConfig_
  let allPendingAndOverDueDriverfee = dueDriverFees <> pendingRegistrationDfee
  invoicesForDfee <- QINV.findByDriverFeeIds (map (.id) allPendingAndOverDueDriverfee)
  now <- getCurrentTime
  mbDriverStat <- QDS.findById (cast driverId)
  let planFareBreakup = mkPlanFareBreakup currency offers.offerResp now
      coinCashLeft = if plan.eligibleForCoinDiscount then Just $ max 0.0 $ maybe 0.0 (.coinCovertedToCashLeft) mbDriverStat else Nothing
      planChargeWithDiscount = find (\x -> x.component == "DISCOUNTED_FEE") planFareBreakup <&> (.amount)
      maxPlanCharge = find (\x -> x.component == "MAX_FEE_LIMIT") planFareBreakup <&> (.amount)
      coinDiscountUpto = min <$> coinCashLeft <*> minMaybe planChargeWithDiscount maxPlanCharge
  driver <- B.runInReplica $ QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  mbtranslation <- CQPTD.findByPlanIdAndLanguage plan.id (fromMaybe ENGLISH driver.language)
  let translatedName = maybe plan.name (.name) mbtranslation
      translatedDescription = maybe plan.description (.description) mbtranslation
      planBaseFrequcency = getPlanBaseFrequency planBaseAmount

  dues <-
    if isCurrentPlanEntity
      then do mkDueDriverFeeInfoEntity serviceNameParam dueDriverFees transporterConfig_
      else return []
  let currentDues = sum $ map (.driverFeeAmount) dues
  let autopayDues = sum $ map (.driverFeeAmount) $ filter (\due -> due.feeType == DF.RECURRING_EXECUTION_INVOICE) dues
  let dueBoothCharges = roundToHalf currency $ sum $ map (.specialZoneAmount) (nubBy (\x y -> (x.startTime == y.startTime) && (x.endTime == y.endTime)) dueDriverFees)
  cancellationPenalties <- getCancellationPenalties (cast driverId) serviceNameParam
  let validInDays = fromMaybe 0 validityInDays
  let driverTierAirportCharges =
        airportRideSubscriptionByTier <&> \tierCharges ->
          maybe tierCharges (\tiers -> filter (\c -> c.serviceTier `elem` tiers) tierCharges) mbDriverServiceTiers
  return
    PlanEntity
      { id = plan.id.getId,
        offers = (makeOfferEntity <$> offers.offerResp) <> (maybe [] (\res -> [res]) $ mkWaiveOfferEntity transporterConfig_ now),
        frequency = planBaseFrequcency,
        name = translatedName,
        description = translatedDescription,
        currentDues,
        autopayDues,
        totalPlanCreditLimit = round maxCreditLimit,
        bankErrors = if isCurrentPlanEntity then calcBankError currency allPendingAndOverDueDriverfee transporterConfig_ now invoicesForDfee else [],
        totalPlanCreditLimitWithCurrency = PriceAPIEntity maxCreditLimit currency,
        currentDuesWithCurrency = PriceAPIEntity currentDues currency,
        autopayDuesWithCurrency = PriceAPIEntity autopayDues currency,
        dueBoothChargesWithCurrency = PriceAPIEntity dueBoothCharges currency,
        coinEntity = CoinEntity <$> coinDiscountUpto <*> (PriceAPIEntity <$> coinDiscountUpto <*> pure currency),
        remainingPlanCreditLimit = Nothing,
        planBaseAmount = getPlanAmount plan.planBaseAmount,
        airportRideSubscriptionByTier = driverTierAirportCharges,
        isSubscriptionWalletManaged = Just (serviceNameParam == YATRI_SUBSCRIPTION && walletSubscriptionCity),
        oldDuesDiscountOffer =
          if any (isJust . (.oldDuesDiscountAmount)) dueDriverFees
            then activeOldDuesDiscount transporterConfig_.oldDuesDiscount now
            else Nothing,
        ..
      }
  where
    -- For prepaid the amount charged (and discounted) is registrationAmount; planBaseAmount is the ride credit and must not be used as the offer base. Postpaid still uses planBaseAmoun
    offerBaseAmount = case serviceNameParam of
      PREPAID_SUBSCRIPTION -> plan.registrationAmount
      _ -> getPlanAmount plan.planBaseAmount
    makeOfferEntity offer =
      OfferEntity
        { title = offer.offerDescription.title,
          description = offer.offerDescription.description,
          tnc = offer.offerDescription.tnc,
          offerId = offer.offerId
        }
    makeOfferReq paymentCurrency date paymentMode_ transporterConfig = do
      let baseAmount = offerBaseAmount
      driver <- QP.findById driverId >>= fromMaybeM (PersonDoesNotExist driverId.getId)
      now <- getCurrentTime
      isMemberEligibleForOffers <- SPayment.checkDriverMembership driverId merchantOpCityId plan.serviceName subscriptionConfig
      offerBasket <- Payment.mkOfferBasket merchantOpCityId ((.paymentServiceName) <$> subscriptionConfig) baseAmount
      let offerOrder = Payment.OfferOrder {orderId = Nothing, amount = baseAmount, currency = paymentCurrency, basket = offerBasket}
          customerReq = Payment.OfferCustomer {customerId = driverId.getId, email = driver.email, mobile = Nothing}
      return
        Payment.OfferListReq
          { order = offerOrder,
            customer = Just customerReq,
            planId = plan.id.getId,
            registrationDate = addUTCTime (fromIntegral transporterConfig.timeDiffFromUtc) date, -- check what can be udf for prepaid
            dutyDate = addUTCTime (fromIntegral transporterConfig.timeDiffFromUtc) now,
            paymentMode = getPaymentModeAndVehicleCategoryKey plan,
            numOfRides = if paymentMode_ == AUTOPAY then 0 else -1,
            offerListingMetric = if transporterConfig.enableUdfForOffers then Just Payment.IS_VISIBLE else Nothing,
            staticCustomerId = Nothing,
            deviceImei = Nothing,
            membershipStatus = Payment.MembershipStatus <$> isMemberEligibleForOffers,
            udf2Override = Nothing
          }
    mkPlanFareBreakup currency offers now = do
      let baseAmount = offerBaseAmount
          (discountAmountOffers, finalOrderAmountOffers) =
            if null offers
              then (0.0, baseAmount)
              else do
                let bestOffer = DL.minimumBy (comparing (.finalOrderAmount)) offers
                if plan.allowStrikeOff
                  then (bestOffer.discountAmount, bestOffer.finalOrderAmount)
                  else (0.0, baseAmount)
          waiveOffPercentage = fromMaybe 0.0 $ driverPlan <&> (.waiverOffPercentage)
          waiveoffMultiplier = 1.0 - (waiveOffPercentage / 100.0)
          waiveOffEnabledOn = fromMaybe now $ driverPlan >>= (.waiveOffEnabledOn)
          waiveOffValidTill = fromMaybe now $ driverPlan >>= (.waiveOffValidTill)
          isWaiveoffValid = now >= waiveOffEnabledOn && now < waiveOffValidTill
          oRegistrationAmount = fromMaybe plan.registrationAmount plan.originalRegistrationAmount
          (discountAmount, finalOrderAmount) =
            if isWaiveoffValid
              then do
                case (driverPlan <&> (.waiveOfMode)) of
                  Just WITH_OFFER -> (max 0.0 (discountAmountOffers + (finalOrderAmountOffers * (waiveOffPercentage / 100.0))), max 0.0 (finalOrderAmountOffers * waiveoffMultiplier))
                  Just WITHOUT_OFFER -> (max 0.0 (baseAmount * (waiveOffPercentage / 100.0)), max 0.0 (baseAmount * waiveoffMultiplier))
                  _ -> (discountAmountOffers, finalOrderAmountOffers)
              else (discountAmountOffers, finalOrderAmountOffers)
      [ PlanFareBreakup {component = "INITIAL_BASE_FEE", amount = baseAmount, amountWithCurrency = PriceAPIEntity baseAmount currency},
        PlanFareBreakup {component = "REGISTRATION_FEE", amount = plan.registrationAmount, amountWithCurrency = PriceAPIEntity plan.registrationAmount currency},
        PlanFareBreakup {component = "ORIGINAL_REGISTRATION_FEE", amount = oRegistrationAmount, amountWithCurrency = PriceAPIEntity oRegistrationAmount currency},
        PlanFareBreakup {component = "MAX_FEE_LIMIT", amount = plan.maxAmount, amountWithCurrency = PriceAPIEntity plan.maxAmount currency},
        PlanFareBreakup {component = "DISCOUNTED_FEE", amount = discountAmount, amountWithCurrency = PriceAPIEntity discountAmount currency},
        PlanFareBreakup {component = "FINAL_FEE", amount = finalOrderAmount, amountWithCurrency = PriceAPIEntity finalOrderAmount currency}
        ]
    driverFeeAndInvoiceIdsWithValidError currency transporterConfig mapDfee now =
      mapMaybe
        ( \invoice -> do
            let isExpiredError = now > maybe now (addUTCTime transporterConfig.bankErrorExpiry) invoice.bankErrorUpdatedAt
            case (invoice.bankErrorMessage, invoice.bankErrorCode, mapDfee M.!? invoice.driverFeeId, isExpiredError) of
              (Just message, Just code, Just dfee, False) ->
                do Just
                  ErrorEntity
                    { message = message,
                      code = code,
                      amount = dfee.govtCharges + dfee.platformFee.fee + dfee.platformFee.cgst + dfee.platformFee.sgst,
                      amountWithCurrency = PriceAPIEntity (dfee.govtCharges + dfee.platformFee.fee + dfee.platformFee.cgst + dfee.platformFee.sgst) currency
                    }
              (_, _, _, _) -> Nothing
        )
    getLatestInvoice = map (maximumBy (compare `on` INV.createdAt)) . groupBy (\a b -> a.driverFeeId == b.driverFeeId) . sortBy (compare `on` INV.driverFeeId)
    calcBankError currency allPendingAndOverDueDriverfee transporterConfig_ now invoicesForDfee = do
      let mapDriverFeeByDriverFeeId = M.fromList (map (\df -> (df.id, df)) allPendingAndOverDueDriverfee)
      driverFeeAndInvoiceIdsWithValidError currency transporterConfig_ mapDriverFeeByDriverFeeId now (getLatestInvoice invoicesForDfee)
    mkWaiveOfferEntity transporterConfig now = do
      let waiveOffPercentage = fromMaybe 0.0 $ driverPlan <&> (.waiverOffPercentage)
          waiveOffEnabledOn = fromMaybe now $ driverPlan >>= (.waiveOffEnabledOn)
          waiveOffValidTill = fromMaybe now $ driverPlan >>= (.waiveOffValidTill)
          isWaiveoffValid = now >= waiveOffEnabledOn && now < waiveOffValidTill
          waiveoffTitle = fromMaybe "NAN" $ subscriptionConfig <&> (.waiveOffOfferTitle)
          waiveoffDesc = fromMaybe "NAN" $ subscriptionConfig <&> (.waiveOffOfferDescription)
      if isWaiveoffValid
        then
          Just $
            OfferEntity
              { title = buildWaiveOffTitle waiveoffTitle waiveOffPercentage,
                description = buildWaiveOffDesc waiveoffDesc waiveOffPercentage waiveOffEnabledOn waiveOffValidTill transporterConfig,
                tnc = Nothing,
                offerId = "NAN"
              }
        else Nothing
    buildWaiveOffTitle title waiveOffPercentage =
      if title == "NAN"
        then Nothing
        else Just $ T.replace "{#percentage#}" (show $ waiveOffPercentage) title
    buildWaiveOffDesc descp waiveOffPercentage waiveOffEnabledOn waiveOffValidTill transporterConfig = do
      let nominalDiffTimeLocale = secondsToNominalDiffTime transporterConfig.timeDiffFromUtc
          waiveOffEnabledOnLocale = DT.addUTCTime nominalDiffTimeLocale waiveOffEnabledOn
          waiveOffValidTillLocale = DT.addUTCTime nominalDiffTimeLocale waiveOffValidTill
      if descp == "NAN"
        then Nothing
        else
          Just $
            T.replace "{#percentage#}" (show $ waiveOffPercentage)
              . T.replace "{#waiveOffStartDate#}" (getDate waiveOffEnabledOnLocale)
              . T.replace "{#waiveOffEndDate#}" (getDate waiveOffValidTillLocale)
              $ descp
    getDate utctime = do
      let day = DT.utctDay utctime
      T.pack $ DT.formatTime DT.defaultTimeLocale "%d-%m-%Y" day

getPlanBaseFrequency :: PlanBaseAmount -> Text
getPlanBaseFrequency planBaseAmount = case planBaseAmount of
  PERRIDE_BASE _ -> "PER_RIDE"
  DAILY_BASE _ -> "DAILY"
  WEEKLY_BASE _ -> "WEEKLY"
  MONTHLY_BASE _ -> "MONTHLY"
  RECHARGE_BASE _ -> "RECHARGE"

mkMandateDetailEntity :: Maybe (Id DM.Mandate) -> Flow (Maybe MandateDetailsEntity)
mkMandateDetailEntity mandateId = do
  case mandateId of
    Just id -> do
      mandate <- B.runInReplica $ QM.findById id >>= fromMaybeM (MandateNotFound id.getId)
      return $
        Just
          MandateDetails
            { status = mandate.status,
              startDate = mandate.startDate,
              endDate = mandate.endDate,
              mandateId = mandate.id.getId,
              payerVpa = mandate.payerVpa,
              frequency = "Aspresented",
              maxAmount = round mandate.maxAmount,
              maxAmountWithCurrency = PriceAPIEntity mandate.maxAmount mandate.currency,
              payerApp = mandate.payerApp,
              autopaySetupDate = mandate.createdAt
            }
    Nothing -> return Nothing

mkDueDriverFeeInfoEntity ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  ServiceNames ->
  [DF.DriverFee] ->
  TransporterConfig ->
  m [DriverDuesEntity]
mkDueDriverFeeInfoEntity serviceName driverFees transporterConfig = do
  mapM
    ( \driverFee -> do
        driverFeesInWindow <- QDF.findFeeInRangeAndDriverIdAndServiceName driverFee.startTime driverFee.endTime driverFee.driverId serviceName
        invoice <- listToMaybe <$> QINV.findActiveByDriverFeeIds [driverFee.id]
        mbPlan <- getPlanDataFromDriverFee driverFee
        let invoiceType = invoice <&> (.paymentMode)
            maxRidesEligibleForCharge = planMaxRides =<< mbPlan
            createdAt =
              if invoiceType `elem` [Just INV.MANUAL_INVOICE, Just INV.MANDATE_SETUP_INVOICE, Nothing]
                then invoice <&> (.createdAt)
                else Nothing
            executionAt =
              if invoiceType == Just INV.AUTOPAY_INVOICE
                then calcExecutionTime transporterConfig (driverFee.autopayPaymentStage) <$> (driverFee.stageUpdatedAt)
                else Nothing
            feeType
              | (\dfee -> dfee.feeType == DF.MANDATE_REGISTRATION) driverFee = DF.MANDATE_REGISTRATION
              | invoiceType == Just INV.AUTOPAY_INVOICE = DF.RECURRING_EXECUTION_INVOICE
              | otherwise = DF.RECURRING_INVOICE
        -- FIXME should we round to half?
        let driverFeeAmount = roundToHalf driverFee.currency (driverFee.govtCharges + driverFee.platformFee.fee + driverFee.platformFee.cgst + driverFee.platformFee.sgst + fromMaybe 0 driverFee.cancellationPenaltyAmount)
        return
          DriverDuesEntity
            { autoPayStage = driverFee.autopayPaymentStage,
              paymentStatus = invoice <&> (.invoiceStatus),
              totalEarnings = driverFee.totalEarnings,
              totalRides = calcNumRides driverFee transporterConfig,
              planAmount = fromMaybe 0.0 driverFee.feeWithoutDiscount,
              planAmountWithCurrency = PriceAPIEntity (fromMaybe 0.0 driverFee.feeWithoutDiscount) driverFee.currency,
              isSplit = length driverFeesInWindow > 1,
              offerAndPlanDetails = driverFee.planOfferTitle,
              rideTakenOn = driverFee.startTime,
              driverFeeAmount,
              driverFeeAmountWithCurrency = PriceAPIEntity driverFeeAmount driverFee.currency,
              createdAt,
              executionAt,
              feeType,
              maxRidesEligibleForCharge,
              isCoinCleared = driverFee.status == DF.CLEARED_BY_YATRI_COINS,
              coinDiscountAmount = driverFee.amountPaidByCoin,
              coinDiscountAmountWithCurrency = flip PriceAPIEntity driverFee.currency <$> driverFee.amountPaidByCoin,
              oldDuesDiscountAmount = driverFee.oldDuesDiscountAmount,
              oldDuesDiscountAmountWithCurrency = flip PriceAPIEntity driverFee.currency <$> driverFee.oldDuesDiscountAmount,
              specialZoneRideCount = driverFee.specialZoneRideCount,
              totalSpecialZoneCharges = driverFee.specialZoneAmount,
              totalSpecialZoneChargesWithCurrency = PriceAPIEntity driverFee.specialZoneAmount driverFee.currency,
              specialZoneRideCharges = driverFee.specialZoneRideCharges,
              totalEarningsWithCurrency = PriceAPIEntity driverFee.totalEarnings driverFee.currency,
              driverFeeId = driverFee.id.getId,
              status = driverFee.status
            }
    )
    driverFees

planMaxRides :: Plan -> Maybe Int
planMaxRides plan = do
  case plan.planBaseAmount of
    PERRIDE_BASE baseAmount -> Just $ round $ (plan.maxAmount) / baseAmount
    _ -> Nothing

getPlanDataFromDriverFee ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  DF.DriverFee ->
  m (Maybe Plan)
getPlanDataFromDriverFee driverFee = do
  let (mbPlanId, mbPaymentMode, serviceName) = (driverFee.planId, driverFee.planMode, driverFee.serviceName)
  case (mbPlanId, mbPaymentMode) of
    (Just planId, _) -> do
      let paymentMode = fromMaybe MANUAL mbPaymentMode
      QPD.findByIdAndPaymentModeWithServiceName planId paymentMode serviceName
    _ -> return Nothing

calcExecutionTime :: TransporterConfig -> Maybe DF.AutopayPaymentStage -> UTCTime -> UTCTime
calcExecutionTime transporterConfig' autopayPaymentStage scheduledAt = do
  let notificationTimeDiff = transporterConfig'.driverAutoPayNotificationTime
      executionTimeDiff = transporterConfig'.driverAutoPayExecutionTime
  case autopayPaymentStage of
    Just DF.NOTIFICATION_SCHEDULED -> addUTCTime (notificationTimeDiff + executionTimeDiff) scheduledAt
    Just DF.NOTIFICATION_ATTEMPTING -> addUTCTime executionTimeDiff scheduledAt
    Just DF.EXECUTION_SCHEDULED -> addUTCTime executionTimeDiff scheduledAt
    _ -> scheduledAt

minMaybe :: Ord a => Maybe a -> Maybe a -> Maybe a
minMaybe (Just a) (Just b) = Just $ min a b
minMaybe a b = a <|> b

getVehicleCategory :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id SP.Person -> SubscriptionConfig -> m DVC.VehicleCategory
getVehicleCategory personId subscriptionConfig = do
  mVehicle <- QVehicle.findById personId
  return $ case mVehicle of
    Nothing -> subscriptionConfig.defaultCityVehicleCategory
    Just vehicle -> fromMaybe (Vehicle.castVehicleVariantToVehicleCategory vehicle.variant) vehicle.category

isOnFreeTrial :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id SP.Person -> SubscriptionConfig -> Int -> Maybe DriverPlan -> m (Bool, Maybe Int)
isOnFreeTrial driverId subscriptionConfig freeTrialDaysLeft mbDriverPlan = do
  numRides :: (Maybe Int) <- Redis.get $ mkCachedKeyTotalRidesByDriverId driverId
  case mbDriverPlan <&> (.isOnFreeTrial) of
    Just False -> return (False, Nothing)
    _ -> do
      driverStats <- if isJust numRides then pure Nothing else QDS.findByPrimaryKey driverId
      let freeTrialRides = fromMaybe 0 $ subscriptionConfig.numberOfFreeTrialRides
      let totalRides = fromMaybe 0 $ numRides <|> (driverStats <&> (.totalRides))
      let isOnFreeTrial' = not $ (totalRides > freeTrialRides && subscriptionConfig.freeTrialRidesApplicable) || freeTrialDaysLeft <= 0
      fork "update free trial flag" $ QDPlan.updateFreeTrialByDriverIdAndServiceName isOnFreeTrial' driverId subscriptionConfig.serviceName
      return (isOnFreeTrial', Just totalRides)

updateWaiveOffByDriver :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> [WaiveOffEntity] -> m ()
updateWaiveOffByDriver merchantOpCityId waiveOffEntities = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  if (length waiveOffEntities) > transporterConfig.bulkWaiveOffLimit
    then throwError $ InvalidRequest "Length entities exceeds bulk update limit"
    else QDPlan.updateAllWithWaiveOffPercantageAndType waiveOffEntities

getCancellationPenalties :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id SP.Driver -> ServiceNames -> m [CancellationPenaltyInformation]
getCancellationPenalties driverId serviceName = do
  unbilledDriverFees <- QDF.findUnbilledCancellationPenaltiesForDriver driverId serviceName
  let unbilledPenalties = map (mkCancellationPenaltyInfo False Nothing) unbilledDriverFees
  billedDriverFees <- QDF.findSubscriptionFeesWithCancellationPenalties driverId serviceName
  let rPenalties = filter (\billedDriverFee -> billedDriverFee.feeType == DF.RECURRING_INVOICE) billedDriverFees
      rEPenaltiesSplitOfDriverFeeIds = mapMaybe (.splitOfDriverFeeId) $ filter (\billedDriverFee -> billedDriverFee.feeType == DF.RECURRING_EXECUTION_INVOICE && billedDriverFee.splitOfDriverFeeId /= Nothing) billedDriverFees
  parentRecurringExecution <- QDF.findParentRecurringExecutionBySplitOfDriverFeeIds rEPenaltiesSplitOfDriverFeeIds
  let allManualFeeIds = nub $ (.id) <$> rPenalties
      allExecutionFeeIds = nub $ (.id) <$> parentRecurringExecution
  let allSubscriptionFeeIds = allManualFeeIds <> allExecutionFeeIds
  originalPenalties <- nub <$> QDF.findOriginalCancellationPenaltiesForSubscriptionFee allSubscriptionFeeIds
  let billedPenalties = map (\penalty -> let payType = penalty.addedToFeeId >>= \feeId -> if feeId `elem` allManualFeeIds then Just MANUAL else if feeId `elem` allExecutionFeeIds then Just AUTOPAY else Nothing in mkCancellationPenaltyInfo True payType penalty) originalPenalties
  return $ nubBy (\a b -> a.id == b.id) $ filter (\p -> p.amount > 0) $ unbilledPenalties <> billedPenalties
  where
    mkCancellationPenaltyInfo isBilled payType driverFee =
      CancellationPenaltyInformation
        { id = driverFee.id.getId,
          startTime = driverFee.startTime,
          endTime = driverFee.endTime,
          paymentMode = payType,
          numRideCancelled = driverFee.numRides,
          amount = fromMaybe 0.0 driverFee.cancellationPenaltyAmount,
          gst = if isBilled then cancellationGst (fromMaybe 0.0 driverFee.cancellationPenaltyAmount) else 0.0,
          ..
        }

-- | GST component embedded in a (GST-inclusive) cancellation penalty amount.
cancellationGst :: HighPrecMoney -> HighPrecMoney
cancellationGst amount = amount * 0.18 / 1.18

-- | Full chronological cancellation-charge history (incurred -> billed -> paid).
-- Drives off every CANCELLATION_PENALTY row and resolves the parent invoice it was folded
-- into, so paid charges remain visible after the invoice clears (which 'getCancellationPenalties'
-- drops). Newest first, with optional offset/limit for parity with payment history.
getCancellationChargeHistory ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id SP.Driver ->
  ServiceNames ->
  Maybe Int ->
  Maybe Int ->
  m CancellationChargeHistoryRes
getCancellationChargeHistory driverId serviceName mbLimit mbOffset = do
  -- Ordering (newest first), the zero/null-amount exclusion, and limit/offset are handled
  -- in the storage query, so we only resolve parent invoices for the returned page.
  penalties <- QDF.findAllCancellationPenaltiesForDriver driverId serviceName mbLimit mbOffset
  let parentIds = nub $ mapMaybe (.addedToFeeId) penalties
  parents <- QDF.findDriverFeesByIds parentIds
  let parentMap = M.fromList $ map (\pf -> (pf.id, pf)) parents
      charges = map (mkCancellationChargeHistoryItem parentMap) penalties
  return $ CancellationChargeHistoryRes {charges}
  where
    paidStatuses = [DF.CLEARED, DF.COLLECTED_CASH, DF.CLEARED_BY_YATRI_COINS, DF.SETTLED]
    mkCancellationChargeHistoryItem parentMap penalty =
      let mbParent = penalty.addedToFeeId >>= (`M.lookup` parentMap)
          chargeState
            | penalty.status `elem` [DF.EXEMPTED, DF.INACTIVE] = WAIVED
            | otherwise = case mbParent of
              Nothing -> if isJust penalty.addedToFeeId then BILLED_UNPAID else PENDING
              Just parent
                | parent.status == DF.EXEMPTED -> WAIVED
                | parent.status `elem` paidStatuses -> PAID
                | otherwise -> BILLED_UNPAID
          mbPaymentMode =
            mbParent >>= \parent -> case parent.feeType of
              DF.RECURRING_INVOICE -> Just MANUAL
              DF.RECURRING_EXECUTION_INVOICE -> Just AUTOPAY
              _ -> Nothing
          penaltyAmount = fromMaybe 0.0 penalty.cancellationPenaltyAmount
       in CancellationChargeHistoryItem
            { id = penalty.id.getId,
              incurredAt = penalty.createdAt,
              startTime = penalty.startTime,
              endTime = penalty.endTime,
              numRideCancelled = penalty.numRides,
              amount = penaltyAmount,
              currency = penalty.currency,
              gst = if chargeState `elem` [PENDING, WAIVED] then 0.0 else cancellationGst penaltyAmount,
              state = chargeState,
              paymentMode = mbPaymentMode,
              paidAt = if chargeState == PAID then penalty.collectedAt <|> (mbParent >>= (.collectedAt)) <|> (mbParent <&> (.updatedAt)) else Nothing,
              parentFeeId = penalty.addedToFeeId <&> (.getId),
              planOfferTitle = mbParent >>= (.planOfferTitle)
            }

-- | One special-ride charge as shown on the Yatri Plan screen.
--
-- isWaived is true only for fare policies marked PlanBased on a plan that sets
-- waivesSpecialRideCharges. Airport / Intercity / Rental are configured FixedAmount, which no plan
-- can waive, so they report False on every plan -- matching the mockup, where those three show the
-- same price on both the Daily Per Ride and Daily Unlimited screens.
--
-- amount is always the charge itself, so the UI can strike it through when waived rather than
-- losing the number. isEligible is Nothing where eligibility is not yet resolvable (see
-- fareCategories).
data FareCategoryEntity = FareCategoryEntity
  { category :: Text,
    isWaived :: Bool,
    isEligible :: Maybe Bool,
    amount :: HighPrecMoney,
    amountWithCurrency :: PriceAPIEntity,
    tiers :: Maybe [FareTierEntity]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

-- | Populated for any category whose fare policy points at a platform_fee_slab set (see
-- Storage.CachedQueries.PlatformFeeSlab), the same rows SharedLogic.FareCalculator reads to
-- resolve the actual per-ride charge. Absent when the policy has no slab set, in which case the
-- category falls back to a single flat amount (farePolicy.platformFee).
data FareTierEntity = FareTierEntity
  { minDistanceMeters :: Int,
    maxDistanceMeters :: Maybe Int,
    amount :: HighPrecMoney,
    amountWithCurrency :: PriceAPIEntity
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data FareCategoriesRes = FareCategoriesRes
  { planId :: Text,
    planName :: Text,
    categories :: [FareCategoryEntity]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

-- | Computed on read from live fare_policy/conditional_charges rows, the same principle as
-- PriceBreakup.getPriceBreakup: no stored snapshot, so a displayed price cannot drift from what
-- actually gets charged.
--
-- Scope of the category list is the intersection of what the merchant's operating city configures
-- (fare_product rows for this city) and what the plan covers (fare products whose service tier maps
-- to the plan's vehicle category) -- so a Cab plan never shows Auto-only categories, and a city that
-- does not run Rental shows no Rental row.
--
-- A category is charged (FixedAmount, never waivable), plan-dependent (PlanBased, waived per
-- plan.waivesSpecialRideCharges), or always free (NoCharge -- e.g. Purple ride for Cab, which shows
-- "Included" on every plan). MAHILA_SHAKTI/RENTAL/INTERCITY/AIRPORT come from fare_product rows;
-- PURPLE_RIDE/AUTO_INSTANT are conditional_charges on the vehicle category's base OneWay policy,
-- since neither is a distinct service tier or trip category.
--
-- Eligibility resolved: MAHILA_SHAKTI via the Cohort# driver tag, RENTAL and INTERCITY via
-- DriverInformation switches, PURPLE_RIDE always True (no opt-in gate exists). AIRPORT is Nothing
-- pending the namma_tag name for the Airport Priority Drivers whitelist; AUTO_INSTANT is Nothing,
-- blocked on cohort work. Callers that don't want per-driver gating (e.g. the plan-detail screen,
-- which shows every category uniformly) should ignore this field rather than filter on it.
-- EsqDBReplicaFlow: the airport check resolves fareProduct.area through
-- Lib.Queries.SpecialLocation.findById, which runs in replica. This is a read-only display path, so
-- replica is the right side to read from.
fareCategories ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) =>
  Id Plan ->
  Maybe Text ->
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  m FareCategoriesRes
fareCategories planId mbPlanName (driverId, _merchantId, merchantOpCityId) = do
  -- name is an optional QueryParam on the route -- when the caller has it (the common case, since
  -- the plan list/detail screens already carry it), pin the exact row for a clearer 404 on
  -- mismatch; when omitted, planId alone is enough (id is not globally unique across
  -- PaymentMode, but fare-category data doesn't vary by that, so any matching row works).
  plan <- case mbPlanName of
    Just planName -> QPlanExtra.findByIdAndName planId planName >>= fromMaybeM (PlanNotFound planId.getId)
    Nothing -> QPlanExtra.findById planId >>= fromMaybeM (PlanNotFound planId.getId)
  now <- getCurrentTime
  mbPerson <- QPerson.findById driverId
  mbLocked <- DPLocks.findWithPreferenceLocks driverId
  fareProducts <- CQFareProduct.findAllFareProductByMerchantOpCityId merchantOpCityId
  let relevantProducts =
        filter
          (\fp -> fp.enabled && Vehicle.castVehicleVariantToVehicleCategory (Vehicle.castServiceTierToVariant fp.vehicleServiceTier) == plan.vehicleCategory)
          fareProducts
  entries <- catMaybes <$> mapM (toFareCategory plan now mbPerson mbLocked) relevantProducts
  conditionalEntries <- conditionalChargeCategories plan now mbPerson mbLocked relevantProducts
  pure $
    FareCategoriesRes
      { planId = planId.getId,
        planName = plan.name,
        categories = nubBy (\a b -> a.category == b.category) (entries <> conditionalEntries)
      }
  where
    toFareCategory plan now mbPerson mbLocked fareProduct = do
      mbCategory <- categoryOf fareProduct
      case mbCategory of
        Nothing -> pure Nothing
        Just categoryName -> do
          mbFarePolicy <- CQFP.findFarePolicyFromDB fareProduct.farePolicyId
          case mbFarePolicy of
            Nothing -> pure Nothing
            Just farePolicy -> case waivedFor farePolicy.platformFeeChargesBy plan of
              Nothing -> pure Nothing
              Just isWaived -> do
                mbTiers <- maybe (pure Nothing) (slabTiers farePolicy.currency) farePolicy.platformFeeSlabSetId
                let flatAmt = fromMaybe 0 farePolicy.platformFee + fromMaybe 0 farePolicy.cgst + fromMaybe 0 farePolicy.sgst
                    amt = maybe flatAmt (DL.minimum . map (.amount)) mbTiers
                pure $
                  Just
                    FareCategoryEntity
                      { category = categoryName,
                        isWaived,
                        isEligible = eligibilityFor categoryName now mbPerson mbLocked,
                        amount = amt,
                        amountWithCurrency = PriceAPIEntity amt farePolicy.currency,
                        tiers = mbTiers
                      }

    -- Shared across fare policies, not per policy -- see SharedLogic.FareCalculator for why.
    slabTiers currency slabSetId = do
      slabs <- CQPlatformFeeSlab.findAllBySlabSetId slabSetId
      pure $
        if null slabs
          then Nothing
          else
            Just $
              DL.sortOn (.minDistanceMeters) $
                map
                  ( \s ->
                      -- GST-inclusive, matching how FareCalculator actually charges this tier
                      -- (platformFee + platformFee * cgstPercentage + platformFee * sgstPercentage)
                      -- -- keeps this consistent with the flatAmt fallback above, which also
                      -- includes cgst/sgst.
                      let tierAmount = s.platformFee + s.platformFee * s.cgstPercentage + s.platformFee * s.sgstPercentage
                       in FareTierEntity
                            { minDistanceMeters = s.minDistanceMeters,
                              maxDistanceMeters = s.maxDistanceMeters,
                              amount = tierAmount,
                              amountWithCurrency = PriceAPIEntity tierAmount currency
                            }
                  )
                  slabs

    -- NoCharge is now emitted, not excluded: it represents a special ride that is always free
    -- (e.g. Purple ride for Cab), which the mockup shows as a normal "Included" row, not an absent
    -- one. SlabBased/Subscription/None remain excluded -- they are not "special ride, always- or
    -- plan-dependently-charged" fees in the sense this endpoint reports on.
    waivedFor chargesBy plan = case chargesBy of
      DFP.NoCharge -> Just True
      DFP.PlanBased -> Just (fromMaybe False plan.waivesSpecialRideCharges)
      DFP.FixedAmount -> Just False
      _ -> Nothing

    -- Each category is identified by whatever the config actually keys it on: service tier for
    -- Mahila Shakti, trip category for Rental/Intercity, and pickup special location for Airport.
    categoryOf fareProduct
      | fareProduct.vehicleServiceTier == DTC.MAHILA_SHAKTI = pure $ Just "MAHILA_SHAKTI"
      | otherwise = case fareProduct.tripCategory of
        DTC.Rental _ -> pure $ Just "RENTAL"
        DTC.InterCity _ _ -> pure $ Just "INTERCITY"
        _ -> case SL.pickupSpecialZoneIdFromArea fareProduct.area of
          Just specialLocationId -> do
            mbSpecialLocation <- QSpecialLocation.findById (Id specialLocationId)
            -- "SureAirport" is the live category string, already relied on by
            -- SharedLogic.AirportEntryFee.isAirportPickupArea.
            pure $ if maybe False (\sl -> sl.category == "SureAirport") mbSpecialLocation then Just "AIRPORT" else Nothing
          Nothing -> pure Nothing

    -- Purple ride and Auto instant are conditional add-ons to an ordinary ride, not distinct
    -- vehicle service tiers or trip categories, so categoryOf's fare_product scan cannot find
    -- them. They live on the vehicle category's base OneWay fare policy via conditional_charges
    -- instead -- the same mechanism SAFETY_PLUS_CHARGES already uses (see Driver.hs:1889).
    conditionalChargeCategories plan now mbPerson mbLocked relevantProducts =
      case find isBaseOneWayProduct relevantProducts of
        Nothing -> pure []
        Just baseProduct -> do
          mbBaseFarePolicy <- CQFP.findFarePolicyFromDB baseProduct.farePolicyId
          case mbBaseFarePolicy of
            Nothing -> pure []
            Just baseFarePolicy -> do
              charges <- QConditionalCharges.findAllByFp baseFarePolicy.id.getId
              pure $ mapMaybe (toConditionalEntry plan now mbPerson mbLocked baseFarePolicy.currency) charges

    isBaseOneWayProduct fp = case fp.tripCategory of
      DTC.OneWay DTC.OneWayOnDemandDynamicOffer -> fp.area == SL.Default
      _ -> False

    -- Purple ride and Auto instant have no platform_fee_charges_by column of their own (that would
    -- need a schema change for a distinction this simple) -- their waived/charged rule is fixed in
    -- code instead: Purple ride is always included, Auto instant follows the plan the same way
    -- Mahila Shakti does.
    toConditionalEntry plan now mbPerson mbLocked currency chargeRow = do
      (categoryName, isWaived) <- case chargeRow.chargeCategory of
        DCCE.PURPLE_RIDE_CHARGE -> Just ("PURPLE_RIDE", True)
        DCCE.AUTO_INSTANT_CHARGE -> Just ("AUTO_INSTANT", fromMaybe False plan.waivesSpecialRideCharges)
        _ -> Nothing
      Just
        FareCategoryEntity
          { category = categoryName,
            isWaived,
            isEligible = eligibilityFor categoryName now mbPerson mbLocked,
            amount = chargeRow.charge,
            amountWithCurrency = PriceAPIEntity chargeRow.charge currency,
            tiers = Nothing
          }

    eligibilityFor categoryName now mbPerson mbLocked = case categoryName of
      "MAHILA_SHAKTI" -> Just $ hasCohortTag DTC.MAHILA_SHAKTI now mbPerson
      "RENTAL" -> Just $ maybe False (\(locked :: DPLocks.LockedDriver) -> locked.canSwitchToRental) mbLocked
      "INTERCITY" -> Just $ maybe False (\(locked :: DPLocks.LockedDriver) -> locked.canSwitchToInterCity) mbLocked
      -- Every driver can take purple rides -- there is no opt-in or cohort gating them. Note this
      -- only takes effect once purple rides are priced as their own fare product: today the concept
      -- exists solely as booking.disabilityTag (a rider attribute) and the PurpleRideCompleted coin
      -- reward, neither of which is a chargeable fare category, so categoryOf cannot yet emit it.
      "PURPLE_RIDE" -> Just True
      _ -> Nothing

    -- Same gate dispatch uses (Storage.Queries.Person.GetNearestDrivers.isTierEligibleForDriver):
    -- the cohort tag value is always "Cohort#<tier>", and expired tags do not count.
    hasCohortTag tier now mbPerson =
      Yudhishthira.elemTagNameValue
        (LYT.TagNameValue ("Cohort#" <> show tier))
        (Yudhishthira.filterExpiredTags' now (fromMaybe [] (mbPerson >>= (.driverTag))))
