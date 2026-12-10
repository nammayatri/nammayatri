{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE CPP #-}
{-# OPTIONS_GHC -Wwarn=x-partial #-}

module Tools.Payment
  ( module Reexport,
    createOrder,
    createOrderWithGatewayReferenceId,
    withGatewayReferenceId,
    getPaymentServiceConfig,
    updateOrder,
    orderStatus,
    abortOrder,
    refundOrder,
    PaymentServiceType (..),
    createCustomer,
    getCustomer,
    createEphemeralKeys,
    getStripePublishableKey,
    getCardList,
    createPaymentIntent,
    updatePaymentMethodInIntent,
    capturePaymentIntent,
    updateAmountInPaymentIntent,
    createSetupIntent,
    deleteCard,
    getPaymentIntent,
    cancelPaymentIntent,
    verifyVpa,
    VendorSplitDetails (..),
    SplitType (..),
    mkSplitSettlementDetails,
    mkUnaggregatedSplitSettlementDetails,
    mkUnaggregatedRefundSplitSettlementDetails,
    groupSumVendorSplits,
    roundVendorFee,
    getIsSplitEnabled,
    getIsRefundSplitEnabled,
    getIsPercentageSplit,
    useDomainOffers,
    roundToTwoDecimalPlaces,
    fetchGatewayReferenceId,
    fetchOfferSKUConfig,
    substituteVehicleTypeInOfferSKU,
    substituteOverrideTypeInOfferSKU,
    mkOfferBasket,
    extractSplitSettlementDetailsAmount,
    getPaymentOrderValidity,
    offerList,
    offerApply,
    createRefund,
    getRefund,
    createPayment,
    refundPayment,
    refundPaymentByServiceType,
    getRefundStatus,
    loadLoyaltyProgramMap,
    resolvePaymentServiceByMode,
  )
where

import Control.Applicative ((<|>))
import Data.Aeson
import Data.List (groupBy, sortBy, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantServiceConfig as DMSC
import qualified Domain.Types.MerchantServiceUsageConfig as DMSUC
import qualified Domain.Types.PlaceBasedServiceConfig as Fields
import Domain.Types.TicketPlace
import qualified EulerHS.Language as L
import Kernel.External.Payment.Interface as Reexport hiding
  ( Wallet,
    abortOrder,
    autoRefunds,
    cancelPaymentIntent,
    capturePaymentIntent,
    createCustomer,
    createEphemeralKeys,
    createOrder,
    createPayment,
    createPaymentIntent,
    createRefund,
    createSetupIntent,
    deleteCard,
    getCardList,
    getCustomer,
    getPaymentIntent,
    getRefund,
    getRefundStatus,
    isSplitEnabled,
    offerApply,
    offerList,
    orderStatus,
    refundPayment,
    updateAmountInPaymentIntent,
    updateOrder,
    updatePaymentMethodInIntent,
  )
import qualified Kernel.External.Payment.Interface as Payment
import qualified Kernel.External.Payment.Juspay.Config as JuspayConfig
import qualified Kernel.External.Payment.Stripe.Config as Fields
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Version
import Kernel.Utils.Common
import Kernel.Utils.TH (mkHttpInstancesForEnum)
import Kernel.Utils.Version
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Domain.Types.Account as FAccount
import Lib.Payment.Domain.Types.PaymentOrder
import qualified SharedLogic.MessageBuilder as MessageBuilder
import qualified Storage.CachedQueries.PlaceBasedServiceConfig as CQPBSC
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import System.Environment as SE

-- RideBooking (BoothOnline / Kaali-Peeli): uses Paytm EDC from shared-kernel (PaytmEDCConfig).
rideBookingPaymentService :: Payment.PaymentService
rideBookingPaymentService = Payment.PaytmEDC

createOrder :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id TicketPlace) -> PaymentServiceType -> Maybe Text -> Maybe Version -> Maybe Bool -> Payment.CreateOrderReq -> m Payment.CreateOrderResp
createOrder = createOrderWithGatewayReferenceId Nothing

-- | createOrder, opening the order on the given Juspay gateway instead of the one in the merchant
-- service config. Nothing keeps the merchant service config's gateway.
--
-- The override goes on the config rather than on the request because the shared kernel's
-- createOrder overwrites metadataGatewayReferenceId with the config's gatewayReferenceId.
createOrderWithGatewayReferenceId :: ServiceFlow m r => Maybe Text -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id TicketPlace) -> PaymentServiceType -> Maybe Text -> Maybe Version -> Maybe Bool -> Payment.CreateOrderReq -> m Payment.CreateOrderResp
createOrderWithGatewayReferenceId mbGatewayReferenceId = runWithServiceConfigAndServiceName (Payment.createOrder . withGatewayReferenceId mbGatewayReferenceId)

withGatewayReferenceId :: Maybe Text -> Payment.PaymentServiceConfig -> Payment.PaymentServiceConfig
withGatewayReferenceId (Just gatewayReferenceId) (Payment.JuspayConfig cfg) = Payment.JuspayConfig $ cfg {JuspayConfig.gatewayReferenceId = Just gatewayReferenceId}
withGatewayReferenceId _ vsc = vsc

-- | Resolve the payment service config without calling the gateway.
--
-- For callers that must build the gateway's own request payload but must not send it -- an order
-- another system opens on our behalf under the same order short id. Goes through
-- runWithServiceConfigAndServiceName so the place-based override and service-name resolution stay
-- identical to an actual call; only the final step differs, handing back the config instead of using it.
getPaymentServiceConfig :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id TicketPlace) -> PaymentServiceType -> Maybe Version -> m Payment.PaymentServiceConfig
getPaymentServiceConfig merchantId merchantOperatingCityId mbPlaceId paymentServiceType clientSdkVersion =
  runWithServiceConfigAndServiceName (\vsc _ _ -> pure vsc) merchantId merchantOperatingCityId mbPlaceId paymentServiceType Nothing clientSdkVersion Nothing ()

updateOrder :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id TicketPlace) -> PaymentServiceType -> Maybe Text -> Maybe Version -> Maybe Bool -> Payment.OrderUpdateReq -> m Payment.OrderUpdateResp
updateOrder = runWithServiceConfigAndServiceName Payment.updateOrder

orderStatus :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id TicketPlace) -> PaymentServiceType -> Maybe Text -> Maybe Version -> Maybe Bool -> Payment.OrderStatusReq -> m Payment.OrderStatusResp
orderStatus = runWithServiceConfigAndServiceName Payment.orderStatus

abortOrder :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id TicketPlace) -> PaymentServiceType -> Maybe Text -> Maybe Version -> Maybe Bool -> Payment.OrderStatusReq -> m Payment.OrderStatusResp
abortOrder = runWithServiceConfigAndServiceName Payment.abortOrder

offerList :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id TicketPlace) -> PaymentServiceType -> Maybe Text -> Maybe Version -> Payment.OfferListReq -> m Payment.OfferListResp
offerList merchantId merchantOperatingCityId mbPlaceId paymentServiceType mRoutingId clientSdkVersion = runWithServiceConfigAndServiceName Payment.offerList merchantId merchantOperatingCityId mbPlaceId paymentServiceType mRoutingId clientSdkVersion Nothing

offerApply :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id TicketPlace) -> PaymentServiceType -> Maybe Text -> Maybe Version -> Payment.OfferApplyReq -> m Payment.OfferApplyResp
offerApply merchantId merchantOperatingCityId mbPlaceId paymentServiceType mRoutingId clientSdkVersion = runWithServiceConfigAndServiceName Payment.offerApply merchantId merchantOperatingCityId mbPlaceId paymentServiceType mRoutingId clientSdkVersion Nothing

refundOrder :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id TicketPlace) -> PaymentServiceType -> Maybe Text -> Maybe Version -> Payment.AutoRefundReq -> m Payment.AutoRefundResp
refundOrder merchantId merchantOperatingCityId mbPlaceId paymentServiceType mRoutingId clientSdkVersion = runWithServiceConfigAndServiceName Payment.autoRefunds merchantId merchantOperatingCityId mbPlaceId paymentServiceType mRoutingId clientSdkVersion Nothing

verifyVpa :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id TicketPlace) -> PaymentServiceType -> Maybe Text -> Maybe Version -> Payment.VerifyVPAReq -> m Payment.VerifyVPAResp
verifyVpa merchantId merchantOperatingCityId mbPlaceId paymentServiceType mRoutingId clientSdkVersion = runWithServiceConfigAndServiceName Payment.verifyVPA merchantId merchantOperatingCityId mbPlaceId paymentServiceType mRoutingId clientSdkVersion Nothing

---- Ride Payment Related Functions (mostly stripe) ---
createCustomer :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> CreateCustomerReq -> m CreateCustomerResp
createCustomer = runWithServiceConfig1 Payment.createCustomer (.createPaymentCustomer)

getCustomer :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> CustomerId -> m CreateCustomerResp
getCustomer = runWithServiceConfig1 Payment.getCustomer (.createPaymentCustomer)

createEphemeralKeys :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> CustomerId -> m Text
createEphemeralKeys = runWithServiceConfig1 Payment.createEphemeralKeys (.createEphemeralKeys)

getStripePublishableKey :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> m (Maybe Text, Maybe Int)
getStripePublishableKey merchantId merchantOperatingCityId paymentMode = do
  paymentService <- resolvePaymentServiceByMode (.createSetupIntent) merchantOperatingCityId paymentMode
  if paymentService `notElem` [Payment.Stripe, Payment.StripeTest]
    then pure (Nothing, Nothing)
    else do
      mbMerchantServiceConfig <-
        getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.PaymentService paymentService)}) Nothing
      pure $ case (.serviceConfig) <$> mbMerchantServiceConfig of
        Just (DMSC.PaymentServiceConfig (Payment.StripeConfig stripeCfg)) -> (stripeCfg.publishableKey, stripeCfg.publishableKeyVersion)
        _ -> (Nothing, Nothing)

getCardList :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> CustomerId -> m CustomerCardListResp
getCardList = runWithServiceConfig1 Payment.getCardList (.getCardList)

createPaymentIntent :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> CreatePaymentIntentReq -> m CreatePaymentIntentResp
createPaymentIntent = runWithServiceConfig1 Payment.createPaymentIntent (.createPaymentIntent)

cancelPaymentIntent :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> PaymentIntentId -> m CreatePaymentIntentResp
cancelPaymentIntent = runWithServiceConfig1 Payment.cancelPaymentIntent (.cancelPaymentIntent)

getPaymentIntent :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> PaymentIntentId -> m CreatePaymentIntentResp
getPaymentIntent = runWithServiceConfig1 Payment.getPaymentIntent (.createPaymentIntent)

updatePaymentMethodInIntent :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> PaymentIntentId -> PaymentMethodId -> m ()
updatePaymentMethodInIntent = runWithServiceConfig2 Payment.updatePaymentMethodInIntent (.updatePaymentMethodInIntent)

-- | The application-fee argument is 'Nothing' for an intent created platform-only (no transfer_data);
--   Stripe rejects the parameter outright on such an intent, so it must be omitted rather than zeroed.
capturePaymentIntent :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> PaymentIntentId -> HighPrecMoney -> Maybe HighPrecMoney -> m ()
capturePaymentIntent = runWithServiceConfig3 Payment.capturePaymentIntent (.capturePaymentIntent)

updateAmountInPaymentIntent :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> PaymentIntentId -> HighPrecMoney -> Maybe HighPrecMoney -> m ()
updateAmountInPaymentIntent = runWithServiceConfig3 Payment.updateAmountInPaymentIntent (.updateAmountInPaymentIntent)

createSetupIntent :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> CustomerId -> m CreateSetupIntentResp
createSetupIntent = runWithServiceConfig1 Payment.createSetupIntent (.createSetupIntent)

deleteCard :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> PaymentMethodId -> m ()
deleteCard = runWithServiceConfig1 Payment.deleteCard (.deleteCard)

createRefund :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> Payment.CreateRefundReq -> m Payment.CreateRefundResp
createRefund = runWithServiceConfig1 Payment.createRefund (.createRefunds)

getRefund :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> Payment.GetRefundReq -> m Payment.GetRefundResp
getRefund = runWithServiceConfig1 Payment.getRefund (.getRefunds)

createPayment :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> Maybe Text -> Payment.CreatePaymentReq -> m Payment.CreatePaymentResp
createPayment = runWithServiceConfig2 Payment.createPayment (.createPaymentIntent)

refundPayment :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> Maybe Text -> Payment.RefundPaymentReq -> m Payment.RefundPaymentResp
refundPayment = runWithServiceConfig2 Payment.refundPayment (.createRefunds)

refundPaymentByServiceType :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id TicketPlace) -> PaymentServiceType -> Maybe Text -> Maybe Version -> Payment.RefundPaymentReq -> m Payment.RefundPaymentResp
refundPaymentByServiceType merchantId merchantOperatingCityId mbPlaceId paymentServiceType mRoutingId clientSdkVersion =
  runWithServiceConfigAndServiceName Payment.refundPayment merchantId merchantOperatingCityId mbPlaceId paymentServiceType mRoutingId clientSdkVersion Nothing

getRefundStatus :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe DMPM.PaymentMode -> Payment.GetRefundReq -> m Payment.RefundPaymentResp
getRefundStatus = runWithServiceConfig1 Payment.getRefundStatus (.getRefunds)

runWithServiceConfigAndServiceName ::
  ServiceFlow m r =>
  (Payment.PaymentServiceConfig -> Maybe Text -> req -> m resp) ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id TicketPlace) ->
  PaymentServiceType ->
  Maybe Text ->
  Maybe Version ->
  Maybe Bool ->
  req ->
  m resp
runWithServiceConfigAndServiceName func merchantId merchantOperatingCityId mbPlaceId paymentServiceType mRoutingId clientSdkVersion mbIsMockPayment req = do
  placeBasedConfig <- case mbPlaceId of
    Just id -> do
      paymentServiceName <- decidePaymentService (DMSC.PaymentService Payment.Juspay) clientSdkVersion
      CQPBSC.findByPlaceIdAndServiceName id paymentServiceName
    Nothing -> return Nothing
  paymentServiceName <- getPaymentServiceByType paymentServiceType
  merchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just paymentServiceName}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Payment" (show rideBookingPaymentService))
  case (placeBasedConfig <&> (.serviceConfig)) <|> Just merchantServiceConfig.serviceConfig of
    Just (DMSC.PaymentServiceConfig vsc) -> func (overrideMockUrlIfNeeded vsc mbIsMockPayment) mRoutingId req
    Just (DMSC.MetroPaymentServiceConfig vsc) -> func (overrideMockUrlIfNeeded vsc mbIsMockPayment) mRoutingId req
    Just (DMSC.BusPaymentServiceConfig vsc) -> func (overrideMockUrlIfNeeded vsc mbIsMockPayment) mRoutingId req
    Just (DMSC.BbpsPaymentServiceConfig vsc) -> func (overrideMockUrlIfNeeded vsc mbIsMockPayment) mRoutingId req
    Just (DMSC.MultiModalPaymentServiceConfig vsc) -> func (overrideMockUrlIfNeeded vsc mbIsMockPayment) mRoutingId req
    Just (DMSC.PassPaymentServiceConfig vsc) -> func (overrideMockUrlIfNeeded vsc mbIsMockPayment) mRoutingId req
    Just (DMSC.ParkingPaymentServiceConfig vsc) -> func (overrideMockUrlIfNeeded vsc mbIsMockPayment) mRoutingId req
    Just (DMSC.DepositPaymentServiceConfig vsc) -> func (overrideMockUrlIfNeeded vsc mbIsMockPayment) mRoutingId req
    Just (DMSC.JuspayWalletServiceConfig vsc) -> func (overrideMockUrlIfNeeded vsc mbIsMockPayment) mRoutingId req
    _ -> throwError $ InternalError "Unknown Service Config"
  where
    overrideMockUrlIfNeeded :: Payment.PaymentServiceConfig -> Maybe Bool -> Payment.PaymentServiceConfig
    overrideMockUrlIfNeeded vsc (Just True) = vsc
    overrideMockUrlIfNeeded vsc _ =
      case vsc of
        Payment.JuspayConfig cfg -> Payment.JuspayConfig $ cfg {JuspayConfig.mockStatusUrl = Nothing}
        Payment.PaytmEDCConfig _ -> vsc
        _ -> vsc
    getPaymentServiceByType = \case
      Normal -> decidePaymentService (DMSC.PaymentService Payment.Juspay) clientSdkVersion
      BookingDeposit -> pure $ DMSC.DepositPaymentService Payment.Juspay
      Wallet -> pure $ DMSC.JuspayWalletService Payment.Juspay
      BBPS -> pure $ DMSC.BbpsPaymentService Payment.Juspay
      FRFSBooking -> pure $ DMSC.MetroPaymentService Payment.Juspay
      FRFSBusBooking -> pure $ DMSC.BusPaymentService Payment.Juspay
      FRFSOnboardTicket -> pure $ DMSC.BusPaymentService Payment.Juspay
      FRFSMultiModalBooking -> pure $ DMSC.MultiModalPaymentService Payment.Juspay
      FRFSPassPurchase -> pure $ DMSC.PassPaymentService Payment.Juspay
      ParkingBooking -> pure $ DMSC.ParkingPaymentService Payment.Juspay
      RideBooking -> decidePaymentService (DMSC.PaymentService rideBookingPaymentService) clientSdkVersion
      OnlineRideHailing -> pure $ DMSC.PaymentService Payment.Stripe
      RideHailing -> pure $ DMSC.PaymentService Payment.Juspay
      STCL -> pure $ DMSC.MembershipPaymentService Payment.Juspay

decidePaymentService :: (ServiceFlow m r) => DMSC.ServiceName -> Maybe Version -> m DMSC.ServiceName
decidePaymentService paymentServiceName clientSdkVersion = do
  aaClientSdkVersion <- L.runIO $ (T.pack . (fromMaybe "999.999.999") <$> SE.lookupEnv "AA_ENABLED_CLIENT_SDK_VERSION")
  return $ case clientSdkVersion of
    Just v
      | v >= textToVersionDefault aaClientSdkVersion -> DMSC.PaymentService Payment.AAJuspay
    _ -> paymentServiceName

modifyPaymentServiceByMode :: PaymentService -> DMPM.PaymentMode -> PaymentService
modifyPaymentServiceByMode Payment.Stripe DMPM.LIVE = Payment.Stripe
modifyPaymentServiceByMode Payment.Stripe DMPM.TEST = Payment.StripeTest
modifyPaymentServiceByMode Payment.StripeTest _ = Payment.StripeTest
modifyPaymentServiceByMode Payment.Juspay _ = Payment.Juspay
modifyPaymentServiceByMode Payment.AAJuspay _ = Payment.AAJuspay
modifyPaymentServiceByMode Payment.PaytmEDC _ = Payment.PaytmEDC

-- | The payment service a call with this mode will run against. Mirrors runWithServiceConfig*.
resolvePaymentServiceByMode ::
  ServiceFlow m r =>
  (DMSUC.MerchantServiceUsageConfig -> PaymentService) ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DMPM.PaymentMode ->
  m PaymentService
resolvePaymentServiceByMode getCfg merchantOperatingCityId paymentMode = do
  merchantConfig <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)
  pure $ modifyPaymentServiceByMode (getCfg merchantConfig) (fromMaybe DMPM.LIVE paymentMode)

runWithServiceConfig1 ::
  ServiceFlow m r =>
  (Payment.PaymentServiceConfig -> req -> m resp) ->
  (DMSUC.MerchantServiceUsageConfig -> PaymentService) ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DMPM.PaymentMode ->
  req ->
  m resp
runWithServiceConfig1 func getCfg merchantId merchantOperatingCityId paymentMode req = do
  merchantConfig <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)
  let paymentService = modifyPaymentServiceByMode (getCfg merchantConfig) (fromMaybe DMPM.LIVE paymentMode)
  merchantPaymentServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.PaymentService paymentService)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Payment" (show paymentService))
  case merchantPaymentServiceConfig.serviceConfig of
    DMSC.PaymentServiceConfig msc -> func msc req
    _ -> throwError $ InternalError "Unknown Service Config"

runWithServiceConfig2 ::
  ServiceFlow m r =>
  (Payment.PaymentServiceConfig -> req1 -> req2 -> m resp) ->
  (DMSUC.MerchantServiceUsageConfig -> PaymentService) ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DMPM.PaymentMode ->
  req1 ->
  req2 ->
  m resp
runWithServiceConfig2 func getCfg merchantId merchantOperatingCityId paymentMode req1 req2 = do
  merchantConfig <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)
  let paymentService = modifyPaymentServiceByMode (getCfg merchantConfig) (fromMaybe DMPM.LIVE paymentMode)
  merchantPaymentServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.PaymentService paymentService)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Payment" (show paymentService))
  case merchantPaymentServiceConfig.serviceConfig of
    DMSC.PaymentServiceConfig msc -> func msc req1 req2
    _ -> throwError $ InternalError "Unknown Service Config"

runWithServiceConfig3 ::
  ServiceFlow m r =>
  (Payment.PaymentServiceConfig -> req1 -> req2 -> req3 -> m resp) ->
  (DMSUC.MerchantServiceUsageConfig -> PaymentService) ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DMPM.PaymentMode ->
  req1 ->
  req2 ->
  req3 ->
  m resp
runWithServiceConfig3 func getCfg merchantId merchantOperatingCityId paymentMode req1 req2 req3 = do
  merchantConfig <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)
  let paymentService = modifyPaymentServiceByMode (getCfg merchantConfig) (fromMaybe DMPM.LIVE paymentMode)
  merchantPaymentServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.PaymentService paymentService)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Payment" (show paymentService))
  case merchantPaymentServiceConfig.serviceConfig of
    DMSC.PaymentServiceConfig msc -> func msc req1 req2 req3
    _ -> throwError $ InternalError "Unknown Service Config"

data SplitType = FIXED | FLEXIBLE deriving (Eq, Ord, Read, Show, Generic, ToSchema, ToParamSchema)

instance ToJSON SplitType where
  toJSON = String . show

instance FromJSON SplitType where
  parseJSON = fmap read . parseJSON

$(mkHttpInstancesForEnum ''SplitType)

data VendorSplitDetails = VendorSplitDetails {splitAmount :: HighPrecMoney, splitType :: SplitType, vendorId :: Text, ticketId :: Maybe Text}
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

roundToTwoDecimalPlaces :: HighPrecMoney -> HighPrecMoney
roundToTwoDecimalPlaces x = fromIntegral (round (x * 100) :: Integer) / 100

-- Round Double percentage to 2 decimal places
roundPercentageToTwoDecimals :: Double -> Double
roundPercentageToTwoDecimals x = fromIntegral (round (x * 100) :: Integer) / 100

roundVendorFee :: VendorSplitDetails -> VendorSplitDetails
roundVendorFee vf = vf {splitAmount = roundToTwoDecimalPlaces vf.splitAmount}

-- Convert absolute amount to percentage based on total amount
-- Formula: (amount / totalAmount) * 100
convertToPercentage :: HighPrecMoney -> HighPrecMoney -> HighPrecMoney
convertToPercentage amount totalAmount = roundToTwoDecimalPlaces $ (amount / totalAmount) * 100

mkSplitSettlementDetails :: (MonadFlow m) => Bool -> HighPrecMoney -> [VendorSplitDetails] -> Bool -> Bool -> m (Maybe SplitSettlementDetails)
mkSplitSettlementDetails isSplitEnabled totalAmount vendorFees isPercentageSplitEnabled isSingleMode = case isSplitEnabled of
  False -> return Nothing
  True -> do
    uuid <- L.generateGUID
    when (isPercentageSplitEnabled && totalAmount <= 0) $ do
      logError $ "Percentage split requested with non-positive total amount: " <> show totalAmount
      throwError (InternalError "Percentage split requires total amount > 0")
    if isPercentageSplitEnabled && isSingleMode
      then do
        -- Create percentage-based splits with aggregation
        let sortedVendorFees = sortBy (compare `on` (\p -> (p.vendorId, p.ticketId))) (roundVendorFee <$> vendorFees)
            groupedVendorFees = groupBy ((==) `on` (\p -> (p.vendorId, p.ticketId))) sortedVendorFees
            mbVendorSplits = map (computePercentageSplit uuid) groupedVendorFees
            vendorPercentageSplits = catMaybes mbVendorSplits
            -- Round each vendor percentage to 2 decimals and sum them
            totalVendorPercentage = sum $ map (\SplitPercentage {amountPercentage} -> amountPercentage) vendorPercentageSplits
            -- Calculate marketplace percentage (100% - sum of vendor percentages) and round to 2 decimals
            -- This ensures the total is exactly 100.00
            marketplacePercentage = roundPercentageToTwoDecimals (100.0 - totalVendorPercentage)

        when (marketplacePercentage < 0) $ do
          logError $ "Marketplace percentage is negative: " <> show marketplacePercentage <> " for vendorFees: " <> show vendorFees <> "totalVendorPercentage: " <> show totalVendorPercentage
          throwError (InternalError "Marketplace percentage is negative")

        logInfo $ "Creating aggregated percentage-based split settlement details - vendorPercentageSplits: " <> show vendorPercentageSplits <> " marketplacePercentage: " <> show marketplacePercentage
        logInfo $ "Aggregated percentage-based split settlement details created successfully with totalAmount: " <> show totalAmount <> " and " <> show (length vendorPercentageSplits) <> " vendor splits"

        return $
          Just $
            PercentageBased $
              SplitSettlementDetailsPercentage
                { marketplace = MarketplacePercentage marketplacePercentage,
                  mdrBorneBy = ALL,
                  vendor = VendorPercentage vendorPercentageSplits
                }
      else do
        -- Create amount-based splits with aggregation (existing logic)
        let sortedVendorFees = sortBy (compare `on` (\p -> (p.vendorId, p.ticketId))) (roundVendorFee <$> vendorFees)
            groupedVendorFees = groupBy ((==) `on` (\p -> (p.vendorId, p.ticketId))) sortedVendorFees
            mbVendorSplits = map (computeSplit uuid) groupedVendorFees
            vendorSplits = catMaybes mbVendorSplits
            totalVendorAmount = roundToTwoDecimalPlaces $ sum $ map (\Split {amount} -> amount) vendorSplits
            marketplaceAmount = roundToTwoDecimalPlaces (totalAmount - totalVendorAmount)
        when (marketplaceAmount < 0) $ do
          logError $ "Marketplace amount is negative: " <> show marketplaceAmount <> " for vendorFees: " <> show vendorFees <> " totalVendorAmount: " <> show totalVendorAmount <> " totalAmount: " <> show totalAmount
          throwError (InternalError "Marketplace amount is negative")

        logInfo $ "Creating aggregated amount-based split settlement details - vendorSplits: " <> show vendorSplits <> " marketplaceAmount: " <> show marketplaceAmount
        logInfo $ "Aggregated amount-based split settlement details created successfully with totalAmount: " <> show totalAmount <> " totalVendorAmount: " <> show totalVendorAmount <> " and " <> show (length vendorSplits) <> " vendor splits"

        return $
          Just $
            AmountBased $
              SplitSettlementDetailsAmount
                { marketplace = Marketplace marketplaceAmount,
                  mdrBorneBy = ALL,
                  vendor = Vendor vendorSplits
                }
  where
    computeSplit uniqueId feesForVendor =
      case feesForVendor of
        [] -> Nothing
        (firstFee : _) ->
          Just $
            Split
              { amount = roundToTwoDecimalPlaces $ sum $ map (\fee -> splitAmount fee) feesForVendor,
                merchantCommission = 0,
                subMid = firstFee.vendorId,
                uniqueSplitId = fromMaybe uniqueId firstFee.ticketId
              }

    computePercentageSplit uniqueId feesForVendor =
      case feesForVendor of
        [] -> Nothing
        (firstFee : _) ->
          let aggregatedAmount = roundToTwoDecimalPlaces $ sum (map splitAmount feesForVendor)
              percentageAmount = convertToPercentage aggregatedAmount totalAmount
              roundedPercentage = roundPercentageToTwoDecimals (realToFrac percentageAmount)
           in Just $
                SplitPercentage
                  { amountPercentage = roundedPercentage,
                    merchantCommissionPercentage = 0,
                    subMid = firstFee.vendorId,
                    uniqueSplitId = fromMaybe uniqueId firstFee.ticketId
                  }

mkUnaggregatedSplitSettlementDetails :: (MonadFlow m) => Bool -> HighPrecMoney -> [VendorSplitDetails] -> Bool -> Bool -> m (Maybe SplitSettlementDetails)
mkUnaggregatedSplitSettlementDetails isSplitEnabled totalAmount vendorFees isPercentageSplitEnabled isSingleMode = case isSplitEnabled of
  False -> return Nothing
  True -> do
    uuid <- L.generateGUID
    when (isPercentageSplitEnabled && totalAmount <= 0) $ do
      logError $ "Percentage split requested with non-positive total amount: " <> show totalAmount
      throwError (InternalError "Percentage split requires total amount > 0")
    if isPercentageSplitEnabled && isSingleMode
      then do
        -- Create percentage-based splits
        let vendorPercentageSplits =
              map
                ( \fee ->
                    let roundedFee = roundVendorFee fee
                        -- Convert absolute amount to percentage: (amount / totalAmount) * 100
                        percentageAmount = convertToPercentage (splitAmount roundedFee) totalAmount
                        roundedPercentage = roundPercentageToTwoDecimals (realToFrac percentageAmount)
                     in SplitPercentage
                          { amountPercentage = roundedPercentage,
                            merchantCommissionPercentage = 0,
                            subMid = vendorId roundedFee,
                            uniqueSplitId = fromMaybe uuid fee.ticketId
                          }
                )
                vendorFees

            -- Calculate marketplace percentage (100% - sum of vendor percentages)
            -- Round each vendor percentage to 2 decimals and sum them
            totalVendorPercentage = sum $ map (\SplitPercentage {amountPercentage} -> amountPercentage) vendorPercentageSplits
            -- Round marketplace percentage to 2 decimals to ensure total is exactly 100.00
            marketplacePercentage = roundPercentageToTwoDecimals (100.0 - totalVendorPercentage)

        when (marketplacePercentage < 0) $ do
          logError $ "Marketplace percentage is negative: " <> show marketplacePercentage <> " for vendorFees: " <> show vendorFees <> "totalVendorPercentage: " <> show totalVendorPercentage
          throwError (InternalError "Marketplace percentage is negative")

        logInfo $ "Creating percentage-based split settlement details - vendorPercentageSplits: " <> show vendorPercentageSplits <> " marketplacePercentage: " <> show marketplacePercentage
        logInfo $ "Split settlement details created successfully with totalAmount: " <> show totalAmount <> " and " <> show (length vendorPercentageSplits) <> " vendor splits"

        return $
          Just $
            PercentageBased $
              SplitSettlementDetailsPercentage
                { marketplace = MarketplacePercentage marketplacePercentage,
                  mdrBorneBy = ALL,
                  vendor = VendorPercentage vendorPercentageSplits
                }
      else do
        let vendorSplits =
              map
                ( \fee ->
                    let roundedFee = roundVendorFee fee
                     in Split
                          { amount = splitAmount roundedFee,
                            merchantCommission = 0,
                            subMid = vendorId roundedFee,
                            uniqueSplitId = fromMaybe uuid fee.ticketId
                          }
                )
                vendorFees
            totalVendorAmount = roundToTwoDecimalPlaces $ sum $ map (\Split {amount} -> amount) vendorSplits
            marketplaceAmount = roundToTwoDecimalPlaces (totalAmount - totalVendorAmount)
        when (marketplaceAmount < 0) $ do
          logError $ "Marketplace amount is negative: " <> show marketplaceAmount <> " for vendorFees: " <> show vendorFees <> "totalVendorAmount: " <> show totalVendorAmount <> " totalAmount: " <> show totalAmount
          throwError (InternalError "Marketplace amount is negative")

        logInfo $ "Creating amount-based split settlement details - vendorSplits: " <> show vendorSplits <> " marketplaceAmount: " <> show marketplaceAmount
        logInfo $ "Amount-based split settlement details created successfully with totalAmount: " <> show totalAmount <> " totalVendorAmount: " <> show totalVendorAmount <> " and " <> show (length vendorSplits) <> " vendor splits"

        return $
          Just $
            AmountBased $
              SplitSettlementDetailsAmount
                { marketplace = Marketplace marketplaceAmount,
                  mdrBorneBy = ALL,
                  vendor = Vendor vendorSplits
                }

mkUnaggregatedRefundSplitSettlementDetails :: (MonadFlow m) => Bool -> HighPrecMoney -> [VendorSplitDetails] -> m (Maybe RefundSplitSettlementDetails)
mkUnaggregatedRefundSplitSettlementDetails isSplitEnabled totalAmount vendorFees = case isSplitEnabled of
  False -> return Nothing
  True -> do
    uuid <- L.generateGUID
    let vendorSplits =
          map
            ( \fee ->
                let roundedFee = roundVendorFee fee
                 in RefundSplit
                      { refundAmount = splitAmount roundedFee,
                        subMid = vendorId roundedFee,
                        uniqueSplitId = fromMaybe uuid fee.ticketId
                      }
            )
            vendorFees
        totalVendorAmount = roundToTwoDecimalPlaces $ sum $ map (\RefundSplit {refundAmount} -> refundAmount) vendorSplits
        marketplaceAmount = roundToTwoDecimalPlaces (totalAmount - totalVendorAmount)
    when (marketplaceAmount < 0) $ do
      logError $ "Marketplace amount is negative: " <> show marketplaceAmount <> " for vendorFees: " <> show vendorFees <> "totalVendorAmount: " <> show totalVendorAmount <> " totalAmount: " <> show totalAmount
      throwError (InternalError "Marketplace amount is negative")

    logInfo $ "Creating refund split settlement details - vendorSplits: " <> show vendorSplits <> " marketplaceAmount: " <> show marketplaceAmount
    logInfo $ "Refund split settlement details created successfully with totalAmount: " <> show totalAmount <> " totalVendorAmount: " <> show totalVendorAmount <> " and " <> show (length vendorSplits) <> " vendor refund splits"

    return $
      Just $
        RefundSplitSettlementDetails
          { marketplace = RefundMarketplace marketplaceAmount,
            mdrBorneBy = ALL,
            vendor = RefundVendor vendorSplits
          }

groupSumVendorSplits :: [VendorSplitDetails] -> [VendorSplitDetails]
groupSumVendorSplits vendorFees = map (\groups -> (head groups) {splitAmount = roundToTwoDecimalPlaces $ sum (map splitAmount groups)}) (groupBy ((==) `on` vendorId) (sortOn vendorId vendorFees))

getIsSplitEnabled ::
  (MonadTime m, MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id TicketPlace) ->
  PaymentServiceType ->
  m Bool
getIsSplitEnabled merchantId merchantOperatingCityId mbPlaceId paymentServiceType = do
  placeBasedConfig <- case mbPlaceId of
    Just id -> CQPBSC.findByPlaceIdAndServiceName id (DMSC.PaymentService Payment.Juspay)
    Nothing -> return Nothing
  merchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (getPaymentServiceByType paymentServiceType)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Payment" (show Payment.Juspay))
  return $ case (placeBasedConfig <&> (.serviceConfig)) <|> Just merchantServiceConfig.serviceConfig of
    Just (DMSC.PaymentServiceConfig vsc) -> Payment.isSplitEnabled vsc
    Just (DMSC.MetroPaymentServiceConfig vsc) -> Payment.isSplitEnabled vsc
    Just (DMSC.BusPaymentServiceConfig vsc) -> Payment.isSplitEnabled vsc
    Just (DMSC.BbpsPaymentServiceConfig vsc) -> Payment.isSplitEnabled vsc
    Just (DMSC.MultiModalPaymentServiceConfig vsc) -> Payment.isSplitEnabled vsc
    Just (DMSC.PassPaymentServiceConfig vsc) -> Payment.isSplitEnabled vsc
    Just (DMSC.ParkingPaymentServiceConfig vsc) -> Payment.isSplitEnabled vsc
    Just (DMSC.DepositPaymentServiceConfig vsc) -> Payment.isSplitEnabled vsc
    Just (DMSC.MembershipPaymentServiceConfig vsc) -> Payment.isSplitEnabled vsc
    _ -> False
  where
    getPaymentServiceByType = \case
      Normal -> DMSC.PaymentService Payment.Juspay
      BookingDeposit -> DMSC.DepositPaymentService Payment.Juspay
      Wallet -> DMSC.JuspayWalletService Payment.Juspay
      BBPS -> DMSC.BbpsPaymentService Payment.Juspay
      FRFSBooking -> DMSC.MetroPaymentService Payment.Juspay
      FRFSBusBooking -> DMSC.BusPaymentService Payment.Juspay
      FRFSOnboardTicket -> DMSC.BusPaymentService Payment.Juspay
      FRFSMultiModalBooking -> DMSC.MultiModalPaymentService Payment.Juspay
      FRFSPassPurchase -> DMSC.PassPaymentService Payment.Juspay
      ParkingBooking -> DMSC.ParkingPaymentService Payment.Juspay
      RideBooking -> DMSC.PaymentService rideBookingPaymentService
      RideHailing -> DMSC.PaymentService Payment.Juspay
      OnlineRideHailing -> DMSC.PaymentService Payment.Stripe
      STCL -> DMSC.MembershipPaymentService Payment.Juspay

useDomainOffers ::
  (MonadTime m, MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id TicketPlace) ->
  PaymentServiceType ->
  m Bool
useDomainOffers merchantId merchantOperatingCityId mbPlaceId paymentServiceType = do
  placeBasedConfig <- case mbPlaceId of
    Just id -> CQPBSC.findByPlaceIdAndServiceName id (DMSC.PaymentService Payment.Juspay)
    Nothing -> return Nothing
  merchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (getPaymentServiceByType paymentServiceType)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Payment" (show Payment.Juspay))
  return $ case (placeBasedConfig <&> (.serviceConfig)) <|> Just merchantServiceConfig.serviceConfig of
    Just (DMSC.PaymentServiceConfig vsc) -> Payment.getUseDomainOffers vsc
    Just (DMSC.MetroPaymentServiceConfig vsc) -> Payment.getUseDomainOffers vsc
    Just (DMSC.BusPaymentServiceConfig vsc) -> Payment.getUseDomainOffers vsc
    Just (DMSC.BbpsPaymentServiceConfig vsc) -> Payment.getUseDomainOffers vsc
    Just (DMSC.MultiModalPaymentServiceConfig vsc) -> Payment.getUseDomainOffers vsc
    Just (DMSC.PassPaymentServiceConfig vsc) -> Payment.getUseDomainOffers vsc
    Just (DMSC.ParkingPaymentServiceConfig vsc) -> Payment.getUseDomainOffers vsc
    Just (DMSC.DepositPaymentServiceConfig vsc) -> Payment.getUseDomainOffers vsc
    Just (DMSC.MembershipPaymentServiceConfig vsc) -> Payment.getUseDomainOffers vsc
    _ -> False
  where
    getPaymentServiceByType = \case
      Normal -> DMSC.PaymentService Payment.Juspay
      BookingDeposit -> DMSC.DepositPaymentService Payment.Juspay
      Wallet -> DMSC.JuspayWalletService Payment.Juspay
      BBPS -> DMSC.BbpsPaymentService Payment.Juspay
      FRFSBooking -> DMSC.MetroPaymentService Payment.Juspay
      FRFSBusBooking -> DMSC.BusPaymentService Payment.Juspay
      FRFSOnboardTicket -> DMSC.BusPaymentService Payment.Juspay
      FRFSMultiModalBooking -> DMSC.MultiModalPaymentService Payment.Juspay
      FRFSPassPurchase -> DMSC.PassPaymentService Payment.Juspay
      ParkingBooking -> DMSC.ParkingPaymentService Payment.Juspay
      RideBooking -> DMSC.PaymentService rideBookingPaymentService
      RideHailing -> DMSC.PaymentService Payment.Juspay
      OnlineRideHailing -> DMSC.PaymentService Payment.Juspay
      STCL -> DMSC.MembershipPaymentService Payment.Juspay

getIsPercentageSplit ::
  (MonadTime m, MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id TicketPlace) ->
  PaymentServiceType ->
  m Bool
getIsPercentageSplit merchantId merchantOperatingCityId mbPlaceId paymentServiceType = do
  placeBasedConfig <- case mbPlaceId of
    Just id -> CQPBSC.findByPlaceIdAndServiceName id (DMSC.PaymentService Payment.Juspay)
    Nothing -> return Nothing
  merchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (getPaymentServiceByType paymentServiceType)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Payment" (show Payment.Juspay))
  return $ case (placeBasedConfig <&> (.serviceConfig)) <|> Just merchantServiceConfig.serviceConfig of
    Just (DMSC.PaymentServiceConfig vsc) -> Payment.isPercentageSplit vsc
    Just (DMSC.MetroPaymentServiceConfig vsc) -> Payment.isPercentageSplit vsc
    Just (DMSC.BusPaymentServiceConfig vsc) -> Payment.isPercentageSplit vsc
    Just (DMSC.BbpsPaymentServiceConfig vsc) -> Payment.isPercentageSplit vsc
    Just (DMSC.MultiModalPaymentServiceConfig vsc) -> Payment.isPercentageSplit vsc
    Just (DMSC.PassPaymentServiceConfig vsc) -> Payment.isPercentageSplit vsc
    Just (DMSC.ParkingPaymentServiceConfig vsc) -> Payment.isPercentageSplit vsc
    Just (DMSC.DepositPaymentServiceConfig vsc) -> Payment.isPercentageSplit vsc
    Just (DMSC.MembershipPaymentServiceConfig vsc) -> Payment.isPercentageSplit vsc
    _ -> False
  where
    getPaymentServiceByType = \case
      Normal -> DMSC.PaymentService Payment.Juspay
      BookingDeposit -> DMSC.DepositPaymentService Payment.Juspay
      Wallet -> DMSC.JuspayWalletService Payment.Juspay
      BBPS -> DMSC.BbpsPaymentService Payment.Juspay
      FRFSBooking -> DMSC.MetroPaymentService Payment.Juspay
      FRFSBusBooking -> DMSC.BusPaymentService Payment.Juspay
      FRFSOnboardTicket -> DMSC.BusPaymentService Payment.Juspay
      FRFSMultiModalBooking -> DMSC.MultiModalPaymentService Payment.Juspay
      FRFSPassPurchase -> DMSC.PassPaymentService Payment.Juspay
      ParkingBooking -> DMSC.ParkingPaymentService Payment.Juspay
      RideBooking -> DMSC.PaymentService rideBookingPaymentService
      RideHailing -> DMSC.PaymentService Payment.Juspay
      OnlineRideHailing -> DMSC.PaymentService Payment.Stripe
      STCL -> DMSC.MembershipPaymentService Payment.Juspay

getIsRefundSplitEnabled ::
  (MonadTime m, MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id TicketPlace) ->
  PaymentServiceType ->
  m Bool
getIsRefundSplitEnabled merchantId merchantOperatingCityId mbPlaceId paymentServiceType = do
  placeBasedConfig <- case mbPlaceId of
    Just id -> CQPBSC.findByPlaceIdAndServiceName id (DMSC.PaymentService Payment.Juspay)
    Nothing -> return Nothing
  merchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (getPaymentServiceByType paymentServiceType)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Payment" (show Payment.Juspay))
  return $ case (placeBasedConfig <&> (.serviceConfig)) <|> Just merchantServiceConfig.serviceConfig of
    Just (DMSC.PaymentServiceConfig vsc) -> Payment.isRefundSplitEnabled vsc
    Just (DMSC.MetroPaymentServiceConfig vsc) -> Payment.isRefundSplitEnabled vsc
    Just (DMSC.BusPaymentServiceConfig vsc) -> Payment.isRefundSplitEnabled vsc
    Just (DMSC.BbpsPaymentServiceConfig vsc) -> Payment.isRefundSplitEnabled vsc
    Just (DMSC.MultiModalPaymentServiceConfig vsc) -> Payment.isRefundSplitEnabled vsc
    Just (DMSC.PassPaymentServiceConfig vsc) -> Payment.isRefundSplitEnabled vsc
    Just (DMSC.ParkingPaymentServiceConfig vsc) -> Payment.isRefundSplitEnabled vsc
    Just (DMSC.DepositPaymentServiceConfig vsc) -> Payment.isRefundSplitEnabled vsc
    Just (DMSC.MembershipPaymentServiceConfig vsc) -> Payment.isRefundSplitEnabled vsc
    _ -> False
  where
    getPaymentServiceByType = \case
      Normal -> DMSC.PaymentService Payment.Juspay
      BookingDeposit -> DMSC.DepositPaymentService Payment.Juspay
      Wallet -> DMSC.JuspayWalletService Payment.Juspay
      BBPS -> DMSC.BbpsPaymentService Payment.Juspay
      FRFSBooking -> DMSC.MetroPaymentService Payment.Juspay
      FRFSBusBooking -> DMSC.BusPaymentService Payment.Juspay
      FRFSOnboardTicket -> DMSC.BusPaymentService Payment.Juspay
      FRFSMultiModalBooking -> DMSC.MultiModalPaymentService Payment.Juspay
      FRFSPassPurchase -> DMSC.PassPaymentService Payment.Juspay
      ParkingBooking -> DMSC.ParkingPaymentService Payment.Juspay
      RideBooking -> DMSC.PaymentService rideBookingPaymentService
      RideHailing -> DMSC.PaymentService Payment.Juspay
      OnlineRideHailing -> DMSC.PaymentService Payment.Stripe
      STCL -> DMSC.MembershipPaymentService Payment.Juspay

getPaymentOrderValidity ::
  (MonadTime m, MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id TicketPlace) ->
  PaymentServiceType ->
  m (Maybe Seconds)
getPaymentOrderValidity merchantId merchantOperatingCityId mbPlaceId paymentServiceType = do
  placeBasedConfig <- case mbPlaceId of
    Just id -> CQPBSC.findByPlaceIdAndServiceName id (DMSC.PaymentService Payment.Juspay)
    Nothing -> return Nothing
  merchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (getPaymentServiceByType paymentServiceType)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Payment" (show Payment.Juspay))
  return $ case (placeBasedConfig <&> (.serviceConfig)) <|> Just merchantServiceConfig.serviceConfig of
    Just (DMSC.PaymentServiceConfig vsc) -> extractPaymentOrderValidity vsc
    Just (DMSC.MetroPaymentServiceConfig vsc) -> extractPaymentOrderValidity vsc
    Just (DMSC.BusPaymentServiceConfig vsc) -> extractPaymentOrderValidity vsc
    Just (DMSC.BbpsPaymentServiceConfig vsc) -> extractPaymentOrderValidity vsc
    Just (DMSC.MultiModalPaymentServiceConfig vsc) -> extractPaymentOrderValidity vsc
    Just (DMSC.PassPaymentServiceConfig vsc) -> extractPaymentOrderValidity vsc
    Just (DMSC.ParkingPaymentServiceConfig vsc) -> extractPaymentOrderValidity vsc
    Just (DMSC.DepositPaymentServiceConfig vsc) -> extractPaymentOrderValidity vsc
    Just (DMSC.MembershipPaymentServiceConfig vsc) -> extractPaymentOrderValidity vsc
    Just (DMSC.JuspayWalletServiceConfig vsc) -> extractPaymentOrderValidity vsc
    _ -> Nothing
  where
    extractPaymentOrderValidity = \case
      JuspayConfig cfg -> cfg.paymentOrderValidity
      _ -> Nothing

    getPaymentServiceByType = \case
      Normal -> DMSC.PaymentService Payment.Juspay
      BookingDeposit -> DMSC.DepositPaymentService Payment.Juspay
      Wallet -> DMSC.JuspayWalletService Payment.Juspay
      BBPS -> DMSC.BbpsPaymentService Payment.Juspay
      FRFSBooking -> DMSC.MetroPaymentService Payment.Juspay
      FRFSBusBooking -> DMSC.BusPaymentService Payment.Juspay
      FRFSOnboardTicket -> DMSC.BusPaymentService Payment.Juspay
      FRFSMultiModalBooking -> DMSC.MultiModalPaymentService Payment.Juspay
      FRFSPassPurchase -> DMSC.PassPaymentService Payment.Juspay
      ParkingBooking -> DMSC.ParkingPaymentService Payment.Juspay
      RideBooking -> DMSC.PaymentService rideBookingPaymentService
      RideHailing -> DMSC.PaymentService Payment.Juspay
      OnlineRideHailing -> DMSC.PaymentService Payment.Stripe
      STCL -> DMSC.MembershipPaymentService Payment.Juspay

extractSplitSettlementDetailsAmount :: Maybe SplitSettlementDetails -> Maybe SplitSettlementDetailsAmount
extractSplitSettlementDetailsAmount Nothing = Nothing
extractSplitSettlementDetailsAmount (Just (AmountBased details)) = Just details
extractSplitSettlementDetailsAmount (Just (PercentageBased _)) = Nothing

fetchGatewayReferenceId ::
  (MonadTime m, MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id TicketPlace) ->
  PaymentServiceType ->
  m (Maybe Text)
fetchGatewayReferenceId merchantId merchantOperatingCityId mbPlaceId paymentServiceType = do
  placeBasedConfig <- case mbPlaceId of
    Just id -> CQPBSC.findByPlaceIdAndServiceName id (DMSC.PaymentService Payment.Juspay)
    Nothing -> return Nothing
  merchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (getPaymentServiceByType paymentServiceType)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Payment" (show Payment.Juspay))
  return $ case (placeBasedConfig <&> (.serviceConfig)) <|> Just merchantServiceConfig.serviceConfig of
    Just (DMSC.PaymentServiceConfig vsc) -> Payment.getGatewayReferenceId vsc
    Just (DMSC.MetroPaymentServiceConfig vsc) -> Payment.getGatewayReferenceId vsc
    Just (DMSC.BusPaymentServiceConfig vsc) -> Payment.getGatewayReferenceId vsc
    Just (DMSC.BbpsPaymentServiceConfig vsc) -> Payment.getGatewayReferenceId vsc
    Just (DMSC.MultiModalPaymentServiceConfig vsc) -> Payment.getGatewayReferenceId vsc
    Just (DMSC.PassPaymentServiceConfig vsc) -> Payment.getGatewayReferenceId vsc
    Just (DMSC.ParkingPaymentServiceConfig vsc) -> Payment.getGatewayReferenceId vsc
    Just (DMSC.DepositPaymentServiceConfig vsc) -> Payment.getGatewayReferenceId vsc
    Just (DMSC.MembershipPaymentServiceConfig vsc) -> Payment.getGatewayReferenceId vsc
    _ -> Nothing
  where
    getPaymentServiceByType = \case
      Normal -> DMSC.PaymentService Payment.Juspay
      BookingDeposit -> DMSC.DepositPaymentService Payment.Juspay
      Wallet -> DMSC.JuspayWalletService Payment.Juspay
      BBPS -> DMSC.BbpsPaymentService Payment.Juspay
      FRFSBooking -> DMSC.MetroPaymentService Payment.Juspay
      FRFSBusBooking -> DMSC.BusPaymentService Payment.Juspay
      FRFSOnboardTicket -> DMSC.BusPaymentService Payment.Juspay
      FRFSMultiModalBooking -> DMSC.MultiModalPaymentService Payment.Juspay
      FRFSPassPurchase -> DMSC.PassPaymentService Payment.Juspay
      ParkingBooking -> DMSC.ParkingPaymentService Payment.Juspay
      RideBooking -> DMSC.PaymentService rideBookingPaymentService
      RideHailing -> DMSC.PaymentService Payment.Juspay
      OnlineRideHailing -> DMSC.PaymentService Payment.Stripe
      STCL -> DMSC.MembershipPaymentService Payment.Juspay

fetchOfferSKUConfig ::
  (MonadTime m, MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id TicketPlace) ->
  PaymentServiceType ->
  m (Maybe Text, Maybe Text) -- (adult SKU, child SKU)
fetchOfferSKUConfig merchantId merchantOperatingCityId mbPlaceId paymentServiceType = do
  placeBasedConfig <- case mbPlaceId of
    Just id -> CQPBSC.findByPlaceIdAndServiceName id (DMSC.PaymentService Payment.Juspay)
    Nothing -> return Nothing
  merchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (getPaymentServiceByType paymentServiceType)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Payment" (show Payment.Juspay))
  return $ case (placeBasedConfig <&> (.serviceConfig)) <|> Just merchantServiceConfig.serviceConfig of
    Just (DMSC.PaymentServiceConfig vsc) -> mkSKUPair vsc
    Just (DMSC.MetroPaymentServiceConfig vsc) -> mkSKUPair vsc
    Just (DMSC.BusPaymentServiceConfig vsc) -> mkSKUPair vsc
    Just (DMSC.BbpsPaymentServiceConfig vsc) -> mkSKUPair vsc
    Just (DMSC.MultiModalPaymentServiceConfig vsc) -> mkSKUPair vsc
    Just (DMSC.PassPaymentServiceConfig vsc) -> mkSKUPair vsc
    Just (DMSC.ParkingPaymentServiceConfig vsc) -> mkSKUPair vsc
    Just (DMSC.DepositPaymentServiceConfig vsc) -> mkSKUPair vsc
    Just (DMSC.MembershipPaymentServiceConfig vsc) -> mkSKUPair vsc
    _ -> (Nothing, Nothing)
  where
    mkSKUPair vsc = (Payment.offerSKUConfig vsc, Payment.childOfferSKUConfig vsc)
    getPaymentServiceByType = \case
      Normal -> DMSC.PaymentService Payment.Juspay
      BookingDeposit -> DMSC.DepositPaymentService Payment.Juspay
      Wallet -> DMSC.JuspayWalletService Payment.Juspay
      BBPS -> DMSC.BbpsPaymentService Payment.Juspay
      FRFSBooking -> DMSC.MetroPaymentService Payment.Juspay
      FRFSBusBooking -> DMSC.BusPaymentService Payment.Juspay
      FRFSOnboardTicket -> DMSC.BusPaymentService Payment.Juspay
      FRFSMultiModalBooking -> DMSC.MultiModalPaymentService Payment.Juspay
      FRFSPassPurchase -> DMSC.PassPaymentService Payment.Juspay
      ParkingBooking -> DMSC.ParkingPaymentService Payment.Juspay
      RideBooking -> DMSC.PaymentService rideBookingPaymentService
      RideHailing -> DMSC.PaymentService Payment.Juspay
      OnlineRideHailing -> DMSC.PaymentService Payment.Stripe
      STCL -> DMSC.MembershipPaymentService Payment.Juspay

offerSKUVehicleServiceTierTypePlaceholder :: Text
offerSKUVehicleServiceTierTypePlaceholder = MessageBuilder.templateText "VEHICLE_SERVICE_TIER_TYPE"

offerSKUVehicleTypePlaceholder :: Text
offerSKUVehicleTypePlaceholder = MessageBuilder.templateText "VEHICLE_TYPE"

offerSKUOverrideTypePlaceholder :: Text
offerSKUOverrideTypePlaceholder = MessageBuilder.templateText "OVERRIDE_TYPE"

substituteVehicleTypeInOfferSKU :: (Show a, Show b) => a -> Maybe b -> Maybe Text -> Maybe Text
substituteVehicleTypeInOfferSKU vehicleType mbVehicleServiceTierType =
  substituteOverrideTypeInOfferSKU (Nothing :: Maybe Text) vehicleType mbVehicleServiceTierType

substituteOverrideTypeInOfferSKU :: (Show a, Show b, Show c) => Maybe c -> a -> Maybe b -> Maybe Text -> Maybe Text
substituteOverrideTypeInOfferSKU mbOverrideType vehicleType mbVehicleServiceTierType =
  fmap
    ( T.replace offerSKUVehicleTypePlaceholder (T.pack (show vehicleType))
        . T.replace offerSKUVehicleServiceTierTypePlaceholder (maybe "" (T.pack . show) mbVehicleServiceTierType)
        . T.replace offerSKUOverrideTypePlaceholder (maybe "" (\overrideType -> "_" <> T.toLower (T.pack (show overrideType))) mbOverrideType)
    )

mkOfferBasket ::
  (MonadTime m, MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id TicketPlace) ->
  PaymentServiceType ->
  HighPrecMoney ->
  Int ->
  m [Payment.Basket]
mkOfferBasket merchantId merchantOperatingCityId mbPlaceId paymentServiceType amount quantity = do
  (mbOfferSKUProductId, _mbChildOfferSKUProductId) <- fetchOfferSKUConfig merchantId merchantOperatingCityId mbPlaceId paymentServiceType
  pure $ case mbOfferSKUProductId of
    Just offerSKUProductId -> [Payment.Basket {Payment.id = offerSKUProductId, Payment.unitPrice = amount, Payment.quantity = quantity}]
    Nothing -> [Payment.Basket {Payment.id = "no_basket", Payment.unitPrice = 0, Payment.quantity = quantity}]

loadLoyaltyProgramMap ::
  (CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m (Maybe (Map.Map Text (FAccount.CounterpartyType, Maybe HighPrecMoney)))
loadLoyaltyProgramMap merchantId merchantOperatingCityId = do
  mbCfg <-
    getOneConfig
      ( MerchantServiceConfigDimensions
          { merchantOperatingCityId = merchantOperatingCityId.getId,
            merchantId = merchantId.getId,
            serviceName = Just (DMSC.JuspayWalletService Payment.Juspay)
          }
      )
      Nothing
  pure $ case mbCfg of
    Just cfg -> case cfg.serviceConfig of
      DMSC.JuspayWalletServiceConfig (Payment.JuspayConfig jcfg) ->
        Map.mapMaybe (\e -> (,) <$> readMaybe (T.unpack e.programType) <*> pure e.conversionRate) <$> jcfg.loyaltyProgramMap
      _ -> Nothing
    Nothing -> Nothing
