{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Payment orders and gateway webhooks of the rider app. Ride-hailing money (fare, deposit, cancellation
--   fee, tip, dues) is modelled in SharedLogic.RiderPayment; this module keeps the gateway plumbing
--   (webhooks, status, orders) and the Paytm EDC booth flow, and hands every ride-hailing order to
--   SharedLogic.RiderPayment.Webhook. FRFS, parking, pass, BBPS and ticket orders keep their handlers here.
module Domain.Action.UI.Payment
  ( DPayment.PaymentStatusResp (..),
    createOrder,
    getRideBookingPaymentStatusByBookingId,
    getStatus,
    getStatusS2S,
    getOrder,
    juspayWebhookHandler,
    paytmEdcCallbackHandler,
    PaytmEdcCallbackReq (..),
    mkFulfillmentHandler,
    stripeWebhookHandler,
    stripeTestWebhookHandler,
  )
where

import Control.Applicative ((<|>))
-- import Data.Aeson (defaultOptions, withObject, (.:?))
import qualified Data.Aeson as A
import Data.Aeson.Types ()
import Data.OpenApi ()
import qualified Data.Text
import qualified Domain.Action.UI.BBPS as BBPS
import qualified Domain.Action.UI.FRFSTicketService as FRFSTicketService
import qualified Domain.Action.UI.ParkingBooking as ParkingBooking
import qualified Domain.Action.UI.Pass as Pass
import qualified Domain.Action.UI.RidePayment as DRidePayment
import qualified Domain.Action.UI.TicketService as TicketService
import qualified Domain.Types.Booking as DRB
-- TODO: Uncomment when PaytmEDC module is available in shared-kernel
-- import qualified Kernel.External.Payment.PaytmEDC.Checksum as PaytmEDCChecksum

import Domain.Types.Extra.MerchantPaymentMethod ()
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantServiceConfig as DMSC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PlaceBasedServiceConfig as Fields
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.TicketBooking as DTB
import Environment
import GHC.Generics ()
import Kernel.Beam.Functions as B
import Kernel.External.Encryption
import qualified Kernel.External.Payment.Interface as KPayment
import qualified Kernel.External.Payment.Interface.Events.Types as PEInterface
import qualified Kernel.External.Payment.Interface.Juspay as Juspay
import qualified Kernel.External.Payment.Interface.Stripe as Stripe
import qualified Kernel.External.Payment.Interface.Types as Payment
import qualified Kernel.External.Payment.Stripe.Types.Common as Stripe
import qualified Kernel.External.Payment.Stripe.Types.Webhook as StripeWebhookTypes
import qualified Kernel.External.Payment.Stripe.Webhook as StripeWebhook
import qualified Kernel.External.Payment.Types as Payment
import Kernel.Prelude hiding (head)
import Kernel.Storage.Esqueleto as Esq hiding (Value)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Tools.Logging (withDynamicLogLevel)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common hiding (id)
import Kernel.Types.HideSecrets (hideSecrets)
import Kernel.Types.Id
import Kernel.Types.Servant (RawByteString (..))
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.JourneyModule.Utils as JMU
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import Servant (BasicAuthData)
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.RiderPayment.Refund as Refund
import qualified SharedLogic.RiderPayment.Webhook as Webhook
import qualified SharedLogic.Utils as SLUtils
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.PlaceBasedServiceConfig as CQPBSC
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import qualified Storage.Queries.Booking as QRideB
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.TicketBooking as QTB
import Tools.Error
import qualified Tools.Payment as Payment

-- create order -----------------------------------------------------

createOrder ::
  (Id DP.Person, Id DM.Merchant) ->
  Id DRide.Ride ->
  Flow Payment.CreateOrderResp
createOrder (personId, merchantId) rideId = do
  logInfo $ "Order created for rideId" <> show rideId
  ride <- B.runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  -- ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  unless (ride.status == DRide.COMPLETED) $ throwError (RideInvalidStatus $ show ride.status)
  totalFare <- ride.totalFare & fromMaybeM (RideFieldNotPresent "totalFare")
  person <- B.runInReplica $ QP.findById personId >>= fromMaybeM (PersonNotFound $ getId personId)
  -- person <- QP.findById personId >>= fromMaybeM (PersonNotFound $ getId personId)
  riderId <- B.runInReplica $ QRide.findRiderIdByRideId ride.id >>= fromMaybeM (InternalError "riderId not found")
  -- riderId <- QRide.findRiderIdByRideId ride.id >>= fromMaybeM (InternalError "riderId not found")
  unless (person.id == riderId) $ throwError NotAnExecutor
  customerEmail <- person.email & fromMaybeM (PersonFieldNotPresent "email") >>= decrypt
  customerPhone <- person.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
  isSplitEnabled <- Payment.getIsSplitEnabled merchantId person.merchantOperatingCityId Nothing Payment.Normal
  isPercentageSplitEnabled <- Payment.getIsPercentageSplit merchantId person.merchantOperatingCityId Nothing Payment.Normal
  splitSettlementDetails <- Payment.mkSplitSettlementDetails isSplitEnabled totalFare.amount [] isPercentageSplitEnabled False
  staticCustomerId <- SLUtils.getStaticCustomerId person customerPhone
  nwAddress <- asks (.nwAddress)
  udf1 <- SLUtils.getPersonUdf1 person
  offerBasket <- Payment.mkOfferBasket merchantId person.merchantOperatingCityId Nothing Payment.Normal totalFare.amount 1
  let createOrderReq =
        Payment.CreateOrderReq
          { orderId = rideId.getId,
            orderShortId = ride.shortId.getShortId, -- should be Alphanumeric with character length less than 18.
            amount = totalFare.amount,
            customerId = staticCustomerId,
            customerEmail,
            customerPhone,
            customerFirstName = person.firstName,
            customerLastName = person.lastName,
            createMandate = Nothing,
            mandateMaxAmount = Nothing,
            mandateFrequency = Nothing,
            mandateStartDate = Nothing,
            mandateEndDate = Nothing,
            optionsGetUpiDeepLinks = Nothing,
            metadataExpiryInMins = Nothing,
            metadataGatewayReferenceId = Nothing,
            webhookUrl = Just nwAddress,
            splitSettlementDetails = splitSettlementDetails,
            basket = offerBasket,
            paymentRules = Nothing,
            autoRefundPostSuccess = Nothing,
            paymentFilter = Nothing,
            udf1 = udf1,
            udf2 = Nothing,
            udf3 = Nothing
          }

  let commonMerchantId = cast @DM.Merchant @DPayment.Merchant merchantId
      commonPersonId = cast @DP.Person @DPayment.Person personId
  isMetroTestTransaction <- asks (.isMetroTestTransaction)
  let createOrderCall = Payment.createOrder merchantId person.merchantOperatingCityId Nothing Payment.Normal (Just person.id.getId) person.clientSdkVersion (Just False)
  DPayment.createOrderService commonMerchantId (Just $ cast person.merchantOperatingCityId) commonPersonId Nothing Nothing Payment.Normal isMetroTestTransaction createOrderReq createOrderCall False Nothing False >>= fromMaybeM (InternalError "Order expired please try again")

-- | Get payment status by booking id. With Paytm EDC callback, confirm is triggered server-side on success; this is optional (UI refresh / fallback only).
getRideBookingPaymentStatusByBookingId ::
  (Id DP.Person, Id DM.Merchant) ->
  Id DRB.Booking ->
  Flow DPayment.PaymentStatusResp
getRideBookingPaymentStatusByBookingId (personId, merchantId) bookingId = do
  booking <- QRideB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  unless (booking.riderId == personId) $ throwError NotAnExecutor
  paymentOrder <- QOrder.findByDomainEntityIdAndServiceType bookingId.getId DOrder.RideBooking >>= fromMaybeM (PaymentOrderNotFound bookingId.getId)
  getStatus (personId, merchantId) paymentOrder.id

-- order status -----------------------------------------------------

getStatus ::
  (Id DP.Person, Id DM.Merchant) ->
  Id DOrder.PaymentOrder ->
  Flow DPayment.PaymentStatusResp
getStatus (personId, merchantId) orderId = do
  paymentOrder <- QOrder.findById orderId |<|>| QOrder.findByShortId (ShortId orderId.getId) >>= fromMaybeM (PaymentOrderNotFound orderId.getId)
  let paymentServiceType = fromMaybe DOrder.Normal paymentOrder.paymentServiceType
      fulfillmentHandler = mkFulfillmentHandler paymentServiceType (cast paymentOrder.merchantId) paymentOrder.id
  currentOrderStatus <- SPayment.syncOrderStatus fulfillmentHandler merchantId personId paymentOrder
  -- Check if current order is not successful and has a groupId
  case (currentOrderStatus.paymentFulfillmentStatus, paymentOrder.groupId) of
    (Just DPayment.FulfillmentSucceeded, _) -> pure currentOrderStatus
    (_, Nothing) -> pure currentOrderStatus
    (_, Just groupId) -> do
      now <- getCurrentTime
      otherOrders <- QOrder.findAllByGroupId groupId now
      let otherOrdersInGroup = filter (\o -> o.id /= paymentOrder.id) otherOrders
          successOtherOrder = find (\o -> o.paymentFulfillmentStatus == Just DPayment.FulfillmentSucceeded) otherOrdersInGroup
      fork "syncRemainingOrdersInGroup" $ do
        let remainingOrders = filter (\o -> maybe True (\successOrder -> o.id /= successOrder.id) successOtherOrder) otherOrdersInGroup
        mapM_
          ( \order -> do
              let orderPaymentServiceType = fromMaybe DOrder.Normal order.paymentServiceType
                  orderFulfillmentHandler = mkFulfillmentHandler orderPaymentServiceType (cast order.merchantId) order.id
              void $ SPayment.syncOrderStatus orderFulfillmentHandler merchantId personId order
          )
          remainingOrders
      -- Check if any other order has FulfillmentSucceeded status
      case successOtherOrder of
        Just successfulOrder -> do
          let successPaymentServiceType = fromMaybe DOrder.Normal successfulOrder.paymentServiceType
              successFulfillmentHandler = mkFulfillmentHandler successPaymentServiceType (cast successfulOrder.merchantId) successfulOrder.id
          logInfo $ "Found successful order in group: " <> successfulOrder.id.getId <> ", syncing instead of current order: " <> paymentOrder.id.getId
          SPayment.syncOrderStatus successFulfillmentHandler merchantId personId successfulOrder
        Nothing -> pure currentOrderStatus

-- order status s2s -----------------------------------------------------
getStatusS2S :: Id DOrder.PaymentOrder -> Id DP.Person -> Id DM.Merchant -> Maybe Data.Text.Text -> Flow DPayment.PaymentStatusResp
getStatusS2S orderId personId merchantId mbApiKey = do
  -- Verify API key
  apiKey <- mbApiKey & fromMaybeM (MissingHeader "api-key")
  expectedApiKey <- asks (.parkingApiKey)
  unless (apiKey == expectedApiKey) $ throwError (InvalidRequest "Invalid API key")
  getStatus (personId, merchantId) orderId

getOrder ::
  ( CacheFlow m r,
    EsqDBReplicaFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    CoreMetrics m,
    HasKafkaProducer r
  ) =>
  (Id DP.Person, Id DM.Merchant) ->
  Id DOrder.PaymentOrder ->
  m DOrder.PaymentOrderAPIEntity
getOrder (personId, _) orderId = do
  order <- B.runInReplica $ QOrder.findById orderId >>= fromMaybeM (PaymentOrderNotFound orderId.getId)
  -- order <- QOrder.findById orderId >>= fromMaybeM (PaymentOrderNotFound orderId.getId)
  unless (order.personId == cast personId) $ throwError NotAnExecutor
  mkOrderAPIEntity order

mkOrderAPIEntity :: (EncFlow m r, HasKafkaProducer r) => DOrder.PaymentOrder -> m DOrder.PaymentOrderAPIEntity
mkOrderAPIEntity DOrder.PaymentOrder {..} = do
  clientAuthToken_ <- decrypt `mapM` clientAuthToken
  return $ DOrder.PaymentOrderAPIEntity {clientAuthToken = clientAuthToken_, ..}

-- Paytm EDC callback types following standard Paytm webhook structure: { head: {...}, body: {...} }
data PaytmEdcCallbackHead = PaytmEdcCallbackHead
  { requestTimestamp :: Text,
    checksum :: Text
  }
  deriving (Generic, Show, FromJSON, ToJSON)

instance ToSchema PaytmEdcCallbackHead

data PaytmEdcCallbackBody = PaytmEdcCallbackBody
  { resultInfo :: ResultInfo,
    merchantRefereneceNo :: Text,
    merchantTransactionId :: Text
  }
  deriving (Generic, Show, FromJSON, ToJSON)

instance ToSchema PaytmEdcCallbackBody

data ResultInfo = ResultInfo
  { resultStatus :: Text,
    resultCodeId :: Text,
    resultCode :: Text,
    resultMsg :: Text
  }
  deriving (Generic, Show, FromJSON, ToJSON)

instance ToSchema ResultInfo

data PaytmEdcCallbackReq = PaytmEdcCallbackReq
  { head :: PaytmEdcCallbackHead,
    body :: PaytmEdcCallbackBody
  }
  deriving (Generic, Show, FromJSON, ToJSON)

instance ToSchema PaytmEdcCallbackReq

-- webhook ----------------------------------------------------------

fetchPaymentServiceConfig ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe Payment.PaymentServiceType ->
  Maybe Text ->
  Payment.PaymentService ->
  Flow (Payment.PaymentServiceConfig, DMOC.MerchantOperatingCity)
fetchPaymentServiceConfig merchantShortId mbCity mbServiceType mbPlaceId service = do
  merchant <- CQM.findByShortId merchantShortId >>= fromMaybeM (MerchantNotFound merchantShortId.getShortId)
  let city = fromMaybe merchant.defaultCity mbCity
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show city)
  placeBasedConfig <- case mbPlaceId of
    Just id -> CQPBSC.findByPlaceIdAndServiceName (Id id) (DMSC.PaymentService service)
    Nothing -> return Nothing
  merchantServiceConfig' <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId, merchantId = merchant.id.getId, serviceName = Just (getPaymentServiceByType mbServiceType)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantOperatingCity.id.getId "Payment" (show service))
  (,merchantOperatingCity) <$> case (placeBasedConfig <&> (.serviceConfig)) <|> Just merchantServiceConfig'.serviceConfig of
    Just (DMSC.PaymentServiceConfig vsc) -> pure vsc
    Just (DMSC.MetroPaymentServiceConfig vsc) -> pure vsc
    Just (DMSC.BusPaymentServiceConfig vsc) -> pure vsc
    Just (DMSC.BbpsPaymentServiceConfig vsc) -> pure vsc
    Just (DMSC.MultiModalPaymentServiceConfig vsc) -> pure vsc
    Just (DMSC.PassPaymentServiceConfig vsc) -> pure vsc
    Just (DMSC.ParkingPaymentServiceConfig vsc) -> pure vsc
    Just (DMSC.DepositPaymentServiceConfig vsc) -> pure vsc
    _ -> throwError $ InternalError "Unknown Service Config"
  where
    getPaymentServiceByType = \case
      Just Payment.Normal -> DMSC.PaymentService service
      Just Payment.BBPS -> DMSC.BbpsPaymentService service
      Just Payment.FRFSBooking -> DMSC.MetroPaymentService service
      Just Payment.FRFSBusBooking -> DMSC.BusPaymentService service
      Just Payment.FRFSMultiModalBooking -> DMSC.MultiModalPaymentService service
      Just Payment.FRFSPassPurchase -> DMSC.PassPaymentService service
      Just Payment.ParkingBooking -> DMSC.ParkingPaymentService service
      Just DOrder.BookingDeposit -> DMSC.DepositPaymentService service
      Just DOrder.RideBooking -> DMSC.PaymentService service
      _ -> DMSC.PaymentService service

juspayWebhookHandler ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe Payment.PaymentServiceType ->
  Maybe Text ->
  BasicAuthData ->
  Value ->
  Flow AckResponse
juspayWebhookHandler merchantShortId mbCity mbServiceType mbPlaceId authData value = do
  (paymentServiceConfig, merchantOperatingCity) <- fetchPaymentServiceConfig merchantShortId mbCity mbServiceType mbPlaceId Payment.Juspay
  let commonMerchantOperatingCityId = Kernel.Types.Id.cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOperatingCity.id
  orderWebhookResponse <- Juspay.orderStatusWebhook paymentServiceConfig (DPayment.juspayWebhookService commonMerchantOperatingCityId) authData value
  osr <- case orderWebhookResponse of
    Nothing -> throwError $ InternalError "Order Contents not found."
    Just osr' -> pure osr'
  (orderShortId, status) <- getOrderData osr
  logDebug $ "order short Id from Response bap webhook: " <> show orderShortId
  whenJust mbServiceType $ \paymentServiceType -> do
    Redis.whenWithLockRedis (mkOrderStatusCheckKey orderShortId status) 60 $ do
      paymentOrder <- QOrder.findByShortId (ShortId orderShortId) >>= fromMaybeM (PaymentOrderNotFound orderShortId)
      mocId <- paymentOrder.merchantOperatingCityId & fromMaybeM (InternalError "MerchantOperatingCityId not found in payment order")
      person <- QP.findById (cast paymentOrder.personId) >>= fromMaybeM (InvalidRequest "Person not found")
      ticketPlaceId <-
        case paymentServiceType of
          Payment.Normal -> do
            ticketBooking <- QTB.findById (cast paymentOrder.id)
            return $ ticketBooking <&> (.ticketPlaceId)
          _ -> return Nothing
      let orderStatusCall = Payment.orderStatus (cast paymentOrder.merchantId) (cast mocId) ticketPlaceId paymentServiceType (Just paymentOrder.personId.getId) person.clientSdkVersion paymentOrder.isMockPayment
      void $ callWebhookHandlerWithOrderStatus merchantOperatingCity paymentServiceType (ShortId orderShortId) orderStatusCall
  pure Ack
  where
    getOrderData osr = case osr of
      Payment.OrderStatusResp {..} -> pure (orderShortId, transactionStatus)
      _ -> throwError $ InternalError "Order Id not found in response."
    callWebhookHandlerWithOrderStatus merchantOperatingCity paymentServiceType' orderShortId orderStatusCall = do
      paymentOrder <- QOrder.findByShortId orderShortId >>= fromMaybeM (PaymentOrderNotFound orderShortId.getShortId)
      let paymentServiceType = fromMaybe paymentServiceType' paymentOrder.paymentServiceType
          fulfillmentHandler = mkFulfillmentHandler paymentServiceType (cast paymentOrder.merchantId) paymentOrder.id
      SPayment.orderStatusHandler merchantOperatingCity.id fulfillmentHandler paymentServiceType paymentOrder orderStatusCall

-- | Paytm EDC callback. The route is unauthenticated and Paytm's checksum is not verified, so nothing in
-- the body is trusted: it only names the order. Its real status is fetched from Paytm and fulfilled from
-- that, exactly as the terminal poll in SharedLogic.RiderPayment.BeforeConfirm does.
paytmEdcCallbackHandler :: PaytmEdcCallbackReq -> Flow AckResponse
paytmEdcCallbackHandler req = do
  -- merchantRefereneceNo is our orderId (UUID) we sent to Paytm
  -- merchantTransactionId is our orderShortId we sent to Paytm (Paytm may echo it back or use their own)
  let PaytmEdcCallbackReq {body = PaytmEdcCallbackBody {merchantRefereneceNo = orderIdText, merchantTransactionId = merchantTxnId}} = req
  logDebug $ "Paytm EDC callback received: " <> show req
  -- Try finding by shortId first (merchantTransactionId), then by orderId (merchantRefereneceNo)
  paymentOrder <-
    QOrder.findByShortId (ShortId merchantTxnId)
      >>= maybe (QOrder.findById (Id orderIdText) >>= fromMaybeM (PaymentOrderNotFound $ "orderId:" <> orderIdText <> " or shortId:" <> merchantTxnId)) pure
  let lockKey = "PaytmEdcCallback:" <> getShortId paymentOrder.shortId
      paymentServiceType = fromMaybe DOrder.Normal paymentOrder.paymentServiceType
      fulfillmentHandler = mkFulfillmentHandler paymentServiceType (cast paymentOrder.merchantId) paymentOrder.id
  Redis.whenWithLockRedis lockKey 60 $
    void $ SPayment.syncOrderStatus fulfillmentHandler (cast paymentOrder.merchantId) (cast paymentOrder.personId) paymentOrder
  pure Ack

-- | Webhook path for ticket orders (the ticket booking id is the order id); other Normal orders, such as ride payments, keep the fallback.
ticketBookingOrderStatusHandler :: Id DOrder.PaymentOrder -> Id DM.Merchant -> DPayment.PaymentStatusResp -> Flow (DPayment.PaymentFulfillmentStatus, Maybe Text, Maybe Text)
ticketBookingOrderStatusHandler orderId merchantId paymentStatusResp =
  QTB.findById (cast orderId) >>= \case
    Nothing -> SPayment.fallbackOrderStatusHandler paymentStatusResp
    Just booking -> do
      person <- QP.findById booking.personId >>= fromMaybeM (PersonNotFound booking.personId.getId)
      TicketService.applyTicketPaymentStatus merchantId person booking.shortId paymentStatusResp
      status <- DPayment.getTransactionStatus paymentStatusResp
      updated <- QTB.findById booking.id >>= fromMaybeM (TicketBookingNotFound booking.shortId.getShortId)
      case updated.status of
        -- a refund reports as refunded whatever state the booking is in
        _ | status == Payment.AUTO_REFUNDED -> SPayment.fallbackOrderStatusHandler paymentStatusResp
        DTB.Booked -> pure (DPayment.FulfillmentSucceeded, Just booking.id.getId, Nothing)
        DTB.RefundInitiated -> pure (DPayment.FulfillmentRefundInitiated, Just booking.id.getId, Nothing)
        _ -> SPayment.fallbackOrderStatusHandler paymentStatusResp

-- | The fulfilment handler of an order: ride-hailing orders go to the rider payment webhook, every
--   other service keeps its own.
mkFulfillmentHandler :: Payment.PaymentServiceType -> Id DM.Merchant -> Id DOrder.PaymentOrder -> SPayment.FulfillmentStatusHandler Flow
mkFulfillmentHandler paymentServiceType merchantId orderId paymentStatusResp = case Webhook.rideHailingFulfillmentHandler paymentServiceType merchantId orderId of
  Just rideHailing -> rideHailing paymentStatusResp
  Nothing -> otherServices
  where
    otherServices = case paymentServiceType of
      DOrder.FRFSBooking -> FRFSTicketService.frfsOrderStatusHandler merchantId paymentStatusResp JMU.switchFRFSQuoteTierUtil
      DOrder.FRFSBusBooking -> FRFSTicketService.frfsOrderStatusHandler merchantId paymentStatusResp JMU.switchFRFSQuoteTierUtil
      DOrder.FRFSMultiModalBooking -> FRFSTicketService.frfsOrderStatusHandler merchantId paymentStatusResp JMU.switchFRFSQuoteTierUtil
      DOrder.FRFSPassPurchase -> do
        status <- DPayment.getTransactionStatus paymentStatusResp
        Pass.passOrderStatusHandler orderId merchantId status
      DOrder.ParkingBooking -> do
        status <- DPayment.getTransactionStatus paymentStatusResp
        ParkingBooking.parkingBookingOrderStatusHandler orderId merchantId status
      DOrder.BBPS -> do
        paymentFulfillStatus <- BBPS.bbpsOrderStatusHandler merchantId paymentStatusResp
        pure (paymentFulfillStatus, Nothing, Nothing)
      DOrder.Normal -> ticketBookingOrderStatusHandler orderId merchantId paymentStatusResp
      _ -> SPayment.fallbackOrderStatusHandler paymentStatusResp

mkOrderStatusCheckKey :: Text -> Payment.TransactionStatus -> Text
mkOrderStatusCheckKey orderId status = "lockKey:orderId:" <> orderId <> ":status" <> show status

-- FIXME payout
stripeWebhookHandler,
  stripeTestWebhookHandler ::
    ShortId DM.Merchant ->
    Maybe Context.City ->
    Maybe Payment.PaymentServiceType ->
    Maybe Text ->
    Maybe Text ->
    RawByteString ->
    Flow AckResponse
stripeWebhookHandler = stripeWebhookHandler' DMPM.LIVE
stripeTestWebhookHandler = stripeWebhookHandler' DMPM.TEST

stripeWebhookHandler' ::
  DMPM.PaymentMode ->
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe Payment.PaymentServiceType ->
  Maybe Text ->
  Maybe Text ->
  RawByteString ->
  Flow AckResponse
stripeWebhookHandler' paymentMode merchantShortId mbCity mbServiceType mbPlaceId mbSigHeader rawBytes = withDynamicLogLevel "payment-mode" $ withLogTag "stripeWebhook" $ do
  logDebug $ "paymentMode|webhook|endpointMode=" <> show paymentMode
  let serviceName = case paymentMode of
        DMPM.LIVE -> Payment.Stripe
        DMPM.TEST -> Payment.StripeTest
  (paymentServiceConfig, merchantOperatingCity) <- fetchPaymentServiceConfig merchantShortId mbCity mbServiceType mbPlaceId serviceName
  sigHeader <- mbSigHeader & fromMaybeM (InvalidRequest "Stripe-Signature header did not found")
  case paymentServiceConfig of
    Payment.StripeConfig cfg -> do
      encryptedSecret <- cfg.webhookEndpointSecret & fromMaybeM (InternalError "STRIPE_WEBHOOK_SECRET_NOT_FOUND")
      let tolerance = fromMaybe 300 cfg.webhookToleranceSeconds
      StripeWebhook.verifyStripeWebhookSignature encryptedSecret tolerance sigHeader rawBytes
    _ -> throwError (InternalError "NOT_STRIPE_CONFIG")
  webhookReq <- case A.eitherDecode rawBytes.getRawByteString of
    Right (req :: StripeWebhookTypes.WebhookReq) -> pure req
    Left err -> do
      logInfo $ "Stripe webhook parsing failed: " <> show err
      throwError $ InvalidRequest "STRIPE_WEBHOOK_PARSING_FAILED"
  withLogTag ("eventId-" <> webhookReq.id.getId) $ do
    let dedupKey = stripePaymentWebhookEventDedupKey paymentMode webhookReq.id
    isDuplicatedEvent <- isDuplicateStripeWebhookEvent dedupKey stripeWebhookEventDedupTtl7Days
    if isDuplicatedEvent
      then do
        logInfo "Duplicated Stripe webhook event found; skipping"
        pure Ack
      else do
        -- Run synchronously instead of shared-kernel's forked serviceEventWebhook so lock
        -- contention and processing errors propagate before returning HTTP Ack, and release
        -- the 7-day dedup claim on failure so Stripe retries can re-process the event.
        result <- try @_ @SomeException $ do
          resp <- Stripe.buildServiceEventResp webhookReq
          let respDump = encodeToText $ hideSecrets @StripeWebhookTypes.WebhookReq webhookReq
          if resp.livemode /= (paymentMode == DMPM.LIVE)
            then do
              logInfo $ "paymentMode|webhook|livemode mismatch, ignoring. endpointMode=" <> show paymentMode <> " eventLivemode=" <> show resp.livemode
              pure Ack
            else stripeWebhookAction paymentMode merchantOperatingCity.id resp respDump
        case result of
          Right ackResp -> pure ackResp
          Left err -> do
            Redis.del dedupKey
            throwM err

-- | TTL for Stripe webhook event deduplication (covers Stripe retry window with margin).
stripeWebhookEventDedupTtl7Days :: Redis.ExpirationTime
stripeWebhookEventDedupTtl7Days = 7 * 24 * 60 * 60

stripePaymentWebhookEventDedupKey :: DMPM.PaymentMode -> Id Stripe.Event -> Text
stripePaymentWebhookEventDedupKey paymentMode eventId = "Stripe:Payment:" <> show paymentMode <> ":Webhook:Event-" <> eventId.getId

-- | Marks a Stripe webhook event as seen (SET NX + EX). Returns 'True' if this delivery is a duplicate.
isDuplicateStripeWebhookEvent :: (Redis.HedisFlow m env, TryException m) => Text -> Redis.ExpirationTime -> m Bool
isDuplicateStripeWebhookEvent key ttl =
  not <$> Redis.setNxExpire key ttl True

-- | True when the event targets an order created in the other Stripe environment.
--   Legacy orders read back as 'Juspay' (unknown) and are allowed through.
isCrossModeOrder :: DMPM.PaymentMode -> Maybe Text -> Flow Bool
isCrossModeOrder _ Nothing = pure False
isCrossModeOrder paymentMode (Just orderShortId) = do
  let expectedService = case paymentMode of
        DMPM.LIVE -> Payment.Stripe
        DMPM.TEST -> Payment.StripeTest
  QOrder.findByShortId (ShortId orderShortId) >>= \case
    Nothing -> pure False
    Just order -> do
      let mismatched = order.serviceProvider `elem` [Payment.Stripe, Payment.StripeTest] && order.serviceProvider /= expectedService
      logDebug $ "paymentMode|webhook|orderShortId=" <> orderShortId <> " orderServiceProvider=" <> show order.serviceProvider <> " expected=" <> show expectedService <> " crossMode=" <> show mismatched
      when mismatched $
        logError $
          "Stripe webhook targets an order from another environment; ignoring. orderShortId=" <> orderShortId
            <> " endpointMode="
            <> show paymentMode
            <> " orderServiceProvider="
            <> show order.serviceProvider
      pure mismatched

stripeWebhookAction ::
  DMPM.PaymentMode ->
  Id DMOC.MerchantOperatingCity ->
  PEInterface.ServiceEventResp ->
  Text ->
  Flow AckResponse
stripeWebhookAction paymentMode merchantOperatingCityId resp respDump = do
  let stripeWebhookData = DPayment.mkStripeWebhookData resp.eventData
  let commonMerchantOperatingCityId = Kernel.Types.Id.cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOperatingCityId
  let eventOrderShortId = case stripeWebhookData of
        DPayment.RefundWebhookData refundInfo -> refundInfo.orderShortId
        DPayment.OrderTxnWebhookData (mbOrderShortId, _) -> mbOrderShortId
        _ -> Nothing
  crossMode <- isCrossModeOrder paymentMode eventOrderShortId
  if crossMode
    then pure Ack
    else case stripeWebhookData of
      DPayment.RefundWebhookData refundInfo -> do
        orderId <- (Id @DOrder.PaymentOrder <$>) $ refundInfo.orderId & fromMaybeM (InvalidRequest "orderId not found")
        refundsId <- (Id @DRefunds.Refunds <$>) $ refundInfo.refundsId & fromMaybeM (InvalidRequest "refundsId not found")
        lockRes <- Redis.whenWithLockRedisAndReturnValue (DRidePayment.refundRequestProccessingKey orderId) 60 $ do
          void $ DPayment.stripeWebhookService commonMerchantOperatingCityId resp respDump stripeWebhookData
          -- the gateway's answer lands through the kernel transfer of this attempt; the refund
          -- request, the ride, the invoice and the BPP follow it
          Refund.landAttempt Refund.fullAfterEffects refundsId refundInfo.status False
        case lockRes of
          Left _ -> throwError $ InternalError ("Concurrent refund webhook processing in progress for orderId: " <> orderId.getId)
          Right _ -> pure Ack
      DPayment.OrderTxnWebhookData (_mbOrderShortId, orderTxn) -> do
        ackResp <- DPayment.stripeWebhookService commonMerchantOperatingCityId resp respDump stripeWebhookData
        whenJust _mbOrderShortId $ \orderShortId -> do
          mbOrder <- QOrder.findByShortId (ShortId orderShortId)
          whenJust mbOrder $ \order -> case orderTxn.transactionStatus of
            KPayment.CHARGED -> Webhook.onRideHailingOrderCharged order
            KPayment.CANCELLED -> logInfo $ "payment intent cancelled via webhook for order " <> order.id.getId <> "; its holds are released by the cancellation flow"
            _ -> pure ()
        pure ackResp
      _ -> DPayment.stripeWebhookService commonMerchantOperatingCityId resp respDump stripeWebhookData
