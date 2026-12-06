module SharedLogic.Payment where

import qualified API.Types.UI.RidePayment as APIRidePayment
import qualified Beckn.ACL.Cancel as ACL
import qualified Beckn.ACL.Update as UpdateACL
import qualified BecknV2.FRFS.Enums as Spec
import qualified BecknV2.FRFS.Utils as Utils
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import BecknV2.OnDemand.Settlement (PaymentChargeDetails (..))
import qualified BecknV2.OnDemand.Settlement as PaymentCharge
import qualified Data.HashMap.Strict as HM
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Domain.Action.UI.Cancel as DCancel
import qualified Domain.Types.Booking as Booking
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingPayment as DBP
import qualified Domain.Types.CancellationReason as SCR
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.FRFSRecon as Recon
import qualified Domain.Types.FRFSTicketBooking as Fields
import qualified Domain.Types.FRFSTicketBookingPayment as DFRFSTicketBookingPayment
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBooking
import qualified Domain.Types.FRFSTicketStatus as DFRFSTicketStatus
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.OfferEntity as DOfferEntity
import qualified Domain.Types.ParkingTransaction as DPT
import Domain.Types.PaymentChargeBearer (PaymentChargeBearer (..))
import qualified Domain.Types.PaymentCustomer as DPaymentCustomer
import qualified Domain.Types.Person as Person
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as Fields
import qualified Domain.Types.RefundRequest as DRefundRequest
import qualified Domain.Types.Ride as Ride
import qualified Domain.Types.TicketBooking as Fields
import qualified Domain.Types.TicketPlace as DTP
import Kernel.External.Encryption
import qualified Kernel.External.Notification as Notification
import qualified Kernel.External.Payment.Interface as Payment
import qualified Kernel.External.Payment.Interface.Types as PInterface
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import qualified Kernel.External.Wallet.Interface.Types as Fields
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import qualified Kernel.Storage.Esqueleto as Esq
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer, KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.CacheFlow
import Kernel.Types.Id
import qualified Kernel.Types.SlidingWindowCounters as SWC
import Kernel.Types.Version (Version)
import Kernel.Utils.Common
import qualified Kernel.Utils.SlidingWindowCounters as SWC
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import Lib.Finance.FinanceM (FinanceCtx (..))
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Finance.Utils.GstBreakdown as GstBreakdown
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import qualified Lib.Payment.Storage.HistoryQueries.Refunds as HQRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import qualified Lib.Payment.Wallet.Service as LoyaltyWalletSvc
import qualified Lib.Payment.Wallet.Types as WalletSummary
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified Lib.Types.SpecialLocation as SL
import qualified SharedLogic.BookingDepositLedger as BookingDepositLedger
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import qualified SharedLogic.CallFRFSBPP as CallFRFSBPP
import qualified SharedLogic.FRFSRefundUpdate as FRFSRefundUpdate
import qualified SharedLogic.FRFSUtils as FRFSUtils
import qualified SharedLogic.Finance.Rails as FinanceRails
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import qualified SharedLogic.InvoiceEmailSchedule as SInvoiceEmailSchedule
import SharedLogic.JobScheduler
import qualified SharedLogic.JobScheduler as JobScheduler
import SharedLogic.Offer
import qualified SharedLogic.Utils as SLUtils
import Storage.Beam.Payment ()
import Storage.Beam.VehicleRecovery ()
import qualified Storage.CachedQueries.BecknConfig as CQBC
import qualified Storage.CachedQueries.Merchant as CQM
import Storage.ConfigPilot.Config.BecknConfig (BecknConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.BookingPayment as QBookingPayment
import qualified Storage.Queries.FRFSQuoteCategory as QFRFSQuoteCategory
import qualified Storage.Queries.FRFSRecon as QRecon
import qualified Storage.Queries.FRFSTicketBooking as QFRFSTicketBooking
import qualified Storage.Queries.FRFSTicketBookingPayment as QFRFSTicketBookingPayment
import qualified Storage.Queries.OfferEntity as QOfferEntity
import qualified Storage.Queries.ParkingTransaction as QPT
import qualified Storage.Queries.PaymentCustomer as QPaymentCustomer
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PurchasedPass as QPurchasedPass
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import qualified Storage.Queries.RefundRequest as QRefundRequest
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.TicketBooking as QTB
import qualified Storage.Queries.VehicleRecoveryExtra as QVRE
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.LoyaltyWallet as LoyaltyWallet
import Tools.Metrics.BAPMetrics
import qualified Tools.Notifications as TNotifications
import qualified Tools.Payment as TPayment
import TransactionLogs.Types
import qualified UrlShortner.Common as UrlShortner
import qualified VehicleRecovery.Domain.Types.VehicleRecovery as DVR
import qualified VehicleRecovery.Storage.BeamFlow as VRBeamFlow

-------------------------------------------------------------------------------------------------------
----------------------------------- Payment Order Status Handler --------------------------------------
-------------------------------------------------------------------------------------------------------

getLoyaltyInfo ::
  ( MonadFlow m,
    EncFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    CoreMetrics m
  ) =>
  Text ->
  Id Merchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m [WalletSummary.LoyaltyProgramSummary]
getLoyaltyInfo customerId merchantId merchantOperatingCityId = do
  resp <- LoyaltyWallet.loyaltyInfo customerId merchantId merchantOperatingCityId
  mbProgramMap <- TPayment.loadLoyaltyProgramMap merchantId merchantOperatingCityId
  let resolveProgramType pid = T.pack . show . fst <$> (Map.lookup pid =<< mbProgramMap)
  pure $ map (WalletSummary.toLoyaltyProgramSummary resolveProgramType) (fromMaybe [] resp.programs)

-- | Type alias for fulfillment status handler function
-- This allows callers to pass the appropriate handler for their payment service type
type FulfillmentStatusHandler m =
  DPayment.PaymentStatusResp ->
  m (DPayment.PaymentFulfillmentStatus, Maybe Text, Maybe Text)

fallbackOrderStatusHandler ::
  (MonadFlow m) =>
  DPayment.PaymentStatusResp ->
  m (DPayment.PaymentFulfillmentStatus, Maybe Text, Maybe Text)
fallbackOrderStatusHandler paymentStatusResp = do
  status <- DPayment.getTransactionStatus paymentStatusResp
  let fulfillment = case status of
        Payment.CHARGED -> DPayment.FulfillmentSucceeded
        Payment.CANCELLED -> DPayment.FulfillmentFailed
        Payment.CLIENT_AUTH_TOKEN_EXPIRED -> DPayment.FulfillmentFailed
        Payment.AUTO_REFUNDED -> DPayment.FulfillmentRefunded
        Payment.NEW -> DPayment.FulfillmentPending
        Payment.PENDING_VBV -> DPayment.FulfillmentPending
        Payment.AUTHORIZING -> DPayment.FulfillmentPending
        Payment.COD_INITIATED -> DPayment.FulfillmentPending
        Payment.STARTED -> DPayment.FulfillmentPending
        Payment.JUSPAY_DECLINED -> DPayment.FulfillmentPending
        Payment.AUTHORIZATION_FAILED -> DPayment.FulfillmentPending
        Payment.AUTHENTICATION_FAILED -> DPayment.FulfillmentPending
        Payment.PARTIAL_CHARGED -> DPayment.FulfillmentPending
  pure (fulfillment, Nothing, Nothing)

orderStatusHandler ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    ServiceFlow m r,
    SchedulerFlow r,
    EsqDBReplicaFlow m r,
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c,
    CallFRFSBPP.BecknAPICallFlow m r,
    HasFlowEnv m r '["googleSAPrivateKey" ::: String],
    HasBAPMetrics m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "ltsHedisEnv" r Redis.HedisEnv,
    HasField "isMetroTestTransaction" r Bool,
    HasField "blackListedJobs" r [Text],
    Finance.HasActorInfo m r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  FulfillmentStatusHandler m ->
  DOrder.PaymentServiceType ->
  DOrder.PaymentOrder ->
  (Payment.OrderStatusReq -> m Payment.OrderStatusResp) ->
  m DPayment.PaymentStatusResp
orderStatusHandler merchantOpCityId fulfillmentHandler paymentService paymentOrder orderStatusCall = do
  Redis.withWaitAndLockMasterCloudCrossAppRedis
    "payment"
    "waitForOrderStatusHandlerLock"
    makePaymentOrderStatusHandlerLockKey
    60
    100
    ( do
        let commonMerchantOperatingCityId = cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOpCityId
        orderStatusResponse <- DPayment.orderStatusService commonMerchantOperatingCityId paymentOrder.personId paymentOrder.id orderStatusCall
        mbUpdatedPaymentOrder <- QPaymentOrder.findById paymentOrder.id
        let updatedPaymentOrder = fromMaybe paymentOrder mbUpdatedPaymentOrder
        orderStatusHandlerWithRefunds fulfillmentHandler paymentService paymentOrder updatedPaymentOrder orderStatusResponse
    )
  where
    makePaymentOrderStatusHandlerLockKey :: Text
    makePaymentOrderStatusHandlerLockKey = "orderStatusHandler:paymentOrder:" <> paymentOrder.id.getId

orderStatusHandlerWithRefunds ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    ServiceFlow m r,
    SchedulerFlow r,
    EsqDBReplicaFlow m r,
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c,
    CallFRFSBPP.BecknAPICallFlow m r,
    HasFlowEnv m r '["googleSAPrivateKey" ::: String],
    HasBAPMetrics m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "ltsHedisEnv" r Redis.HedisEnv,
    HasField "isMetroTestTransaction" r Bool,
    HasField "blackListedJobs" r [Text],
    Finance.HasActorInfo m r
  ) =>
  FulfillmentStatusHandler m ->
  DOrder.PaymentServiceType ->
  DOrder.PaymentOrder ->
  DOrder.PaymentOrder ->
  DPayment.PaymentStatusResp ->
  m DPayment.PaymentStatusResp
orderStatusHandlerWithRefunds fulfillmentHandler paymentService paymentOrder updatedPaymentOrder paymentStatusResponse = do
  refundStatusHandler paymentOrder paymentService
  eitherPaymentFullfillmentStatusWithEntityIdAndTransactionId <-
    withTryCatch "orderStatusHandler:orderStatusHandler" $
      fulfillmentHandler paymentStatusResponse
  finalPaymentStatusResponse <-
    case paymentStatusResponse.status of
      Payment.CHARGED -> do
        case eitherPaymentFullfillmentStatusWithEntityIdAndTransactionId of
          Right paymentFullfillmentStatusWithEntityIdAndTransactionId ->
            case paymentFullfillmentStatusWithEntityIdAndTransactionId of
              (DPayment.FulfillmentFailed, domainEntityId, _) -> do
                paymentStatusRespWithRefund <- initiateRefundWithPaymentStatusRespSync (cast paymentOrder.personId) paymentOrder.id
                return $ mkPaymentStatusResp paymentStatusRespWithRefund (Just DPayment.FulfillmentFailed) domainEntityId
              (DPayment.FulfillmentRefundPending, domainEntityId, _) -> do
                paymentStatusRespWithRefund <- initiateRefundWithPaymentStatusRespSync (cast paymentOrder.personId) paymentOrder.id
                return $ mkPaymentStatusResp paymentStatusRespWithRefund (Just DPayment.FulfillmentRefundPending) domainEntityId
              -- If Payment Charged after the Order Validity, then initiate the Refund for the Customer
              (DPayment.FulfillmentPending, domainEntityId, _) -> do
                now <- getCurrentTime
                case paymentOrder.validTill of
                  Just orderValidTill -> do
                    if now > orderValidTill
                      then do
                        paymentStatusRespWithRefund <- initiateRefundWithPaymentStatusRespSync (cast paymentOrder.personId) paymentOrder.id
                        return $ mkPaymentStatusResp paymentStatusRespWithRefund (Just DPayment.FulfillmentPending) domainEntityId
                      else return $ mkPaymentStatusResp paymentStatusResponse (Just DPayment.FulfillmentPending) domainEntityId
                  _ -> return $ mkPaymentStatusResp paymentStatusResponse (Just DPayment.FulfillmentPending) domainEntityId
              (paymentFulfillmentStatus, domainEntityId, _) -> return $ mkPaymentStatusResp paymentStatusResponse (Just paymentFulfillmentStatus) domainEntityId
          Left err -> do
            logError $ "Error in payment fullfillment status handler: " <> show err
            return $ mkPaymentStatusResp paymentStatusResponse paymentOrder.paymentFulfillmentStatus paymentOrder.domainEntityId
      Payment.AUTO_REFUNDED -> do
        return $ mkPaymentStatusResp paymentStatusResponse (Just DPayment.FulfillmentRefundInitiated) paymentOrder.domainEntityId
      _ -> return $ mkPaymentStatusResp paymentStatusResponse paymentOrder.paymentFulfillmentStatus paymentOrder.domainEntityId
  -- Create the Recon Entry and Trigger the Refund Notifications
  case eitherPaymentFullfillmentStatusWithEntityIdAndTransactionId of
    Right (newPaymentFulfillmentStatus, _, mbDomainTransactionId) -> do
      whenJust paymentOrder.paymentFulfillmentStatus $ \oldPaymentFulfillmentStatus -> do
        let personId = cast @DPayment.Person @Person.Person paymentOrder.personId
        when (newPaymentFulfillmentStatus /= oldPaymentFulfillmentStatus) $ do
          -- Recon Entry
          whenJust mbDomainTransactionId $ \domainTransactionId -> do
            void $
              withTryCatch "createReconEntry" $ do
                when (newPaymentFulfillmentStatus == DPayment.FulfillmentSucceeded) $ do
                  case paymentService of
                    DOrder.FRFSPassPurchase -> createPassReconEntry domainTransactionId
                    _ -> pure ()
          -- Refund Notify
          fork "Process Refunds Notifications" $ do
            case newPaymentFulfillmentStatus of
              DPayment.FulfillmentRefundInitiated -> unless (paymentService == DOrder.BookingDeposit) $ TNotifications.notifyPaymentFulfillment Notification.REFUND_PENDING paymentOrder.id personId paymentService
              DPayment.FulfillmentRefundFailed -> TNotifications.notifyPaymentFulfillment Notification.REFUND_FAILED paymentOrder.id personId paymentService
              DPayment.FulfillmentRefunded -> TNotifications.notifyPaymentFulfillment Notification.REFUND_SUCCESS paymentOrder.id personId paymentService
              DPayment.FulfillmentPending -> do
                when (paymentOrder.status /= updatedPaymentOrder.status && updatedPaymentOrder.status == Payment.CHARGED) $ do
                  TNotifications.notifyPaymentFulfillment Notification.FULFILLMENT_PENDING paymentOrder.id personId paymentService
              DPayment.FulfillmentSucceeded -> do
                -- FRFS shuttle bookings get a dedicated shuttle-only reassurance (push + opt-in WhatsApp),
                -- gated on RiderConfig.busTrackingNotificationTiers. The status handler's domain entity id is
                -- the journeyId (not a booking id), so resolve the booking(s) from the payment order and
                -- notify per booking. handledByShuttle = True if any shuttle booking was notified, so the
                -- generic FULFILLMENT_SUCCESS push still fires for everything else.
                bookingPayments <- QFRFSTicketBookingPayment.findAllByOrderId paymentOrder.id
                handledByShuttle <-
                  fmap or $
                    mapM (\bp -> TNotifications.notifyShuttleBookingConfirmed personId bp.frfsTicketBookingId) bookingPayments
                unless handledByShuttle $
                  TNotifications.notifyPaymentFulfillment Notification.FULFILLMENT_SUCCESS paymentOrder.id personId paymentService
              _ -> pure ()
        -- Invalidate the Offer List Cache
        case newPaymentFulfillmentStatus of
          DPayment.FulfillmentSucceeded -> do
            fork "Invalidate Offer List Cache" $ do
              person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
              let merchantOperatingCityId = maybe person.merchantOperatingCityId (cast @DPayment.MerchantOperatingCity @DMOC.MerchantOperatingCity) paymentOrder.merchantOperatingCityId
              invalidateOfferListCache person merchantOperatingCityId (mkPrice (Just paymentOrder.currency) paymentOrder.amount)
            fork "increment rider spend" $
              Redis.runInMasterCloudRedisCellWithCrossAppRedis $
                SWC.incrementByValue
                  (round paymentOrder.amount)
                  (FRFSUtils.riderSpendKey personId)
                  (SWC.SlidingWindowOptions 30 SWC.Days)
          DPayment.FulfillmentRefunded ->
            fork "decrement rider spend" $
              Redis.runInMasterCloudRedisCellWithCrossAppRedis $
                SWC.decrementByValueInTimeBucket
                  paymentOrder.createdAt
                  (round paymentOrder.amount)
                  (FRFSUtils.riderSpendKey personId)
                  (SWC.SlidingWindowOptions 30 SWC.Days)
          _ -> pure ()
    _ -> pure ()
  -- Update the Payment Order with the new payment fulfillment status, domain entity id and domain transaction id
  case eitherPaymentFullfillmentStatusWithEntityIdAndTransactionId of
    Right (_, _, domainTransactionId) -> do
      QPaymentOrder.updatePaymentFulfillmentStatus paymentOrder.id finalPaymentStatusResponse.paymentFulfillmentStatus finalPaymentStatusResponse.domainEntityId domainTransactionId
    _ -> pure ()

  case (finalPaymentStatusResponse, updatedPaymentOrder.merchantOperatingCityId) of
    (DPayment.PaymentStatus {orderLoyaltyInfo = Just loyalty}, Just commonMerchantOperatingCityId) -> do
      whenJust paymentOrder.paymentFulfillmentStatus $ \oldPaymentFulfillmentStatus -> do
        when (finalPaymentStatusResponse.paymentFulfillmentStatus /= Just oldPaymentFulfillmentStatus) $ do
          let personId = cast @DPayment.Person @Person.Person updatedPaymentOrder.personId
              merchantId = cast @DPayment.Merchant @Merchant.Merchant updatedPaymentOrder.merchantId
              merchantOperatingCityId = cast @DPayment.MerchantOperatingCity @DMOC.MerchantOperatingCity commonMerchantOperatingCityId
              fetchFullInfo = getLoyaltyInfo personId.getId merchantId merchantOperatingCityId
          mbProgramMap <- TPayment.loadLoyaltyProgramMap merchantId merchantOperatingCityId
          let resolveProgram pid = pure $ (Map.lookup pid) =<< mbProgramMap
          let domainEntityId = fromMaybe updatedPaymentOrder.id.getId finalPaymentStatusResponse.domainEntityId
          res <-
            withTryCatch "processLoyaltyInfoFromOrderStatus" $
              LoyaltyWalletSvc.processLoyaltyInfoFromOrderStatus
                personId.getId
                updatedPaymentOrder
                domainEntityId
                loyalty
                resolveProgram
                fetchFullInfo
          case res of
            Left err -> logError $ "loyalty processing failed for order " <> updatedPaymentOrder.id.getId <> ": " <> show err
            Right () -> pure ()
    (DPayment.PaymentStatus {orderLoyaltyInfo = Just _}, Nothing) ->
      logInfo $ "loyalty processing skipped: order " <> updatedPaymentOrder.id.getId <> " has no merchantOperatingCityId"
    _ -> pure ()
  return finalPaymentStatusResponse
  where
    mkPaymentStatusResp :: DPayment.PaymentStatusResp -> Maybe DPayment.PaymentFulfillmentStatus -> Maybe Text -> DPayment.PaymentStatusResp
    mkPaymentStatusResp paymentStatusResponse' paymentFulfillmentStatus' domainEntityId' = do
      case paymentStatusResponse' of
        DPayment.PaymentStatus {..} -> DPayment.PaymentStatus {DPayment.paymentFulfillmentStatus = paymentFulfillmentStatus', DPayment.domainEntityId = domainEntityId', ..}
        _ -> paymentStatusResponse'

    createPassReconEntry ::
      ( EsqDBFlow m r,
        CacheFlow m r,
        MonadFlow m,
        EsqDBReplicaFlow m r
      ) =>
      Text ->
      m ()
    createPassReconEntry transactionId = do
      case paymentStatusResponse.status of
        Payment.CHARGED -> do
          purchasedPassPayment <- QPurchasedPassPayment.findByPrimaryKey (Id transactionId) >>= fromMaybeM (InvalidRequest $ "Purchase pass payment not found for id: " <> transactionId)
          bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = purchasedPassPayment.merchantOperatingCityId.getId, merchantId = purchasedPassPayment.merchantId.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (Utils.frfsVehicleCategoryToBecknVehicleCategory Spec.BUS), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback purchasedPassPayment.merchantOperatingCityId purchasedPassPayment.merchantId (show Spec.FRFS) (Utils.frfsVehicleCategoryToBecknVehicleCategory Spec.BUS))) >>= fromMaybeM (InternalError "Beckn Config not found")
          mkPassReconEntry bapConfig purchasedPassPayment
        _ -> return ()
      where
        mkPassReconEntry bapConfig purchasedPassPayment = do
          let finderFee :: Price = mkPrice Nothing $ fromMaybe 0 $ (readMaybe . T.unpack) =<< bapConfig.buyerFinderFee
          now <- getCurrentTime
          reconId <- generateGUID
          let reconEntry =
                Recon.FRFSRecon
                  { Recon.id = reconId,
                    Recon.frfsTicketBookingId = Id purchasedPassPayment.id.getId,
                    Recon.networkOrderId = purchasedPassPayment.id.getId,
                    Recon.collectorSubscriberId = bapConfig.subscriberId,
                    Recon.receiverSubscriberId = "MTC bus pass",
                    Recon.date = show now,
                    Recon.time = show now,
                    Recon.mobileNumber = Nothing,
                    Recon.sourceStationCode = Nothing,
                    Recon.destinationStationCode = Nothing,
                    Recon.ticketQty = Nothing,
                    Recon.ticketNumber = Nothing,
                    Recon.transactionRefNumber = Nothing,
                    Recon.transactionUUID = paymentStatusResponse.txnUUID,
                    Recon.txnId = paymentStatusResponse.txnId,
                    Recon.fare = mkPrice Nothing purchasedPassPayment.amount,
                    Recon.buyerFinderFee = finderFee,
                    Recon.totalOrderValue = mkPrice Nothing purchasedPassPayment.amount,
                    Recon.settlementAmount = mkPrice Nothing purchasedPassPayment.amount,
                    Recon.beneficiaryIFSC = Nothing,
                    Recon.beneficiaryBankAccount = Nothing,
                    Recon.collectorIFSC = bapConfig.bapIFSC,
                    Recon.settlementReferenceNumber = Nothing,
                    Recon.settlementDate = Nothing,
                    Recon.differenceAmount = Nothing,
                    Recon.message = Nothing,
                    Recon.ticketStatus = Nothing,
                    Recon.providerId = "MTC Bus Pass",
                    Recon.providerName = "MTC Bus Pass Provider",
                    Recon.entityType = Just Recon.BUS_PASS,
                    Recon.reconStatus = Just Recon.PENDING,
                    Recon.paymentGateway = Nothing,
                    Recon.merchantId = Just purchasedPassPayment.merchantId,
                    Recon.merchantOperatingCityId = Just purchasedPassPayment.merchantOperatingCityId,
                    Recon.createdAt = now,
                    Recon.updatedAt = now,
                    -- This is the pass purchase itself, the row a discounted trip points back at.
                    -- Nothing was overridden to buy it, so the override columns stay empty here.
                    Recon.overrideType = Nothing,
                    Recon.overriddenAmount = Nothing,
                    Recon.overrideAppliedEntityId = Nothing
                  }
          void $ QRecon.create reconEntry

refundRequestProccessingKey :: Kernel.Types.Id.Id DOrder.PaymentOrder -> Text
refundRequestProccessingKey orderId = "RefundRequest:Processing:OrderId" <> orderId.getId

refundStatusToRequestStatus :: Payment.RefundStatus -> DRefundRequest.RefundRequestStatus
refundStatusToRequestStatus = \case
  Payment.REFUND_SUCCESS -> DRefundRequest.REFUNDED
  Payment.REFUND_FAILURE -> DRefundRequest.FAILED
  Payment.REFUND_CANCELED -> DRefundRequest.FAILED
  Payment.REFUND_PENDING -> DRefundRequest.APPROVED
  Payment.MANUAL_REVIEW -> DRefundRequest.APPROVED
  Payment.REFUND_REQUIRES_ACTION -> DRefundRequest.APPROVED

refundStatusToBookingPaymentStatus :: DRefunds.Refunds -> DBP.BookingPaymentStatus
refundStatusToBookingPaymentStatus refund = case refund.status of
  Payment.REFUND_SUCCESS -> DBP.REFUNDED
  Payment.REFUND_FAILURE -> DBP.REFUND_FAILED
  _ -> case refund.isApiCallSuccess of
    Nothing -> DBP.REFUND_PENDING
    Just True -> DBP.REFUND_INITIATED
    Just False -> DBP.REFUND_FAILED

refundStatusHandler ::
  ( EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    EsqDBReplicaFlow m r,
    ServiceFlow m r,
    Finance.HasActorInfo m r,
    MonadMask m,
    HasBAPMetrics m r,
    CallFRFSBPP.BecknAPICallFlow m r,
    HasRequestId r
  ) =>
  DOrder.PaymentOrder ->
  DOrder.PaymentServiceType ->
  m ()
refundStatusHandler paymentOrder paymentServiceType = do
  refundsEntry <- HQRefunds.findAllByOrderId paymentOrder.shortId
  mapM_
    ( \refundEntry -> do
        case paymentServiceType of
          DOrder.FRFSBooking -> bookingsRefundStatusHandler refundEntry
          DOrder.FRFSBusBooking -> bookingsRefundStatusHandler refundEntry
          DOrder.FRFSMultiModalBooking -> bookingsRefundStatusHandler refundEntry
          DOrder.FRFSPassPurchase -> passesRefundStatusHandler refundEntry
          DOrder.ParkingBooking -> parkingBookingRefundStatusHandler refundEntry
          DOrder.BookingDeposit -> bookingDepositRefundStatusHandler refundEntry
          _ -> pure ()
    )
    refundsEntry
  where
    bookingsRefundStatusHandler ::
      ( EsqDBFlow m r,
        CacheFlow m r,
        MonadFlow m,
        EsqDBReplicaFlow m r,
        ServiceFlow m r,
        EncFlow m r,
        HasBAPMetrics m r,
        CallFRFSBPP.BecknAPICallFlow m r,
        HasRequestId r
      ) =>
      DRefunds.Refunds ->
      m ()
    bookingsRefundStatusHandler refund = do
      let isRefundApiCallSuccess = refund.isApiCallSuccess
      bookingPayments <- QFRFSTicketBookingPayment.findAllByOrderId paymentOrder.id
      mapM_
        ( \bookingPayment -> do
            let bookingId = bookingPayment.frfsTicketBookingId
            mbBooking <- QFRFSTicketBooking.findById bookingId
            case mbBooking of
              Nothing -> pure ()
              Just booking -> do
                when (booking.status `elem` [DFRFSTicketBooking.NEW, DFRFSTicketBooking.APPROVED, DFRFSTicketBooking.PAYMENT_PENDING]) $ do
                  FRFSUtils.markFRFSBookingStatus DFRFSTicketBooking.FAILED "refunded_before_confirm" booking
            case refund.status of
              Payment.REFUND_SUCCESS -> do
                let alreadyRefunded = bookingPayment.status == DFRFSTicketBookingPayment.REFUNDED
                unless alreadyRefunded $
                  whenJust mbBooking $ \booking ->
                    when (booking.status `elem` [DFRFSTicketBooking.COUNTER_CANCELLED, DFRFSTicketBooking.CANCELLED]) $
                      do
                        quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId booking.quoteId
                        bapConfig <-
                          getOneConfig (BecknConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, merchantId = booking.merchantId.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (Utils.frfsVehicleCategoryToBecknVehicleCategory booking.vehicleType), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback booking.merchantOperatingCityId booking.merchantId (show Spec.FRFS) (Utils.frfsVehicleCategoryToBecknVehicleCategory booking.vehicleType)))
                            >>= fromMaybeM (InternalError "Beckn Config not found")
                        let fareParameters = FRFSUtils.mkFareParameters (FRFSUtils.mkCategoryPriceItemFromQuoteCategories quoteCategories)
                        person <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
                        mRiderNumber <- mapM decrypt person.mobileNumber
                        if booking.status == DFRFSTicketBooking.COUNTER_CANCELLED
                          then FRFSUtils.createCancellationReconEntries DFRFSTicketStatus.COUNTER_CANCELLED FRFSUtils.counterCancellationRefundTag booking bapConfig refund.refundAmount mRiderNumber fareParameters
                          else whenJust booking.refundAmount $ \bookingRefundAmount ->
                            FRFSUtils.createCancellationReconEntries DFRFSTicketStatus.CANCELLED FRFSUtils.cancellationRefundTag booking bapConfig bookingRefundAmount mRiderNumber fareParameters
                        let updatedRefundAmount = case paymentOrder.effectAmount of
                              Just effectAmount | effectAmount /= paymentOrder.amount -> effectAmount
                              _ -> maybe refund.refundAmount abs booking.refundAmount
                        FRFSRefundUpdate.sendRefundUpdateToBpp booking paymentOrder.id refund.arn updatedRefundAmount
                FRFSUtils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.REFUNDED "refund_success" mbBooking bookingPayment
              Payment.REFUND_FAILURE ->
                FRFSUtils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.REFUND_FAILED "refund_failure" mbBooking bookingPayment
              _ ->
                case isRefundApiCallSuccess of
                  Nothing -> FRFSUtils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.REFUND_PENDING "refund_api_call_unknown" mbBooking bookingPayment
                  Just True -> FRFSUtils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.REFUND_INITIATED "refund_api_call_success" mbBooking bookingPayment
                  Just False -> FRFSUtils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.REFUND_FAILED "refund_api_call_failed" mbBooking bookingPayment
        )
        bookingPayments

    passesRefundStatusHandler ::
      ( EsqDBFlow m r,
        CacheFlow m r,
        MonadFlow m,
        EsqDBReplicaFlow m r,
        ServiceFlow m r,
        EncFlow m r
      ) =>
      DRefunds.Refunds ->
      m ()
    passesRefundStatusHandler refund = do
      purchasedPassPayment <- QPurchasedPassPayment.findOneByPaymentOrderId paymentOrder.id >>= fromMaybeM (PurchasedPassPaymentNotFound paymentOrder.id.getId)
      purchasedPass <- QPurchasedPass.findById purchasedPassPayment.purchasedPassId >>= fromMaybeM (PurchasedPassNotFound purchasedPassPayment.purchasedPassId.getId)
      case refund.status of
        Payment.REFUND_SUCCESS -> do
          QPurchasedPassPayment.updateStatusByOrderId DPurchasedPass.Refunded paymentOrder.id
          when (purchasedPass.status == DPurchasedPass.Pending && purchasedPass.startDate == purchasedPassPayment.startDate && purchasedPass.endDate == purchasedPassPayment.endDate) $ do
            QPurchasedPass.updateStatusById DPurchasedPass.Refunded purchasedPass.id
        Payment.REFUND_FAILURE -> do
          QPurchasedPassPayment.updateStatusByOrderId DPurchasedPass.RefundFailed paymentOrder.id
          when (purchasedPass.status == DPurchasedPass.Pending && purchasedPass.startDate == purchasedPassPayment.startDate && purchasedPass.endDate == purchasedPassPayment.endDate) $ do
            QPurchasedPass.updateStatusById DPurchasedPass.RefundFailed purchasedPass.id
        Payment.REFUND_PENDING -> do
          QPurchasedPassPayment.updateStatusByOrderId DPurchasedPass.RefundPending paymentOrder.id
          when (purchasedPass.status == DPurchasedPass.Pending && purchasedPass.startDate == purchasedPassPayment.startDate && purchasedPass.endDate == purchasedPassPayment.endDate) $ do
            QPurchasedPass.updateStatusById DPurchasedPass.RefundPending purchasedPass.id
        Payment.MANUAL_REVIEW -> do
          QPurchasedPassPayment.updateStatusByOrderId DPurchasedPass.RefundInitiated paymentOrder.id
          when (purchasedPass.status == DPurchasedPass.Pending && purchasedPass.startDate == purchasedPassPayment.startDate && purchasedPass.endDate == purchasedPassPayment.endDate) $ do
            QPurchasedPass.updateStatusById DPurchasedPass.RefundInitiated purchasedPass.id
        _ ->
          case refund.isApiCallSuccess of
            Nothing -> do
              QPurchasedPassPayment.updateStatusByOrderId DPurchasedPass.RefundPending paymentOrder.id
              when (purchasedPass.status == DPurchasedPass.Pending && purchasedPass.startDate == purchasedPassPayment.startDate && purchasedPass.endDate == purchasedPassPayment.endDate) $ do
                QPurchasedPass.updateStatusById DPurchasedPass.RefundPending purchasedPass.id
            Just True -> do
              QPurchasedPassPayment.updateStatusByOrderId DPurchasedPass.RefundInitiated paymentOrder.id
              when (purchasedPass.status == DPurchasedPass.Pending && purchasedPass.startDate == purchasedPassPayment.startDate && purchasedPass.endDate == purchasedPassPayment.endDate) $ do
                QPurchasedPass.updateStatusById DPurchasedPass.RefundInitiated purchasedPass.id
            Just False -> do
              QPurchasedPassPayment.updateStatusByOrderId DPurchasedPass.RefundFailed paymentOrder.id
              when (purchasedPass.status == DPurchasedPass.Pending && purchasedPass.startDate == purchasedPassPayment.startDate && purchasedPass.endDate == purchasedPassPayment.endDate) $ do
                QPurchasedPass.updateStatusById DPurchasedPass.RefundFailed purchasedPass.id

    parkingBookingRefundStatusHandler ::
      ( EsqDBFlow m r,
        CacheFlow m r,
        MonadFlow m,
        EsqDBReplicaFlow m r,
        ServiceFlow m r,
        EncFlow m r
      ) =>
      DRefunds.Refunds ->
      m ()
    parkingBookingRefundStatusHandler refund = do
      parkingTransaction <- QPT.findByPaymentOrderId paymentOrder.id >>= fromMaybeM (InvalidRequest "Parking transaction not found")
      case refund.status of
        Payment.REFUND_SUCCESS -> do
          QPT.updateStatusById DPT.Refunded parkingTransaction.id
        Payment.REFUND_FAILURE -> do
          QPT.updateStatusById DPT.RefundFailed parkingTransaction.id
        _ ->
          case refund.isApiCallSuccess of
            Nothing -> QPT.updateStatusById DPT.RefundPending parkingTransaction.id
            Just True -> QPT.updateStatusById DPT.RefundInitiated parkingTransaction.id
            Just False -> QPT.updateStatusById DPT.RefundFailed parkingTransaction.id

    bookingDepositRefundStatusHandler ::
      ( EsqDBFlow m r,
        CacheFlow m r,
        MonadFlow m,
        EsqDBReplicaFlow m r,
        ServiceFlow m r,
        EncFlow m r,
        Finance.HasActorInfo m r,
        MonadMask m
      ) =>
      DRefunds.Refunds ->
      m ()
    bookingDepositRefundStatusHandler refund = do
      let newStatus = if BookingDepositLedger.unknownRefundOutcome refund then DBP.REFUND_INITIATED else refundStatusToBookingPaymentStatus refund
      -- A thrown refund call is not a decline: it is not recorded as a failed transfer either.
      unless (BookingDepositLedger.unknownRefundOutcome refund) $
        FinanceRails.updateDepositRefundTransferStatus refund.id.getId (Just (show refund.status)) (FinanceRails.refundStatusToTransferStatus refund.status)
      depositReqs <- filter (\r -> r.refundPurpose == DRefundRequest.BOOKING_DEPOSIT) <$> QRefundRequest.findAllByOrderId paymentOrder.id
      case depositReqs of
        [] -> pure ()
        _ ->
          -- Waits for an in-flight refund call on this order, so the request it links is visible here.
          BookingDepositLedger.withDepositRefundCallLock paymentOrder.id . BookingDepositLedger.withDepositRefundLock paymentOrder.id $
            QRefundRequest.findByRefundsId (Just refund.id) >>= \mbReq ->
              whenJust mbReq $ \req ->
                -- A thrown refund call is not a decline: only CheckRefundStatus's gateway answer may resolve it.
                when (req.status == DRefundRequest.APPROVED && refund.status `elem` [Payment.REFUND_SUCCESS, Payment.REFUND_FAILURE, Payment.REFUND_CANCELED] && not (BookingDepositLedger.unknownRefundOutcome refund)) $ do
                  BookingDepositLedger.resolveDepositRefundLegs req.personId paymentOrder.id refund.status
                  QRefundRequest.updateRefundStatus (refundStatusToRequestStatus refund.status) req.id
      rows <- QBookingPayment.findAllByOrderId paymentOrder.id
      forM_ rows $ \row ->
        when (row.status /= newStatus) $ QBookingPayment.updateStatusById newStatus row.id

initiateRefundWithPaymentStatusRespSync ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    Finance.HasActorInfo m r,
    EsqDBReplicaFlow m r,
    ServiceFlow m r,
    EncFlow m r,
    SchedulerFlow r,
    HasBAPMetrics m r,
    HasField "blackListedJobs" r [Text],
    CallFRFSBPP.BecknAPICallFlow m r,
    HasRequestId r
  ) =>
  Id Person.Person ->
  Id DOrder.PaymentOrder ->
  m DPayment.PaymentStatusResp
initiateRefundWithPaymentStatusRespSync personId paymentOrderId = do
  paymentOrder <- QPaymentOrder.findById paymentOrderId >>= fromMaybeM (InvalidRequest "Payment order not found")
  paymentServiceType <- paymentOrder.paymentServiceType & fromMaybeM (InvalidRequest "Payment service type not found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  processRefund person paymentOrder paymentServiceType
  towingPlaceId <- towingPlaceOfOrder paymentOrder
  let merchantOperatingCityId = fromMaybe person.merchantOperatingCityId (cast <$> paymentOrder.merchantOperatingCityId)
      orderStatusCall = TPayment.orderStatus (cast paymentOrder.merchantId) merchantOperatingCityId towingPlaceId paymentServiceType (Just person.id.getId) person.clientSdkVersion paymentOrder.isMockPayment
      commonMerchantOperatingCityId = cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOperatingCityId
  paymentStatusResp <- DPayment.orderStatusService commonMerchantOperatingCityId paymentOrder.personId paymentOrder.id orderStatusCall
  refundStatusHandler paymentOrder paymentServiceType
  return paymentStatusResp
  where
    processRefund ::
      ( EsqDBFlow m r,
        CacheFlow m r,
        Finance.HasActorInfo m r,
        EsqDBReplicaFlow m r,
        ServiceFlow m r,
        EncFlow m r,
        SchedulerFlow r,
        HasField "blackListedJobs" r [Text]
      ) =>
      Person.Person ->
      DOrder.PaymentOrder ->
      DOrder.PaymentServiceType ->
      m ()
    processRefund person paymentOrder paymentServiceType = do
      let merchantOperatingCityId = fromMaybe person.merchantOperatingCityId (cast <$> paymentOrder.merchantOperatingCityId)
      towingPlaceId <- towingPlaceOfOrder paymentOrder
      let refundsOrderCall = TPayment.refundOrder (cast paymentOrder.merchantId) merchantOperatingCityId towingPlaceId paymentServiceType (Just person.id.getId) person.clientSdkVersion
      let commonMerchantOperatingCityId = cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOperatingCityId
      mbRefundResp <- DPayment.createRefundService commonMerchantOperatingCityId paymentOrder.shortId refundsOrderCall
      whenJust mbRefundResp $ \refundResp -> do
        let refundRequestId = (listToMaybe refundResp.refunds) <&> (.requestId) -- TODO :: When will refunds be more than one ? even if more than 1 there requestId would be same right ?
        whenJust refundRequestId $ \refundId -> do
          (scheduleAfter, _) <- FinanceRails.refundPollPacing person.merchantId.getId merchantOperatingCityId.getId
          let jobData =
                JobScheduler.CheckRefundStatusJobData
                  { JobScheduler.refundId = refundId,
                    JobScheduler.numberOfRetries = 0
                  }
          createJobIn @_ @'CheckRefundStatus (Just person.merchantId) (Just merchantOperatingCityId) scheduleAfter (jobData :: JobScheduler.CheckRefundStatusJobData)
          logInfo $ "Scheduled refund status check job for " <> refundId <> " in " <> show scheduleAfter <> " (initial check)"

markRefundPendingWithAmount ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    SchedulerFlow r,
    EsqDBReplicaFlow m r,
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c,
    CallFRFSBPP.BecknAPICallFlow m r,
    HasFlowEnv m r '["googleSAPrivateKey" ::: String],
    HasBAPMetrics m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "ltsHedisEnv" r Redis.HedisEnv,
    HasField "isMetroTestTransaction" r Bool,
    HasField "blackListedJobs" r [Text],
    Finance.HasActorInfo m r
  ) =>
  Id Person.Person ->
  Id DOrder.PaymentOrder ->
  HighPrecMoney ->
  m ()
markRefundPendingWithAmount personId orderId amount = do
  paymentOrder <- QPaymentOrder.findById orderId >>= fromMaybeM (PaymentOrderNotFound orderId.getId)
  mbExistingRefund <- HQRefunds.findLatestByOrderId paymentOrder.shortId
  case mbExistingRefund of
    -- createRefundService refuses a second refund per order, so a repeat dispute would silently no-op -- log it rather than blocking the callback.
    Just existingRefund ->
      logError $
        "Refund already exists for orderId: " <> orderId.getId
          <> ", existingRefundId: "
          <> existingRefund.id.getId
          <> ", existingRefundAmount: "
          <> show existingRefund.refundAmount
          <> ", requestedAmount: "
          <> show amount
          <> " - no further refund will be issued for this order"
    Nothing -> do
      bookingPayments <- QFRFSTicketBookingPayment.findAllByOrderId orderId
      mapM_ (FRFSUtils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.REFUND_PENDING "refund_with_amount" Nothing) bookingPayments
      void $ initiateRefundWithPaymentStatusRespSync personId orderId

markRefundPendingAndSyncOrderStatus ::
  forall m r c.
  ( CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    SchedulerFlow r,
    EsqDBReplicaFlow m r,
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c,
    CallFRFSBPP.BecknAPICallFlow m r,
    HasFlowEnv m r '["googleSAPrivateKey" ::: String],
    HasBAPMetrics m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "ltsHedisEnv" r Redis.HedisEnv,
    HasField "isMetroTestTransaction" r Bool,
    HasField "blackListedJobs" r [Text],
    Finance.HasActorInfo m r
  ) =>
  Id Merchant.Merchant ->
  Id Person.Person ->
  Id DOrder.PaymentOrder ->
  m DPayment.PaymentStatusResp
markRefundPendingAndSyncOrderStatus merchantId personId orderId = do
  paymentOrder <- QPaymentOrder.findById orderId >>= fromMaybeM (PaymentOrderNotFound orderId.getId)
  let paymentServiceType = fromMaybe DOrder.Normal paymentOrder.paymentServiceType
  case paymentServiceType of
    DOrder.FRFSBooking -> markBookingsRefundPending paymentOrder
    DOrder.FRFSBusBooking -> markBookingsRefundPending paymentOrder
    DOrder.FRFSMultiModalBooking -> markBookingsRefundPending paymentOrder
    DOrder.FRFSPassPurchase -> markPassesRefundPending paymentOrder
    DOrder.ParkingBooking -> markParkingRefundPending paymentOrder
    _ -> pure ()
  -- Hardcoded refund handler since this is only used for refund scenarios
  let refundFulfillmentHandler _ = pure (DPayment.FulfillmentRefundPending, Nothing, Nothing)
  syncOrderStatus refundFulfillmentHandler merchantId personId paymentOrder
  where
    markBookingsRefundPending :: DOrder.PaymentOrder -> m ()
    markBookingsRefundPending paymentOrder = do
      bookingPayments <- QFRFSTicketBookingPayment.findAllByOrderId paymentOrder.id
      mapM_ (FRFSUtils.markFRFSBookingPaymentStatus DFRFSTicketBookingPayment.REFUND_PENDING "sync_order_status" Nothing) bookingPayments

    markPassesRefundPending paymentOrder = do
      QPurchasedPassPayment.updateStatusByOrderId DPurchasedPass.RefundPending paymentOrder.id

    markParkingRefundPending paymentOrder = do
      mbParkingTransaction <- QPT.findByPaymentOrderId paymentOrder.id
      whenJust mbParkingTransaction $ \parkingTransaction -> do
        QPT.updateStatusById DPT.RefundPending parkingTransaction.id

syncOrderStatus ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EncFlow m r,
    SchedulerFlow r,
    EsqDBReplicaFlow m r,
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c,
    CallFRFSBPP.BecknAPICallFlow m r,
    HasFlowEnv m r '["googleSAPrivateKey" ::: String],
    HasBAPMetrics m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "ltsHedisEnv" r Redis.HedisEnv,
    HasField "isMetroTestTransaction" r Bool,
    HasField "blackListedJobs" r [Text],
    Finance.HasActorInfo m r
  ) =>
  FulfillmentStatusHandler m ->
  Id Merchant.Merchant ->
  Id Person.Person ->
  DOrder.PaymentOrder ->
  m DPayment.PaymentStatusResp
syncOrderStatus fulfillmentHandler merchantId personId paymentOrder = do
  person <- QPerson.findById personId >>= fromMaybeM (InvalidRequest "Person not found")
  commonMerchantOperatingCityId <- paymentOrder.merchantOperatingCityId & fromMaybeM (InternalError "MerchantOperatingCityId not found in payment order")
  let paymentServiceType = fromMaybe DOrder.Normal paymentOrder.paymentServiceType
      mocId = cast @DPayment.MerchantOperatingCity @DMOC.MerchantOperatingCity commonMerchantOperatingCityId
  ticketPlaceId <-
    case paymentServiceType of
      DOrder.Normal -> do
        ticketBooking <- QTB.findById (cast paymentOrder.id)
        return $ ticketBooking <&> (.ticketPlaceId)
      DOrder.RideBooking -> return Nothing
      DOrder.ParkingBooking -> towingPlaceOfOrder paymentOrder
      _ -> return Nothing
  let orderStatusCall = TPayment.orderStatus merchantId mocId ticketPlaceId paymentServiceType (Just person.id.getId) person.clientSdkVersion paymentOrder.isMockPayment
  orderStatusHandler mocId fulfillmentHandler paymentServiceType paymentOrder orderStatusCall

-- | The parking place of a towing's online payment, so that its status and refund calls go to the place's own payment account.
-- Only a ParkingBooking order that belongs to a towing has one; every other order keeps the account of its city.
towingPlaceOfOrder :: (VRBeamFlow.BeamFlow m r) => DOrder.PaymentOrder -> m (Maybe (Id DTP.TicketPlace))
towingPlaceOfOrder paymentOrder
  | paymentOrder.paymentServiceType == Just DOrder.ParkingBooking = (>>= fmap Id . (.ticketPlaceId)) <$> QVRE.findByPaymentOrderId paymentOrder.id.getId
  | otherwise = pure Nothing

-------------------------------------------------------------------------------------------------------
------------------------------------- Payment Utility Functions ---------------------------------------
-------------------------------------------------------------------------------------------------------

-- | Optional ledger info for ride payments. When provided, ledger entries are
--   created/settled/voided alongside the payment intent operations.
data RidePaymentLedgerInfo = RidePaymentLedgerInfo
  { rideFare :: HighPrecMoney, -- base ride fare without tax (post-discount when discount applied)
    gstAmount :: HighPrecMoney, -- GST/VAT on ride fare (post-discount when discount applied)
    tollFare :: HighPrecMoney, -- toll charges without tax
    tollVatAmount :: HighPrecMoney, -- VAT on toll charges
    parkingCharge :: HighPrecMoney, -- parking charges without tax
    parkingChargeVat :: HighPrecMoney, -- VAT on parking charges
    airportEntryFee :: HighPrecMoney,
    airportEntryFeeTax :: HighPrecMoney,
    platformFee :: HighPrecMoney, -- application fee / platform commission
    paymentCharge :: HighPrecMoney,
    paymentChargeVat :: HighPrecMoney,
    offerDiscountAmount :: HighPrecMoney, -- discount absorbed by marketplace (0 for CASHBACK or no offer)
    cashbackPayoutAmount :: HighPrecMoney, -- cashback to pay rider (0 for DISCOUNT or no offer)
    cancellationCharge :: HighPrecMoney, -- cancellation fee without tax (0 for normal ride)
    cancellationTax :: HighPrecMoney, -- GST/VAT on cancellation fee (0 for normal ride)
    taxRegime :: Tax.Regime,
    gstRates :: Maybe GstBreakdown.GstRateBreakup,
    financeCtx :: FinanceCtx
  }
  deriving (Show, Generic)

-- | Smart constructor for RidePaymentLedgerInfo from numeric fields.
--   Call sites that can project into [FareBreakup] (ride-completed,
--   ride-assigned, scheduled PI execution) go through
--   'buildLedgerInfoFromBreakups' which uses this internally; call sites
--   where only pre-aggregated dues are available (debt settlement) build
--   the numeric fields themselves and pass them here directly.
mkRidePaymentLedgerInfo ::
  HighPrecMoney -> -- rideFare (tax-exclusive)
  HighPrecMoney -> -- gstAmount
  HighPrecMoney -> -- tollFare (tax-exclusive)
  HighPrecMoney -> -- tollVatAmount
  HighPrecMoney -> -- parkingCharge (tax-exclusive)
  HighPrecMoney -> -- parkingChargeVat
  (HighPrecMoney, HighPrecMoney) ->
  HighPrecMoney -> -- platformFee
  HighPrecMoney -> -- paymentCharge (the payment-charge share of platformFee)
  HighPrecMoney -> -- paymentChargeVat
  HighPrecMoney -> -- offerDiscountAmount
  HighPrecMoney -> -- cashbackPayoutAmount
  HighPrecMoney -> -- cancellationCharge (0 for normal ride)
  HighPrecMoney -> -- cancellationTax (0 for normal ride)
  Tax.Regime ->
  Maybe GstBreakdown.GstRateBreakup ->
  FinanceCtx ->
  RidePaymentLedgerInfo
mkRidePaymentLedgerInfo rideFare gstAmount tollFare tollVatAmount parkingCharge parkingChargeVat (airportEntryFee, airportEntryFeeTax) platformFee paymentCharge paymentChargeVat offerDiscountAmount cashbackPayoutAmount cancellationCharge cancellationTax taxRegime gstRates financeCtx =
  RidePaymentLedgerInfo
    { rideFare,
      gstAmount,
      tollFare,
      tollVatAmount,
      parkingCharge,
      parkingChargeVat,
      airportEntryFee,
      airportEntryFeeTax,
      platformFee,
      paymentCharge,
      paymentChargeVat,
      offerDiscountAmount,
      cashbackPayoutAmount,
      cancellationCharge,
      cancellationTax,
      taxRegime,
      gstRates,
      financeCtx
    }

buildLedgerInfoFromBreakups ::
  Maybe Tax.RiderTaxRates ->
  Maybe SL.FareSettlementType ->
  HighPrecMoney ->
  [DFareBreakup.FareBreakup] ->
  HighPrecMoney -> -- requestedDiscount (bookingDiscountAmount)
  HighPrecMoney -> -- cashbackPayoutAmount (0 for DISCOUNT or no offer)
  HighPrecMoney -> -- applicationFeeAmount (platform commission + payment charge)
  FinanceCtx ->
  RidePaymentLedgerInfo
buildLedgerInfoFromBreakups mbRiderTaxRates mbFareSettlementType fare allBreakups discount cashback appFee ctx =
  mkRidePaymentLedgerInfo
    (fare - snd lineSums.rideFare - sum [base + tax | (base, tax) <- [lineSums.toll, lineSums.parking, lineSums.airportEntryFee, lineSums.cancellationFee, lineSums.paymentCharge]] - appFee)
    (snd lineSums.rideFare)
    (fst lineSums.toll)
    (snd lineSums.toll)
    (fst lineSums.parking)
    (snd lineSums.parking)
    lineSums.airportEntryFee
    appFee
    (fst lineSums.paymentCharge)
    (snd lineSums.paymentCharge)
    (FB.clampDiscount fare breakupLines discount)
    cashback
    (fst lineSums.cancellationFee)
    (snd lineSums.cancellationFee)
    (RidePaymentFinance.ledgerTaxRegime mbRiderTaxRates ((.description) <$> breakups) ctx)
    (RidePaymentFinance.gstRatesFromLines ((\fb -> (fb.description, fb.amount.amount)) <$> breakups))
    ctx
  where
    breakups = FB.withoutBoothLines (SL.edcCollectsParking mbFareSettlementType) (.description) allBreakups
    breakupLines = (\fb -> FB.BreakupLine fb.description fb.amount.amount) <$> breakups
    lineSums = FB.componentLines breakupLines

-- | Build offer stats input from a person. Resolves staticCustomerId from phone
--   and passes raw identifiers to the payment library for entity resolution.
buildOfferStatsInput ::
  ( MonadFlow m,
    EsqDBReplicaFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    EncFlow m r
  ) =>
  Person.Person ->
  m DPayment.OfferStatsInput
buildOfferStatsInput person = do
  personPhone <- mapM decrypt person.mobileNumber
  personEmail <- mapM decrypt person.email
  staticCustomerId <- case personPhone of
    Just phone -> SLUtils.getStaticCustomerId person phone
    Nothing -> pure person.id.getId
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  pure
    DPayment.OfferStatsInput
      { personId = person.id.getId,
        staticPersonId = if staticCustomerId /= person.id.getId then Just staticCustomerId else Nothing,
        deviceId = person.deviceId,
        email = personEmail,
        mobile = personPhone,
        timeDiffFromUtc = riderConfig.timeDiffFromUtc
      }

-- | Retrieve the ride payment order for a rideId (domainEntityId = rideId).
--   Returns only the ride PI order, NOT the tip PI order (which uses "tip:<rideId>").
getOrderIdForRide :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Ride.Ride -> m (Maybe (Id DOrder.PaymentOrder))
getOrderIdForRide rideId = do
  mbOrder <- QPaymentOrder.findByDomainEntityId rideId.getId
  pure $ (.id) <$> mbOrder

-- | Inverse of getOrderIdForRide: a refund_request's orderId is a payment_order id, NOT a ride id.
--   payment_order.id is an independently generated GUID; the rideId lives on the order's
--   domainEntityId — never cast the order GUID to a ride GUID.
getRideIdForOrder :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DOrder.PaymentOrder -> m (Maybe (Id Ride.Ride))
getRideIdForOrder orderId = do
  mbOrder <- QPaymentOrder.findById orderId
  pure $ Id <$> ((.domainEntityId) =<< mbOrder)

-- | Retrieve ALL payment orders for a ride (ride PI + tip PI).
--   Useful for capture, refund, and status operations that need to act on all orders.
getAllOrdersForRide :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Ride.Ride -> m [DOrder.PaymentOrder]
getAllOrdersForRide rideId = do
  mbRideOrder <- QPaymentOrder.findByDomainEntityId rideId.getId
  mbTipOrder <- QPaymentOrder.findByDomainEntityId ("tip:" <> rideId.getId)
  pure $ catMaybes [mbRideOrder, mbTipOrder]

type MakePaymentIntentConstraints m r c =
  ( MonadFlow m,
    EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    ServiceFlow m r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    FinanceBeamFlow.BeamFlow m r,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    Finance.HasActorInfo m r
  )

-- | The portion of the Stripe payment charge the platform collects via the application
--   fee: added when the CUSTOMER or DRIVER bears it, zero when the PLATFORM bears it.
-- | The payment charge levied on an amount outside the original fare, split the
--   way the invoice and ledger need it.
data LeviedPaymentCharge = LeviedPaymentCharge
  { -- | The charge and its VAT, for invoice lines and ledger legs.
    chargeNet :: HighPrecMoney,
    chargeVat :: HighPrecMoney,
    -- | What the rider is captured on top of the amount.
    riderGrossUp :: HighPrecMoney,
    -- | What the platform collects as the payment intent's application fee.
    applicationFee :: HighPrecMoney
  }

-- | Levy the ride's payment charge on an amount outside the original fare.
--
--   Mirrors the fare exactly rather than inventing a policy. Under
--   PAYMENT_CUSTOMER the rider pays the charge on top and the platform collects
--   it, so the driver still receives the full amount; under PAYMENT_DRIVER the
--   rider pays only the amount and the driver funds the fee out of it; under
--   PAYMENT_PLATFORM the platform absorbs it. So a tip or cancellation fee is
--   not silently cheaper to process than a fare of the same size.
levyPaymentChargeOn :: Maybe PaymentChargeDetails -> HighPrecMoney -> LeviedPaymentCharge
levyPaymentChargeOn mbPaymentCharge amount =
  case mbPaymentCharge of
    Just paymentCharge
      | amount > 0 ->
        let charged = PaymentCharge.chargeOn paymentCharge amount
            gross = Tax.taxedTotal charged
         in case paymentCharge.bearer of
              PAYMENT_CUSTOMER -> LeviedPaymentCharge charged.taxExclusive charged.tax gross gross
              PAYMENT_DRIVER -> LeviedPaymentCharge charged.taxExclusive charged.tax 0 gross
              _ -> none
    _ -> none
  where
    none = LeviedPaymentCharge 0 0 0 0

paymentChargeForAppFee :: Maybe HighPrecMoney -> Maybe Text -> HighPrecMoney
paymentChargeForAppFee mbCharge mbBearer =
  case mbBearer of
    Just bearer
      | bearer `elem` ["PAYMENT_CUSTOMER", "PAYMENT_DRIVER"] -> fromMaybe 0 mbCharge
    _ -> 0

makePaymentIntent ::
  MakePaymentIntentConstraints m r c =>
  Id Merchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DMPM.PaymentMode ->
  Id Person.Person ->
  Maybe (Id Ride.Ride) ->
  Maybe (Id DOrder.PaymentOrder) ->
  DOrder.PaymentServiceType ->
  DPayment.CreatePaymentIntentServiceReq ->
  Maybe RidePaymentLedgerInfo ->
  -- | Collect the whole amount to the platform account instead of routing it to the ride's connected
  --   account. Pass 'True' only where the collection must not depend on that account being able to
  --   receive funds (dues settlement, cancellation fees); the counterparty is paid at payout instead.
  Bool ->
  m (Maybe DPayment.CreatePaymentIntentServiceResp)
makePaymentIntent merchantId merchantOpCityId paymentMode personId mbRideId mbExistingOrderId paymentServiceType req mbLedgerInfo platformOnly = do
  logDebug $ "makePaymentIntent: rideId=" <> show ((.getId) <$> mbRideId) <> " existingOrderId=" <> show ((.getId) <$> mbExistingOrderId) <> " mbLedgerInfo=" <> show mbLedgerInfo
  let effectiveAmount = req.amount - req.discountAmount
  -- If offer fully covers the fare, skip payment service (treat as cash/free ride flow)
  if effectiveAmount <= 0
    then do
      logInfo $ "Post-offer amount <= 0, skipping payment intent creation for ride: " <> show ((.getId) <$> mbRideId)
      pure Nothing
    else do
      let commonMerchantId = cast @Merchant.Merchant @DPayment.Merchant merchantId
          commonMerchantOperatingCityId = cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOpCityId
          commonPersonId = cast @Person.Person @DPayment.Person personId
          createPaymentCall = TPayment.createPayment merchantId merchantOpCityId paymentMode Nothing
          cancelPaymentCall piId = do
            cancelResp <- TPayment.cancelPaymentIntent merchantId merchantOpCityId paymentMode piId
            pure
              PInterface.CreatePaymentResp
                { paymentServiceOrderId = cancelResp.paymentIntentId,
                  clientSecret = cancelResp.clientSecret,
                  status = Payment.castToTransactionStatus cancelResp.status,
                  sdkPayload = Nothing,
                  paymentLinks = Nothing,
                  -- Synthetic response for the cancel path: the caller only reads the status, and
                  -- cancelling never re-routes an intent, so there is no routing to report.
                  chargeRouting = Nothing
                }
          incrementAuthCall piId amount applicationFeeAmount =
            TPayment.updateAmountInPaymentIntent merchantId merchantOpCityId paymentMode piId amount applicationFeeAmount
      nwAddress <- asks (.nwAddress)
      -- Build the offer basket so a Juspay-configured createPaymentIntent carries the real SKU basket.
      -- On Stripe the basket has no wire representation and is dropped by createPayment.
      offerBasket <- TPayment.mkOfferBasket merchantId merchantOpCityId Nothing paymentServiceType effectiveAmount 1
      mbCardMetadata <- getCardMetadataForPaymentMethod personId paymentMode req.paymentMethod
      resolvedPaymentService <- TPayment.resolvePaymentServiceByMode (.createPaymentIntent) merchantOpCityId paymentMode
      logDebug $ "paymentMode|intent|mode=" <> show paymentMode <> " resolvedService=" <> show resolvedPaymentService <> " customer=" <> req.customer <> " driverAccountId=" <> req.driverAccountId
      let serviceReq =
            DPayment.CreatePaymentServiceReq
              { amount = effectiveAmount,
                currency = req.currency,
                customerId = req.customer,
                customerEmail = fromMaybe "" req.receiptEmail,
                customerPhone = "",
                customerFirstName = Nothing,
                customerLastName = Nothing,
                paymentMethodId = Just req.paymentMethod,
                cardBrand = mbCardMetadata >>= (.cardBrand),
                cardIsin = mbCardMetadata >>= (.cardIsin),
                cardLastFourDigits = mbCardMetadata >>= (.cardLastFourDigits),
                cardIssuer = mbCardMetadata >>= (.cardIssuer),
                cardType = mbCardMetadata >>= (.cardType),
                driverAccountId = Just req.driverAccountId,
                applicationFeeAmount = Just req.applicationFeeAmount,
                chargeRouting = if platformOnly then Just Payment.PlatformOnlyCharge else Nothing,
                receiptEmail = req.receiptEmail,
                splitSettlementDetails = Nothing,
                createMandate = Nothing,
                mandateMaxAmount = Nothing,
                mandateFrequency = Nothing,
                mandateStartDate = Nothing,
                mandateEndDate = Nothing,
                metadataGatewayReferenceId = Nothing,
                optionsGetUpiDeepLinks = Nothing,
                metadataExpiryInMins = Nothing,
                basket = offerBasket,
                paymentRules = Nothing,
                webhookUrl = Just nwAddress,
                udf1 = Nothing,
                udf2 = Nothing,
                offerId = req.offerId <&> (.getId),
                discountAmount = Just req.discountAmount,
                payoutAmount = Nothing,
                domainEntityId = (.getId) <$> mbRideId,
                serviceProvider = resolvedPaymentService
              }
      mbServiceResp <- DPayment.createPaymentService commonMerchantId (Just commonMerchantOperatingCityId) commonPersonId mbExistingOrderId Nothing paymentServiceType serviceReq createPaymentCall cancelPaymentCall (Just incrementAuthCall)
      serviceResp <- mbServiceResp & fromMaybeM (InternalError "Payment order expired, please try again")
      let resp =
            DPayment.CreatePaymentIntentServiceResp
              { paymentIntentId = serviceResp.paymentServiceOrderId,
                orderId = serviceResp.orderId
              }
      -- Create or update PENDING core ride ledger entries (RideFare, GST, PlatformFee) after successful payment creation.
      -- Cancellation entries are handled via cancellationCharge/cancellationTax fields; tip entries are managed separately.
      whenJust mbLedgerInfo $ \ledgerInfo ->
        void $
          RidePaymentFinance.upsertCoreRidePaymentLedger
            ledgerInfo.financeCtx
            ledgerInfo.taxRegime
            ledgerInfo.gstRates
            ledgerInfo.rideFare
            ledgerInfo.gstAmount
            ledgerInfo.tollFare
            ledgerInfo.tollVatAmount
            ledgerInfo.parkingCharge
            ledgerInfo.parkingChargeVat
            (ledgerInfo.airportEntryFee, ledgerInfo.airportEntryFeeTax)
            ledgerInfo.platformFee
            ledgerInfo.offerDiscountAmount
            ledgerInfo.cashbackPayoutAmount
            ledgerInfo.cancellationCharge
            ledgerInfo.cancellationTax
            (ledgerInfo.paymentCharge, ledgerInfo.paymentChargeVat)
      pure (Just resp)

cancelPaymentIntent ::
  ( MonadFlow m,
    EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    FinanceBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r
  ) =>
  Id Merchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DMPM.PaymentMode ->
  Id Ride.Ride ->
  m ()
cancelPaymentIntent merchantId merchantOpCityId paymentMode rideId = do
  let cancelPaymentIntentCall = TPayment.cancelPaymentIntent merchantId merchantOpCityId paymentMode
      commonMerchantOperatingCityId = cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOpCityId
  -- Cancel at Stripe — tolerate failures (PI may already be cancelled/captured/expired)
  handle (\(e :: SomeException) -> logError $ "Cancel payment intent failed for ride " <> rideId.getId <> ": " <> show e) $
    DPayment.cancelPaymentIntentService commonMerchantOperatingCityId (cast @Ride.Ride @DPayment.Ride rideId) cancelPaymentIntentCall
  -- Void unsettled ledger entries and ride invoice regardless of Stripe cancel result
  void $ RidePaymentFinance.voidRidePaymentEntriesAndInvoice rideId.getId

chargePaymentIntent ::
  ( MonadFlow m,
    EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    FinanceBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text]
  ) =>
  Id Merchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DMPM.PaymentMode ->
  DOrder.PaymentServiceType ->
  Payment.PaymentIntentId ->
  Id Ride.Ride ->
  Text -> -- settlement reason
  Id Person.Person ->
  DPayment.OfferStatsInput -> -- callback to build stats input (called only on success)
  m Bool
chargePaymentIntent merchantId merchantOpCityId paymentMode paymentServiceType paymentIntentId rideId settledReason personId offerStatsInput = do
  let capturePaymentIntentCall = TPayment.capturePaymentIntent merchantId merchantOpCityId paymentMode
      getPaymentIntentCall = TPayment.getPaymentIntent merchantId merchantOpCityId paymentMode
      commonMerchantOperatingCityId = cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOpCityId
      applyOfferCall = TPayment.offerApply merchantId merchantOpCityId Nothing paymentServiceType Nothing Nothing
  useDomainOffers <- TPayment.useDomainOffers merchantId merchantOpCityId Nothing paymentServiceType
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  charged <- DPayment.chargePaymentIntentService commonMerchantOperatingCityId paymentServiceType paymentIntentId capturePaymentIntentCall getPaymentIntentCall offerStatsInput useDomainOffers applyOfferCall ride.createdAt
  ledgerResult <- withTryCatch "chargePaymentIntent:ledger" $ do
    -- Find all unsettled ledger entries (PENDING or DUE) for this ride
    unsettledEntries <- RidePaymentFinance.findUnsettledRidePaymentEntries rideId.getId
    whenJust (NE.nonEmpty unsettledEntries) $ \unsettledEntriesNE -> do
      let entryIds = map (.id) unsettledEntries
      if charged
        then do
          -- Settle all unsettled entries on successful capture.
          -- chargePaymentIntent fires only on the online (Stripe) capture path → isOnline=True.
          let ctx =
                RidePaymentFinance.buildRiderFinanceCtx
                  merchantId.getId
                  merchantOpCityId.getId
                  (NE.head unsettledEntriesNE).currency
                  True
                  personId.getId
                  rideId.getId
                  Nothing
                  Nothing
                  Nothing
          result <- RidePaymentFinance.settleRidePaymentLedger ctx entryIds settledReason
          case result of
            Right () -> do
              logInfo $ "Settled " <> show (length entryIds) <> " ledger entries for ride: " <> rideId.getId <> " reason: " <> settledReason
              -- markRideInvoicePaid now closes both the Ride and (if any) RideCancellation invoice.
              paidInvoiceTypes <- RidePaymentFinance.markRideInvoicePaid rideId.getId
              SInvoiceEmailSchedule.schedulePaidInvoiceEmails merchantId merchantOpCityId rideId paidInvoiceTypes
            Left err -> logError $ "Failed to settle ledger entries for ride " <> rideId.getId <> ": " <> show err
        else do
          -- Mark entries as DUE on failed capture so getDueAmount picks them up
          RidePaymentFinance.markEntriesAsDue entryIds
          RidePaymentFinance.markRideInvoiceIssued rideId.getId
          logWarning $ "Marked " <> show (length entryIds) <> " ledger entries as DUE for ride: " <> rideId.getId <> " (capture failed)"
  case ledgerResult of
    Left (err :: SomeException) -> logError $ "AUDIT: Payment " <> (if charged then "captured" else "failed") <> " but ledger update failed for ride " <> rideId.getId <> ": " <> show err
    Right () -> pure ()
  pure charged

-- | Unified refund wrapper. Uses refundPaymentService under the hood.
makeRefundPayment ::
  ( EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    Finance.HasActorInfo m r
  ) =>
  Id Merchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DMPM.PaymentMode ->
  DPayment.RefundPaymentServiceReq ->
  m (Maybe Payment.RefundPaymentResp)
makeRefundPayment merchantId merchantOpCityId paymentMode refundReq = do
  let refundCall = TPayment.refundPayment merchantId merchantOpCityId paymentMode Nothing
  DPayment.refundPaymentService refundReq refundCall

makeRefundPaymentByServiceType ::
  ( EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    Finance.HasActorInfo m r
  ) =>
  Id Merchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DOrder.PaymentServiceType ->
  Maybe Version ->
  DPayment.RefundPaymentServiceReq ->
  m (Maybe Payment.RefundPaymentResp)
makeRefundPaymentByServiceType merchantId merchantOpCityId paymentServiceType clientSdkVersion refundReq = do
  let refundCall = TPayment.refundPaymentByServiceType merchantId merchantOpCityId Nothing paymentServiceType Nothing clientSdkVersion
  DPayment.refundPaymentService refundReq refundCall

-- | Refresh status for the given Refunds row. Nothing in mbRefundsId = no attempt yet → no refresh.
getRefundStatusForOrder ::
  ( EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    Finance.HasActorInfo m r
  ) =>
  Id Merchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DMPM.PaymentMode ->
  Id DOrder.PaymentOrder ->
  Maybe (Id DRefunds.Refunds) ->
  m (Maybe Payment.RefundPaymentResp)
getRefundStatusForOrder merchantId merchantOpCityId paymentMode orderId mbRefundsId = do
  let getRefundStatusCall = TPayment.getRefundStatus merchantId merchantOpCityId paymentMode
      commonMerchantOperatingCityId = cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOpCityId
  DPayment.getRefundStatusService orderId mbRefundsId commonMerchantOperatingCityId getRefundStatusCall

paymentErrorHandler ::
  ( EncFlow m r,
    Esq.EsqDBReplicaFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r
  ) =>
  Booking.Booking ->
  SomeException ->
  m ()
paymentErrorHandler booking exec = do
  let err = fromException @Payment.StripeError exec
  cancelBooking err
  where
    cancelBooking err = do
      let req =
            DCancel.CancelReq
              { reasonCode = SCR.CancellationReasonCode (maybe "UNKOWN_ERROR" toErrorCode err),
                reasonStage = SCR.OnAssign,
                additionalInfo = err >>= toMessage,
                reallocate = Nothing,
                blockOnCancellationRate = Nothing,
                abortPaytmEdc = Nothing
              }
      dCancelRes <- DCancel.cancel booking Nothing req SBCR.ByApplication
      void $ withShortRetry $ CallBPP.cancelV2 booking.merchantId dCancelRes.bppUrl =<< ACL.buildCancelReqV2 dCancelRes req.reallocate

validatePaymentInstrument :: (MonadThrow m, Log m) => Merchant.Merchant -> Maybe DMPM.PaymentInstrument -> Maybe Payment.PaymentMethodId -> m ()
validatePaymentInstrument merchant mbPaymentInstrument mbPaymentMethodId = do
  if merchant.onlinePayment
    then do
      let paymentInstrument = fromMaybe (DMPM.Card DMPM.DefaultCardType) mbPaymentInstrument
      case paymentInstrument of
        DMPM.Card _ -> when (isNothing mbPaymentMethodId) $ throwError PaymentMethodRequired
        DMPM.Cash -> pure ()
        _ -> throwError (InvalidRequest "Only Card and Cash payment instruments supported")
    else do
      let paymentInstrument = fromMaybe DMPM.Cash mbPaymentInstrument
      case paymentInstrument of
        DMPM.Cash -> pure ()
        DMPM.BoothOnline -> pure ()
        _ -> throwError (InvalidRequest "Only Cash and BoothOnline payment instruments supported")

isOnlinePayment :: Maybe Merchant.Merchant -> Booking.Booking -> Bool
isOnlinePayment mbMerchant booking = maybe False (.onlinePayment) mbMerchant && booking.paymentInstrument /= Just DMPM.Cash

-- in case if person.paymentMode was already changed, we use booking.paymentMode for old completed rides
getCustomerAndPaymentMethod :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Booking.Booking -> Person.Person -> m (Payment.CustomerId, Payment.PaymentMethodId)
getCustomerAndPaymentMethod booking person = do
  let paymentMode = fromMaybe DMPM.LIVE booking.paymentMode
  logDebug $ "getCustomerAndPaymentMethod: " <> show booking.id.getId <> " " <> show person.id.getId <> " " <> show paymentMode
  paymentCustomer <- QPaymentCustomer.findByPersonIdAndPaymentMode (Just person.id) (Just paymentMode) >>= fromMaybeM (PersonFieldNotPresent "paymentCustomer")
  logDebug $ "paymentCustomer: " <> show paymentCustomer
  paymentMethodId <- paymentCustomer.defaultPaymentMethodId & fromMaybeM (PersonFieldNotPresent "defaultPaymentMethodId")
  pure (paymentCustomer.customerId, paymentMethodId)

updateDefaultPersonPaymentMethodId ::
  (ServiceFlow m r, MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Person.Person ->
  Payment.PaymentMethodId ->
  m ()
updateDefaultPersonPaymentMethodId person paymentMethodId = do
  mbCard <- findCustomerCardById person paymentMethodId
  updateDefaultPersonPaymentMethodIdWithCard person paymentMethodId mbCard

getCardMetadataForPaymentMethod ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id Person.Person ->
  Maybe DMPM.PaymentMode ->
  Payment.PaymentMethodId ->
  m (Maybe DPaymentCustomer.PaymentCustomer)
getCardMetadataForPaymentMethod personId mbPaymentMode paymentMethodId = do
  let paymentMode = fromMaybe DMPM.LIVE mbPaymentMode
  mbPaymentCustomer <- QPaymentCustomer.findByPersonIdAndPaymentMode (Just personId) (Just paymentMode)
  pure $ mbPaymentCustomer >>= \pc -> if pc.defaultPaymentMethodId == Just paymentMethodId then Just pc else Nothing

findCustomerCardById ::
  (ServiceFlow m r, MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Person.Person ->
  Payment.PaymentMethodId ->
  m (Maybe PInterface.CustomerCard)
findCustomerCardById person paymentMethodId = do
  let paymentMode = fromMaybe DMPM.LIVE person.paymentMode
  QPaymentCustomer.findByPersonIdAndPaymentMode (Just person.id) (Just paymentMode) >>= \case
    Nothing -> pure Nothing
    Just paymentCustomer -> do
      cardList <- TPayment.getCardList person.merchantId person.merchantOperatingCityId person.paymentMode paymentCustomer.customerId
      pure $ find (\card -> card.cardId == paymentMethodId) cardList

updateDefaultPersonPaymentMethodIdWithCard ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Person.Person ->
  Payment.PaymentMethodId ->
  Maybe PInterface.CustomerCard ->
  m ()
updateDefaultPersonPaymentMethodIdWithCard person paymentMethodId mbCard = do
  let paymentMode = fromMaybe DMPM.LIVE person.paymentMode
  QPaymentCustomer.updateDefaultPaymentMethodId
    (Just paymentMethodId)
    (mbCard <&> (.brand))
    Nothing
    (mbCard <&> (.last4))
    Nothing
    (T.toUpper <$> (mbCard >>= (.funding)))
    (Just person.id)
    (Just paymentMode)

-------------------------------------------------------------------------------------------------------
------------------------------------- Pending Payment Validation --------------------------------------
-------------------------------------------------------------------------------------------------------

paymentJobExecLockKey :: Text -> Text
paymentJobExecLockKey rideId = "PaymentJobExec:RideId-" <> rideId

-- | Capture pending payment before allowing new ride.
-- Finds rides with uncaptured payment (Initiated or NotInitiated), attempts capture.
-- Success -> allow new ride. Failure -> block ride; user can retry via Get Dues / Clear Dues.
filterPendingDuesEntries :: [LE.LedgerEntry] -> [Text] -> [LE.LedgerEntry]
filterPendingDuesEntries entries excludedRefTypes =
  entries
    & filter (\e -> e.status == LE.DUE)
    & filter (\e -> e.referenceType `notElem` excludedRefTypes)

getDuesForPerson ::
  ( MonadFlow m,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    FinanceBeamFlow.BeamFlow m r
  ) =>
  Person.Person ->
  m APIRidePayment.GetDueAmountResp
getDuesForPerson person = do
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
  let excludedPurposes = fromMaybe [] (riderConfig >>= (.duesExcludedPaymentPurposes))
  mbLatestRideBooking <- QRide.findMostRecentRideForRider person.id
  case mbLatestRideBooking of
    Nothing -> pure noDues
    Just (ride, _) -> do
      pendingEntries <- RidePaymentFinance.findDueRidePaymentEntries ride.id.getId
      let filteredEntries = filterPendingDuesEntries pendingEntries excludedPurposes
      case NE.nonEmpty filteredEntries of
        Nothing -> pure noDues
        Just filteredEntriesNE -> do
          let totalAmount = RidePaymentFinance.dueAmountToClear filteredEntries
              currency = NE.head filteredEntriesNE & (.currency)
          logInfo $
            "AUDIT: Get Dues - person_id: " <> person.id.getId
              <> ", ride_id: "
              <> ride.id.getId
              <> ", due_invoices: "
              <> show (length filteredEntries)
              <> ", total_amount: "
              <> show totalAmount
          pure $
            APIRidePayment.GetDueAmountResp
              { rides = [APIRidePayment.DueAmountRide {rideId = ride.id, amount = totalAmount, items = [APIRidePayment.DueItem {reference = ref, amount = amt} | (ref, amt) <- RidePaymentFinance.dueItems filteredEntries]}],
                totalDueAmount = totalAmount,
                rideFareDue = RidePaymentFinance.sumByRefType RidePaymentFinance.ridePaymentRefRideFare filteredEntries,
                gstDue = sum [RidePaymentFinance.sumByRefType (RidePaymentFinance.ridePaymentRefGST taxRegime) filteredEntries | taxRegime <- RidePaymentFinance.taxRegimes],
                tollFareDue = RidePaymentFinance.sumByRefType RidePaymentFinance.ridePaymentRefTollFare filteredEntries,
                tollVatDue = sum [RidePaymentFinance.sumByRefType (RidePaymentFinance.ridePaymentRefTollVAT taxRegime) filteredEntries | taxRegime <- RidePaymentFinance.taxRegimes],
                platformFeeDue = RidePaymentFinance.sumByRefType RidePaymentFinance.ridePaymentRefPlatformFee filteredEntries,
                currency = Just currency
              }
  where
    noDues =
      APIRidePayment.GetDueAmountResp
        { rides = [],
          totalDueAmount = 0,
          rideFareDue = 0,
          gstDue = 0,
          tollFareDue = 0,
          tollVatDue = 0,
          platformFeeDue = 0,
          currency = Nothing
        }

getDefaultPaymentMethodForDues ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Person.Person ->
  m Payment.PaymentMethodId
getDefaultPaymentMethodForDues p = do
  let paymentMode = fromMaybe DMPM.LIVE p.paymentMode
  paymentCustomer <- QPaymentCustomer.findByPersonIdAndPaymentMode (Just p.id) (Just paymentMode) >>= fromMaybeM (InvalidRequest "No payment customer found.")
  paymentCustomer.defaultPaymentMethodId & fromMaybeM (InvalidRequest "No default payment method found. Please provide a payment method.")

clearDuesForPerson ::
  ( MakePaymentIntentConstraints m r c,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text],
    EsqDBReplicaFlow m r,
    CoreMetrics m,
    HasRequestId r,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl]
  ) =>
  Person.Person ->
  Payment.PaymentMethodId ->
  m APIRidePayment.ClearDuesResp
clearDuesForPerson person paymentMethodId = Redis.withWaitAndLockRedis ("ClearDues:PersonId-" <> person.id.getId) 10 5000 $ do
  duesResp <- getDuesForPerson person
  when (duesResp.totalDueAmount <= 0 || null duesResp.rides) $
    throwError $ InvalidRequest "No pending dues to clear"
  currency <- duesResp.currency & fromMaybeM (InvalidRequest "Currency required when dues present")
  rideId <- listToMaybe duesResp.rides <&> (.rideId) & fromMaybeM (InvalidRequest "No ride id found")
  Redis.withWaitAndLockRedis (paymentJobExecLockKey rideId.getId) 10 5000 $ do
    ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
    pendingEntries <- RidePaymentFinance.findDueRidePaymentEntries rideId.getId
    booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
    (customerPaymentId, _) <- getCustomerAndPaymentMethod booking person
    driverAccountId <- ride.driverAccountId & fromMaybeM (RideFieldNotPresent "driverAccountId")
    email <- mapM decrypt person.email
    let debtPaymentCharge = paymentChargeForAppFee ride.paymentCharge ride.paymentChargeBearer
        debtApplicationFeeAmount = fromMaybe 0 ride.commission + debtPaymentCharge
    let createPaymentIntentServiceReq =
          DPayment.CreatePaymentIntentServiceReq
            { amount = duesResp.totalDueAmount,
              applicationFeeAmount = debtApplicationFeeAmount,
              discountAmount = 0,
              offerId = Nothing,
              currency = currency,
              customer = customerPaymentId,
              paymentMethod = paymentMethodId,
              receiptEmail = email,
              driverAccountId
            }
    -- Creating the intent can fail at the gateway (card, network, or a restricted counterparty
    -- account). That must surface as a FAILED response the app can render, not an unhandled
    -- exception: an uncaught throw here 500s the endpoint and leaves the rider with DUE entries and
    -- no way to act on them, which is exactly how riders end up permanently blocked.
    eitherIntent <-
      withTryCatch "clearDuesForPerson:makePaymentIntent" $
        makePaymentIntent
          person.merchantId
          booking.merchantOperatingCityId
          booking.paymentMode
          person.id
          (Just rideId)
          Nothing
          DOrder.RideHailing
          createPaymentIntentServiceReq
          Nothing
          True -- platform-only: never route dues through the ride's connected account
    let gatewayFailure msg =
          APIRidePayment.ClearDuesResp
            { orderId = Nothing,
              status = APIRidePayment.FAILED,
              amountCleared = 0,
              currency = currency,
              ridesCleared = [],
              errorMessage = Just msg
            }
    case eitherIntent of
      Left (err :: SomeException) -> do
        logError $
          "AUDIT: Debt settlement INTENT CREATE FAILED - ride_id: " <> rideId.getId
            <> ", error: "
            <> show err
            <> " (dues remain DUE)"
        pure $ gatewayFailure (mapPaymentErrorToUserMessage (show err))
      Right Nothing -> do
        logError $ "AUDIT: Debt settlement INTENT MISSING - ride_id: " <> rideId.getId
        pure $ gatewayFailure "Payment order expired, please try again."
      Right (Just paymentIntentResp) -> do
        logInfo $
          "AUDIT: Debt settlement for ride " <> rideId.getId
            <> ", amount: "
            <> show duesResp.totalDueAmount
            <> ", pending_entries: "
            <> show (length pendingEntries)
        captureResult <-
          withTryCatch "clearDuesForPerson:chargePaymentIntent" $ do
            offerStatsInput <- buildOfferStatsInput person
            chargePaymentIntent
              person.merchantId
              booking.merchantOperatingCityId
              booking.paymentMode
              DOrder.RideHailing
              paymentIntentResp.paymentIntentId
              rideId
              RidePaymentFinance.settledReasonDebtSettlement
              booking.riderId
              offerStatsInput
        case captureResult of
          Right True -> do
            QRide.markPaymentStatus Ride.Completed rideId
            whenJust ride.cancellationChargesOnCancel $ \_ -> do
              mbMerchant <- CQM.findById person.merchantId
              mbMobileNumber <- mapM decrypt person.mobileNumber
              case (mbMerchant, mbMobileNumber) of
                (Just merchant, Just mobileNumber) ->
                  void $
                    withTryCatch "clearDuesForPerson:syncCancellationLedger" $
                      CallBPPInternal.customerCancellationDuesSync
                        merchant.driverOfferApiKey
                        merchant.driverOfferBaseUrl
                        merchant.driverOfferMerchantId
                        mobileNumber
                        (fromMaybe "+91" person.mobileCountryCode)
                        person.currentCity
                        CallBPPInternal.SettleCancellationLedger
                        ride.bppRideId.getId
                _ -> logError $ "clearDuesForPerson: skipping cancellation ledger sync, missing merchant or mobile number for rideId: " <> rideId.getId
            when (isNothing ride.cancellationChargesOnCancel) $ notifyBppPaymentStatus True rideId
            logInfo $
              "AUDIT: Debt settlement CAPTURED - order_id: " <> paymentIntentResp.orderId.getId
                <> ", amount: "
                <> show duesResp.totalDueAmount
                <> ", settled_entries: "
                <> show (length pendingEntries)
            pure $
              APIRidePayment.ClearDuesResp
                { orderId = Just paymentIntentResp.orderId,
                  status = APIRidePayment.SUCCESS,
                  amountCleared = duesResp.totalDueAmount,
                  currency = currency,
                  ridesCleared = [rideId],
                  errorMessage = Nothing
                }
          Right False -> do
            logError $ "AUDIT: Debt settlement FAILED - order_id: " <> paymentIntentResp.orderId.getId <> ", ride_id: " <> rideId.getId
            pure $
              APIRidePayment.ClearDuesResp
                { orderId = Just paymentIntentResp.orderId,
                  status = APIRidePayment.FAILED,
                  amountCleared = 0,
                  currency = currency,
                  ridesCleared = [],
                  errorMessage = Just "Payment failed. Please try again."
                }
          Left (err :: SomeException) -> do
            let userFriendlyMessage = mapPaymentErrorToUserMessage (show err)
            logError $
              "AUDIT: Debt settlement EXCEPTION - order_id: " <> paymentIntentResp.orderId.getId
                <> ", ride_id: "
                <> rideId.getId
                <> ", error: "
                <> show err
                <> " (parent invoices remain unsettled)"
            pure $
              APIRidePayment.ClearDuesResp
                { orderId = Just paymentIntentResp.orderId,
                  status = APIRidePayment.FAILED,
                  amountCleared = 0,
                  currency = currency,
                  ridesCleared = [],
                  errorMessage = Just userFriendlyMessage
                }
  where
    mapPaymentErrorToUserMessage :: Text -> Text
    mapPaymentErrorToUserMessage errMsg
      | "insufficient" `T.isInfixOf` T.toLower errMsg = "Payment failed due to insufficient funds. Please check your payment method."
      | "declined" `T.isInfixOf` T.toLower errMsg = "Payment was declined by your bank. Please try a different payment method."
      | "expired" `T.isInfixOf` T.toLower errMsg = "Payment method has expired. Please update your payment method."
      | "invalid" `T.isInfixOf` T.toLower errMsg = "Invalid payment method. Please check your payment details."
      | "timeout" `T.isInfixOf` T.toLower errMsg = "Payment request timed out. Please try again."
      | "network" `T.isInfixOf` T.toLower errMsg = "Network error occurred. Please check your connection and try again."
      | otherwise = "Payment failed. Please try again or contact support if the issue persists."

capturePendingPaymentIfExists ::
  ( SchedulerFlow r,
    HasField "blackListedJobs" r [Text],
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    EncFlow m r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    FinanceBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl]
  ) =>
  Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  m ()
capturePendingPaymentIfExists person merchantOperatingCityId = do
  -- Find most recent ride for this rider
  mbLatestRideBooking <- QRide.findMostRecentRideForRider person.id
  case mbLatestRideBooking of
    Nothing -> pure () -- No rides, allow new ride
    Just (ride, booking) ->
      Redis.withWaitAndLockRedisWithTimeout (paymentJobExecLockKey ride.id.getId) 10 20 50000 $ do
        -- 1. If there are already DUE entries (previous capture failed), block immediately
        existingDues <- RidePaymentFinance.findDueRidePaymentEntries ride.id.getId
        unless (null existingDues) $ do
          let dueAmount = sum $ map (.amount) existingDues
          logError $ "Blocking new ride: rider has " <> show (length existingDues) <> " DUE entries totaling " <> show dueAmount <> " for ride " <> ride.id.getId
          throwError $ InvalidRequest "You have pending dues from a previous ride. Please clear your dues before booking a new ride."

        -- 2. If there are PENDING entries, attempt capture now
        pendingEntries <- RidePaymentFinance.findPendingRidePaymentEntries ride.id.getId
        unless (null pendingEntries) $ do
          let totalPending = sum $ map (.amount) pendingEntries
          logInfo $ "Found " <> show (length pendingEntries) <> " PENDING ledger entries totaling " <> show totalPending <> " for ride " <> ride.id.getId <> ", attempting capture"

          mbOrderId <- getOrderIdForRide ride.id
          whenJust mbOrderId $ \orderId -> do
            mbOrder <- QPaymentOrder.findById orderId
            whenJust mbOrder $ \order -> do
              let paymentIntentId = order.paymentServiceOrderId
              -- chargePaymentIntent will mark entries as DUE on failure, SETTLED on success
              offerStatsInput <- buildOfferStatsInput person
              paymentCharged <- chargePaymentIntent booking.merchantId merchantOperatingCityId booking.paymentMode DOrder.RideHailing paymentIntentId ride.id RidePaymentFinance.settledReasonRidePayment booking.riderId offerStatsInput
              if paymentCharged
                then do
                  logInfo $ "Successfully captured payment for ride " <> ride.id.getId
                  QRide.markPaymentStatus Ride.Completed ride.id
                  notifyBppPaymentStatus True ride.id
                else do
                  logError $ "Failed to capture payment for ride " <> ride.id.getId
                  QRide.markPaymentStatus Ride.Failed ride.id
                  notifyBppPaymentStatus False ride.id
                  -- chargePaymentIntent already marked entries as DUE, now block
                  throwError $ InvalidRequest "You have pending dues from a previous ride. Please clear your dues before booking a new ride."

zeroEffectivePaymentDueToOffer ::
  (MonadFlow m, EncFlow m r, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, FinanceBeamFlow.BeamFlow m r, HasKafkaProducer r, Finance.HasActorInfo m r, SchedulerFlow r, HasField "blackListedJobs" r [Text]) =>
  Id Merchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Id Ride.Ride ->
  Person.Person ->
  Maybe Text ->
  Currency ->
  HighPrecMoney -> -- discountApplicableFareAmountTaxIncl: discount-applicable ride fare inclusive of its VAT (same basis offer was applied against)
  HighPrecMoney -> -- discountAmount (from ride/booking; matches what's persisted)
  RidePaymentLedgerInfo ->
  Booking.Booking ->
  m ()
zeroEffectivePaymentDueToOffer merchantId merchantOperatingCityId rideId person mbOfferId currency discountApplicableFareAmountTaxIncl discountAmount li booking = do
  -- Offer fully covers fare, no payment needed — create SETTLED ledger entries
  logInfo $ "Post-offer amount <= 0, skipping charge for ride: " <> rideId.getId
  logDebug $ "zeroEffectivePaymentDueToOffer: rideId=" <> rideId.getId <> " mbOfferId=" <> show mbOfferId <> " ledgerInfo=" <> show li
  whenJust mbOfferId $ \offerId -> do
    result <-
      RidePaymentFinance.createFullyDiscountedRidePaymentLedger
        li.financeCtx
        li.taxRegime
        li.gstRates
        li.rideFare
        li.gstAmount
        li.tollFare
        li.tollVatAmount
        li.parkingCharge
        li.parkingChargeVat
        (li.airportEntryFee, li.airportEntryFeeTax)
        li.platformFee
        li.offerDiscountAmount
        (li.paymentCharge, li.paymentChargeVat)
        (li.cancellationCharge, li.cancellationTax)
    case result of
      Right _ ->
        logInfo $ "Created SETTLED ledger for fully discounted ride: " <> rideId.getId
      Left err -> logError $ "Failed to create fully discounted ledger: " <> show err
    riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
    let enableRideHailingOffers = maybe False (.enableRideHailingOffers) riderConfig
    when enableRideHailingOffers $ do
      mbRideOfferEntity <- QOfferEntity.findByEntityIdAndEntityType rideId.getId DOfferEntity.RIDE
      whenJust mbRideOfferEntity $ \rideOfferEntity -> do
        useDomainOffers <- TPayment.useDomainOffers merchantId merchantOperatingCityId Nothing DOrder.RideHailing
        let applyOfferCall = TPayment.offerApply merchantId merchantOperatingCityId Nothing DOrder.RideHailing Nothing person.clientSdkVersion
        offerStatsInput <- buildOfferStatsInput person
        void $
          withTryCatch "applyOfferWithoutPayment:zeroEffective" $ do
            let mbProduct = Just (show booking.vehicleServiceTierType, discountApplicableFareAmountTaxIncl)
            DPayment.applyOfferWithoutPaymentService rideId.getId offerId rideOfferEntity.offerCode offerStatsInput (Just discountAmount) Nothing discountApplicableFareAmountTaxIncl currency merchantId.getId merchantOperatingCityId.getId useDomainOffers applyOfferCall booking.createdAt mbProduct
  QRide.markPaymentStatus Ride.Completed rideId

notifyBppPaymentStatus ::
  ( EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasShortDurationRetryCfg r c
  ) =>
  Bool ->
  Id Ride.Ride ->
  m ()
notifyBppPaymentStatus isPaid rideId = void . withTryCatch "notifyBppPaymentStatus" $ do
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  bppBookingId <- booking.bppBookingId & fromMaybeM (InvalidRequest "BPP booking ID not found")
  merchant <- CQM.findById booking.merchantId >>= fromMaybeM (MerchantDoesNotExist booking.merchantId.getId)
  messageId <- generateGUID
  updateReq <-
    UpdateACL.buildUpdateReq
      UpdateACL.UpdateBuildReq
        { bppBookingId = bppBookingId,
          bppId = booking.providerId,
          bppUrl = booking.providerUrl,
          transactionId = booking.transactionId,
          merchant = merchant,
          messageId = messageId,
          city = merchant.defaultCity,
          details =
            UpdateACL.UPaymentCompletedBuildReqDetails
              UpdateACL.PaymentCompletedBuildReqDetails
                { bppRideId = ride.bppRideId,
                  paymentMethodInfo = DMPM.PaymentMethodInfo {paymentType = DMPM.ON_FULFILLMENT, paymentInstrument = DMPM.Card DMPM.DefaultCardType, collectedBy = DMPM.BAP},
                  paymentStatus = if isPaid then Enums.PAID else Enums.NOT_PAID
                }
        }
  void . withShortRetry $ CallBPP.updateV2 booking.merchantId booking.providerUrl updateReq
