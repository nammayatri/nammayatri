{-
  SharedLogic.RiderPayment.TopUp

  Money coming INTO the rider wallet from a payment gateway. Both shapes are kernel INBOUND
  transfers against the wallet account; the kernel gates them (class config transferInEnabled),
  keys a row on the gateway order and credits the wallet exactly once when the money lands.

    PayNowOrder  the rider pays an order now: 'mintPayNowOrder' creates or re-serves the order and
                 hands back the SDK payload; the webhook credits it when CHARGED. The order's rail
                 follows the rider's instrument: a Juspay sheet the app shows, or, for a BoothOnline
                 rider, a Paytm EDC terminal the booth attendant's machine pops ('isPushedRail').
    CardIntent   a saved card is authorized now and captured later: 'authorizeCardIntent' sizes the
                 intent (and its row) to the shortfall, 'captureCardIntent' takes the money, and the
                 Charge that owns it credits the wallet right after.

  'creditCharged' is the single place a CHARGED order becomes wallet balance: through the row's
  credit recipe when the kernel minted one, directly (idempotent) for an order from before the rail.

  Reference vocabulary. New writes use one name for every purpose; the deposit-era names are read
  too so rows and legs written before this module keep resolving:
    ledger credit legs   RIDER_WALLET_TOPUP      (legacy BOOKING_DEPOSIT_TOPUP)
    transfer rows        RiderWalletTopup        (legacy BookingDepositTopup)
-}
module SharedLogic.RiderPayment.TopUp
  ( -- * Reference vocabulary
    topUpLedgerRefType,
    topUpLedgerRefTypes,
    topUpTransferRefType,
    topUpTransferRefTypes,
    serviceTypeFor,
    isPushedRail,

    -- * Pay-now orders
    PayNowRequest (..),
    PayNowOutcome (..),
    mintPayNowOrder,
    attemptVerdict,
    isDeadOrder,
    isFailedAttempt,
    payWindowMinutes,
    abortBoothOrder,

    -- * Card intents
    CardIntentConstraints,
    CardIntentReq (..),
    authorizeCardIntent,
    startCardTopUp,
    captureCardIntent,
    captureIntoWallet,
    cancelCardIntent,

    -- * Landing the money
    creditCharged,
    findTopUpTransfer,
    markTopUpFailed,
    inboundRail,
  )
where

import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.EDCMachineMapping as Fields
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PaymentCustomer as Fields
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import Environment (Flow)
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Payment.Interface as Payment
import qualified Kernel.External.Payment.Interface.Types as PInterface
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Account as Fields
import qualified Lib.Finance.Domain.Types.Transfer as DT
import Lib.Finance.FinanceM (runFinance)
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Finance.Storage.Queries.Transfer as QTransfer
import qualified Lib.Finance.Storage.Queries.TransferExtra as QTransferExtra
import qualified Lib.Finance.Transfer.Inbound as Inbound
import Lib.Finance.Transfer.Rail
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.PaymentTransaction as Fields
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as QTxn
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import qualified SharedLogic.Utils as SLUtils
import Storage.Beam.Payment ()
import qualified Storage.Queries.EDCMachineMappingExtra as QEDCMachineMapping
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Payment as TPayment

-- ---------------------------------------------------------------------------
-- Reference vocabulary
-- ---------------------------------------------------------------------------

topUpLedgerRefType :: Text
topUpLedgerRefType = "RIDER_WALLET_TOPUP"

-- | Every name a top-up credit leg was ever written under, newest first.
topUpLedgerRefTypes :: [Text]
topUpLedgerRefTypes = [topUpLedgerRefType, "BOOKING_DEPOSIT_TOPUP"]

topUpTransferRefType :: Text
topUpTransferRefType = "RiderWalletTopup"

topUpTransferRefTypes :: [Text]
topUpTransferRefTypes = [topUpTransferRefType, "BookingDepositTopup"]

-- | The gateway configuration a top-up for this purpose is created under. Deposits keep their own
--   (DepositPaymentService) so a city may route them to a dedicated merchant account; a booth rider's
--   orders go to the Paytm EDC configuration (RideBooking); everything else is a ride payment.
serviceTypeFor :: RC.ChargePurpose -> Maybe DMPM.PaymentInstrument -> DOrder.PaymentServiceType
serviceTypeFor purpose paymentInstrument = case purpose of
  RC.BookingDeposit -> DOrder.BookingDeposit
  _ | isPushedRail paymentInstrument -> DOrder.RideBooking
  _ -> DOrder.RideHailing

-- | The order is pushed to a terminal server-side (a booth attendant's EDC machine) rather than
--   pulled by the rider's app: it is minted as soon as the Charge needs it, not when the app asks.
isPushedRail :: Maybe DMPM.PaymentInstrument -> Bool
isPushedRail = (== Just DMPM.BoothOnline)

-- ---------------------------------------------------------------------------
-- Pay-now orders
-- ---------------------------------------------------------------------------

data PayNowRequest = PayNowRequest
  { rider :: DP.Person,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    currency :: Currency,
    purpose :: RC.ChargePurpose,
    -- | picks the rail (see 'serviceTypeFor')
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    -- | booth rail: the agent whose EDC terminal pops the order
    dashboardAgentId :: Maybe Text,
    -- | the booking or ride the order funds; stamped on the order as its domain entity
    chargeRef :: Text,
    -- | the shortfall, never the whole Charge: balance released by earlier rides is reused
    amount :: HighPrecMoney,
    isMockPayment :: Bool,
    -- | after this instant no new order is minted (the booking is about to be cancelled)
    payWindowDeadline :: Maybe UTCTime,
    orderExpiryMinutes :: Int
  }

data PayNowOutcome
  = -- | an order the rider can pay now
    PayNowReady Payment.CreateOrderResp
  | -- | a payment on an earlier order is CHARGED or mid-flight; nothing new to pay
    PayNowInFlight
  | -- | the gateway or the kernel could not issue an order; poll again
    PayNowUnavailable
  | -- | the Charge's pay window has closed
    PayNowWindowClosed

-- | Create (or re-serve) the pay-now order for a Charge's shortfall. One live order per Charge: a
--   dead order is replaced, a payable one is served again, a charged or mid-payment one is left
--   alone. The kernel owns the intent: it gates the top-up, keys a transfer row on the order and
--   supersedes the orders this one replaces; this module only says how the gateway order is made.
mintPayNowOrder :: PayNowRequest -> Flow PayNowOutcome
mintPayNowOrder req = do
  let mintLockKey = "RiderWallet:TopUpMint:" <> req.chargeRef
  eRes <-
    Redis.whenWithLockRedisAndReturnValue mintLockKey 120 $
      withTryCatch "riderWallet:mintPayNowOrder" mintViaKernel
  case eRes of
    Left () -> do
      logInfo $ "rider wallet top-up: mint already in flight for " <> req.chargeRef <> "; not issuing a second gateway call"
      pure PayNowUnavailable
    Right (Left err) -> do
      logError $ "rider wallet top-up: mint failed for " <> req.chargeRef <> ": " <> show err
      pure PayNowUnavailable
    Right (Right res) -> pure res
  where
    ctx = Wallet.mkWalletCtx req.rider.id req.merchantId req.merchantOperatingCityId req.currency ""
    serviceType = serviceTypeFor req.purpose req.paymentInstrument
    boothRail = isPushedRail req.paymentInstrument

    mintViaKernel =
      Wallet.ensureWalletAccount ctx >>= \case
        Nothing -> PayNowUnavailable <$ logError ("rider wallet top-up: account unavailable for " <> req.chargeRef)
        Just acc -> do
          outcomeRef <- liftIO (newIORef Nothing)
          let collect _ = do
                res <- mint
                liftIO (writeIORef outcomeRef (Just res))
                case res of
                  PayNowReady orderResp -> do
                    latest <- latestAttempt
                    attempt <- fromMaybeM (InternalError "rider wallet top-up: order missing after mint") latest
                    pure RailCollectResult {railOrderId = attempt.id.getId, payload = toJSON orderResp, replacesOrderIds = []}
                  _ -> throwError (InternalError "rider wallet top-up: no order issued")
          issued <-
            withTryCatch "riderWallet:initiateTransferIn" $
              Inbound.initiateTransferIn
                (inboundRail collect)
                Inbound.InboundSpec
                  { amount = req.amount,
                    referenceType = topUpTransferRefType,
                    accountId = acc.id,
                    metadata = DT.emptyTransferMetadata,
                    merchantOperatingCityId = req.merchantOperatingCityId.getId
                  }
          liftIO (readIORef outcomeRef) >>= \case
            Just outcome -> pure outcome
            Nothing -> do
              logError $ "rider wallet top-up: intent not issued for " <> req.chargeRef <> ": " <> either show (either show (const "no order")) issued
              pure PayNowUnavailable

    -- every order ever minted for this Charge, newest first
    attempts = filter (\o -> o.paymentServiceType == Just serviceType) <$> QOrder.findAllByDomainEntityId req.chargeRef
    latestAttempt = listToMaybe <$> attempts

    mint =
      latestAttempt >>= \case
        Just order
          | order.status `elem` [Payment.CANCELLED, Payment.AUTO_REFUNDED] -> do
            -- final at the gateway (a webhook wrote it): never re-serve its sheet
            markTopUpFailed order.id Nothing
            freshMint
          | order.status == Payment.CHARGED -> pure PayNowInFlight
          | otherwise -> reuseOrMint order
        Nothing -> freshMint

    -- Re-serving keeps the order even when its amount no longer equals the shortfall: replacing a
    -- live order leaves two payable orders. A surplus is credited and the Charge's refund-to-source
    -- gives it back.
    reuseOrMint order = do
      mbResp <- callCreateOrder order.id.getId Nothing
      case mbResp of
        Just orderResp -> pure (PayNowReady orderResp)
        Nothing
          | isDeadOrder order.status -> do
            -- Dead here can mean only that our client token lapsed; a payment begun before that can
            -- still complete, so the gateway status is refreshed before the order is written off.
            ordNow <- QOrder.findById order.id
            if maybe False (\o -> o.status `elem` [Payment.CHARGED, Payment.PENDING_VBV, Payment.AUTHORIZING, Payment.STARTED]) ordNow
              then do
                logInfo $ "rider wallet top-up: order " <> order.id.getId <> " is charged or mid-payment; not replacing it"
                pure PayNowInFlight
              else do
                markTopUpFailed order.id Nothing
                logInfo $ "rider wallet top-up: order " <> order.id.getId <> " can no longer be paid; minting a fresh one for " <> req.chargeRef
                freshMint
          | otherwise -> do
            logError $ "rider wallet top-up: order " <> order.id.getId <> " gave no SDK payload but is not dead (" <> show order.status <> "); not minting a second order"
            pure PayNowUnavailable

    freshMint = do
      now <- getCurrentTime
      case payWindowMinutes req.orderExpiryMinutes req.payWindowDeadline now of
        Nothing -> do
          logInfo $ "rider wallet top-up: pay window closed for " <> req.chargeRef <> "; not minting an order"
          pure PayNowWindowClosed
        Just expiryMins -> do
          orderIdText <- generateGUID
          mbResp <- callCreateOrder orderIdText (Just expiryMins)
          case mbResp of
            Nothing -> do
              logError $ "rider wallet top-up: order unavailable for " <> req.chargeRef <> " (expired or no SDK payload)"
              pure PayNowUnavailable
            Just orderResp -> do
              void $ QOrder.updatePaymentFulfillmentStatus (Id orderIdText) (Just DPayment.FulfillmentPending) (Just req.chargeRef) Nothing
              -- the terminal the order was pushed to, for the abort and the audit trail
              when boothRail $ boothTerminal >>= \tid -> void (QOrder.updatePaytmTid (Id orderIdText) (Just tid))
              pure (PayNowReady orderResp)

    -- the EDC machine assigned to the booth agent who made the booking
    boothTerminal = do
      agentId <- req.dashboardAgentId & fromMaybeM (InvalidRequest "A booth-paid booking needs the booth agent who made it; none recorded")
      mapping <-
        QEDCMachineMapping.findActiveByPersonIdAndMerchant (Id agentId) req.merchantId req.merchantOperatingCityId
          >>= fromMaybeM (InvalidRequest "Dashboard user does not have an assigned EDC machine. Booking cannot be done.")
      pure mapping.terminalId

    callCreateOrder orderIdText expiryMins = do
      let person = req.rider
      customerEmail <- fromMaybe "noreply@nammayatri.in" <$> mapM decrypt person.email
      customerPhone <- person.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
      staticCustomerId <- SLUtils.getStaticCustomerId person customerPhone
      orderShortId <- generateShortId
      nwAddress <- asks (.nwAddress)
      udf1 <- SLUtils.getPersonUdf1 person
      -- the booth rail settles through the gateway's split and offer basket, as its orders always did
      mbTerminalId <- if boothRail then Just <$> boothTerminal else pure Nothing
      splitSettlementDetails <-
        if boothRail
          then do
            isSplitEnabled <- TPayment.getIsSplitEnabled req.merchantId req.merchantOperatingCityId Nothing serviceType
            isPercentageSplitEnabled <- TPayment.getIsPercentageSplit req.merchantId req.merchantOperatingCityId Nothing serviceType
            TPayment.mkSplitSettlementDetails isSplitEnabled req.amount [] isPercentageSplitEnabled False
          else pure Nothing
      basket <- if boothRail then TPayment.mkOfferBasket req.merchantId req.merchantOperatingCityId Nothing serviceType req.amount 1 else pure []
      let createOrderReq =
            Payment.CreateOrderReq
              { orderId = orderIdText,
                orderShortId = orderShortId.getShortId,
                amount = req.amount,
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
                metadataExpiryInMins = expiryMins,
                metadataGatewayReferenceId = mbTerminalId,
                webhookUrl = Just nwAddress,
                splitSettlementDetails,
                basket,
                paymentRules = Nothing,
                autoRefundPostSuccess = Nothing,
                paymentFilter = Nothing,
                udf1 = udf1,
                udf2 = Nothing,
                udf3 = Nothing
              }
          commonMerchantId = cast @DM.Merchant @DPayment.Merchant req.merchantId
          commonPersonId = cast @DP.Person @DPayment.Person person.id
          createOrderCall = TPayment.createOrder req.merchantId req.merchantOperatingCityId Nothing serviceType (Just person.id.getId) person.clientSdkVersion (Just req.isMockPayment)
          orderValidity = Just . Seconds $ (req.orderExpiryMinutes + 30) * 60
      isMetroTestTransaction <- asks (.isMetroTestTransaction)
      DPayment.createOrderService commonMerchantId (Just $ cast req.merchantOperatingCityId) commonPersonId orderValidity Nothing serviceType isMetroTestTransaction createOrderReq createOrderCall req.isMockPayment Nothing False

-- | Abort the booth terminal's pending order for a booking, if one is still waiting on the machine
--   (the booking ended: SharedLogic.RiderPayment.Charge.unwind). Fire-and-forget: failures are logged.
abortBoothOrder :: (ServiceFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DRB.Booking -> m ()
abortBoothOrder bookingId = do
  mbOrder <- QOrder.findByDomainEntityIdAndServiceType bookingId.getId DOrder.RideBooking
  case mbOrder of
    Nothing -> logInfo $ "booth order abort: no booth order for booking " <> bookingId.getId
    Just order
      | order.paymentFulfillmentStatus /= Just DPayment.FulfillmentPending -> logInfo $ "booth order abort: order " <> order.id.getId <> " is not pending; nothing to abort"
      | isNothing order.paytmTid -> logInfo $ "booth order abort: order " <> order.id.getId <> " carries no terminal; nothing to abort"
      | otherwise -> case order.merchantOperatingCityId of
        Nothing -> logError $ "booth order abort: order " <> order.id.getId <> " has no city; cannot abort"
        Just mocId -> do
          let abortReq =
                Payment.OrderStatusReq
                  { orderShortId = order.shortId.getShortId,
                    orderId = order.id.getId,
                    transactionDateTime = Just order.createdAt,
                    terminalId = order.paytmTid
                  }
          res <- withTryCatch "boothOrder:abort" $ TPayment.abortOrder (cast order.merchantId) (cast mocId) Nothing DOrder.RideBooking Nothing Nothing Nothing abortReq
          case res of
            Left err -> logError $ "booth order abort failed for order " <> order.id.getId <> ": " <> show err
            Right _ -> logInfo $ "booth order aborted: " <> order.id.getId

-- | Gateway payable window for an order minted now, in whole minutes (at least one), closing a minute
--   before the Charge's deadline so no payment lands on a booking already being cancelled. Nothing
--   once the window has closed. Without a deadline the policy's expiry applies as it is.
payWindowMinutes :: Int -> Maybe UTCTime -> UTCTime -> Maybe Int
payWindowMinutes orderExpiryMinutes mbDeadline now = case mbDeadline of
  Nothing -> Just orderExpiryMinutes
  Just deadline ->
    let secondsLeft = floor (diffUTCTime (addUTCTime (-60) deadline) now) :: Int
     in if secondsLeft <= 0 then Nothing else Just (max 1 (min orderExpiryMinutes (secondsLeft `div` 60)))

-- | (in flight, failed) for the latest order of a Charge. In flight: CHARGED at the gateway but not
--   yet credited here. Failed: its last transaction failed but the order stays payable, so this is a
--   retryable failure, not an unpaid verdict.
attemptVerdict :: Maybe DOrder.PaymentOrder -> (Bool, Bool)
attemptVerdict = \case
  Just order ->
    let inFlight = order.status == Payment.CHARGED
     in (inFlight, not inFlight && isFailedAttempt order.status)
  Nothing -> (False, False)

isDeadOrder :: Payment.TransactionStatus -> Bool
isDeadOrder = (`elem` [Payment.CANCELLED, Payment.CLIENT_AUTH_TOKEN_EXPIRED, Payment.AUTO_REFUNDED])

isFailedAttempt :: Payment.TransactionStatus -> Bool
isFailedAttempt = (`elem` [Payment.AUTHENTICATION_FAILED, Payment.AUTHORIZATION_FAILED, Payment.JUSPAY_DECLINED])

-- | Collection rail of a pay-now top-up: the kernel runs the intent (gate, the order's row, its
--   status); the domain supplies only how the gateway order is created or re-served.
inboundRail :: (Applicative m) => (RailCollectRequest -> m RailCollectResult) -> TransferRail m
inboundRail collect =
  TransferRail
    { railKey = DT.JUSPAY_PG,
      submit = \_ -> pure (RailDeferred "COLLECTION_RAIL"),
      pollStatus = \_ -> pure Nothing,
      classifyStatus = \_ -> OutcomePending,
      collectPayload = Just collect
    }

-- ---------------------------------------------------------------------------
-- Card intents
-- ---------------------------------------------------------------------------

type CardIntentConstraints m r c =
  ( MonadFlow m,
    EncFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    ServiceFlow m r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    FinanceBeamFlow.BeamFlow m r,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    Finance.HasActorInfo m r
  )

data CardIntentReq = CardIntentReq
  { -- | what the gateway authorizes (the shortfall; the amount the rider's balance does not cover)
    amount :: HighPrecMoney,
    -- | what the offer takes off at the gateway (face value plus the payment charge it removed)
    discountAmount :: HighPrecMoney,
    offerId :: Maybe Text,
    -- | platform commission plus the payment charge the platform collects
    applicationFeeAmount :: HighPrecMoney,
    currency :: Currency,
    driverAccountId :: Payment.AccountId,
    -- | the ride (or "tip:<rideId>") the intent belongs to; the order's domain entity
    rideRef :: Id DRide.Ride,
    -- | re-size this order's intent instead of creating one
    existingOrderId :: Maybe (Id DOrder.PaymentOrder),
    -- | collect to the platform account instead of routing to the ride's connected account (dues,
    --   cancellation fees: must not depend on that account being able to receive funds)
    platformOnly :: Bool
  }

-- | Authorize (or re-size) the saved-card intent for a Charge. Nothing when the effective amount is
--   zero (an offer covers it all). Pure gateway work: the Charge posts its own holds.
authorizeCardIntent ::
  (CardIntentConstraints m r c) =>
  DRB.Booking ->
  DP.Person ->
  CardIntentReq ->
  m (Maybe DPayment.CreatePaymentIntentServiceResp)
authorizeCardIntent booking person req = do
  let effectiveAmount = req.amount - req.discountAmount
  if effectiveAmount <= 0
    then do
      logInfo $ "card intent: post-offer amount <= 0, nothing to authorize for " <> req.rideRef.getId
      pure Nothing
    else do
      (customerPaymentId, paymentMethodId) <- SPayment.getCustomerAndPaymentMethod booking person
      email <- mapM decrypt person.email
      let merchantId = booking.merchantId
          merchantOpCityId = booking.merchantOperatingCityId
          paymentMode = booking.paymentMode
          commonMerchantId = cast @DM.Merchant @DPayment.Merchant merchantId
          commonMerchantOperatingCityId = cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOpCityId
          commonPersonId = cast @DP.Person @DPayment.Person person.id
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
                  chargeRouting = Nothing
                }
          incrementAuthCall piId amount applicationFeeAmount =
            TPayment.updateAmountInPaymentIntent merchantId merchantOpCityId paymentMode piId amount applicationFeeAmount
      nwAddress <- asks (.nwAddress)
      offerBasket <- TPayment.mkOfferBasket merchantId merchantOpCityId Nothing DOrder.RideHailing effectiveAmount 1
      mbCardMetadata <- SPayment.getCardMetadataForPaymentMethod person.id paymentMode paymentMethodId
      resolvedPaymentService <- TPayment.resolvePaymentServiceByMode (.createPaymentIntent) merchantOpCityId paymentMode
      let serviceReq =
            DPayment.CreatePaymentServiceReq
              { amount = effectiveAmount,
                currency = req.currency,
                customerId = customerPaymentId,
                customerEmail = fromMaybe "" email,
                customerPhone = "",
                customerFirstName = Nothing,
                customerLastName = Nothing,
                paymentMethodId = Just paymentMethodId,
                cardBrand = mbCardMetadata >>= (.cardBrand),
                cardIsin = mbCardMetadata >>= (.cardIsin),
                cardLastFourDigits = mbCardMetadata >>= (.cardLastFourDigits),
                cardIssuer = mbCardMetadata >>= (.cardIssuer),
                cardType = mbCardMetadata >>= (.cardType),
                driverAccountId = Just req.driverAccountId,
                applicationFeeAmount = Just req.applicationFeeAmount,
                chargeRouting = if req.platformOnly then Just Payment.PlatformOnlyCharge else Nothing,
                receiptEmail = email,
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
                offerId = req.offerId,
                discountAmount = Just req.discountAmount,
                payoutAmount = Nothing,
                domainEntityId = Just req.rideRef.getId,
                serviceProvider = resolvedPaymentService
              }
      mbServiceResp <- DPayment.createPaymentService commonMerchantId (Just commonMerchantOperatingCityId) commonPersonId req.existingOrderId Nothing DOrder.RideHailing serviceReq createPaymentCall cancelPaymentCall (Just incrementAuthCall)
      serviceResp <- mbServiceResp & fromMaybeM (InternalError "Payment order expired, please try again")
      pure $ Just DPayment.CreatePaymentIntentServiceResp {paymentIntentId = serviceResp.paymentServiceOrderId, orderId = serviceResp.orderId}

-- | Authorize (or, when asked to reuse the order under the request's reference, re-size) the card
--   intent that funds a Charge's shortfall, with a kernel INBOUND transfer row keyed on the order so
--   the capture credits the wallet through the same recipe as every top-up. A kernel that refuses
--   (class config) leaves the intent working as before, credited directly. Nothing when the offer
--   covers the whole amount.
startCardTopUp ::
  (CardIntentConstraints m r c) =>
  DRB.Booking ->
  DP.Person ->
  -- | re-size the order already under the request's reference instead of minting a second
  Bool ->
  CardIntentReq ->
  m (Maybe DPayment.CreatePaymentIntentServiceResp)
startCardTopUp booking rider reuseOrder req0 = do
  mbExistingOrderId <- if reuseOrder then fmap (.id) <$> QOrder.findByDomainEntityId req0.rideRef.getId else pure Nothing
  let req = req0 {existingOrderId = mbExistingOrderId}
      -- what the gateway will actually take: the row is credited for this much
      effectiveAmount = req.amount - req.discountAmount
      authorizeOnly = authorizeCardIntent booking rider req
  case mbExistingOrderId of
    -- re-size: the row, if any, follows the new amount
    Just orderId -> do
      mbResp <- authorizeOnly
      whenJust mbResp $ \_ -> do
        mbRow <- findTopUpTransfer orderId.getId
        whenJust mbRow $ \row -> QTransferExtra.updateInboundAmountById effectiveAmount row.id
      pure mbResp
    Nothing -> do
      let ctx = Wallet.mkWalletCtx booking.riderId booking.merchantId booking.merchantOperatingCityId req.currency ""
      Wallet.ensureWalletAccount ctx >>= \case
        Nothing -> authorizeOnly
        Just acc -> do
          outcomeRef <- liftIO (newIORef Nothing)
          let collect _ = do
                mbResp <- authorizeOnly
                liftIO (writeIORef outcomeRef (Just mbResp))
                case mbResp of
                  Just resp -> pure RailCollectResult {railOrderId = resp.orderId.getId, payload = toJSON resp.paymentIntentId, replacesOrderIds = []}
                  Nothing -> throwError (InternalError "card top-up: the offer covers the amount, no intent to track")
          issued <-
            withTryCatch "cardTopUp:initiateTransferIn" $
              Inbound.initiateTransferIn
                (inboundRail collect)
                Inbound.InboundSpec
                  { amount = effectiveAmount,
                    referenceType = topUpTransferRefType,
                    accountId = acc.id,
                    metadata = DT.emptyTransferMetadata,
                    merchantOperatingCityId = booking.merchantOperatingCityId.getId
                  }
          liftIO (readIORef outcomeRef) >>= \case
            Just outcome -> pure outcome
            Nothing -> do
              logInfo $ "card top-up: kernel did not track the intent for " <> req.rideRef.getId <> " (" <> either show (either show (const "no order")) issued <> "); authorizing without a row"
              authorizeOnly

-- | Capture an authorized intent. True when the gateway took the money. Pure gateway work: the
--   Charge credits the wallet and settles its holds on True.
captureCardIntent ::
  (CardIntentConstraints m r c) =>
  DRB.Booking ->
  DP.Person ->
  Payment.PaymentIntentId ->
  Id DRide.Ride ->
  m Bool
captureCardIntent booking person paymentIntentId rideId = do
  let merchantId = booking.merchantId
      merchantOpCityId = booking.merchantOperatingCityId
      paymentMode = booking.paymentMode
      capturePaymentIntentCall = TPayment.capturePaymentIntent merchantId merchantOpCityId paymentMode
      getPaymentIntentCall = TPayment.getPaymentIntent merchantId merchantOpCityId paymentMode
      commonMerchantOperatingCityId = cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOpCityId
      applyOfferCall = TPayment.offerApply merchantId merchantOpCityId Nothing DOrder.RideHailing Nothing Nothing
  useDomainOffers <- TPayment.useDomainOffers merchantId merchantOpCityId Nothing DOrder.RideHailing
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  offerStatsInput <- SPayment.buildOfferStatsInput person
  DPayment.chargePaymentIntentService commonMerchantOperatingCityId DOrder.RideHailing paymentIntentId capturePaymentIntentCall getPaymentIntentCall offerStatsInput useDomainOffers applyOfferCall ride.createdAt

-- | Capture an authorized intent and land the money in the wallet: True when the gateway took it, the
--   order's top-up marked failed when it did not. The first argument wraps the wallet credit: 'id'
--   for a caller already holding the rider wallet lock (a top-up started from inside a Charge's
--   authorize), 'Wallet.withRiderWalletLock' otherwise.
captureIntoWallet ::
  (CardIntentConstraints m r c) =>
  (m () -> m ()) ->
  DRB.Booking ->
  DP.Person ->
  DPayment.CreatePaymentIntentServiceResp ->
  Id DRide.Ride ->
  m Bool
captureIntoWallet underWalletLock booking person resp rideId = do
  captured <- captureCardIntent booking person resp.paymentIntentId rideId
  if captured
    then do
      order <- QOrder.findById resp.orderId >>= fromMaybeM (PaymentOrderNotFound resp.orderId.getId)
      underWalletLock $ creditCharged booking.riderId booking.merchantId booking.merchantOperatingCityId order
      pure True
    else False <$ markTopUpFailed resp.orderId Nothing

-- | Cancel every uncaptured intent of a ride at the gateway. Failures are tolerated: the intent may
--   already be cancelled, captured or expired.
cancelCardIntent ::
  ( MonadFlow m,
    EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    FinanceBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r
  ) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DMPM.PaymentMode ->
  Id DRide.Ride ->
  m ()
cancelCardIntent merchantId merchantOpCityId paymentMode rideId = do
  let cancelPaymentIntentCall = TPayment.cancelPaymentIntent merchantId merchantOpCityId paymentMode
      commonMerchantOperatingCityId = cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOpCityId
  handle (\(e :: SomeException) -> logError $ "card intent: cancel failed for ride " <> rideId.getId <> ": " <> show e) $
    DPayment.cancelPaymentIntentService commonMerchantOperatingCityId (cast @DRide.Ride @DPayment.Ride rideId) cancelPaymentIntentCall

-- ---------------------------------------------------------------------------
-- Landing the money
-- ---------------------------------------------------------------------------

-- | A CHARGED order becomes wallet balance, once. Through the kernel row's credit recipe when a row
--   was minted for the order (its own amount is credited), directly for an order from before the
--   rail. The caller holds the rider wallet lock.
creditCharged ::
  (FinanceBeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DOrder.PaymentOrder ->
  m ()
creditCharged riderId merchantId merchantOpCityId order = do
  let orderId = order.id.getId
      ctx = Wallet.mkWalletCtx riderId merchantId merchantOpCityId order.currency orderId
  alreadyCredited <- or <$> mapM (`Wallet.hasCreditFor` orderId) topUpLedgerRefTypes
  if alreadyCredited
    then logInfo $ "rider wallet top-up: order " <> orderId <> " already credited; skipping"
    else do
      mbRow <- findTopUpTransfer orderId
      -- What the gateway actually took: the order's charged transactions. The order row's own amount
      -- is the sum asked for; it is stored at two decimals (whole units before migration 0017), so
      -- a kernel row is matched against it at that precision. A row minted for a different sum
      -- would credit the wrong one and is left aside.
      txns <- QTxn.findAllByOrderId order.id
      let charged = sum [t.amount | t <- txns, t.status == Payment.CHARGED]
          landed = if charged > 0 then charged else order.amount
          cents x = roundToIntegral (x * 100) :: Integer
          sameSum t = cents t.amount == cents order.amount || cents t.amount == cents landed
          usableRow = case mbRow of
            Just t | t.status == DT.SUCCEEDED || sameSum t -> Just t
            _ -> Nothing
      when (isJust mbRow && isNothing usableRow) $
        logError $ "rider wallet top-up: transfer row amount differs from order amount for " <> orderId <> "; crediting the charged amount directly"
      case usableRow of
        Just row ->
          Inbound.applyInboundTransferOutcome runFinance ctx (Wallet.topUpCreditRecipe (legacyOrCurrentLegRef row)) row.id (Just "CHARGED") OutcomeSucceeded >>= \case
            Left err -> throwError $ InternalError $ "rider wallet top-up: credit failed for " <> orderId <> ": " <> show err
            Right _ -> logInfo $ "rider wallet top-up: credited " <> show row.amount <> " to rider " <> riderId.getId <> " (order " <> orderId <> ")"
        Nothing -> do
          Wallet.credit ctx topUpLedgerRefType landed
          logInfo $ "rider wallet top-up: credited " <> show landed <> " to rider " <> riderId.getId <> " (order " <> orderId <> ", no kernel row)"
  where
    -- a deposit-era row keeps its deposit-era leg name, so its idempotency anchor stays the same
    legacyOrCurrentLegRef row = if row.referenceType == topUpTransferRefType then topUpLedgerRefType else "BOOKING_DEPOSIT_TOPUP"

-- | The kernel row of a top-up order, under whichever name it was minted.
findTopUpTransfer :: (FinanceBeamFlow.BeamFlow m r) => Text -> m (Maybe DT.Transfer)
findTopUpTransfer orderId = go topUpTransferRefTypes
  where
    go [] = pure Nothing
    go (refType : rest) = QTransfer.findByReference refType orderId >>= maybe (go rest) (pure . Just)

-- | A top-up that will never land (dead order). Tracking only: a credited row stays SUCCEEDED whatever
--   a late gateway status says, and a failure writing the row never fails the payment it describes.
markTopUpFailed :: (FinanceBeamFlow.BeamFlow m r) => Id DOrder.PaymentOrder -> Maybe Text -> m ()
markTopUpFailed orderId mbRaw =
  withTryCatch "riderWallet:markTopUpFailed" go >>= \case
    Left err -> logError $ "rider wallet top-up: transfer tracking skipped for " <> orderId.getId <> ": " <> show err
    Right () -> pure ()
  where
    go =
      findTopUpTransfer orderId.getId >>= \case
        Nothing -> pure ()
        Just t ->
          unless (t.status `elem` [DT.SUCCEEDED, DT.FAILED, DT.REVERSED]) $
            QTransferExtra.updateStatusById DT.FAILED mbRaw Nothing t.id
