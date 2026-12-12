{-
  SharedLogic.RiderPayment.Purpose.Deposit

  The booking deposit: a refundable stake a rider puts down on a scheduled ride, held BEFORE the
  Beckn confirm leaves and given back when the ride completes. Only a fee-bearing cancellation keeps
  it ('forfeit'), and what it keeps is netted off the cancellation fee.

  Everything money-related goes through SharedLogic.RiderPayment.Charge:

    confirm      plan the Charge, authorize it: the wallet covers it -> HELD; short -> AwaitingFunds,
                 the booking is marked requiresPaymentBeforeConfirm and an expiry job is set
    on_init      authorize again; HELD -> send the withheld confirm, else keep withholding
    top-up       the app asks for the shortfall's pay-now order; the webhook credits it, re-authorizes,
                 and on HELD sends the withheld confirm
    ride ends    'returnDeposit': release the hold; per policy send unspent top-ups back to source
    fee cancel   'forfeit': settle the hold into platform revenue
    reschedule   'retireReplacedBooking': the Charge follows the booking that replaced it

  Expiry is never derived on read (an age-based predicate frees money mid-trip, since startTime is
  search time for immediate rides and TRIP_ASSIGNED is not terminal): only the expiry job, the on-read
  confirm-TTL repair or a terminal handler ends a hold.
-}
module SharedLogic.RiderPayment.Purpose.Deposit
  ( policyFor,
    plannedAmount,
    ReserveResult (..),
    reserveAtConfirm,
    reserveAtOnInit,
    scheduleUnfundedExpiry,
    securedAmount,
    TopUpResult (..),
    topUp,
    statusResponse,
    withBookingDeposit,
    syncLatestOrder,
    reconcile,
    onOrderStatus,
    resumeConfirm,
    forfeit,
    returnDeposit,
    isUnpaidAbandon,
    DepositCarry (..),
    retireReplacedBooking,
    expireOrRepair,
    releaseOrphan,
  )
where

import qualified API.Types.UI.BookingDeposit as API
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified Domain.SharedLogic.Cancel as SharedCancel
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Booking.API as SRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingPayment as DBP
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.RefundRequest as DRefundRequest
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import Environment (Flow)
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Ledger.Service as Ledger
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified SharedLogic.CallFRFSBPP as CallFRFSBPP
import SharedLogic.JobScheduler
import qualified SharedLogic.Payment as SPayment
import SharedLogic.RiderPayment.Charge (Charge)
import qualified SharedLogic.RiderPayment.Charge as Charge
import SharedLogic.RiderPayment.Policy (ChargePolicy (..), PolicyInput (..))
import qualified SharedLogic.RiderPayment.Policy as Policy
import qualified SharedLogic.RiderPayment.TopUp as TopUp
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import qualified SharedLogic.RiderPayment.WithheldConfirm as WithheldConfirm
import Storage.Beam.Payment ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RefundRequest as QRefundRequest
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Metrics (HasBAPMetrics)
import qualified UrlShortner.Common as UrlShortner

type DepositFlow m r = (CacheFlow m r, EsqDBFlow m r, Finance.HasActorInfo m r, MonadMask m)

type DepositHoldFlow m r =
  ( DepositFlow m r,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text]
  )

-- | The constraints SharedLogic.Payment.syncOrderStatus carries, for the paths that reconcile an order.
type DepositSyncFlow m r c =
  ( DepositHoldFlow m r,
    EsqDBReplicaFlow m r,
    ServiceFlow m r,
    EncFlow m r,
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
    HasKafkaProducer r
  )

-- ---------------------------------------------------------------------------
-- Policy and planning
-- ---------------------------------------------------------------------------

policyFor :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> m ChargePolicy
policyFor booking =
  Policy.resolve
    PolicyInput
      { merchantOperatingCityId = booking.merchantOperatingCityId,
        purpose = RC.BookingDeposit,
        vehicleCategory = Just (Utils.mapServiceTierToCategory booking.vehicleServiceTierType),
        isScheduled = Just booking.isScheduled,
        onlineByInstrument = True
      }

-- | The deposit a booking carries: the quote's amount, for a scheduled ride, on a client that can
--   pay it, in a city whose policy has the deposit enabled.
plannedAmount :: DQuote.Quote -> Maybe Bool -> Bool -> Bool -> Maybe HighPrecMoney
plannedAmount quote supportsBookingDeposit isScheduled enabled =
  if supportsBookingDeposit == Just True && isScheduled && enabled then mfilter (> 0) quote.bookingDeposit else Nothing

ensureCharge :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> HighPrecMoney -> ChargePolicy -> m Charge
ensureCharge booking fee policy =
  Charge.plan
    Charge.PlanInput
      { booking = booking,
        rideId = Nothing,
        purpose = RC.BookingDeposit,
        amount = Just fee,
        currency = booking.estimatedTotalFare.currency,
        policy = policy,
        expiresAt = Just (addUTCTime (fromIntegral policy.graceSeconds) booking.createdAt)
      }

chargeFor :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> m (Maybe Charge)
chargeFor booking = Charge.findForBooking booking.id RC.BookingDeposit

-- | Whether the deposit ended up held against this booking.
data ReserveResult = Reserved | Insufficient
  deriving (Eq, Show)

-- | At confirm: plan the Charge and try to hold it. Insufficient means the booking must wait for the
--   rider's top-up; its expiry job is set either way (a held deposit on a never-staffed booking is
--   released after the hold grace).
reserveAtConfirm :: (DepositHoldFlow m r) => DRB.Booking -> HighPrecMoney -> m ReserveResult
reserveAtConfirm booking fee = do
  policy <- policyFor booking
  charge <- ensureCharge booking fee policy
  reserve booking fee policy charge

-- | At on_init: the hold that confirm could not place may be possible now (a top-up landed in between).
reserveAtOnInit :: (DepositHoldFlow m r) => DRB.Booking -> HighPrecMoney -> m ReserveResult
reserveAtOnInit = reserveAtConfirm

reserve :: (DepositHoldFlow m r) => DRB.Booking -> HighPrecMoney -> ChargePolicy -> Charge -> m ReserveResult
reserve booking fee policy charge = do
  res <-
    Charge.authorize
      Charge.AuthorizeInput
        { charge = charge,
          policy = policy,
          booking = booking,
          holdSpec = Charge.DepositHold fee,
          onShortfall = const (pure ())
        }
  case res.outcome of
    Charge.Held -> do
      scheduleExpiry booking policy True
      pure Reserved
    Charge.AwaitingFunds _ -> do
      scheduleExpiry booking policy False
      pure Insufficient
    other -> do
      logError $ "booking deposit for " <> booking.id.getId <> " authorized as " <> show other <> "; a deposit is wallet-funded before confirm"
      pure Reserved

-- | One expiry decision per booking. Held: anchored on the ride's start plus the hold grace (a booking
--   that got a driver never expires on age). Unfunded: the pay grace from the booking's creation.
scheduleExpiry :: (DepositHoldFlow m r) => DRB.Booking -> ChargePolicy -> Bool -> m ()
scheduleExpiry booking policy held = do
  now <- getCurrentTime
  let fireIn =
        if held
          then max (fromIntegral policy.holdGraceSeconds) (diffUTCTime (addUTCTime (fromIntegral policy.holdGraceSeconds) booking.startTime) now)
          else fromIntegral policy.graceSeconds
  createJobIn @_ @'BookingDepositExpiry (Just booking.merchantId) (Just booking.merchantOperatingCityId) fireIn $
    BookingDepositExpiryJobData {bookingId = booking.id}

-- | The expiry job of a booking whose deposit could not even be planned (the reserve threw): the
--   booking still ends after the pay grace.
scheduleUnfundedExpiry :: (DepositHoldFlow m r) => DRB.Booking -> m ()
scheduleUnfundedExpiry booking = do
  policy <- policyFor booking
  scheduleExpiry booking policy False

-- | The deposit the BAP actually holds for this booking (what the confirm tells the BPP).
securedAmount :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> m (Maybe HighPrecMoney)
securedAmount booking = case booking.bookingDepositAmount of
  Nothing -> pure Nothing
  Just amount -> do
    holds <- Wallet.findHolds Charge.depositHoldRefType booking.id.getId
    pure $ if null holds then Nothing else Just amount

-- ---------------------------------------------------------------------------
-- Top-up and status (the deposit endpoints)
-- ---------------------------------------------------------------------------

data TopUpResult
  = CoveredByBalance
  | OrderReady Payment.CreateOrderResp
  | OrderProcessing
  | OrderUnavailable
  | PayWindowClosed

-- | The app asks how to fund the deposit: hold it from the balance if it now covers it, otherwise a
--   pay-now order for the shortfall. Returns the available balance too.
topUp :: DRB.Booking -> Bool -> Flow (TopUpResult, HighPrecMoney)
topUp booking isMockPayment = do
  fee <- booking.bookingDepositAmount & fromMaybeM (InvalidRequest "Booking has no booking fee to fund")
  policy <- policyFor booking
  charge <- ensureCharge booking fee policy
  available <- Wallet.availableBalance booking.merchantOperatingCityId booking.riderId
  res <- reserve booking fee policy charge
  case res of
    Reserved -> do
      logInfo $ "booking deposit secured from balance, no order needed: " <> booking.id.getId
      pure (CoveredByBalance, available)
    Insufficient -> do
      latest <- listToMaybe <$> Charge.ordersOf charge
      let (paidInFlight, _) = TopUp.attemptVerdict latest
      if paidInFlight
        then do
          logInfo $ "booking deposit order already CHARGED for " <> booking.id.getId <> "; fulfilment in flight"
          pure (OrderProcessing, available)
        else do
          rider <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
          outcome <-
            TopUp.mintPayNowOrder
              TopUp.PayNowRequest
                { rider,
                  merchantId = booking.merchantId,
                  merchantOperatingCityId = booking.merchantOperatingCityId,
                  currency = booking.estimatedTotalFare.currency,
                  purpose = RC.BookingDeposit,
                  chargeRef = Charge.chargeRef charge,
                  amount = max 0 (fee - available),
                  isMockPayment,
                  payWindowDeadline = charge.expiresAt,
                  orderExpiryMinutes = policy.orderExpiryMinutes
                }
          case outcome of
            TopUp.PayNowReady resp -> do
              latestNow <- listToMaybe <$> Charge.ordersOf charge
              whenJust latestNow $ \o -> Charge.setPaymentOrder charge o.id DBP.PENDING
              pure (OrderReady resp, available)
            TopUp.PayNowInFlight -> pure (OrderProcessing, available)
            TopUp.PayNowUnavailable -> pure (OrderUnavailable, available)
            TopUp.PayNowWindowClosed -> pure (PayWindowClosed, available)

-- | What the app shows for the deposit, from the ledger (the Charge's holds), the latest order and the
--   refund requests of its orders.
statusResponse :: (DepositSyncFlow m r c) => DRB.Booking -> HighPrecMoney -> m API.BookingDepositStatusResp
statusResponse booking fee = do
  mbCharge <- chargeFor booking
  holdState <- maybe (pure (Charge.HoldState False [])) Charge.holdStateOf mbCharge
  orders <- maybe (pure []) Charge.ordersOf mbCharge
  refundReqs <- concat <$> mapM (QRefundRequest.findAllByOrderId . (.id)) orders
  let refundStates = [r.status | r <- refundReqs, r.refundPurpose == DRefundRequest.BOOKING_DEPOSIT]
      refundInProgress = DRefundRequest.APPROVED `elem` refundStates
      refundFailed = DRefundRequest.FAILED `elem` refundStates
      refunded = DRefundRequest.REFUNDED `elem` refundStates
  available <- Wallet.availableBalance booking.merchantOperatingCityId booking.riderId
  if holdState.settled || booking.status `elem` DRB.terminalBookingStatus || refundInProgress || refundFailed
    then do
      let st
            | holdState.settled = API.FORFEITED
            | refunded = API.REFUNDED
            | refundFailed = API.REFUND_FAILED
            | refundInProgress = API.REFUND_IN_PROGRESS
            | not (null orders) && any ((== Payment.CHARGED) . (.status)) orders = API.REFUND_IN_PROGRESS
            | otherwise = API.REFUNDED
      pure (mkResp available st)
    else do
      res <- withTryCatch "deposit:liveStatus" (liveStatus holdState (listToMaybe orders))
      case res of
        Right st -> pure (mkResp available st)
        Left err -> do
          logError $ "booking deposit live status failed for " <> booking.id.getId <> "; returning RETRY: " <> show err
          pure (mkResp 0 API.RETRY)
  where
    mkResp available st = API.BookingDepositStatusResp {requiredAmount = fee, availableBalance = available, feeStatus = st}
    liveStatus holdState mbLatestOrder
      | not (null holdState.pending) = do
        resumeIfWithheld booking
        pure API.COVERED
      | otherwise = do
        let (inFlight, attemptFailed) = TopUp.attemptVerdict mbLatestOrder
        pure $
          if inFlight
            then API.PROCESSING
            else if attemptFailed then API.FAILED else API.PAYABLE

-- | A held deposit on a withheld booking means the confirm can go: a poll from the app is a trigger too.
resumeIfWithheld :: (DepositSyncFlow m r c) => DRB.Booking -> m ()
resumeIfWithheld booking =
  when (booking.requiresPaymentBeforeConfirm && booking.status == DRB.NEW) $ do
    triggered <- WithheldConfirm.isTriggered booking.id
    unless triggered $ fork "deposit:resumeConfirm" $ WithheldConfirm.resume booking.id

-- | The deposit block of a booking API entity. Reallocated and rescheduled bookings are skipped: the
--   rekey moved their Charge to the new booking.
withBookingDeposit :: DRB.Booking -> SRB.BookingAPIEntity -> Flow SRB.BookingAPIEntity
withBookingDeposit booking entity = case booking.bookingDepositAmount of
  Just amount | booking.status `notElem` DRB.replacedBookingStatuses -> do
    mbCharge <- chargeFor booking
    holdState <- maybe (pure (Charge.HoldState False [])) Charge.holdStateOf mbCharge
    everHeld <- not . null <$> Ledger.getEntriesByReference Charge.depositHoldRefType booking.id.getId
    orders <- maybe (pure []) Charge.ordersOf mbCharge
    refundReqs <- filter (\r -> r.refundPurpose == DRefundRequest.BOOKING_DEPOSIT) . concat <$> mapM (QRefundRequest.findAllByOrderId . (.id)) orders
    let refundStates = map (.status) refundReqs
        isLive = booking.status `notElem` DRB.terminalBookingStatus && null holdState.pending && not holdState.settled
        (inFlight, attemptFailed) = if isLive then TopUp.attemptVerdict (listToMaybe orders) else (False, False)
        displayStatus
          | holdState.settled = API.FORFEITED
          | booking.status `elem` DRB.terminalBookingStatus =
            if DRefundRequest.FAILED `elem` refundStates
              then API.REFUND_FAILED
              else
                if DRefundRequest.APPROVED `elem` refundStates
                  then API.REFUND_IN_PROGRESS
                  else
                    if DRefundRequest.REFUNDED `elem` refundStates
                      then API.REFUNDED
                      else if everHeld then API.RETURNED_TO_WALLET else API.NOT_PAID
          | not (null holdState.pending) = API.COVERED
          | inFlight = API.PROCESSING
          | attemptFailed = API.FAILED
          | otherwise = API.PAYABLE
    refunds <- concat <$> mapM (\o -> QOrder.findById o.id >>= SRB.getOrderRefunds) [o | o <- orders, o.id `elem` map (.orderId) refundReqs]
    pure entity {SRB.bookingDeposit = Just (SRB.BookingDepositInfo amount displayStatus refunds)}
  _ -> pure entity

-- ---------------------------------------------------------------------------
-- The money landing
-- ---------------------------------------------------------------------------

-- | Reconcile the latest pay-now order with the gateway (the deposit endpoints call this before answering).
syncLatestOrder :: (DepositSyncFlow m r c) => DRB.Booking -> m ()
syncLatestOrder booking = do
  mbCharge <- chargeFor booking
  whenJust mbCharge $ \charge -> do
    mbLatest <- listToMaybe <$> Charge.ordersOf charge
    whenJust mbLatest $ \order ->
      unless (TopUp.isDeadOrder order.status || order.status == Payment.CHARGED) $ do
        eitherResult <- withTryCatch "deposit:syncOrder" $ SPayment.syncOrderStatus (onOrderStatus False order.id) booking.merchantId booking.riderId order
        case eitherResult of
          Left err -> logError $ "booking deposit order sync for " <> order.id.getId <> " errored: " <> show err
          Right statusResp -> do
            resolvedStatus <- DPayment.getTransactionStatus statusResp
            logInfo $ "booking deposit order sync: " <> order.id.getId <> " at " <> show resolvedStatus

-- | Honour a payment made on any live order before deciding anything terminal (the expiry job and
--   on_cancel call this first). A superseded order can still be CHARGED, so every non-dead order is synced.
reconcile :: (DepositSyncFlow m r c) => Bool -> DRB.Booking -> m ()
reconcile suppressConfirm booking =
  when (isJust booking.bookingDepositAmount) $ do
    mbCharge <- chargeFor booking
    whenJust mbCharge $ \charge -> do
      orders <- filter (\o -> not (TopUp.isDeadOrder o.status)) <$> Charge.ordersOf charge
      forM_ orders $ \order ->
        void . withTryCatch "deposit:reconcile" $
          SPayment.syncOrderStatus (onOrderStatus suppressConfirm order.id) booking.merchantId booking.riderId order

-- | What a CHARGED deposit order calls for, decided under the fulfil lock and acted on after it.
data PaidDepositAction
  = SettleTerminal DRB.Booking
  | Fulfilled (Maybe (Id DP.Person))

-- | The webhook landing of a deposit order. CHARGED: credit the wallet, hold the deposit, send the
--   withheld confirm; a booking that already ended gets the money back instead. A failed transaction
--   leaves the order payable (a retry on it can still be CHARGED); only a dead order closes it.
onOrderStatus :: (DepositSyncFlow m r c) => Bool -> Id DOrder.PaymentOrder -> SPayment.FulfillmentStatusHandler m
onOrderStatus suppressConfirm orderId paymentStatusResp = do
  status <- DPayment.getTransactionStatus paymentStatusResp
  case status of
    Payment.CHARGED -> settleCharged
    _ -> do
      when (TopUp.isDeadOrder status) $ do
        TopUp.markTopUpFailed orderId (Just (show status))
        mbCharge <- chargeOfOrder
        whenJust mbCharge $ \(charge, _) -> Charge.setPaymentOrder charge orderId DBP.FAILED
      pure (DPayment.FulfillmentPending, Nothing, Nothing)
  where
    chargeOfOrder = do
      order <- QOrder.findById orderId >>= fromMaybeM (PaymentOrderNotFound orderId.getId)
      bookingIdText <- order.domainEntityId & fromMaybeM (InvalidRequest "BookingDeposit order has no domainEntityId")
      let bookingId = Id bookingIdText :: Id DRB.Booking
      mbCharge <- Charge.findForBooking bookingId RC.BookingDeposit
      pure $ (,order) <$> mbCharge

    settleCharged = do
      order <- QOrder.findById orderId >>= fromMaybeM (PaymentOrderNotFound orderId.getId)
      bookingIdText <- order.domainEntityId & fromMaybeM (InvalidRequest "BookingDeposit order has no domainEntityId")
      let bookingId = Id bookingIdText :: Id DRB.Booking
      action <- WithheldConfirm.withFulfilLock bookingId $ creditAndDecide order bookingId
      case action of
        SettleTerminal bookingNow -> do
          returnDeposit bookingNow
          pure (DPayment.FulfillmentRefundInitiated, Just bookingIdText, Nothing)
        Fulfilled mbConfirmFor -> do
          whenJust mbConfirmFor $ WithheldConfirm.send bookingId
          pure (DPayment.FulfillmentSucceeded, Just bookingIdText, Nothing)

    creditAndDecide order bookingId = do
      booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
      fee <- booking.bookingDepositAmount & fromMaybeM (InvalidRequest "Booking has no booking fee")
      policy <- policyFor booking
      charge <- ensureCharge booking fee policy
      landed <- Charge.onTopUpCharged charge booking policy (Charge.DepositHold fee) order
      case landed of
        Left bookingNow -> pure (SettleTerminal bookingNow)
        Right outcome -> do
          let secured = outcome == Charge.Held
          when secured $ scheduleExpiry booking policy True
          unless secured $ logInfo $ "booking deposit payment credited for " <> bookingId.getId <> " but still short of the deposit"
          alreadyTriggered <- WithheldConfirm.isTriggered bookingId
          if not suppressConfirm && secured && not alreadyTriggered && booking.status == DRB.NEW
            then do
              void $ booking.bppBookingId & fromMaybeM (InvalidRequest $ "Booking deposit paid but on_init not yet processed for " <> bookingId.getId <> "; deferring confirm")
              claimed <- WithheldConfirm.claim bookingId
              pure (Fulfilled (if claimed then Just booking.riderId else Nothing))
            else pure (Fulfilled Nothing)

-- | Resume the withheld confirm of a booking whose deposit is held.
resumeConfirm :: (WithheldConfirm.SendFlow m r c) => Id DRB.Booking -> m ()
resumeConfirm = WithheldConfirm.resume

-- ---------------------------------------------------------------------------
-- The money leaving
-- ---------------------------------------------------------------------------

-- | A fee-bearing cancellation keeps the deposit: settle it into platform revenue. Returns what was
--   kept (netted off the cancellation fee by the caller).
forfeit :: (DepositFlow m r) => DRB.Booking -> m HighPrecMoney
forfeit booking =
  case booking.bookingDepositAmount of
    Nothing -> pure 0
    Just _ ->
      chargeFor booking >>= \case
        Nothing -> pure 0
        Just charge -> do
          let ctx = Wallet.mkWalletCtx booking.riderId booking.merchantId booking.merchantOperatingCityId booking.estimatedTotalFare.currency booking.id.getId
          Charge.settle charge booking ctx "booking deposit forfeited"

-- | The booking ended without forfeiting: release the hold and, per policy, send the top-ups the
--   deposit consumed back to source. Platform fault and completed rides both land here.
returnDeposit :: (Charge.RefundFlow m r c) => DRB.Booking -> m ()
returnDeposit booking =
  when (isJust booking.bookingDepositAmount) $
    chargeFor booking >>= \case
      Nothing -> pure ()
      Just charge -> do
        policy <- policyFor booking
        if policy.autoRefundUnspentTopUp
          then Charge.refundToSource charge booking
          else Charge.release charge booking "booking ended; deposit returned to the wallet"

-- | A rider who cancels while the deposit is still unpaid simply left the pay screen: no fee, no push.
isUnpaidAbandon :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> SBCR.CancellationSource -> m Bool
isUnpaidAbandon booking source
  | source /= SBCR.ByUser || isNothing booking.bookingDepositAmount || not booking.requiresPaymentBeforeConfirm || booking.status /= DRB.NEW = pure False
  | otherwise = null <$> Wallet.findHolds Charge.depositHoldRefType booking.id.getId

-- | How strictly the old booking's deposit must follow it to the new booking.
data DepositCarry
  = -- | a failed move is logged and the booking is retired anyway (reallocation)
    DepositBestEffort
  | -- | a failed move fails the retirement, which the caller retries (reschedule: never a second deposit)
    DepositMustMove
  deriving (Eq, Show)

-- | A booking another booking took over: its deposit Charge moves to the new booking, it ends in the
--   given status, and its ride, if any, is cancelled.
retireReplacedBooking :: (DepositHoldFlow m r) => DepositCarry -> DRB.BookingStatus -> DRB.Booking -> DRB.Booking -> Maybe (Id DRide.Ride) -> m ()
retireReplacedBooking depositCarry status oldBooking newBooking mbRideId = do
  let move =
        whenJust newBooking.bookingDepositAmount $ \_ ->
          chargeFor oldBooking >>= \case
            Nothing -> logError $ "deposit rekey: old booking " <> oldBooking.id.getId <> " has no deposit Charge; placing none on " <> newBooking.id.getId
            Just charge -> Charge.rekey charge oldBooking newBooking
  case depositCarry of
    DepositMustMove -> move
    DepositBestEffort -> void $ withTryCatch "reallocation:rekeyDeposit" move
  void $ QRB.updateStatus oldBooking.riderId oldBooking.id status
  whenJust mbRideId $ \rideId -> void $ QRide.updateStatus rideId DRide.CANCELLED

-- ---------------------------------------------------------------------------
-- Expiry
-- ---------------------------------------------------------------------------

-- | Resolve a deposit-bearing booking that was never staffed: cancel it BAP-locally and give the
--   deposit back. The grace anchors on the ride's start when a hold was ever placed, on the booking's
--   creation otherwise. True when this call repaired the booking.
expireOrRepair :: (Charge.RefundFlow m r c) => DRB.Booking -> m Bool
expireOrRepair booking = do
  now <- getCurrentTime
  policy <- policyFor booking
  mbRide <- QRide.findActiveByRBId booking.id
  entries <- Ledger.getEntriesByReference Charge.depositHoldRefType booking.id.getId
  let everHeld = not (null entries)
      (graceAnchor, graceSeconds) =
        if everHeld then (booking.startTime, policy.holdGraceSeconds) else (booking.createdAt, policy.graceSeconds)
      repairable =
        isJust booking.bookingDepositAmount
          && booking.status `elem` [DRB.NEW, DRB.CONFIRMED]
          && isNothing mbRide
          && addUTCTime (fromIntegral graceSeconds) graceAnchor < now
  if not repairable
    then do
      logInfo $ "deposit expiry: booking " <> booking.id.getId <> " not repairable; status=" <> show booking.status <> " activeRide=" <> show (isJust mbRide) <> " graceEnd=" <> show (addUTCTime (fromIntegral graceSeconds) graceAnchor) <> " anchoredOn=" <> (if everHeld then "startTime" else "createdAt")
      pure False
    else do
      outcome <- withTryCatch "deposit:expiry:cancellationLock" $ do
        cancelled <- SharedCancel.tryCancellationLock booking.transactionId $ do
          bookingNow <- QRB.findById booking.id >>= fromMaybeM (BookingDoesNotExist booking.id.getId)
          rideNow <- QRide.findActiveByRBId booking.id
          let stillRepairable = bookingNow.status `elem` [DRB.NEW, DRB.CONFIRMED] && isNothing rideNow
          when stillRepairable $ do
            QRB.updateStatus booking.riderId booking.id DRB.CANCELLED
            QBPL.makeAllInactiveByBookingId booking.id
            QBCR.upsert =<< buildLocalCancellationReason booking
          pure stillRepairable
        SharedCancel.releaseCancellationLock booking.transactionId
        pure cancelled
      case outcome of
        Left err -> do
          logInfo $ "deposit expiry: repair skipped for " <> booking.id.getId <> "; cancellation in progress elsewhere: " <> show err
          pure False
        Right False -> do
          logInfo $ "deposit expiry: repair skipped for " <> booking.id.getId <> "; it was assigned or settled meanwhile"
          pure False
        Right True -> do
          refunded <- withTryCatch "deposit:expiry:return" $ returnDeposit booking
          case refunded of
            Left err -> logError $ "booking " <> booking.id.getId <> " is cancelled but its deposit could not be returned; settle it manually: " <> show err
            Right () -> logInfo $ "deposit expiry: repaired never-staffed booking " <> booking.id.getId <> " and returned its deposit"
          pure True

-- | A hold whose booking row never materialised: release it to the wallet (nothing to refund).
releaseOrphan :: (DepositFlow m r) => Id DRB.Booking -> m ()
releaseOrphan bookingId = do
  holds <- Wallet.findHolds Charge.depositHoldRefType bookingId.getId
  unless (null holds) $ do
    logError $ "deposit expiry: orphan hold on booking " <> bookingId.getId <> " released to the wallet"
    Wallet.voidHolds "booking deposit released (orphan)" holds

buildLocalCancellationReason :: (MonadFlow m) => DRB.Booking -> m SBCR.BookingCancellationReason
buildLocalCancellationReason booking = do
  now <- getCurrentTime
  pure $
    SBCR.BookingCancellationReason
      { bookingId = booking.id,
        rideId = Nothing,
        merchantId = Just booking.merchantId,
        distanceUnit = booking.distanceUnit,
        source = SBCR.ByApplication,
        reasonCode = Nothing,
        reasonStage = Nothing,
        additionalInfo = Just "Booking never staffed past its booking-deposit grace window",
        driverCancellationLocation = Nothing,
        faultParty = Nothing,
        driverDistToPickup = Nothing,
        riderId = Just booking.riderId,
        riderAcknowledgedAt = Nothing,
        createdAt = now,
        updatedAt = now
      }
