{-
  SharedLogic.RiderPayment.BeforeConfirm

  The Charges a booking must fund BEFORE its Beckn confirm leaves, whatever their purpose. Today two
  purposes can be timed BeforeConfirm by a city's policy (SharedLogic.RiderPayment.Policy): the
  booking deposit of a scheduled ride, and the fare of a rider paying at a booth terminal (the
  platform's slice, prepaid). Both are booking-owned Charges (anchored on the booking, see
  SharedLogic.RiderPayment.Charge). Nothing here knows which; a purpose contributes its amount and
  its hold spec and the lifecycle is the same:

    confirm      'planAtConfirm': plan every BeforeConfirm Charge, authorize it. The wallet covers it
                 -> held; short -> awaiting funds, the booking is marked requiresPaymentBeforeConfirm
                 and its expiry deadline is set
    on_init      'authorizeAtOnInit': authorize again (a top-up may have landed, a prepaid amount is
                 re-sized now that the fare breakup exists). All held -> the caller sends the confirm;
                 else a pushed rail (the booth terminal) gets its order now and the app's rail waits
                 for the rider to ask ('topUp')
    top-up       'onOrderStatus': the webhook credits the order, re-authorizes, and on held sends the
                 withheld confirm (SharedLogic.RiderPayment.WithheldConfirm)
    booking ends SharedLogic.RiderPayment.Charge.unwind returns them with every other Charge of the
                 booking; 'retireReplacedBooking' moves them to a replacement booking instead
    expiry       'expireOrRepair': a never-staffed booking past its grace is cancelled BAP-locally

  Expiry is never derived on read (an age-based predicate frees money mid-trip): only the deadline
  job, the on-read confirm-TTL repair or a terminal handler ends a hold.
-}
module SharedLogic.RiderPayment.BeforeConfirm
  ( BeforeConfirmFlow,
    HoldFlow,
    SyncFlow,

    -- * The Charges
    charges,
    pendingCharges,
    hasUnfunded,
    policyFor,
    holdSpecOf,

    -- * Planning and authorizing
    PlanOutcome (..),
    planAtConfirm,
    authorizeAtOnInit,

    -- * Topping up
    TopUpResult (..),
    topUp,

    -- * The money landing
    syncLatestOrders,
    reconcile,
    onOrderStatus,
    resumeIfWithheld,
    resumeConfirm,

    -- * Ending
    isUnpaidAbandon,
    Carry (..),
    retireReplacedBooking,
    expireOrRepair,
    releaseOrphan,
  )
where

import qualified Domain.SharedLogic.Cancel as SharedCancel
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import Environment (Flow)
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Transfer as Fields
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import qualified SharedLogic.CallFRFSBPP as CallFRFSBPP
import SharedLogic.JobScheduler
import SharedLogic.OneShotAssignTimer (StepTimer)
import qualified SharedLogic.Payment as SPayment
import SharedLogic.RiderPayment.Charge (Charge)
import qualified SharedLogic.RiderPayment.Charge as Charge
import SharedLogic.RiderPayment.Policy (ChargePolicy (..))
import qualified SharedLogic.RiderPayment.Policy as Policy
import qualified SharedLogic.RiderPayment.Purpose.RideFare as RideFare
import qualified SharedLogic.RiderPayment.TopUp as TopUp
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import qualified SharedLogic.RiderPayment.WithheldConfirm as WithheldConfirm
import Storage.Beam.Payment ()
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Metrics (HasBAPMetrics)
import qualified UrlShortner.Common as UrlShortner

type BeforeConfirmFlow m r = (CacheFlow m r, EsqDBFlow m r, Finance.HasActorInfo m r, MonadMask m)

-- | Authorizing (which may fund a shortfall) and scheduling the expiry.
type HoldFlow m r c = Charge.ScheduleFlow m r c

-- | The constraints SharedLogic.Payment.syncOrderStatus carries, for the paths that reconcile an order.
type SyncFlow m r c =
  ( HoldFlow m r c,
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

-- | The purposes a city's policy may time BeforeConfirm.
candidatePurposes :: [RC.ChargePurpose]
candidatePurposes = [RC.BookingDeposit, RC.RideFare]

-- ---------------------------------------------------------------------------
-- The Charges
-- ---------------------------------------------------------------------------

-- | The booking's Charges funded before confirm: the ones it owns.
charges :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> m [Charge]
charges booking = filter (.bookingOwned) <$> Charge.chargesOf booking

-- | Those still waiting for money.
pendingCharges :: (BeforeConfirmFlow m r) => DRB.Booking -> m [Charge]
pendingCharges booking = do
  all' <- charges booking
  filterM (fmap unfunded . Charge.currentStatus booking) all'
  where
    unfunded = \case
      Charge.Planned -> True
      Charge.AwaitingFunds _ -> True
      _ -> False

hasUnfunded :: (BeforeConfirmFlow m r) => DRB.Booking -> m Bool
hasUnfunded booking = not . null <$> pendingCharges booking

-- | A Charge collected before confirm is always platform-collected.
policyFor :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> RC.ChargePurpose -> m ChargePolicy
policyFor booking purpose = Policy.resolve $ Policy.inputFor booking purpose True

-- | The hold a BeforeConfirm Charge places: one booking-keyed hold of its amount.
holdSpecOf :: Charge -> Charge.HoldSpec
holdSpecOf charge = case charge.purpose of
  RC.BookingDeposit -> Charge.DepositHold charge.amount
  _ -> Charge.PrepaidFareHold charge.amount

-- | What a purpose would collect before confirm for this booking, from the quote the rider accepted.
--   Nothing = nothing to collect (or the client cannot pay it).
plannedAmountFor :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> DQuote.Quote -> Maybe Bool -> RC.ChargePurpose -> m (Maybe HighPrecMoney)
plannedAmountFor booking quote supportsBookingDeposit = \case
  -- the deposit the BPP quoted, on a client that can pay it
  RC.BookingDeposit -> pure $ if supportsBookingDeposit == Just True then mfilter (> 0) quote.bookingDeposit else Nothing
  RC.RideFare -> mfilter (> 0) . Just <$> RideFare.prepaidAmount booking
  _ -> pure Nothing

-- ---------------------------------------------------------------------------
-- Planning and authorizing
-- ---------------------------------------------------------------------------

data PlanOutcome = PlanOutcome
  { -- | some Charge still waits for money: the confirm is withheld
    awaitingFunds :: Bool,
    -- | the deposit planned, for the booking row and the BPP
    depositAmount :: Maybe HighPrecMoney,
    -- | how long the rider has to fund the Charges, from the booking's creation: the longest grace
    --   among them (0 when nothing is collected before confirm)
    payWindowSeconds :: Int
  }

-- | At confirm: plan and authorize every Charge the city's policy times BeforeConfirm. A reserve that
--   throws is treated as unfunded (the deadline job still ends the booking).
planAtConfirm :: (HoldFlow m r c) => StepTimer m -> DRB.Booking -> DQuote.Quote -> Maybe Bool -> m PlanOutcome
planAtConfirm timer booking quote supportsBookingDeposit = do
  planned <- fmap catMaybes . forM candidatePurposes $ \purpose -> do
    let step name = show purpose <> "." <> name :: Text
    policy <- timer (step "policy") $ policyFor booking purpose
    if not (policy.enabled && policy.timing == RC.BeforeConfirm)
      then pure Nothing
      else
        timer (step "amount") (plannedAmountFor booking quote supportsBookingDeposit purpose) >>= \case
          Nothing -> pure Nothing
          Just amount -> do
            charge <- timer (step "saveCharge") $ ensureCharge booking purpose amount policy
            res <- timer (step "reserve") . withTryCatch "beforeConfirm:reserve" $ reserve booking policy charge
            awaiting <- case res of
              Right held -> pure (not held)
              Left err -> do
                logError $ "before-confirm charge " <> charge.id.getId <> " (" <> show purpose <> ") could not be reserved at confirm for " <> booking.id.getId <> "; treating as unfunded: " <> show err
                scheduleExpiry charge booking policy False
                pure True
            pure (Just (purpose, amount, awaiting, policy.graceSeconds))
  pure
    PlanOutcome
      { awaitingFunds = or [a | (_, _, a, _) <- planned],
        depositAmount = listToMaybe [amt | (RC.BookingDeposit, amt, _, _) <- planned],
        payWindowSeconds = maximum (0 : [g | (_, _, _, g) <- planned])
      }

-- | At on_init: authorize the pending Charges again (a top-up may have landed in between; a prepaid
--   fare is re-sized now that the fare breakup exists). True when every Charge is held and the confirm
--   may go. A Charge still short whose rail is pushed (the booth terminal) gets its order now.
authorizeAtOnInit :: DRB.Booking -> Flow Bool
authorizeAtOnInit booking = do
  pending <- pendingCharges booking
  results <- forM pending $ \charge0 -> do
    policy <- policyFor booking charge0.purpose
    charge <- resize charge0
    held <- reserve booking policy charge
    unless held $
      when (TopUp.isPushedRail booking.paymentInstrument) $
        void $ topUp booking charge False
    pure held
  pure (and results)
  where
    resize charge = case charge.purpose of
      RC.RideFare -> do
        amount <- RideFare.prepaidAmount booking
        if amount /= charge.amount && amount > 0
          then Charge.setAmount charge amount
          else pure charge
      _ -> pure charge

ensureCharge :: (Charge.ChargeFlow m r) => DRB.Booking -> RC.ChargePurpose -> HighPrecMoney -> ChargePolicy -> m Charge
ensureCharge booking purpose amount policy =
  Charge.plan
    Charge.PlanInput
      { booking,
        rideId = Nothing,
        purpose,
        amount,
        currency = booking.estimatedTotalFare.currency,
        policy,
        expiresAt = Just (addUTCTime (fromIntegral policy.graceSeconds) booking.createdAt)
      }

-- | Authorize a BeforeConfirm Charge and set its expiry. True when held.
reserve :: (HoldFlow m r c) => DRB.Booking -> ChargePolicy -> Charge -> m Bool
reserve booking policy charge = do
  res <-
    Charge.authorize
      Charge.AuthorizeInput
        { charge,
          policy,
          booking,
          holdSpec = holdSpecOf charge,
          -- the rider pays a pay-now order when asked; nothing is charged to a card here
          funding = Nothing
        }
  case res.outcome of
    Charge.Held -> True <$ scheduleExpiry charge booking policy True
    Charge.AwaitingFundsOf _ -> False <$ scheduleExpiry charge booking policy False
    other -> do
      logError $ "before-confirm charge " <> charge.id.getId <> " for " <> booking.id.getId <> " authorized as " <> show other <> "; it is wallet-funded before confirm"
      pure True

-- | One expiry decision per Charge. Held: anchored on the ride's start plus the hold grace (a booking
--   that got a driver never expires on age). Unfunded: the pay grace from the booking's creation.
scheduleExpiry :: (HoldFlow m r c) => Charge -> DRB.Booking -> ChargePolicy -> Bool -> m ()
scheduleExpiry charge booking policy held = do
  now <- getCurrentTime
  let fireIn =
        if held
          then max (fromIntegral policy.holdGraceSeconds) (diffUTCTime (addUTCTime (fromIntegral policy.holdGraceSeconds) booking.startTime) now)
          else fromIntegral policy.graceSeconds
  Charge.scheduleDeadline charge booking ChargeExpiry fireIn

-- ---------------------------------------------------------------------------
-- Topping up
-- ---------------------------------------------------------------------------

data TopUpResult
  = CoveredByBalance
  | OrderReady Payment.CreateOrderResp
  | OrderProcessing
  | OrderUnavailable
  | PayWindowClosed

-- | Fund a Charge: hold it from the balance if it now covers it, otherwise a pay-now order for the
--   shortfall on the rail the rider's instrument names. Returns the available balance too.
topUp :: DRB.Booking -> Charge -> Bool -> Flow (TopUpResult, HighPrecMoney)
topUp booking charge isMockPayment = do
  policy <- policyFor booking charge.purpose
  available <- Wallet.availableBalance booking.merchantId booking.merchantOperatingCityId booking.riderId
  held <- reserve booking policy charge
  if held
    then do
      logInfo $ "before-confirm charge " <> charge.id.getId <> " secured from balance, no order needed: " <> booking.id.getId
      pure (CoveredByBalance, available)
    else do
      latest <- listToMaybe <$> Charge.ordersOf booking charge
      let (paidInFlight, _) = TopUp.attemptVerdict latest
      if paidInFlight
        then do
          logInfo $ "before-confirm order already CHARGED for " <> booking.id.getId <> "; fulfilment in flight"
          pure (OrderProcessing, available)
        else do
          rider <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
          outcome <-
            TopUp.mintPayNowOrder
              TopUp.PayNowRequest
                { rider,
                  merchantId = booking.merchantId,
                  merchantOperatingCityId = booking.merchantOperatingCityId,
                  currency = charge.currency,
                  purpose = charge.purpose,
                  paymentInstrument = booking.paymentInstrument,
                  dashboardAgentId = booking.dashboardAgentId,
                  chargeRef = booking.id.getId,
                  amount = max 0 (charge.amount - available),
                  isMockPayment,
                  -- while unfunded, the Charge's deadline is its pay window
                  payWindowDeadline = charge.row.scheduledFor,
                  orderExpiryMinutes = policy.orderExpiryMinutes
                }
          case outcome of
            TopUp.PayNowReady resp -> do
              -- a pushed order is paid on the terminal: the app learns of it by polling, so the
              -- order's link is kept on the booking and the gateway is polled until it answers
              when (TopUp.isPushedRail booking.paymentInstrument) $ do
                whenJust (resp.payment_links >>= (.web)) $ \url ->
                  QRB.updatePaymentInfo booking.id booking.estimatedFare booking.discount booking.estimatedTotalFare (Just (showBaseUrl url))
                latestNow <- listToMaybe <$> Charge.ordersOf booking charge
                whenJust latestNow $ \o -> fork "beforeConfirm:pollPushedOrder" $ pollUntilTerminal booking o.id
              pure (OrderReady resp, available)
            TopUp.PayNowInFlight -> pure (OrderProcessing, available)
            TopUp.PayNowUnavailable -> pure (OrderUnavailable, available)
            TopUp.PayNowWindowClosed -> pure (PayWindowClosed, available)

-- | A terminal has no app to poll for it: ask the gateway every 10 s until the order is final (or 20
--   attempts). The deadline job ends the booking if the order never lands.
pollUntilTerminal :: DRB.Booking -> Id DOrder.PaymentOrder -> Flow ()
pollUntilTerminal booking orderId = go (1 :: Int)
  where
    go attempt = when (attempt <= 20) $ do
      liftIO $ threadDelay (10 * 1000000)
      mbOrder <- QOrder.findById orderId
      case mbOrder of
        Nothing -> logError $ "pushed order poll: order " <> orderId.getId <> " not found"
        Just order
          | TopUp.isDeadOrder order.status || order.status == Payment.CHARGED -> logInfo $ "pushed order poll: order " <> orderId.getId <> " final at " <> show order.status
          | otherwise -> do
            res <- withTryCatch "beforeConfirm:pollPushedOrder" $ SPayment.syncOrderStatus (onOrderStatus False orderId) booking.merchantId booking.riderId order
            case res of
              Left err -> logError ("pushed order poll error for " <> orderId.getId <> ": " <> show err) >> go (attempt + 1)
              Right statusResp -> do
                resolved <- DPayment.getTransactionStatus statusResp
                if TopUp.isDeadOrder resolved || resolved == Payment.CHARGED
                  then logInfo $ "pushed order poll: order " <> orderId.getId <> " resolved to " <> show resolved
                  else go (attempt + 1)

-- ---------------------------------------------------------------------------
-- The money landing
-- ---------------------------------------------------------------------------

-- | Reconcile the latest pay-now order of every BeforeConfirm Charge with the gateway (the deposit
--   endpoints call this before answering).
syncLatestOrders :: (SyncFlow m r c) => DRB.Booking -> m ()
syncLatestOrders booking = do
  cs <- charges booking
  forM_ cs $ \charge -> do
    mbLatest <- listToMaybe <$> Charge.ordersOf booking charge
    whenJust mbLatest $ \order ->
      unless (TopUp.isDeadOrder order.status || order.status == Payment.CHARGED) $ do
        eitherResult <- withTryCatch "beforeConfirm:syncOrder" $ SPayment.syncOrderStatus (onOrderStatus False order.id) booking.merchantId booking.riderId order
        case eitherResult of
          Left err -> logError $ "before-confirm order sync for " <> order.id.getId <> " errored: " <> show err
          Right statusResp -> do
            resolvedStatus <- DPayment.getTransactionStatus statusResp
            logInfo $ "before-confirm order sync: " <> order.id.getId <> " at " <> show resolvedStatus

-- | Honour a payment made on any live order before deciding anything terminal (the deadline job and
--   on_cancel call this first). A superseded order can still be CHARGED, so every non-dead order is synced.
reconcile :: (SyncFlow m r c) => Bool -> DRB.Booking -> m ()
reconcile suppressConfirm booking = do
  cs <- charges booking
  forM_ cs $ \charge -> do
    orders <- filter (\o -> not (TopUp.isDeadOrder o.status)) <$> Charge.ordersOf booking charge
    forM_ orders $ \order ->
      void . withTryCatch "beforeConfirm:reconcile" $
        SPayment.syncOrderStatus (onOrderStatus suppressConfirm order.id) booking.merchantId booking.riderId order

-- | What a CHARGED order calls for, decided under the fulfil lock and acted on after it.
data PaidAction
  = SettleTerminal DRB.Booking
  | Fulfilled (Maybe (Id DP.Person))

-- | The webhook landing of a pay-now order of a BeforeConfirm Charge. CHARGED: credit the wallet,
--   hold the Charge, send the withheld confirm once every Charge is held; a booking that already
--   ended gets the money back instead. A failed transaction leaves the order payable (a retry on it
--   can still be CHARGED); only a dead order closes it.
onOrderStatus :: (SyncFlow m r c) => Bool -> Id DOrder.PaymentOrder -> SPayment.FulfillmentStatusHandler m
onOrderStatus suppressConfirm orderId paymentStatusResp = do
  status <- DPayment.getTransactionStatus paymentStatusResp
  case status of
    Payment.CHARGED -> settleCharged
    _ -> do
      when (TopUp.isDeadOrder status) $ TopUp.markTopUpFailed orderId (Just (show status))
      pure (DPayment.FulfillmentPending, Nothing, Nothing)
  where
    -- the booking the order names, and its BeforeConfirm Charge on the order's gateway configuration
    chargeOfOrder order booking = do
      cs <- charges booking
      pure $ find (\c -> Just (TopUp.serviceTypeFor c.purpose booking.paymentInstrument) == order.paymentServiceType) cs

    settleCharged = do
      order <- QOrder.findById orderId >>= fromMaybeM (PaymentOrderNotFound orderId.getId)
      bookingIdText <- order.domainEntityId & fromMaybeM (InvalidRequest "before-confirm order has no domainEntityId")
      let bookingId = Id bookingIdText :: Id DRB.Booking
      action <- WithheldConfirm.withFulfilLock bookingId $ creditAndDecide order bookingId
      case action of
        SettleTerminal bookingNow -> do
          Charge.unwind bookingNow
          pure (DPayment.FulfillmentRefundInitiated, Just bookingIdText, Nothing)
        Fulfilled mbConfirmFor -> do
          whenJust mbConfirmFor $ WithheldConfirm.send bookingId
          pure (DPayment.FulfillmentSucceeded, Just bookingIdText, Nothing)

    creditAndDecide order bookingId = do
      booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
      charge <- chargeOfOrder order booking >>= fromMaybeM (InvalidRequest $ "Booking " <> bookingId.getId <> " has no before-confirm charge for order " <> order.id.getId)
      policy <- policyFor booking charge.purpose
      landed <- Charge.onTopUpCharged charge booking policy (holdSpecOf charge) order
      case landed of
        Left bookingNow -> pure (SettleTerminal bookingNow)
        Right outcome -> do
          let secured = outcome == Charge.Held
          when secured $ scheduleExpiry charge booking policy True
          unless secured $ logInfo $ "before-confirm payment credited for " <> bookingId.getId <> " but still short of charge " <> charge.id.getId
          allFunded <- null <$> pendingCharges booking
          alreadyTriggered <- WithheldConfirm.isTriggered bookingId
          if not suppressConfirm && allFunded && not alreadyTriggered && booking.status == DRB.NEW
            then do
              void $ booking.bppBookingId & fromMaybeM (InvalidRequest $ "Before-confirm charge paid but on_init not yet processed for " <> bookingId.getId <> "; deferring confirm")
              claimed <- WithheldConfirm.claim bookingId
              pure (Fulfilled (if claimed then Just booking.riderId else Nothing))
            else pure (Fulfilled Nothing)

-- | Every Charge held on a withheld booking means the confirm can go: a poll from the app is a trigger too.
resumeIfWithheld :: (SyncFlow m r c) => DRB.Booking -> m ()
resumeIfWithheld booking =
  when (booking.requiresPaymentBeforeConfirm && booking.status == DRB.NEW) $ do
    funded <- null <$> pendingCharges booking
    triggered <- WithheldConfirm.isTriggered booking.id
    when (funded && not triggered) $ fork "beforeConfirm:resumeConfirm" $ WithheldConfirm.resume booking.id

-- | Resume the withheld confirm of a booking whose Charges are held.
resumeConfirm :: (WithheldConfirm.SendFlow m r c) => Id DRB.Booking -> m ()
resumeConfirm = WithheldConfirm.resume

-- ---------------------------------------------------------------------------
-- Ending
-- ---------------------------------------------------------------------------

-- | A rider who cancels while a before-confirm Charge is still unpaid simply left the pay screen: no
--   fee, no push. Lives on the Charge so Beckn handlers can ask without importing this module.
isUnpaidAbandon :: (Charge.ChargeFlow m r) => DRB.Booking -> SBCR.CancellationSource -> m Bool
isUnpaidAbandon = Charge.isUnpaidAbandon

-- | How strictly the old booking's Charges must follow it to the new booking.
data Carry
  = -- | a failed move is logged and the booking is retired anyway (reallocation)
    BestEffort
  | -- | a failed move fails the retirement, which the caller retries (reschedule: never collected twice)
    MustMove
  deriving (Eq, Show)

-- | A booking another booking took over: its booking-owned Charges move to the new booking, it ends
--   in the given status, its ride, if any, is cancelled, and whatever it still carries (the ride's
--   fare hold and card authorisation; a Charge that could not move) is unwound.
retireReplacedBooking :: (Charge.RefundFlow m r c) => Carry -> DRB.BookingStatus -> DRB.Booking -> DRB.Booking -> Maybe DRide.Ride -> m ()
retireReplacedBooking carry status oldBooking newBooking mbRide = do
  let move = do
        cs <- charges oldBooking
        forM_ cs $ \charge -> Charge.rekey charge oldBooking newBooking
  case carry of
    MustMove -> move
    BestEffort -> void $ withTryCatch "reallocation:rekeyBeforeConfirm" move
  void $ QRB.updateStatus oldBooking.riderId oldBooking.id status
  whenJust mbRide $ \ride -> void $ QRide.updateStatus ride.id DRide.CANCELLED
  Charge.unwind oldBooking

-- | Resolve a booking with BeforeConfirm Charges that was never staffed: cancel it BAP-locally and
--   give the money back. The grace anchors on the ride's start when a hold was ever placed, on the
--   booking's creation otherwise; the longest grace among the Charges applies. True when this call
--   repaired the booking.
expireOrRepair :: (Charge.RefundFlow m r c) => DRB.Booking -> m Bool
expireOrRepair booking = do
  now <- getCurrentTime
  cs <- charges booking
  mbRide <- QRide.findActiveByRBId booking.id
  graceEnds <- forM cs $ \charge -> do
    policy <- policyFor booking charge.purpose
    pure $
      if Charge.everHeld charge
        then addUTCTime (fromIntegral policy.holdGraceSeconds) booking.startTime
        else addUTCTime (fromIntegral policy.graceSeconds) booking.createdAt
  let repairable =
        not (null cs)
          && booking.status `elem` [DRB.NEW, DRB.CONFIRMED]
          && isNothing mbRide
          && maximum graceEnds < now
  if not repairable
    then do
      logInfo $ "before-confirm expiry: booking " <> booking.id.getId <> " not repairable; status=" <> show booking.status <> " activeRide=" <> show (isJust mbRide) <> " graceEnds=" <> show graceEnds
      pure False
    else do
      outcome <- withTryCatch "beforeConfirm:expiry:cancellationLock" $ do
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
          logInfo $ "before-confirm expiry: repair skipped for " <> booking.id.getId <> "; cancellation in progress elsewhere: " <> show err
          pure False
        Right False -> do
          logInfo $ "before-confirm expiry: repair skipped for " <> booking.id.getId <> "; it was assigned or settled meanwhile"
          pure False
        Right True -> do
          refunded <- withTryCatch "beforeConfirm:expiry:return" $ Charge.unwind booking
          case refunded of
            Left err -> logError $ "booking " <> booking.id.getId <> " is cancelled but its before-confirm charges could not be returned; settle them manually: " <> show err
            Right () -> logInfo $ "before-confirm expiry: repaired never-staffed booking " <> booking.id.getId <> " and returned its charges"
          pure True

-- | Holds whose booking row never materialised: release them to the wallet (nothing to refund).
releaseOrphan :: (BeforeConfirmFlow m r) => Id DRB.Booking -> m ()
releaseOrphan bookingId =
  forM_ [Charge.depositHoldRefType, Charge.prepaidFareHoldRefType] $ \refType -> do
    holds <- Wallet.findHolds refType bookingId.getId
    unless (null holds) $ do
      logError $ "before-confirm expiry: orphan " <> refType <> " hold on booking " <> bookingId.getId <> " released to the wallet"
      Wallet.voidHolds "released (orphan booking)" holds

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
        additionalInfo = Just "Booking never staffed past its payment grace window",
        driverCancellationLocation = Nothing,
        faultParty = Nothing,
        driverDistToPickup = Nothing,
        riderId = Just booking.riderId,
        riderAcknowledgedAt = Nothing,
        createdAt = now,
        updatedAt = now
      }
