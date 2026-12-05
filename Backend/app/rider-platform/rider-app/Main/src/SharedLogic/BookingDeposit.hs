{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

-- | Booking-fee money logic. Every balance read, hold, capture, release and refund for the
--   booking fee goes through this module; callers never touch the ledger directly.
--
--   The model, in one paragraph: the fee is a refundable deposit, not fare. It is held as a
--   PENDING ledger entry against the rider's existing OwnerLiability account, which moves no
--   balances (transferPending calls createEntry, not createEntryWithBalanceUpdate). Spendable
--   balance is therefore @account.balance - sum of PENDING holds@. A hold stops counting only
--   when it stops being PENDING, which only BookingDepositExpiry, the on-read repair
--   (handleConfirmTtlExpiry in Domain.Action.UI.Booking), or a terminal handler can cause.
--   Expiry is deliberately NOT derived on read: an age-based
--   predicate frees money mid-trip (startTime is search time for immediate rides and
--   TRIP_ASSIGNED is not terminal), and an age-plus-never-staffed predicate is non-monotone,
--   so a late driver assignment revives a hold after the money was already re-spent.
module SharedLogic.BookingDeposit
  ( bookingDepositHoldRefType,
    bookingDepositTopupRefType,
    bookingDepositRefundRefType,
    getAvailableBalance,
    findHolds,
    depositHoldState,
    bookingDepositFulfilLockKey,
    withBookingDepositFulfilLock,
    whenWithBookingDepositFulfilLock,
    bookingDepositFulfilTriggeredKey,
    isBookingDepositConfirmTriggered,
    claimBookingDepositConfirm,
    releaseBookingDepositConfirm,
    depositAttemptVerdict,
    isDeadDepositOrder,
    isFailedDepositAttempt,
    reserveBookingDeposit,
    rekeyBookingDepositHold,
    DepositCarry (..),
    retireReplacedBooking,
    decideAndSecureBookingDeposit,
    creditAndSecureBookingDeposit,
    CreditOutcome (..),
    FeeDecision (..),
    ReserveResult (..),
    hasCreditForOrder,
    captureBookingDeposit,
    releaseHolds,
    refundBookingDeposit,
    creditRiderBalance,
    depositTopupAccount,
    expireOrRepairBookingDeposit,
    holdGraceSeconds,
    unpaidFeeGraceSeconds,
    depositOrderExpiryMinutes,
    depositOrderExpiryMinutesFor,
    isUnpaidDepositAbandon,
  )
where

import qualified Data.HashMap.Strict as HM
import qualified Domain.SharedLogic.Cancel as SharedCancel
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingPayment as DBP
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RefundRequest as DRefundRequest
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Kernel.External.Notification as Notification
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.External.Types (SchedulerFlow, SchedulerType, ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Account.Service as Account
import qualified Lib.Finance.Balance as FinanceBalance
import Lib.Finance.Domain.Types.Account (Account, CounterpartyType (..))
import qualified Lib.Finance.Domain.Types.Account as Fields
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Domain.Types.Transfer as DT
import Lib.Finance.FinanceM
import qualified Lib.Finance.Ledger.Service as Ledger
import qualified Lib.Finance.Storage.Queries.Transfer as QTransfer
import qualified Lib.Finance.Transfer.Inbound as Inbound
import Lib.Finance.Transfer.Rail (TransferOutcome (OutcomeSucceeded))
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.PaymentTransaction as Fields
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as QPaymentTransaction
import qualified Lib.Payment.Storage.HistoryQueries.Refunds as HQRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.BookingDepositLedger
import qualified SharedLogic.Finance.Rails as FinanceRails
import qualified SharedLogic.Finance.RidePayment as RidePayment
import SharedLogic.JobScheduler
import qualified SharedLogic.Payment as SPayment
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.BookingPayment as QBookingPayment
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RefundRequest as QRefundRequest
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Notifications as Notify

bookingDepositHoldRefType, bookingDepositTopupRefType :: Text
bookingDepositHoldRefType = "BOOKING_DEPOSIT_HOLD"
bookingDepositTopupRefType = "BOOKING_DEPOSIT_TOPUP"

type DepositFlow m r = (CacheFlow m r, EsqDBFlow m r, HasActorInfo m r, MonadMask m)

type DepositHoldFlow m r =
  ( DepositFlow m r,
    SchedulerFlow r,
    HasField "schedulerType" r SchedulerType,
    HasField "blackListedJobs" r [Text]
  )

-- | How long after booking.startTime a NEVER-STAFFED booking's fee hold is expired by
--   BookingDepositExpiry. Holds on bookings that actually got a driver never expire on age.
holdGraceSeconds :: Int
holdGraceSeconds = 600

unpaidFeeGraceSeconds :: Int
unpaidFeeGraceSeconds = 1200

-- | Payable window of a deposit order at the gateway.
depositOrderExpiryMinutes :: Int
depositOrderExpiryMinutes = 30

-- | Gateway payable window for an order minted now, in whole minutes (at least one): it closes by the time
--   the unpaid booking's expiry job runs, so no payment can land on a booking already being cancelled.
--   Nothing once the pay window has closed (a one-minute order would then outlive the expiry job).
depositOrderExpiryMinutesFor :: UTCTime -> UTCTime -> Maybe Int
depositOrderExpiryMinutesFor bookingCreatedAt now =
  let deadline = addUTCTime (fromIntegral (unpaidFeeGraceSeconds - 60)) bookingCreatedAt
      secondsLeft = floor (diffUTCTime deadline now) :: Int
   in if secondsLeft <= 0 then Nothing else Just (max 1 (min depositOrderExpiryMinutes (secondsLeft `div` 60)))

-- | Spendable balance via the kernel's breakdown: ledger balance minus every PENDING
--   hold debiting the account (deposit holds and in-flight deposit-refund legs are the
--   only such entries on a rider wallet), floored at zero.
getAvailableBalance ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity -> -- the booking's city: its rider class config applies
  Id DP.Person ->
  m HighPrecMoney
getAvailableBalance merchantOperatingCityId riderId = do
  mbAcc <- RidePayment.getWalletAccountByOwner RIDER riderId.getId
  case mbAcc of
    Nothing -> pure 0
    Just acc -> do
      breakdown <- FinanceBalance.getBalanceAmountsWith [] merchantOperatingCityId.getId acc []
      pure breakdown.available

hasCreditForOrder :: (CacheFlow m r, EsqDBFlow m r) => Text -> m Bool
hasCreditForOrder referenceId = not . null <$> Ledger.getEntriesByReference bookingDepositTopupRefType referenceId

mkCtx :: Id DP.Person -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> FinanceCtx
mkCtx riderId merchantId merchantOpCityId referenceId =
  RidePayment.buildRiderFinanceCtx
    merchantId.getId
    merchantOpCityId.getId
    INR
    True
    riderId.getId
    referenceId
    Nothing
    Nothing
    Nothing

rekeyBookingDepositHold ::
  DepositHoldFlow m r =>
  DRB.Booking ->
  DRB.Booking ->
  m ()
rekeyBookingDepositHold oldBooking newBooking =
  whenJust newBooking.bookingDepositAmount $ \fee ->
    withRiderFeeLock oldBooking.riderId $ do
      oldHolds <- findHolds oldBooking.id
      if null oldHolds
        then logError $ "Booking deposit rekey: old booking " <> oldBooking.id.getId <> " holds no deposit; placing none on " <> newBooking.id.getId
        else do
          holdBookingDeposit_ newBooking fee
          voided <- withTryCatch "rekeyBookingDepositHold:releaseOldHold" $ releaseHolds_ oldBooking.id
          case voided of
            Left err -> do
              releaseHolds_ newBooking.id
              throwError . InternalError $ "Booking deposit rekey could not release the old hold for " <> oldBooking.id.getId <> ": " <> show err
            Right () -> pure ()
      -- Move, not copy, and repoint each order: the payment handler resolves the booking from the order,
      -- so a payment on a carried order must land on the new booking, and the old one keeps nothing to refund.
      -- PENDING and FAILED too: a superseded order can still be CHARGED.
      rows <- filter (\r -> r.status `elem` [DBP.SUCCESS, DBP.PENDING, DBP.FAILED]) <$> QBookingPayment.findAllByBookingIdAndServiceType oldBooking.id DOrder.BookingDeposit
      forM_ rows $ \row -> do
        now <- getCurrentTime
        QBookingPayment.updateByPrimaryKey row{DBP.bookingId = newBooking.id, DBP.updatedAt = now}
        QPaymentOrder.updateDomainEntityId row.paymentOrderId newBooking.id.getId

-- | How strictly the old booking's deposit must follow it to the new booking.
data DepositCarry
  = -- | A failed move is logged and the booking is retired anyway (reallocation).
    DepositBestEffort
  | -- | A failed move fails the retirement, which the caller retries (reschedule: never a second deposit).
    DepositMustMove
  deriving (Eq, Show)

-- | A booking another booking took over (a reallocation, or a rider reschedule): its booking deposit
-- (hold and payments) moves to the new booking, it ends in the given status, and its ride, if any,
-- is cancelled.
retireReplacedBooking :: DepositHoldFlow m r => DepositCarry -> DRB.BookingStatus -> DRB.Booking -> DRB.Booking -> Maybe (Id DRide.Ride) -> m ()
retireReplacedBooking depositCarry status oldBooking newBooking mbRideId = do
  case depositCarry of
    DepositMustMove -> rekeyBookingDepositHold oldBooking newBooking
    DepositBestEffort -> void $ withTryCatch "reallocation:rekeyBookingDepositHold" $ rekeyBookingDepositHold oldBooking newBooking
  void $ QRB.updateStatus oldBooking.riderId oldBooking.id status
  whenJust mbRideId $ \rideId -> void $ QRide.updateStatus rideId DRide.CANCELLED

-- | Whether the fee ended up reserved against this booking.
data ReserveResult = Reserved | Insufficient
  deriving (Eq, Show)

-- | Outcome of the locked secure-or-plan decision.
data FeeDecision = FeeSecured | FeeShortfall HighPrecMoney

-- | Fee is either secured (a live hold already exists, or the balance covers it and the hold is placed right here) or the caller must fund the reported shortfall with a payment order.
decideAndSecureBookingDeposit ::
  DepositHoldFlow m r =>
  DRB.Booking ->
  HighPrecMoney ->
  m (FeeDecision, HighPrecMoney)
decideAndSecureBookingDeposit booking fee =
  withRiderFeeLock booking.riderId $ decideAndSecure_ booking fee

decideAndSecure_ ::
  DepositHoldFlow m r =>
  DRB.Booking ->
  HighPrecMoney ->
  m (FeeDecision, HighPrecMoney)
decideAndSecure_ booking fee = do
  existingHolds <- findHolds booking.id
  available <- getAvailableBalance booking.merchantOperatingCityId booking.riderId
  let shortfall = fee - available
  if not (null existingHolds)
    then pure (FeeSecured, available)
    else
      if shortfall <= 0
        then (FeeSecured, available) <$ holdBookingDeposit_ booking fee
        else pure (FeeShortfall shortfall, available)

data CreditOutcome
  = CreditedAndSecured
  | CreditedShortBy HighPrecMoney
  | CreditedBookingTerminal DRB.Booking

-- | Credit a paid order and secure the booking's deposit in ONE rider-lock section, so another live
--   booking of the same rider cannot reserve this credit in between.
creditAndSecureBookingDeposit ::
  DepositHoldFlow m r =>
  DRB.Booking ->
  DOrder.PaymentOrder ->
  m CreditOutcome
creditAndSecureBookingDeposit booking order =
  withRiderFeeLock booking.riderId $ do
    creditRiderBalance_ booking.riderId booking.merchantId booking.merchantOperatingCityId order.amount order.id.getId
    bookingNow <- QRB.findById booking.id >>= fromMaybeM (BookingDoesNotExist booking.id.getId)
    if bookingNow.status `elem` DRB.terminalBookingStatus
      then pure (CreditedBookingTerminal bookingNow)
      else case booking.bookingDepositAmount of
        Nothing -> pure CreditedAndSecured
        Just fee ->
          decideAndSecure_ booking fee <&> \case
            (FeeSecured, _) -> CreditedAndSecured
            (FeeShortfall shortfall, _) -> CreditedShortBy shortfall

reserveBookingDeposit ::
  DepositHoldFlow m r =>
  DRB.Booking ->
  HighPrecMoney ->
  m ReserveResult
reserveBookingDeposit booking fee =
  decideAndSecureBookingDeposit booking fee <&> \case
    (FeeSecured, _) -> Reserved
    (FeeShortfall _, _) -> Insufficient

holdBookingDeposit_ ::
  DepositHoldFlow m r =>
  DRB.Booking ->
  HighPrecMoney ->
  m ()
holdBookingDeposit_ booking amount = do
  let riderId = booking.riderId
      merchantId = booking.merchantId
      merchantOpCityId = booking.merchantOperatingCityId
      bookingId = booking.id
      ctx = mkCtx riderId merchantId merchantOpCityId bookingId.getId
  bookingNow <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  when (bookingNow.status `elem` DRB.terminalBookingStatus) $
    throwError $ InvalidRequest $ "Booking " <> bookingId.getId <> " is terminal; refusing to place booking fee hold"
  existingHolds <- findHolds bookingId
  if not (null existingHolds)
    then logInfo $ "Booking deposit already held for booking " <> bookingId.getId <> "; skipping duplicate hold"
    else do
      now <- getCurrentTime
      let grace = holdGraceSeconds
      let fireIn =
            max
              (fromIntegral grace)
              (diffUTCTime (addUTCTime (fromIntegral grace) booking.startTime) now)
      createJobIn @_ @'BookingDepositExpiry (Just merchantId) (Just merchantOpCityId) fireIn $
        BookingDepositExpiryJobData {bookingId = bookingId}
      result <- runFinance ctx (transferPending OwnerLiability SellerRevenue amount bookingDepositHoldRefType)
      case result of
        Left err -> throwError $ InternalError $ "Booking deposit hold failed: " <> show err
        Right (Nothing, _) -> throwError $ InternalError "Booking deposit hold produced no ledger entry"
        Right (Just entryId, _) ->
          logInfo $ "Held booking deposit " <> show amount <> " entry " <> entryId.getId <> " booking " <> bookingId.getId

bookingDepositFulfilLockKey, bookingDepositFulfilTriggeredKey :: Text -> Text
bookingDepositFulfilLockKey bookingIdText = "BookingDeposit:Fulfil:" <> bookingIdText
bookingDepositFulfilTriggeredKey bookingIdText = "BookingDeposit:FulfilTriggered:" <> bookingIdText

-- | Cross-app, like withDepositRefundLock: payments are handled by both the API server and the scheduler.
withBookingDepositFulfilLock :: (Redis.HedisFlow m r, MonadMask m, MonadFlow m) => Id DRB.Booking -> m a -> m a
withBookingDepositFulfilLock bookingId =
  Redis.withWaitAndLockMasterCloudCrossAppRedis "bookingDeposit" "waitForFulfilLock" (bookingDepositFulfilLockKey bookingId.getId) 60 10000

-- | Non-waiting variant (resumers skip when another holder is active). Only the lock calls are cross-app:
--   the work inside keeps the app prefix that KV and cache reads need.
whenWithBookingDepositFulfilLock :: (Redis.HedisFlow m r, MonadMask m, MonadFlow m) => Id DRB.Booking -> m a -> m (Either () a)
whenWithBookingDepositFulfilLock bookingId action = do
  let key = bookingDepositFulfilLockKey bookingId.getId
  locked <- Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.tryLockRedis key 60
  if locked
    then Right <$> finally action (Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.unlockRedis key)
    else pure (Left ())

isBookingDepositConfirmTriggered :: CacheFlow m r => Id DRB.Booking -> m Bool
isBookingDepositConfirmTriggered bookingId =
  Redis.runInMasterCloudRedisCellWithCrossAppRedis $
    (== Just "1") <$> Redis.get @Text (bookingDepositFulfilTriggeredKey bookingId.getId)

claimBookingDepositConfirm :: CacheFlow m r => Id DRB.Booking -> m Bool
claimBookingDepositConfirm bookingId =
  Redis.runInMasterCloudRedisCellWithCrossAppRedis $
    Redis.setNxExpire (bookingDepositFulfilTriggeredKey bookingId.getId) 3600 ("1" :: Text)

releaseBookingDepositConfirm :: CacheFlow m r => Id DRB.Booking -> m ()
releaseBookingDepositConfirm bookingId =
  Redis.runInMasterCloudRedisCellWithCrossAppRedis . void $ Redis.del (bookingDepositFulfilTriggeredKey bookingId.getId)

depositHoldState :: (CacheFlow m r, EsqDBFlow m r) => Id DRB.Booking -> m (Bool, [LE.LedgerEntry])
depositHoldState bookingId = do
  entries <- Ledger.getEntriesByReference bookingDepositHoldRefType bookingId.getId
  pure (any (\e -> e.status == LE.SETTLED) entries, filter (\e -> e.status == LE.PENDING) entries)

-- | (in flight, failed) for the latest attempt, from one read of its order. In flight: still PENDING on our
--   side but already CHARGED at the gateway, or mid-payment there (e.g. a UPI collect awaiting approval) for
--   under 5 minutes; a new sheet then would let the rider capture the order twice, and only one capture is
--   credited. Failed: still PENDING and its last transaction failed; the order stays live, since a retry on it
--   can still be CHARGED, so this is a retryable failure, not an unpaid verdict.
depositAttemptVerdict :: (CacheFlow m r, EsqDBFlow m r) => Maybe DBP.BookingPayment -> m (Bool, Bool)
depositAttemptVerdict = \case
  Just row
    | row.status == DBP.PENDING -> do
      mbOrder <- QPaymentOrder.findById row.paymentOrderId
      inFlight <- maybe (pure False) orderInFlight mbOrder
      pure (inFlight, not inFlight && maybe False (isFailedDepositAttempt . (.status)) mbOrder)
  _ -> pure (False, False)
  where
    orderInFlight order
      | order.status == Payment.CHARGED = pure True
      | order.status `elem` [Payment.STARTED, Payment.PENDING_VBV, Payment.AUTHORIZING] = do
        txns <- QPaymentTransaction.findAllByOrderId order.id
        now <- getCurrentTime
        let startedAt = fromMaybe order.updatedAt (maximumMay (mapMaybe (.dateCreated) txns))
        pure $ diffUTCTime now startedAt < 300
      | otherwise = pure False

isDeadDepositOrder :: Payment.TransactionStatus -> Bool
isDeadDepositOrder = (`elem` [Payment.CANCELLED, Payment.CLIENT_AUTH_TOKEN_EXPIRED, Payment.AUTO_REFUNDED])

isFailedDepositAttempt :: Payment.TransactionStatus -> Bool
isFailedDepositAttempt = (`elem` [Payment.AUTHENTICATION_FAILED, Payment.AUTHORIZATION_FAILED, Payment.JUSPAY_DECLINED])

findHolds :: (CacheFlow m r, EsqDBFlow m r) => Id DRB.Booking -> m [LE.LedgerEntry]
findHolds bookingId = snd <$> depositHoldState bookingId

isUnpaidDepositAbandon :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> SBCR.CancellationSource -> m Bool
isUnpaidDepositAbandon booking source
  | source /= SBCR.ByUser || isNothing booking.bookingDepositAmount || not booking.requiresPaymentBeforeConfirm || booking.status /= DRB.NEW = pure False
  | otherwise = null <$> findHolds booking.id

captureBookingDeposit ::
  DepositFlow m r =>
  DRB.Booking ->
  m HighPrecMoney
captureBookingDeposit booking =
  if isJust booking.bookingDepositAmount
    then withRiderFeeLock booking.riderId $ settleHolds_ booking.id
    else pure 0

settleHolds_ :: (CacheFlow m r, EsqDBFlow m r, HasActorInfo m r) => Id DRB.Booking -> m HighPrecMoney
settleHolds_ bookingId = do
  entries <- Ledger.getEntriesByReference bookingDepositHoldRefType bookingId.getId
  let pending = filter (\e -> e.status == LE.PENDING) entries
      settled = filter (\e -> e.status == LE.SETTLED) entries
  unless (null pending) $ do
    forM_ pending $ \e -> Ledger.settleEntry e.id
    logInfo $ "Captured " <> show (length pending) <> " booking deposit hold(s) for booking " <> bookingId.getId
  pure $ sum (map (.amount) (pending <> settled))

-- | Release by booking id alone, for the expiry job's orphan case where the booking row was never written and no rider id is to hand.
releaseHolds ::
  DepositFlow m r => Id DRB.Booking -> m ()
releaseHolds bookingId = do
  holds <- findHolds bookingId
  case holds of
    [] -> pure ()
    (entry : _) -> do
      logError $ "Orphan booking deposit hold on booking " <> bookingId.getId <> " released to wallet, not refunded"
      mbAcc <- Account.getAccount entry.fromAccountId
      case mbAcc >>= (.counterpartyId) of
        Just riderId ->
          withRiderFeeLock (Id riderId) $ releaseHolds_ bookingId
        Nothing -> do
          logError $ "Booking deposit hold on booking " <> bookingId.getId <> " has no counterparty on its account; releasing unlocked"
          releaseHolds_ bookingId

releaseHolds_ :: (CacheFlow m r, EsqDBFlow m r, HasActorInfo m r) => Id DRB.Booking -> m ()
releaseHolds_ bookingId = do
  holds <- findHolds bookingId
  unless (null holds) $ do
    forM_ holds $ \e -> Ledger.voidEntry e.id "booking deposit released"
    logInfo $ "Released " <> show (length holds) <> " booking deposit hold(s) for booking " <> bookingId.getId

-- | Platform fault: the rider gets their money back.
refundBookingDeposit ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    HasActorInfo m r,
    EsqDBReplicaFlow m r,
    ServiceFlow m r,
    EncFlow m r,
    MonadMask m,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    HasField "blackListedJobs" r [Text],
    HasFlowEnv m r '["maxNotificationShards" ::: Int]
  ) =>
  DRB.Booking ->
  m ()
refundBookingDeposit booking = do
  toSettle <- prepareDepositRefundLedger booking
  forM_ toSettle $ \pair@(_, order) -> do
    withDepositRefundCallLock order.id $ do
      mbReq <- withDepositRefundLock order.id $ claimDepositRefundAttempt booking pair
      forM_ mbReq $ \reqRow -> executeDepositRefundGateway booking reqRow pair

-- | Ledger half of refundBookingDeposit. Refuse if the deposit was already captured (fee-bearing cancellation), void the holds, post the refund legs per paid order
prepareDepositRefundLedger ::
  DepositFlow m r =>
  DRB.Booking ->
  m [(DBP.BookingPayment, DOrder.PaymentOrder)]
prepareDepositRefundLedger booking
  | isNothing booking.bookingDepositAmount = pure []
  | otherwise =
    withRiderFeeLock booking.riderId $ do
      (alreadyCaptured, holds) <- depositHoldState booking.id
      if alreadyCaptured
        then [] <$ logError ("Booking deposit for booking " <> booking.id.getId <> " is already captured; refusing to refund")
        else do
          -- Every attempt: an order is refundable because the wallet credited it (postRefundLegs checks the
          -- ledger), not because of its row status, which a concurrent payment may not have written yet.
          rows <- QBookingPayment.findAllByBookingIdAndServiceType booking.id DOrder.BookingDeposit
          if null rows
            then do
              unless (null holds) $ releaseHolds_ booking.id
              [] <$ logInfo ("Booking deposit released (no paid order to refund) for " <> booking.id.getId)
            else do
              when (length rows > 1) $
                logError $ "Booking " <> booking.id.getId <> " has " <> show (length rows) <> " payable deposit orders; refunding all"
              forM_ holds $ \e -> Ledger.voidEntry e.id "booking deposit refunded to source"
              catMaybes <$> mapM postRefundLegs rows
  where
    postRefundLegs row = do
      mbOrder <- QPaymentOrder.findById row.paymentOrderId
      case mbOrder of
        Nothing -> Nothing <$ logError ("Booking deposit order " <> row.paymentOrderId.getId <> " not found for booking " <> booking.id.getId)
        Just order -> do
          byOrder <- Ledger.getEntriesByReference bookingDepositRefundRefType order.id.getId
          if not (null byOrder)
            then pure (Just (row, order))
            else do
              -- Only money that entered the wallet may leave through it. An order refunded straight
              -- to source was never credited; refunding it here would spend another order's credit.
              credited <- hasCreditForOrder order.id.getId
              available <- getAvailableBalance booking.merchantOperatingCityId booking.riderId
              if not credited
                then Nothing <$ logDebug ("Booking deposit order " <> order.id.getId <> " was never credited; nothing to refund from the wallet")
                else
                  if available < order.amount
                    then
                      Nothing
                        <$ logError
                          ("Booking deposit refund skipped for order " <> order.id.getId <> ": available balance " <> show available <> " < refund amount " <> show order.amount <> " (credit re-spent on a live booking); ops can retry after that booking settles")
                    else do
                      QBookingPayment.updateStatusById DBP.REFUND_PENDING row.id
                      let ctx = mkCtx booking.riderId booking.merchantId booking.merchantOperatingCityId order.id.getId
                      result <- runFinance ctx $ do
                        void $ transferPending OwnerLiability BuyerExternal order.amount bookingDepositRefundRefType
                        void $ transferPending BuyerExternal BuyerAsset order.amount bookingDepositRefundRefType
                      case result of
                        Left err -> Nothing <$ logError ("Booking deposit refund ledger failed for order " <> order.id.getId <> ": " <> show err)
                        Right _ -> pure (Just (row, order))

-- | One auto-approved refund_request per deposit order, so every refund -- inline or ops-triggered -- is visible and retryable in the dashboard queue. Reuses a live APPROVED row (crash resume); leaves FAILED rows for ops (retry is an explicit /respond decision, never automatic); skips REFUNDED/REJECTED.
findOrCreateDepositRefundRequest ::
  (EsqDBFlow m r, CacheFlow m r) =>
  DRB.Booking ->
  (DBP.BookingPayment, DOrder.PaymentOrder) ->
  m (Maybe DRefundRequest.RefundRequest)
findOrCreateDepositRefundRequest booking (_row, order) = do
  existing <- filter (\r -> r.refundPurpose == DRefundRequest.BOOKING_DEPOSIT) <$> QRefundRequest.findAllByOrderId order.id
  case find (\r -> r.status `elem` [DRefundRequest.OPEN, DRefundRequest.APPROVED]) existing of
    Just live -> pure (Just live)
    Nothing
      | not (null existing) -> do
        logInfo $ "Deposit refund request for order " <> order.id.getId <> " already closed; not re-filing"
        pure Nothing
      | otherwise -> do
        mbTxn <- listToMaybe <$> QPaymentTransaction.findAllByOrderId order.id
        case mbTxn of
          Nothing -> Nothing <$ logError ("Deposit refund: no payment transaction for order " <> order.id.getId <> "; cannot file refund_request")
          Just txn -> do
            reqId <- generateGUID
            now <- getCurrentTime
            let reqRow =
                  DRefundRequest.RefundRequest
                    { id = reqId,
                      orderId = order.id,
                      transactionId = txn.id,
                      transactionAmount = order.amount,
                      currency = order.currency,
                      refundPurpose = DRefundRequest.BOOKING_DEPOSIT,
                      personId = booking.riderId,
                      requestedAmount = Just order.amount,
                      requestedRefundComponents = Nothing,
                      approvedRefundedComponents = Nothing,
                      status = DRefundRequest.APPROVED,
                      code = DRefundRequest.RefundRequestCode "BOOKING_DEPOSIT_REFUND",
                      description = "Booking deposit refund to source (platform fault)",
                      responseDescription = Nothing,
                      evidenceS3Path = Nothing,
                      deductFromDriver = Nothing,
                      refundsAmount = Just order.amount,
                      refundsId = Nothing,
                      refundsTries = 1,
                      merchantId = booking.merchantId,
                      merchantOperatingCityId = booking.merchantOperatingCityId,
                      createdAt = now,
                      updatedAt = now
                    }
            QRefundRequest.create reqRow
            pure (Just reqRow)

-- | Run under withDepositRefundLock: returns the request only to the one caller that may call the gateway.
claimDepositRefundAttempt ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    EncFlow m r,
    HasActorInfo m r,
    MonadMask m,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    HasField "blackListedJobs" r [Text]
  ) =>
  DRB.Booking ->
  (DBP.BookingPayment, DOrder.PaymentOrder) ->
  m (Maybe DRefundRequest.RefundRequest)
claimDepositRefundAttempt booking pair = do
  mbReq <- findOrCreateDepositRefundRequest booking pair
  case mbReq of
    Nothing -> pure Nothing
    Just req
      | isJust req.refundsId -> Nothing <$ logInfo ("Deposit refund request " <> req.id.getId <> " already has a gateway attempt; not calling again")
      | otherwise -> do
        claimed <- claimDepositRefundCall req.id.getId
        if claimed
          then pure (Just req)
          else Nothing <$ logInfo ("Deposit refund for request " <> req.id.getId <> " is being sent elsewhere; skipping")

-- | Calls the gateway without the deposit refund lock, then records the verdict under it unless someone already did.
executeDepositRefundGateway ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    EncFlow m r,
    HasActorInfo m r,
    MonadMask m,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    HasField "blackListedJobs" r [Text],
    ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int]
  ) =>
  DRB.Booking ->
  DRefundRequest.RefundRequest ->
  (DBP.BookingPayment, DOrder.PaymentOrder) ->
  m ()
executeDepositRefundGateway booking refundReq pair@(row, order) = do
  let gwReq =
        DPayment.RefundPaymentServiceReq
          { orderId = order.id,
            merchantOpCityId = cast booking.merchantOperatingCityId,
            driverAccountId = Nothing,
            email = Nothing,
            amount = Just order.amount,
            retryIfFailed = False,
            refundsId = refundReq.refundsId
          }
  rider <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  mbResp <- SPayment.makeRefundPaymentByServiceType booking.merchantId booking.merchantOperatingCityId row.paymentServiceType rider.clientSdkVersion gwReq
  case mbResp of
    Nothing -> logInfo $ "Deposit refund gateway skipped for order " <> order.id.getId <> " (in flight elsewhere or attempt already stands); leaving request APPROVED"
    Just resp -> do
      status <- outcomeOf resp
      withDepositRefundLock order.id $ do
        mbReqNow <- QRefundRequest.findById refundReq.id
        case mbReqNow of
          Just reqNow
            | reqNow.status == DRefundRequest.APPROVED && maybe True (== Id resp.refundId) reqNow.refundsId ->
              applyDepositRefundResult booking reqNow pair resp.refundId status resp.errorCode
          _ -> logInfo $ "Deposit refund " <> resp.refundId <> " for order " <> order.id.getId <> " was already recorded; not overwriting it"
  where
    -- A refund call that threw (timeout, 5xx) is recorded FAILURE without knowing whether the gateway took
    -- it. Record it as pending instead: the legs stay held, the request stays APPROVED, and CheckRefundStatus
    -- (scheduled by applyDepositRefundResult) settles or voids it from the gateway's own answer.
    outcomeOf resp
      | resp.status /= Payment.REFUND_FAILURE = pure resp.status
      | otherwise =
        HQRefunds.findById (Id resp.refundId) <&> \case
          Just attempt | unknownRefundOutcome attempt -> Payment.REFUND_PENDING
          _ -> resp.status

-- | Settles or voids the refund legs and records the attempt on the refund request and the booking_payment row.
applyDepositRefundResult ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    EncFlow m r,
    HasActorInfo m r,
    MonadMask m,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    HasField "blackListedJobs" r [Text],
    ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int]
  ) =>
  DRB.Booking ->
  DRefundRequest.RefundRequest ->
  (DBP.BookingPayment, DOrder.PaymentOrder) ->
  Text ->
  Payment.RefundStatus ->
  Maybe Text ->
  m ()
applyDepositRefundResult booking refundReq (row, order) refundId refundStatus errorCode = do
  resolveDepositRefundLegs booking.riderId order.id refundStatus
  -- One tracking row per gateway attempt (the Refunds id), same canonical status as every other transfer.
  FinanceRails.mintDepositRefundTransfer booking.riderId.getId booking.merchantId.getId booking.merchantOperatingCityId.getId order.currency order.amount refundId
  FinanceRails.updateDepositRefundTransferStatus refundId (Just (show refundStatus)) (FinanceRails.refundStatusToTransferStatus refundStatus)
  let reqStatus = SPayment.refundStatusToRequestStatus refundStatus
      bpStatus = case refundStatus of
        Payment.REFUND_SUCCESS -> DBP.REFUNDED
        Payment.REFUND_FAILURE -> DBP.REFUND_FAILED
        Payment.REFUND_CANCELED -> DBP.REFUND_FAILED
        _ -> DBP.REFUND_INITIATED
  QRefundRequest.updateRefundIdAndStatus (Just (Id refundId)) reqStatus refundReq.id
  QBookingPayment.updateStatusById bpStatus row.id
  (pollAfter, _) <- FinanceRails.refundPollPacing booking.merchantId.getId booking.merchantOperatingCityId.getId
  createJobIn @_ @'CheckRefundStatus (Just booking.merchantId) (Just booking.merchantOperatingCityId) pollAfter $
    CheckRefundStatusJobData {refundId = refundId, numberOfRetries = 0}
  logInfo $ "Scheduled CheckRefundStatus for deposit refund " <> refundId <> " order " <> order.id.getId
  unless (refundStatus `elem` [Payment.REFUND_FAILURE, Payment.REFUND_CANCELED]) $
    fork "bookingDeposit:refundInitiatedPN" $
      Notify.notifyPaymentFulfillment Notification.REFUND_PENDING order.id booking.riderId DOrder.BookingDeposit
  when (reqStatus == DRefundRequest.FAILED) $
    logError $
      "Booking deposit gateway refund FAILED for booking " <> booking.id.getId <> " order " <> order.id.getId
        <> " amount "
        <> show order.amount
        <> " (code "
        <> show errorCode
        <> "); refund legs voided, amount back in the rider's wallet. Deposit refund retries are disabled; settle it manually."

-- | Resolve a fee-bearing booking that was never staffed: cancel it BAP-locally and settle the fee
expireOrRepairBookingDeposit ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    HasActorInfo m r,
    EsqDBReplicaFlow m r,
    ServiceFlow m r,
    EncFlow m r,
    MonadMask m,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "blackListedJobs" r [Text],
    HasFlowEnv m r '["maxNotificationShards" ::: Int]
  ) =>
  DRB.Booking ->
  m Bool
expireOrRepairBookingDeposit booking = do
  now <- getCurrentTime
  mbRide <- QRide.findActiveByRBId booking.id
  entries <- Ledger.getEntriesByReference bookingDepositHoldRefType booking.id.getId
  let everHeld = not (null entries)
      (graceAnchor, graceSeconds) =
        if everHeld
          then (booking.startTime, holdGraceSeconds)
          else (booking.createdAt, unpaidFeeGraceSeconds)
      repairable =
        isJust booking.bookingDepositAmount
          && booking.status `elem` [DRB.NEW, DRB.CONFIRMED]
          && isNothing mbRide
          && addUTCTime (fromIntegral graceSeconds) graceAnchor < now
  if not repairable
    then do
      logInfo $
        "BookingDepositExpiry: booking " <> booking.id.getId <> " not repairable; deposit=" <> show booking.bookingDepositAmount
          <> " status="
          <> show booking.status
          <> " activeRide="
          <> show (isJust mbRide)
          <> " graceEnd="
          <> show (addUTCTime (fromIntegral graceSeconds) graceAnchor)
          <> " anchoredOn="
          <> (if everHeld then "startTime (ever held)" else "createdAt (never held)")
          <> " now="
          <> show now
      pure False
    else do
      outcome <- withTryCatch "expireOrRepairBookingDeposit:cancellationLock" $ do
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
          logInfo $ "Booking deposit repair skipped for " <> booking.id.getId <> "; cancellation in progress elsewhere: " <> show err
          pure False
        Right False -> do
          logInfo $ "Booking deposit repair skipped for " <> booking.id.getId <> "; it was assigned or settled meanwhile"
          pure False
        Right True -> do
          refunded <- withTryCatch "expireOrRepairBookingDeposit:refund" $ refundBookingDeposit booking
          case refunded of
            Left err -> logError $ "Booking " <> booking.id.getId <> " is cancelled but its deposit refund failed; settle it manually: " <> show err
            Right () -> logInfo $ "Repaired never-staffed booking " <> booking.id.getId <> " and settled its booking deposit"
          pure True

buildLocalCancellationReason :: MonadFlow m => DRB.Booking -> m SBCR.BookingCancellationReason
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

-- | Money arriving from the payment gateway. Two legs, matching the house pattern: a cash-arrival leg and an allocation leg
creditRiderBalance ::
  DepositFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  HighPrecMoney ->
  Text ->
  m ()
creditRiderBalance riderId merchantId merchantOpCityId amount referenceId =
  withRiderFeeLock riderId $ creditRiderBalance_ riderId merchantId merchantOpCityId amount referenceId

-- | The rider's wallet account a deposit payment order credits; the kernel keys the order's intent on it.
depositTopupAccount ::
  DepositFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m (Maybe Account)
depositTopupAccount riderId merchantId merchantOpCityId =
  FinanceRails.depositTopupWalletAccount (mkCtx riderId merchantId merchantOpCityId "")

creditRiderBalance_ ::
  DepositFlow m r =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  HighPrecMoney ->
  Text ->
  m ()
creditRiderBalance_ riderId merchantId merchantOpCityId amount referenceId = do
  existing <- Ledger.getEntriesByReference bookingDepositTopupRefType referenceId
  when (length existing == 1) $
    logError $ "Booking deposit credit for " <> referenceId <> " has only one leg; ledger is unbalanced"
  let ctx = mkCtx riderId merchantId merchantOpCityId referenceId
  -- The payment's INBOUND transfer row, minted by the kernel when the order was created, posts the two credit
  -- legs once (idempotent on the anchor leg) and is the canonical status of the payment. An order from before
  -- that has no row: credit directly, as before.
  mbRow <- QTransfer.findByReference FinanceRails.depositTopupTransferRefType referenceId
  -- The kernel credits the row's own amount; it must be the order's. A mismatch is not expected
  -- (the row is minted with the order's amount) but would credit the wrong sum, so credit directly.
  let usableRow = case mbRow of
        Just t | t.status == DT.SUCCEEDED || t.amount == amount -> Just t
        _ -> Nothing
  when (isJust mbRow && isNothing usableRow) $
    logError $ "Booking deposit transfer row amount differs from order amount for " <> referenceId <> "; crediting directly"
  case usableRow of
    Just transfer' -> do
      let recipe =
            Inbound.CreditRecipe
              { legs =
                  Inbound.CreditLeg {fromRole = BuyerAsset, toRole = BuyerExternal, portion = Inbound.FullAmount, referenceType = bookingDepositTopupRefType}
                    :| [Inbound.CreditLeg {fromRole = BuyerExternal, toRole = OwnerLiability, portion = Inbound.FullAmount, referenceType = bookingDepositTopupRefType}],
                invoiceConfig = Nothing
              }
      Inbound.applyInboundTransferOutcome runFinance ctx recipe transfer'.id (Just "CHARGED") OutcomeSucceeded >>= \case
        Left err -> throwError $ InternalError $ "Booking deposit credit failed: " <> show err
        Right _ -> logInfo $ "Credited " <> show amount <> " to rider " <> riderId.getId <> " (order " <> referenceId <> ")"
    Nothing ->
      if not (null existing)
        then logInfo $ "Booking deposit already credited for " <> referenceId <> "; skipping duplicate credit"
        else do
          result <- runFinance ctx $ do
            transfer_ BuyerAsset BuyerExternal amount bookingDepositTopupRefType
            transfer BuyerExternal OwnerLiability amount bookingDepositTopupRefType Nothing
          case result of
            Left err -> throwError $ InternalError $ "Booking deposit credit failed: " <> show err
            Right _ -> logInfo $ "Credited " <> show amount <> " to rider " <> riderId.getId
