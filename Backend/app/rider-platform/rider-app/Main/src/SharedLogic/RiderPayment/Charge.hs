{-
  SharedLogic.RiderPayment.Charge

  A Charge is anything the rider is collected for: the fare, the booking deposit, a cancellation
  fee, a tip. One model, one lifecycle, whatever the purpose:

        plan ──► authorize ──► settle
                   │  (hold)      │
                   ├──► release   └──► (refund: the purpose's own flow)
                   └──► awaiting funds ──► top-up lands ──► authorize again

    authorize   reserve the money. ViaWallet: PENDING holds on the rider wallet (the balance does
                not move, what is spendable shrinks). Cash: PENDING memo entries, nothing moves.
    settle      the holds settle; the money leaves the wallet. A wallet that cannot cover them goes
                negative: that negative balance is the rider's dues (SharedLogic.RiderPayment.Wallet).
    release     the holds are voided; the money is spendable again.

  Funding is decided here and nowhere else. A hold the wallet cannot cover is a SHORTFALL, and the
  Charge's policy (SharedLogic.RiderPayment.Policy) says what happens:
    TopUpBeforeHold      no hold yet; the Charge waits for a pay-now top-up (deposits, booth prepay)
    TopUpAlongsideHold   hold now; the purpose starts a top-up for the shortfall (a card intent)
    AllowNegative        hold now; the shortfall becomes dues when the hold settles

  The row behind a Charge is booking_payment (Domain.Types.BookingPayment): the plan, the deadlines,
  the latest top-up order and a one-word status. The hold ledger entries and the kernel transfer rows
  are the authoritative records; 'currentStatus' reads them first and the row second.

  What a Charge holds, by purpose (the reference the holds are keyed on):
    BookingDeposit     one entry  OwnerLiability -> SellerRevenue   ref BOOKING_DEPOSIT_HOLD / booking id
    RideFare           the fare lines (SharedLogic.Finance.RidePayment)          ref ride id
    CancellationFee    the fee, its tax and the payment charge                   ref ride id
    Tip                one entry                                                 ref ride id
  Ride-keyed purposes share the ride's reference, so settling the fare settles every unsettled entry
  of the ride (a cancellation due carried into the fare, a tip added before capture), as before.

  Purpose-specific behaviour (withheld confirms, invoices, BPP sync, cancellation netting) lives in
  SharedLogic.RiderPayment.Purpose.*; those modules call the verbs here and never touch the ledger.
-}
module SharedLogic.RiderPayment.Charge
  ( Charge,

    -- * Finding a Charge
    findForBooking,
    findForRide,
    findAllForBooking,
    ordersOf,
    creditedOrdersOf,
    chargeRef,

    -- * Planning
    PlanInput (..),
    plan,

    -- * The holds behind a Charge
    HoldSpec (..),
    depositHoldRefType,
    chargeHolds,
    HoldState (..),
    holdStateOf,
    currentStatus,
    setStatus,
    setAmount,
    setPaymentOrder,
    setSettleAt,

    -- * Lifecycle verbs
    ChargeFlow,
    RefundFlow,
    AuthorizeInput (..),
    AuthorizeOutcome (..),
    AuthorizeResult (..),
    authorize,
    shortfallFor,
    settle,
    release,
    rekey,

    -- * Money landing
    onTopUpCharged,

    -- * Money going back
    refundToSource,
  )
where

import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingPayment as DBP
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.RefundRequest as DRefundRequest
import qualified Domain.Types.Ride as DRide
import qualified Kernel.External.Notification as Notification
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Invoice as FInvoice
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import Lib.Finance.FinanceM (AccountRole (..), FinanceCtx (..))
import qualified Lib.Finance.Ledger.Service as Ledger
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.PaymentTransaction as Fields
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as QPaymentTransaction
import qualified Lib.Payment.Storage.HistoryQueries.Refunds as HQRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified SharedLogic.Finance.Rails as FinanceRails
import qualified SharedLogic.Finance.RidePayment as RidePayment
import SharedLogic.JobScheduler
import qualified SharedLogic.Payment as SPayment
import SharedLogic.RiderPayment.Policy (ChargePolicy (..))
import qualified SharedLogic.RiderPayment.RefundToSource as RefundToSource
import qualified SharedLogic.RiderPayment.TopUp as TopUp
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import Storage.Beam.Payment ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.BookingPayment as QCharge
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RefundRequest as QRefundRequest
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as Notify

-- | The Charge row. booking_payment keeps its historical name; this is what it means now.
type Charge = DBP.BookingPayment

type ChargeFlow m r = (CacheFlow m r, EsqDBFlow m r, Finance.HasActorInfo m r, MonadMask m)

-- ---------------------------------------------------------------------------
-- Finding a Charge
-- ---------------------------------------------------------------------------

findForBooking :: (CacheFlow m r, EsqDBFlow m r) => Id DRB.Booking -> RC.ChargePurpose -> m (Maybe Charge)
findForBooking = QCharge.findByBookingIdAndPurpose

findForRide :: (CacheFlow m r, EsqDBFlow m r) => Id DRide.Ride -> RC.ChargePurpose -> m (Maybe Charge)
findForRide = QCharge.findByRideIdAndPurpose

findAllForBooking :: (CacheFlow m r, EsqDBFlow m r) => Id DRB.Booking -> m [Charge]
findAllForBooking = QCharge.findAllByBookingId

-- | What the Charge's ledger entries and top-up orders are keyed on: the ride for ride-keyed purposes
--   once the ride exists, the booking otherwise.
chargeRef :: Charge -> Text
chargeRef charge = case charge.purpose of
  RC.BookingDeposit -> charge.bookingId.getId
  _ -> maybe charge.bookingId.getId (.getId) charge.rideId

-- | Every top-up order ever minted for the Charge, newest first.
ordersOf :: (CacheFlow m r, EsqDBFlow m r) => Charge -> m [DOrder.PaymentOrder]
ordersOf charge =
  filter (\o -> o.paymentServiceType == Just (TopUp.serviceTypeFor charge.purpose)) <$> QOrder.findAllByDomainEntityId (chargeRef charge)

-- | The orders whose money actually reached the wallet.
creditedOrdersOf :: (FinanceBeamFlow.BeamFlow m r) => Charge -> m [DOrder.PaymentOrder]
creditedOrdersOf charge = do
  orders <- ordersOf charge
  filterM (\o -> or <$> mapM (`Wallet.hasCreditFor` o.id.getId) TopUp.topUpLedgerRefTypes) orders

-- ---------------------------------------------------------------------------
-- Planning
-- ---------------------------------------------------------------------------

data PlanInput = PlanInput
  { booking :: DRB.Booking,
    rideId :: Maybe (Id DRide.Ride),
    purpose :: RC.ChargePurpose,
    amount :: Maybe HighPrecMoney,
    currency :: Currency,
    policy :: ChargePolicy,
    -- | BeforeConfirm: the booking ends if the Charge is still unfunded by then
    expiresAt :: Maybe UTCTime
  }

-- | The Charge row for a booking and purpose: created once, found afterwards (a legacy booking may
--   already carry one). Nothing is posted here.
plan :: (CacheFlow m r, EsqDBFlow m r) => PlanInput -> m Charge
plan input = do
  existing <- case input.rideId of
    Just rideId -> findForRide rideId input.purpose
    Nothing -> findForBooking input.booking.id input.purpose
  case existing of
    Just charge -> do
      -- an earlier plan (confirm) is completed by a later one (assign) that knows the ride
      when (isNothing charge.rideId && isJust input.rideId) $ QCharge.updateBookingAndRideById charge.bookingId input.rideId charge.id
      pure charge {DBP.rideId = charge.rideId <|> input.rideId}
    Nothing -> do
      rowId <- generateGUID
      now <- getCurrentTime
      let charge =
            DBP.BookingPayment
              { id = rowId,
                bookingId = input.booking.id,
                rideId = input.rideId,
                purpose = input.purpose,
                amount = input.amount,
                currency = Just input.currency,
                fundingMode = Just input.policy.fundingMode,
                timing = Just input.policy.timing,
                chargeStatus = Just RC.CHARGE_PLANNED,
                expiresAt = input.expiresAt,
                settleAt = Nothing,
                paymentOrderId = Nothing,
                paymentServiceType = TopUp.serviceTypeFor input.purpose,
                status = DBP.PENDING,
                merchantId = Just input.booking.merchantId,
                merchantOperatingCityId = Just input.booking.merchantOperatingCityId,
                createdAt = now,
                updatedAt = now
              }
      QCharge.create charge
      pure charge

setStatus :: (CacheFlow m r, EsqDBFlow m r) => Charge -> RC.ChargeStatus -> m ()
setStatus charge st = QCharge.updateChargeStatusById (Just st) charge.id

setAmount :: (CacheFlow m r, EsqDBFlow m r) => Charge -> HighPrecMoney -> Currency -> m ()
setAmount charge amount currency = QCharge.updateAmountById (Just amount) (Just currency) charge.id

setPaymentOrder :: (CacheFlow m r, EsqDBFlow m r) => Charge -> Id DOrder.PaymentOrder -> DBP.BookingPaymentStatus -> m ()
setPaymentOrder charge orderId st = QCharge.updatePaymentOrderById (Just orderId) st charge.id

setSettleAt :: (CacheFlow m r, EsqDBFlow m r) => Charge -> Maybe UTCTime -> m ()
setSettleAt charge at = QCharge.updateSettleAtById at charge.id

-- ---------------------------------------------------------------------------
-- The holds behind a Charge
-- ---------------------------------------------------------------------------

depositHoldRefType :: Text
depositHoldRefType = "BOOKING_DEPOSIT_HOLD"

-- | How a Charge reserves its money. The purpose builds the spec; this module posts it.
data HoldSpec
  = -- | the deposit: one hold that settles into platform revenue when forfeited
    DepositHold HighPrecMoney
  | -- | the fare lines (toll, parking, taxes, platform fee, offer and cashback legs), re-posted at
    --   the new amounts when they change
    FareLines SPayment.RidePaymentLedgerInfo
  | -- | the cancellation fee: base, tax, the payment charge and its tax, with its invoice
    CancellationLines SPayment.RidePaymentLedgerInfo
  | -- | a tip collected on its own after the fare settled
    TipLine FinanceCtx HighPrecMoney

-- | Every entry the Charge holds (PENDING) or held (SETTLED). Ride-keyed purposes share the ride's
--   reference; see the module header.
chargeHolds :: (FinanceBeamFlow.BeamFlow m r) => Charge -> m [LE.LedgerEntry]
chargeHolds charge = case charge.purpose of
  RC.BookingDeposit -> Ledger.getEntriesByReference depositHoldRefType charge.bookingId.getId
  RC.Tip -> maybe (pure []) (Ledger.getEntriesByReference RidePayment.ridePaymentRefTip . (.getId)) charge.rideId
  _ -> maybe (pure []) (RidePayment.findRidePaymentEntries . (.getId)) charge.rideId

data HoldState = HoldState
  { -- | a hold of this Charge settled: the money left the wallet
    settled :: Bool,
    -- | the live holds
    pending :: [LE.LedgerEntry]
  }

holdStateOf :: (FinanceBeamFlow.BeamFlow m r) => Charge -> m HoldState
holdStateOf charge = do
  entries <- chargeHolds charge
  pure
    HoldState
      { settled = any ((== LE.SETTLED) . (.status)) (filter isDebit entries),
        pending = filter ((== LE.PENDING) . (.status)) entries
      }
  where
    -- offer and cashback legs are platform expense, not the rider's money
    isDebit e = e.referenceType `notElem` [RidePayment.ridePaymentRefOfferDiscount, RidePayment.ridePaymentRefCashbackPayout]

-- | The ledger first, the row second: a Charge with a settled hold is SETTLED whatever the row says.
currentStatus :: (FinanceBeamFlow.BeamFlow m r) => Charge -> m RC.ChargeStatus
currentStatus charge = do
  st <- holdStateOf charge
  pure $ case (st.settled, st.pending, charge.chargeStatus) of
    (True, _, _) -> RC.CHARGE_SETTLED
    (_, _ : _, _) -> RC.CHARGE_HELD
    (_, [], Just s) | s `elem` [RC.CHARGE_RELEASED, RC.CHARGE_REFUNDED, RC.CHARGE_FAILED, RC.CHARGE_REKEYED, RC.CHARGE_HOLD_PENDING_FUNDS] -> s
    _ -> RC.CHARGE_PLANNED

-- ---------------------------------------------------------------------------
-- authorize
-- ---------------------------------------------------------------------------

data AuthorizeInput m = AuthorizeInput
  { charge :: Charge,
    policy :: ChargePolicy,
    booking :: DRB.Booking,
    holdSpec :: HoldSpec,
    -- | TopUpAlongsideHold: start the top-up for the uncovered part (a card intent sized to it).
    --   Purposes that top up on demand (a pay-now order the app asks for) pass a no-op.
    onShortfall :: HighPrecMoney -> m ()
  }

data AuthorizeOutcome
  = -- | the wallet covers the Charge; the holds are placed
    Held
  | -- | the holds are placed but the wallet is short by this much; a top-up is in motion or the
    --   shortfall will become dues at settle
    HeldShortBy HighPrecMoney
  | -- | TopUpBeforeHold and the wallet is short: nothing is held until the top-up lands
    AwaitingFunds HighPrecMoney
  | -- | Cash: memo entries written, nothing to fund
    CashRecorded
  deriving (Eq, Show)

data AuthorizeResult = AuthorizeResult
  { outcome :: AuthorizeOutcome,
    holdEntryIds :: [Id LE.LedgerEntry],
    invoiceId :: Maybe (Id FInvoice.Invoice)
  }

-- | Reserve the Charge's money per its policy. Serialised per rider so two live bookings of one rider
--   cannot both reserve the same balance.
authorize :: (ChargeFlow m r) => AuthorizeInput m -> m AuthorizeResult
authorize input = case input.policy.fundingMode of
  RC.Cash -> authorizeLocked input
  RC.ViaWallet -> Wallet.withRiderWalletLock input.booking.riderId (authorizeLocked input)

-- | 'authorize' for a caller that already holds the rider wallet lock.
authorizeLocked :: (ChargeFlow m r) => AuthorizeInput m -> m AuthorizeResult
authorizeLocked input = case input.policy.fundingMode of
  RC.Cash -> do
    (entryIds, mbInv) <- postHolds input
    setStatus input.charge RC.CHARGE_HELD
    pure AuthorizeResult {outcome = CashRecorded, holdEntryIds = entryIds, invoiceId = mbInv}
  RC.ViaWallet -> do
    st <- holdStateOf input.charge
    case input.policy.shortfall of
      -- hold only once the wallet covers it; one hold per Charge
      RC.TopUpBeforeHold
        | not (null st.pending) -> do
          setStatus input.charge RC.CHARGE_HELD
          pure AuthorizeResult {outcome = Held, holdEntryIds = map (.id) st.pending, invoiceId = Nothing}
        | otherwise -> do
          available <- Wallet.availableBalanceExcluding input.booking.merchantOperatingCityId input.booking.riderId st.pending
          let shortfall = requiredAmount input.holdSpec - available
          if shortfall <= 0
            then do
              (entryIds, mbInv) <- postHolds input
              setStatus input.charge RC.CHARGE_HELD
              pure AuthorizeResult {outcome = Held, holdEntryIds = entryIds, invoiceId = mbInv}
            else do
              setStatus input.charge RC.CHARGE_HOLD_PENDING_FUNDS
              pure AuthorizeResult {outcome = AwaitingFunds shortfall, holdEntryIds = [], invoiceId = Nothing}
      -- hold now (the fare lines are upserted to the new amounts), fund the rest alongside
      _ -> do
        (entryIds, mbInv) <- postHolds input
        holdsNow <- (.pending) <$> holdStateOf input.charge
        shortfall <- shortfallFor input.booking holdsNow
        setStatus input.charge RC.CHARGE_HELD
        if shortfall <= 0
          then pure AuthorizeResult {outcome = Held, holdEntryIds = entryIds, invoiceId = mbInv}
          else do
            when (input.policy.shortfall == RC.TopUpAlongsideHold) $ input.onShortfall shortfall
            pure AuthorizeResult {outcome = HeldShortBy shortfall, holdEntryIds = entryIds, invoiceId = mbInv}

-- | What a hold spec asks of the rider's wallet.
requiredAmount :: HoldSpec -> HighPrecMoney
requiredAmount = \case
  DepositHold amt -> amt
  FareLines info -> SPayment.ledgerInfoRiderTotal info
  CancellationLines info -> SPayment.ledgerInfoRiderTotal info
  TipLine _ amt -> amt

-- | Post the holds of a spec. The deposit hold is written once per booking; the fare lines are an
--   upsert (SharedLogic.Finance.RidePayment re-posts them when the amounts change).
postHolds :: (ChargeFlow m r) => AuthorizeInput m -> m ([Id LE.LedgerEntry], Maybe (Id FInvoice.Invoice))
postHolds input = case input.holdSpec of
  DepositHold amt -> do
    when (input.booking.status `elem` DRB.terminalBookingStatus) $
      throwError $ InvalidRequest $ "Booking " <> input.booking.id.getId <> " is terminal; refusing to place a deposit hold"
    existing <- Wallet.findHolds depositHoldRefType input.charge.bookingId.getId
    if not (null existing)
      then pure (map (.id) existing, Nothing)
      else do
        let ctx = Wallet.mkWalletCtx input.booking.riderId input.booking.merchantId input.booking.merchantOperatingCityId (fromMaybe INR input.charge.currency) input.charge.bookingId.getId
        Wallet.hold ctx SellerRevenue amt depositHoldRefType >>= \case
          Left err -> throwError $ InternalError $ "deposit hold failed: " <> show err
          Right [] -> throwError $ InternalError "deposit hold produced no ledger entry"
          Right ids -> do
            logInfo $ "held deposit " <> show amt <> " for booking " <> input.charge.bookingId.getId
            pure (ids, Nothing)
  FareLines info -> do
    res <- RidePayment.upsertCoreRidePaymentLedger info.financeCtx info.taxRegime info.gstRates info.rideFare info.gstAmount info.tollFare info.tollVatAmount info.parkingCharge info.parkingChargeVat (info.airportEntryFee, info.airportEntryFeeTax) info.platformFee info.offerDiscountAmount info.offerChargesDiscount info.fixedPriceIncludedCharges info.cashbackPayoutAmount info.cancellationCharge info.cancellationTax (info.paymentCharge, info.paymentChargeVat)
    pure (res.coreEntryIds <> res.cancellationEntryIds, res.invoiceId)
  CancellationLines info ->
    RidePayment.createPendingCancellationFeeLedger info.financeCtx info.taxRegime info.gstRates info.cancellationCharge info.cancellationTax (info.paymentCharge, info.paymentChargeVat) >>= \case
      Left err -> throwError $ InternalError $ "cancellation fee hold failed: " <> show err
      Right (mbInv, ids) -> pure (ids, mbInv)
  TipLine ctx amt ->
    RidePayment.createTipLedger ctx amt >>= \case
      Left err -> throwError $ InternalError $ "tip hold failed: " <> show err
      Right ids -> pure (ids, Nothing)

-- | How much of these live holds the rider's wallet does not cover. The holds themselves are not
--   counted against the balance, so the answer is the same before and after they are placed.
shortfallFor :: (FinanceBeamFlow.BeamFlow m r) => DRB.Booking -> [LE.LedgerEntry] -> m HighPrecMoney
shortfallFor booking ownHolds = do
  mbAcc <- Wallet.findWalletAccount booking.riderId
  let riderDebits = case mbAcc of
        Just acc -> [e.amount | e <- ownHolds, e.fromAccountId == acc.id]
        -- no account yet: every hold is uncovered
        Nothing -> [e.amount | e <- ownHolds]
  available <- Wallet.availableBalanceExcluding booking.merchantOperatingCityId booking.riderId ownHolds
  pure $ max 0 (sum riderDebits - available)

-- ---------------------------------------------------------------------------
-- settle / release / rekey
-- ---------------------------------------------------------------------------

-- | The money leaves the wallet. Returns the amount settled now plus any settled before, so a repeat
--   call reports the same figure. Ride-keyed purposes settle through the ride ledger, which also
--   closes legs written before the wallet model (SharedLogic.Finance.RidePayment.settleRidePaymentLedger).
settle :: (ChargeFlow m r) => Charge -> DRB.Booking -> FinanceCtx -> Text -> m HighPrecMoney
settle charge booking ctx reason = Wallet.withRiderWalletLock booking.riderId $ do
  entries <- chargeHolds charge
  let pending = filter ((== LE.PENDING) . (.status)) entries
      settledBefore = filter ((== LE.SETTLED) . (.status)) entries
  settledNow <- case charge.purpose of
    RC.BookingDeposit -> Wallet.settleHolds pending
    _ -> do
      unless (null pending) $
        RidePayment.settleRidePaymentLedger ctx (map (.id) pending) reason >>= \case
          Left err -> throwError $ InternalError $ "charge settle failed for " <> charge.id.getId <> ": " <> show err
          Right () -> pure ()
      pure $ sum [e.amount | e <- pending]
  setStatus charge RC.CHARGE_SETTLED
  unless (null pending) $
    logInfo $ "settled " <> show (length pending) <> " hold(s) of charge " <> charge.id.getId <> " (" <> show charge.purpose <> ") reason " <> reason
  pure $ settledNow + (if charge.purpose == RC.BookingDeposit then sum (map (.amount) settledBefore) else 0)

-- | The money is spendable again. Ride-keyed purposes also cancel the ride invoice.
release :: (ChargeFlow m r) => Charge -> DRB.Booking -> Text -> m ()
release charge booking reason = Wallet.withRiderWalletLock booking.riderId $ do
  st <- holdStateOf charge
  case charge.purpose of
    RC.BookingDeposit -> Wallet.voidHolds reason st.pending
    _ -> whenJust charge.rideId $ \rideId -> RidePayment.voidRidePaymentEntriesAndInvoice rideId.getId
  setStatus charge RC.CHARGE_RELEASED
  unless (null st.pending) $
    logInfo $ "released " <> show (length st.pending) <> " hold(s) of charge " <> charge.id.getId <> " (" <> show charge.purpose <> "): " <> reason

-- | A Charge follows its booking to the booking that replaced it (reschedule, reallocation): the hold
--   moves (a new hold under the new booking, the old one voided), every top-up order is re-pointed
--   so a late payment lands on the new booking, and the row itself moves. Move, not copy: the old
--   booking keeps nothing to refund.
rekey :: (ChargeFlow m r) => Charge -> DRB.Booking -> DRB.Booking -> m ()
rekey charge oldBooking newBooking =
  Wallet.withRiderWalletLock oldBooking.riderId $ do
    when (charge.purpose == RC.BookingDeposit) $
      whenJust charge.amount $ \amount -> do
        oldHolds <- (.pending) <$> holdStateOf charge
        if null oldHolds
          then logError $ "charge rekey: " <> charge.id.getId <> " holds nothing on " <> oldBooking.id.getId <> "; placing nothing on " <> newBooking.id.getId
          else do
            let ctx = Wallet.mkWalletCtx newBooking.riderId newBooking.merchantId newBooking.merchantOperatingCityId (fromMaybe INR charge.currency) newBooking.id.getId
            Wallet.hold ctx SellerRevenue amount depositHoldRefType >>= \case
              Left err -> throwError $ InternalError $ "charge rekey: hold on " <> newBooking.id.getId <> " failed: " <> show err
              Right _ -> pure ()
            voided <- withTryCatch "charge:rekey:releaseOld" $ Wallet.voidHolds "moved to replacement booking" oldHolds
            case voided of
              Left err -> do
                newHolds <- Wallet.findHolds depositHoldRefType newBooking.id.getId
                Wallet.voidHolds "rekey rolled back" newHolds
                throwError . InternalError $ "charge rekey could not release the old hold for " <> oldBooking.id.getId <> ": " <> show err
              Right () -> pure ()
    orders <- ordersOf charge
    forM_ orders $ \order -> QOrder.updateDomainEntityId order.id newBooking.id.getId
    QCharge.updateBookingAndRideById newBooking.id charge.rideId charge.id

-- ---------------------------------------------------------------------------
-- Money landing
-- ---------------------------------------------------------------------------

-- | A top-up order is CHARGED: credit the wallet once and re-run the funding decision of the Charge
--   it was minted for, under the rider lock so another live booking cannot reserve the credit in
--   between. Left: the booking had already ended, the credit stays in the wallet for the purpose to
--   refund. Right: how the Charge stands now (a deposit sends its withheld confirm on 'Held').
onTopUpCharged ::
  (ChargeFlow m r) =>
  Charge ->
  DRB.Booking ->
  ChargePolicy ->
  HoldSpec ->
  DOrder.PaymentOrder ->
  m (Either DRB.Booking AuthorizeOutcome)
onTopUpCharged charge booking policy holdSpec order =
  Wallet.withRiderWalletLock booking.riderId $ do
    TopUp.creditCharged booking.riderId booking.merchantId booking.merchantOperatingCityId order
    setPaymentOrder charge order.id DBP.SUCCESS
    if booking.status `elem` DRB.terminalBookingStatus
      then pure (Left booking)
      else
        Right . (.outcome)
          <$> authorizeLocked AuthorizeInput {charge, policy, booking, holdSpec, onShortfall = const (pure ())}

-- ---------------------------------------------------------------------------
-- Money going back
-- ---------------------------------------------------------------------------

type RefundFlow m r c =
  ( ChargeFlow m r,
    EsqDBReplicaFlow m r,
    ServiceFlow m r,
    EncFlow m r,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    HasField "blackListedJobs" r [Text],
    HasFlowEnv m r '["maxNotificationShards" ::: Int]
  )

-- | Send every top-up the Charge did not consume back to source: release the live holds, then one
--   refund per credited order. Refused when a hold already settled (the money was taken). An order
--   whose credit was re-spent on a live booking is skipped with an error log; ops retry it once that
--   booking settles. Each refund is an auto-approved refund request, so it is visible and retryable
--   in the dashboard queue.
refundToSource :: (RefundFlow m r c) => Charge -> DRB.Booking -> m ()
refundToSource charge booking = do
  toSettle <- prepareLedger
  forM_ toSettle $ \order ->
    Wallet.withRefundToSourceCallLock order.id $ do
      mbReq <- Wallet.withRefundToSourceLock order.id $ claimAttempt order
      forM_ mbReq $ \reqRow -> executeAtGateway reqRow order
  where
    prepareLedger =
      Wallet.withRiderWalletLock booking.riderId $ do
        st <- holdStateOf charge
        if st.settled
          then [] <$ logError ("charge " <> charge.id.getId <> " already settled; refusing to refund to source")
          else do
            orders <- ordersOf charge
            if null orders
              then do
                Wallet.voidHolds "released, nothing paid to refund" st.pending
                setStatus charge RC.CHARGE_RELEASED
                [] <$ logInfo ("charge " <> charge.id.getId <> " released (no paid order to refund)")
              else do
                Wallet.voidHolds "refunded to source" st.pending
                setStatus charge RC.CHARGE_REFUNDED
                catMaybes <$> mapM postLegs orders

    postLegs order = do
      alreadyRaised <- RefundToSource.hasLegsFor order.id
      if alreadyRaised
        then pure (Just order)
        else do
          -- only money that entered the wallet through this order may leave through it
          credited <- or <$> mapM (`Wallet.hasCreditFor` order.id.getId) TopUp.topUpLedgerRefTypes
          available <- Wallet.availableBalance booking.merchantOperatingCityId booking.riderId
          if not credited
            then Nothing <$ logDebug ("order " <> order.id.getId <> " was never credited; nothing to refund from the wallet")
            else
              if available < order.amount
                then Nothing <$ logError ("refund to source skipped for order " <> order.id.getId <> ": available " <> show available <> " < " <> show order.amount <> " (credit re-spent on a live booking); ops can retry after it settles")
                else do
                  QCharge.updateStatusById DBP.REFUND_PENDING charge.id
                  let ctx = Wallet.mkWalletCtx booking.riderId booking.merchantId booking.merchantOperatingCityId order.currency order.id.getId
                  Wallet.refundToSourceLegs ctx RefundToSource.refundLedgerRefType order.amount >>= \case
                    Left err -> Nothing <$ logError ("refund to source legs failed for order " <> order.id.getId <> ": " <> show err)
                    Right _ -> pure (Just order)

    -- one auto-approved refund request per order; a live APPROVED row is reused (crash resume), a
    -- FAILED one is left for ops (retry is an explicit /respond decision), REFUNDED/REJECTED skip
    findOrCreateRequest order = do
      existing <- filter (\r -> r.refundPurpose == DRefundRequest.BOOKING_DEPOSIT) <$> QRefundRequest.findAllByOrderId order.id
      case find (\r -> r.status `elem` [DRefundRequest.OPEN, DRefundRequest.APPROVED]) existing of
        Just live -> pure (Just live)
        Nothing
          | not (null existing) -> Nothing <$ logInfo ("refund request for order " <> order.id.getId <> " already closed; not re-filing")
          | otherwise -> do
            mbTxn <- listToMaybe <$> QPaymentTransaction.findAllByOrderId order.id
            case mbTxn of
              Nothing -> Nothing <$ logError ("refund to source: no payment transaction for order " <> order.id.getId <> "; cannot file a refund request")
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
                          description = "Wallet top-up refund to source",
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

    claimAttempt order =
      findOrCreateRequest order >>= \case
        Nothing -> pure Nothing
        Just req
          | isJust req.refundsId -> Nothing <$ logInfo ("refund request " <> req.id.getId <> " already has a gateway attempt; not calling again")
          | otherwise -> do
            claimed <- Wallet.claimRefundToSourceCall req.id.getId
            if claimed then pure (Just req) else Nothing <$ logInfo ("refund for request " <> req.id.getId <> " is being sent elsewhere; skipping")

    executeAtGateway refundReq order = do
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
      mbResp <- SPayment.makeRefundPaymentByServiceType booking.merchantId booking.merchantOperatingCityId charge.paymentServiceType rider.clientSdkVersion gwReq
      case mbResp of
        Nothing -> logInfo $ "refund gateway call skipped for order " <> order.id.getId <> " (in flight elsewhere or attempt already stands); request stays APPROVED"
        Just resp -> do
          status <- outcomeOf resp
          Wallet.withRefundToSourceLock order.id $ do
            mbReqNow <- QRefundRequest.findById refundReq.id
            case mbReqNow of
              Just reqNow
                | reqNow.status == DRefundRequest.APPROVED && maybe True (== Id resp.refundId) reqNow.refundsId ->
                  recordResult reqNow order resp.refundId status resp.errorCode
              _ -> logInfo $ "refund " <> resp.refundId <> " for order " <> order.id.getId <> " was already recorded; not overwriting it"

    -- a refund call that threw (timeout, 5xx) is recorded FAILURE without knowing whether the gateway
    -- took it: record it as pending and let CheckRefundStatus settle or void from the gateway's answer
    outcomeOf resp
      | resp.status /= Payment.REFUND_FAILURE = pure resp.status
      | otherwise =
        HQRefunds.findById (Id resp.refundId) <&> \case
          Just attempt | Wallet.unknownRefundOutcome attempt -> Payment.REFUND_PENDING
          _ -> resp.status

    recordResult refundReq order refundId refundStatus errorCode = do
      forM_ RefundToSource.refundLedgerRefTypes $ \refType -> Wallet.resolveRefundToSourceLegs booking.riderId refType order.id refundStatus
      RefundToSource.trackAttempt booking.riderId booking.merchantId.getId booking.merchantOperatingCityId.getId order.currency order.amount refundId refundStatus
      let reqStatus = SPayment.refundStatusToRequestStatus refundStatus
          rowStatus = case refundStatus of
            Payment.REFUND_SUCCESS -> DBP.REFUNDED
            Payment.REFUND_FAILURE -> DBP.REFUND_FAILED
            Payment.REFUND_CANCELED -> DBP.REFUND_FAILED
            _ -> DBP.REFUND_INITIATED
      QRefundRequest.updateRefundIdAndStatus (Just (Id refundId)) reqStatus refundReq.id
      QCharge.updateStatusById rowStatus charge.id
      (pollAfter, _) <- FinanceRails.refundPollPacing booking.merchantId.getId booking.merchantOperatingCityId.getId
      createJobIn @_ @'CheckRefundStatus (Just booking.merchantId) (Just booking.merchantOperatingCityId) pollAfter $
        CheckRefundStatusJobData {refundId = refundId, numberOfRetries = 0}
      unless (refundStatus `elem` [Payment.REFUND_FAILURE, Payment.REFUND_CANCELED]) $
        fork "riderWallet:refundInitiatedPN" $
          Notify.notifyPaymentFulfillment Notification.REFUND_PENDING order.id booking.riderId charge.paymentServiceType
      when (reqStatus == DRefundRequest.FAILED) $
        logError $ "refund to source FAILED for charge " <> charge.id.getId <> " order " <> order.id.getId <> " amount " <> show order.amount <> " (code " <> show errorCode <> "); legs voided, money back in the wallet; settle it manually"
