{-
  SharedLogic.RiderPayment.Purpose.RideFare

  The fare of a ride as a Charge.

    assign     'authorizeAtAssign': the estimated fare lines are held. ViaWallet and short, the
               shortfall is authorized on the rider's saved card (a CardIntent top-up); a card the
               gateway will not capture cancels the booking, as before.
    ride end   'settleAtRideEnd': the lines are re-held at the final amounts (tip included), the card
               intent is re-sized to the new shortfall, and the settle job is scheduled after the
               city's settle delay. Cash settles on the spot.
    settle job 'executeSettle': capture the intent; the money lands in the wallet; the holds settle.
               A failed capture settles the holds all the same: the wallet goes negative and that
               negative balance is the rider's dues. Nothing else records a due.
    dues       'duesView' reads the negative balance; 'clearDues' tops it up; 'guardNewRide' is what
               select checks (and it captures a fare still waiting on its settle job first).
    cancel     'cancelFare': the card intent is cancelled, the holds voided, the invoice cancelled.

  What is NOT a wallet top-up here: the Paytm EDC booth order of a prepaid booking (RideBooking
  orders; Domain.Action.UI.Payment). A booth collects a fare slice for the platform, not rider money.
-}
module SharedLogic.RiderPayment.Purpose.RideFare
  ( FareFlow,
    policyFor,
    chargeFor,
    AssignInput (..),
    authorizeAtAssign,
    RideEndInput (..),
    settleAtRideEnd,
    executeSettle,
    captureNow,
    cancelFare,
    duesView,
    clearDues,
    duesOrderRef,
    isDuesOrderRef,
    guardNewRide,
    onIntentCharged,
    onWalletTopUpCharged,
    afterWalletCredited,
  )
where

import qualified API.Types.UI.RidePayment as APIRidePayment
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified Data.HashMap.Strict as HM
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Text as T
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.OfferEntity as DOfferEntity
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import Environment (Flow)
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Domain.Types.Transfer as DT
import Lib.Finance.FinanceM (FinanceCtx (..))
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Finance.Storage.Queries.TransferExtra as QTransferExtra
import qualified Lib.Finance.Transfer.Inbound as Inbound
import Lib.Finance.Transfer.Rail (RailCollectResult (..))
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import qualified SharedLogic.InvoiceEmailSchedule as SInvoiceEmailSchedule
import SharedLogic.JobScheduler
import qualified SharedLogic.Offer as SOffer
import qualified SharedLogic.Payment as SPayment
import SharedLogic.RiderPayment.Charge (Charge)
import qualified SharedLogic.RiderPayment.Charge as Charge
import SharedLogic.RiderPayment.Policy (ChargePolicy (..), PolicyInput (..))
import qualified SharedLogic.RiderPayment.Policy as Policy
import qualified SharedLogic.RiderPayment.Purpose.Cancellation as Cancellation
import qualified SharedLogic.RiderPayment.TopUp as TopUp
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import Storage.Beam.Payment ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.OfferEntity as QOfferEntity
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields

-- | What the gateway work needs (the card intent constraints) plus what settling a ride needs
--   (jobs, BPP sync, invoices).
type FareFlow m r c =
  ( TopUp.CardIntentConstraints m r c,
    Charge.ChargeFlow m r,
    EsqDBReplicaFlow m r,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    CoreMetrics m,
    HasRequestId r
  )

policyFor :: (CacheFlow m r, EsqDBFlow m r) => Maybe DM.Merchant -> DRB.Booking -> m ChargePolicy
policyFor mbMerchant booking =
  Policy.resolve
    PolicyInput
      { merchantOperatingCityId = booking.merchantOperatingCityId,
        purpose = RC.RideFare,
        vehicleCategory = Just (Utils.mapServiceTierToCategory booking.vehicleServiceTierType),
        isScheduled = Just booking.isScheduled,
        onlineByInstrument = Policy.onlineByInstrument mbMerchant booking
      }

chargeFor :: (CacheFlow m r, EsqDBFlow m r) => DRide.Ride -> m (Maybe Charge)
chargeFor ride = Charge.findForRide ride.id RC.RideFare

ensureCharge :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> DRide.Ride -> Price -> ChargePolicy -> m Charge
ensureCharge booking ride amount policy =
  Charge.plan
    Charge.PlanInput
      { booking = booking,
        rideId = Just ride.id,
        purpose = RC.RideFare,
        amount = Just amount.amount,
        currency = amount.currency,
        policy = policy,
        expiresAt = Nothing
      }

-- | The finance context fare lines are posted under (the provider fields the invoice needs, the
--   rider's name). isOnline selects wallet legs (True) or the cash memo legs (False).
fareCtx :: DRB.Booking -> DRide.Ride -> DP.Person -> Currency -> Bool -> FinanceCtx
fareCtx booking ride rider currency isOnline =
  RidePaymentFinance.applyBookingProviderFieldsToCtx booking $
    (RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId booking.merchantOperatingCityId.getId currency isOnline booking.riderId.getId ride.id.getId Nothing Nothing (pickupAddress booking))
      { issuedToName = rider.firstName
      }

pickupAddress :: DRB.Booking -> Maybe Text
pickupAddress booking = listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city]

-- ---------------------------------------------------------------------------
-- assign
-- ---------------------------------------------------------------------------

data AssignInput = AssignInput
  { booking :: DRB.Booking,
    ride :: DRide.Ride,
    rider :: DP.Person,
    mbMerchant :: Maybe DM.Merchant,
    -- | the driver's connected account; Just when the ride is paid online
    driverAccountId :: Maybe Payment.AccountId,
    estimatedBreakups :: [DFareBreakup.FareBreakup],
    bookingOfferEntity :: Maybe DOfferEntity.OfferEntity,
    -- | platform commission plus the payment charge the platform collects
    applicationFeeAmount :: HighPrecMoney
  }

-- | Hold the estimated fare when a driver is assigned. Online: the shortfall is authorized on the
--   saved card; a gateway refusal cancels the booking (the rider is told to use another card).
authorizeAtAssign :: (FareFlow m r c) => AssignInput -> m ()
authorizeAtAssign input = do
  policy <- policyFor input.mbMerchant input.booking
  -- a wallet-funded fare needs somewhere to send the money: without the driver's account it is cash
  let fundingMode = if policy.fundingMode == RC.ViaWallet && isJust input.driverAccountId then RC.ViaWallet else RC.Cash
      effectivePolicy = policy {fundingMode}
      isOnline = fundingMode == RC.ViaWallet
      booking = input.booking
      ride = input.ride
      bookingDiscountAmount = maybe 0 (.discountAmount) input.bookingOfferEntity
      -- what the gateway takes off is larger than the offer's face value: discounting the fare also
      -- removes the payment charge that sat on it
      bookingCaptureDiscount = maybe bookingDiscountAmount (\e -> max 0 (e.amountSaved - e.payoutAmount)) input.bookingOfferEntity
      bookingPayoutAmount = maybe 0 (.payoutAmount) input.bookingOfferEntity
      ledgerCtx = fareCtx booking ride input.rider booking.estimatedFare.currency isOnline
      ledgerInfo = SPayment.buildLedgerInfoFromBreakups booking.riderTaxRates booking.fareSettlementType booking.estimatedFare.amount input.estimatedBreakups bookingDiscountAmount (SOffer.offerEntityIncludedCharges input.bookingOfferEntity) bookingPayoutAmount input.applicationFeeAmount ledgerCtx
  charge <- ensureCharge booking ride booking.estimatedFare effectivePolicy
  intentOutcome <- liftIO (newIORef Nothing)
  res <-
    Charge.authorize
      Charge.AuthorizeInput
        { charge,
          policy = effectivePolicy,
          booking,
          holdSpec = Charge.FareLines ledgerInfo,
          onShortfall = \shortfall ->
            whenJust input.driverAccountId $ \driverAccountId -> do
              -- the gateway's own failure is recorded, never thrown under the wallet lock
              outcome <- withTryCatch "rideFare:authorizeCardIntent" $ startCardTopUp booking ride input.rider driverAccountId shortfall bookingCaptureDiscount input.applicationFeeAmount False
              liftIO (writeIORef intentOutcome (Just outcome))
        }
  logInfo $ "ride fare assigned: charge " <> charge.id.getId <> " " <> show res.outcome <> " funding " <> show fundingMode
  liftIO (readIORef intentOutcome) >>= \case
    Nothing -> pure ()
    Just (Left err) -> do
      logError $ "ride fare: card authorization failed at assign for ride " <> ride.id.getId <> ": " <> show err
      SPayment.paymentErrorHandler booking err
      throwError (InvalidRequest "Payment failed, booking cancelled")
    Just (Right Nothing) -> pure ()
    Just (Right (Just resp)) -> do
      -- only an intent the gateway will capture may carry the ride: STARTED (requires_capture) or CHARGED
      mbOrder <- QOrder.findById resp.orderId
      whenJust mbOrder $ \order ->
        when (order.status `notElem` [Payment.STARTED, Payment.CHARGED]) $ do
          let reason = case order.status of
                Payment.PENDING_VBV -> "Your card requires additional authentication. Please use a different payment method."
                Payment.CANCELLED -> "Payment was cancelled. Please try again."
                Payment.AUTHENTICATION_FAILED -> "Card authentication failed. Please use a different payment method."
                Payment.AUTHORIZATION_FAILED -> "Card authorization failed. Please use a different payment method."
                Payment.JUSPAY_DECLINED -> "Payment was declined. Please use a different payment method."
                _ -> "Payment could not be processed. Please try again with a different payment method."
          logError $ "ride fare: intent in non-capturable status " <> show order.status <> ", cancelling ride " <> ride.id.getId
          cancelFare booking ride
          let paymentError = toException (Payment.CardError (Payment.StripeErrorInfo {errorCode = Just (show order.status), errorMessage = Just reason}))
          SPayment.paymentErrorHandler booking paymentError
          throwError $ InvalidRequest "Payment non-capturable, booking cancelled"

-- | Authorize (or re-size) the card intent that funds a ride's shortfall. The kernel keys an INBOUND
--   transfer row on the order so the capture credits the wallet through the same recipe as every
--   top-up; a kernel that refuses (class config) leaves the intent working as before, credited directly.
startCardTopUp ::
  (FareFlow m r c) =>
  DRB.Booking ->
  DRide.Ride ->
  DP.Person ->
  Payment.AccountId ->
  HighPrecMoney -> -- shortfall to fund (net of the offer)
  HighPrecMoney -> -- what the offer takes off at the gateway
  HighPrecMoney -> -- application fee
  Bool -> -- platform only
  m (Maybe DPayment.CreatePaymentIntentServiceResp)
startCardTopUp booking ride rider driverAccountId shortfall captureDiscount applicationFee platformOnly = do
  mbExistingOrderId <- fmap (.id) <$> QOrder.findByDomainEntityId ride.id.getId
  let req =
        TopUp.CardIntentReq
          { amount = shortfall + captureDiscount,
            discountAmount = captureDiscount,
            offerId = booking.selectedOfferId,
            applicationFeeAmount = applicationFee,
            currency = booking.estimatedFare.currency,
            driverAccountId,
            rideRef = ride.id,
            existingOrderId = mbExistingOrderId,
            platformOnly
          }
      authorizeOnly = TopUp.authorizeCardIntent booking rider req
  case mbExistingOrderId of
    -- re-size: the row, if any, follows the new amount
    Just orderId -> do
      mbResp <- authorizeOnly
      whenJust mbResp $ \_ -> do
        mbRow <- TopUp.findTopUpTransfer orderId.getId
        whenJust mbRow $ \row -> QTransferExtra.updateInboundAmountById shortfall row.id
      pure mbResp
    Nothing -> do
      let ctx = Wallet.mkWalletCtx booking.riderId booking.merchantId booking.merchantOperatingCityId booking.estimatedFare.currency ""
      Wallet.ensureWalletAccount ctx >>= \case
        Nothing -> authorizeOnly
        Just acc -> do
          outcomeRef <- liftIO (newIORef Nothing)
          let collect _ = do
                mbResp <- authorizeOnly
                liftIO (writeIORef outcomeRef (Just mbResp))
                case mbResp of
                  Just resp -> pure RailCollectResult {railOrderId = resp.orderId.getId, payload = toJSON resp.paymentIntentId, replacesOrderIds = []}
                  Nothing -> throwError (InternalError "ride fare: offer covers the fare, no intent to track")
          issued <-
            withTryCatch "rideFare:initiateTransferIn" $
              Inbound.initiateTransferIn
                (TopUp.inboundRail collect)
                Inbound.InboundSpec
                  { amount = shortfall,
                    referenceType = TopUp.topUpTransferRefType,
                    accountId = acc.id,
                    metadata = DT.emptyTransferMetadata,
                    merchantOperatingCityId = booking.merchantOperatingCityId.getId
                  }
          liftIO (readIORef outcomeRef) >>= \case
            Just outcome -> pure outcome
            Nothing -> do
              logInfo $ "ride fare: kernel did not track the intent for ride " <> ride.id.getId <> " (" <> either show (either show (const "no order")) issued <> "); authorizing without a row"
              authorizeOnly

-- ---------------------------------------------------------------------------
-- ride end
-- ---------------------------------------------------------------------------

data RideEndInput = RideEndInput
  { booking :: DRB.Booking,
    -- | the ride as the handler is about to persist it (COMPLETED, fare, totalFare with tip)
    ride :: DRide.Ride,
    rider :: DP.Person,
    mbMerchant :: Maybe DM.Merchant,
    -- | the fare the policy computed, without the tip
    totalFare :: Price,
    breakups :: [DFareBreakup.FareBreakup],
    rideOfferEntity :: Maybe DOfferEntity.OfferEntity,
    -- | the discount-applicable fare incl. its tax (the offer's basis)
    discountApplicableFareAmountTaxIncl :: HighPrecMoney,
    applicationFeeAmount :: HighPrecMoney
  }

-- | The ride ended: re-hold the fare at its final lines and settle. Cash settles now; ViaWallet re-sizes
--   the card intent and schedules the settle job after the city's settle delay.
settleAtRideEnd :: (FareFlow m r c) => RideEndInput -> m ()
settleAtRideEnd input = do
  policy <- policyFor input.mbMerchant input.booking
  let booking = input.booking
      ride = input.ride
      isOnline = ride.onlinePayment
      fundingMode = if isOnline then RC.ViaWallet else RC.Cash
      effectivePolicy = policy {fundingMode}
      rideDiscountAmount = maybe 0 (.discountAmount) input.rideOfferEntity
      rideCaptureDiscount = maybe rideDiscountAmount (\e -> max 0 (e.amountSaved - e.payoutAmount)) input.rideOfferEntity
      ridePayoutAmount = maybe 0 (.payoutAmount) input.rideOfferEntity
      ledgerCtx = fareCtx booking ride input.rider input.totalFare.currency isOnline
      ledgerInfo = SPayment.buildLedgerInfoFromBreakups booking.riderTaxRates booking.fareSettlementType input.totalFare.amount input.breakups rideDiscountAmount (SOffer.offerEntityIncludedCharges input.rideOfferEntity) ridePayoutAmount input.applicationFeeAmount ledgerCtx
      tipAmount = maybe 0 (.amount) ride.tipAmount
  charge <- ensureCharge booking ride (mkPrice (Just input.totalFare.currency) (input.totalFare.amount + tipAmount)) effectivePolicy
  Charge.setAmount charge (input.totalFare.amount + tipAmount) input.totalFare.currency
  case fundingMode of
    RC.Cash -> do
      -- the memo lines at the final amounts, settled on the spot: the rider paid the driver
      _ <- Charge.authorize Charge.AuthorizeInput {charge, policy = effectivePolicy, booking, holdSpec = Charge.FareLines ledgerInfo, onShortfall = const (pure ())}
      void $ Charge.settle charge booking ledgerCtx RidePaymentFinance.settledReasonRidePayment
      paidInvoiceTypes <- RidePaymentFinance.markRideInvoicePaid ride.id.getId
      SInvoiceEmailSchedule.schedulePaidInvoiceEmails booking.merchantId booking.merchantOperatingCityId ride.id paidInvoiceTypes
      logInfo $ "cash ride settled for ride " <> ride.id.getId
    RC.ViaWallet
      -- an offer covers the whole fare: nothing to hold, nothing to collect
      | SPayment.ledgerInfoRiderTotal ledgerInfo <= 0 && isJust booking.selectedOfferId ->
        zeroEffective booking ride input.rider ledgerInfo input.discountApplicableFareAmountTaxIncl rideDiscountAmount
    RC.ViaWallet -> do
      ensureTipHold booking ride input.rider tipAmount
      intentOutcome <- liftIO (newIORef Nothing)
      driverAccountId <- ride.driverAccountId & fromMaybeM (RideFieldNotPresent "driverAccountId")
      _ <-
        Charge.authorize
          Charge.AuthorizeInput
            { charge,
              policy = effectivePolicy,
              booking,
              holdSpec = Charge.FareLines ledgerInfo,
              onShortfall = \shortfall -> do
                outcome <- withTryCatch "rideFare:resizeCardIntent" $ startCardTopUp booking ride input.rider driverAccountId shortfall rideCaptureDiscount input.applicationFeeAmount False
                liftIO (writeIORef intentOutcome (Just outcome))
            }
      let jobData = ExecutePaymentIntentJobData {personId = input.rider.id, rideId = ride.id, fare = input.totalFare, applicationFeeAmount = input.applicationFeeAmount}
          scheduleSettle = do
            now <- getCurrentTime
            Charge.setSettleAt charge (Just (addUTCTime policy.settleDelay now))
            createJobIn @_ @'ExecutePaymentIntent (Just booking.merchantId) (Just booking.merchantOperatingCityId) policy.settleDelay jobData
      liftIO (readIORef intentOutcome) >>= \case
        -- the wallet covers the fare: the settle job takes it without the gateway
        Nothing -> scheduleSettle
        Just (Left err) -> do
          logError $ "ride fare: re-sizing the card intent failed at ride end for " <> ride.id.getId <> ": " <> show err <> "; the settle job will retry"
          scheduleSettle
        Just (Right Nothing) -> zeroEffective booking ride input.rider ledgerInfo input.discountApplicableFareAmountTaxIncl rideDiscountAmount
        Just (Right (Just _)) -> scheduleSettle

-- | A tip added while the ride ran has no hold yet: post it so the fare's holds carry it.
ensureTipHold :: (FareFlow m r c) => DRB.Booking -> DRide.Ride -> DP.Person -> HighPrecMoney -> m ()
ensureTipHold booking ride rider tipAmount =
  when (tipAmount > 0) $ do
    existing <- RidePaymentFinance.findRidePaymentEntries ride.id.getId
    unless (any (\e -> e.referenceType == RidePaymentFinance.ridePaymentRefTip && e.status /= LE.VOIDED) existing) $
      void $ RidePaymentFinance.createTipLedger (fareCtx booking ride rider booking.estimatedFare.currency True) tipAmount

-- | An offer covers the whole fare: the lines settle as fully discounted, the offer is applied, the
--   ride is paid. No gateway, no wallet movement.
zeroEffective :: (FareFlow m r c) => DRB.Booking -> DRide.Ride -> DP.Person -> SPayment.RidePaymentLedgerInfo -> HighPrecMoney -> HighPrecMoney -> m ()
zeroEffective booking ride rider ledgerInfo discountApplicableFareAmountTaxIncl discountAmount = do
  SPayment.zeroEffectivePaymentDueToOffer booking.merchantId booking.merchantOperatingCityId ride.id rider booking.selectedOfferId booking.estimatedFare.currency discountApplicableFareAmountTaxIncl discountAmount ledgerInfo booking
  mbCharge <- chargeFor ride
  whenJust mbCharge $ \charge -> Charge.setStatus charge RC.CHARGE_SETTLED
  SPayment.notifyBppPaymentStatus True ride.id

-- ---------------------------------------------------------------------------
-- settle
-- ---------------------------------------------------------------------------

-- | The settle job and every "collect now" path: capture the card intent, land the money, settle the
--   holds. The holds settle whatever the gateway said; a failed capture leaves the wallet negative
--   (dues) and the ride's payment status Failed for the rider to clear. True when the fare is paid.
executeSettle :: (FareFlow m r c) => DRide.Ride -> DRB.Booking -> DP.Person -> m Bool
executeSettle ride booking rider = do
  mbMerchant <- CQM.findById booking.merchantId
  policy <- policyFor mbMerchant booking
  charge <- ensureCharge booking ride (fromMaybe booking.estimatedFare ride.totalFare) policy
  alreadySettled <- RidePaymentFinance.isRidePaymentSettled ride.id.getId
  if alreadySettled
    then do
      logInfo $ "ride fare already settled for ride " <> ride.id.getId
      Charge.setStatus charge RC.CHARGE_SETTLED
      pure True
    else do
      let ledgerCtx = fareCtx booking ride rider booking.estimatedFare.currency True
      holds <- (.pending) <$> Charge.holdStateOf charge
      shortfall <- Charge.shortfallFor booking holds
      mbOrder <- QOrder.findByDomainEntityId ride.id.getId
      funded <-
        if shortfall <= 0
          then pure True
          else case mbOrder of
            Just order | order.status == Payment.CHARGED -> do
              -- captured earlier (a webhook, a retry): the credit may still be owed
              Wallet.withRiderWalletLock booking.riderId $ TopUp.creditCharged booking.riderId booking.merchantId booking.merchantOperatingCityId order
              pure True
            Just order | order.status == Payment.CANCELLED -> do
              logError $ "ride fare: intent already cancelled for ride " <> ride.id.getId <> "; the shortfall becomes dues"
              pure False
            _ -> captureShortfall shortfall
      void $ Charge.settle charge booking ledgerCtx RidePaymentFinance.settledReasonRidePayment
      if funded
        then do
          paidInvoiceTypes <- RidePaymentFinance.markRideInvoicePaid ride.id.getId
          SInvoiceEmailSchedule.schedulePaidInvoiceEmails booking.merchantId booking.merchantOperatingCityId ride.id paidInvoiceTypes
          QRide.markPaymentStatus DRide.Completed ride.id
          SPayment.notifyBppPaymentStatus True ride.id
        else do
          RidePaymentFinance.markRideInvoiceIssued ride.id.getId
          QRide.markPaymentStatus DRide.Failed ride.id
          SPayment.notifyBppPaymentStatus False ride.id
          logError $ "ride fare: capture failed for ride " <> ride.id.getId <> "; the wallet is negative by the shortfall and the rider has to clear dues"
      pure funded
  where
    captureShortfall shortfall = do
      driverAccountId <- ride.driverAccountId & fromMaybeM (RideFieldNotPresent "driverAccountId")
      mbRideOfferEntity <- QOfferEntity.findByEntityIdAndEntityType ride.id.getId DOfferEntity.RIDE
      let rideDiscountAmount = maybe 0 (.discountAmount) mbRideOfferEntity
          rideCaptureDiscount = maybe rideDiscountAmount (\e -> max 0 (e.amountSaved - e.payoutAmount)) mbRideOfferEntity
          applicationFee = fromMaybe 0 ride.commission + SPayment.paymentChargeForAppFee ride.paymentCharge ride.paymentChargeBearer
      QRide.markPaymentStatus DRide.Initiated ride.id
      -- the intent follows the shortfall as it stands now (a top-up may have landed since ride end)
      eitherResp <- withTryCatch "rideFare:captureShortfall:authorize" $ startCardTopUp booking ride rider driverAccountId shortfall rideCaptureDiscount applicationFee False
      case eitherResp of
        Left err -> do
          logError $ "ride fare: could not (re)authorize the intent for ride " <> ride.id.getId <> ": " <> show err
          pure False
        Right Nothing -> pure True -- an offer covers it
        Right (Just resp) -> do
          captured <- withTryCatch "rideFare:captureShortfall:capture" $ TopUp.captureCardIntent booking rider resp.paymentIntentId ride.id
          case captured of
            Right True -> do
              order <- QOrder.findById resp.orderId >>= fromMaybeM (PaymentOrderNotFound resp.orderId.getId)
              Wallet.withRiderWalletLock booking.riderId $ TopUp.creditCharged booking.riderId booking.merchantId booking.merchantOperatingCityId order
              pure True
            Right False -> False <$ TopUp.markTopUpFailed resp.orderId Nothing
            Left err -> False <$ logError ("ride fare: capture threw for ride " <> ride.id.getId <> ": " <> show err)

-- | Collect a ride whose fare is still unsettled, now (the rider's capture endpoint, the pre-select
--   check). False when the gateway refused and the wallet went negative.
captureNow :: (FareFlow m r c) => DRide.Ride -> DRB.Booking -> DP.Person -> m Bool
captureNow ride booking rider =
  Redis.withWaitAndLockRedisWithTimeout (SPayment.paymentJobExecLockKey ride.id.getId) 10 20 50000 $
    executeSettle ride booking rider

-- | The ride will not be paid for (cancelled without a fee, replaced): cancel the intent, void the
--   holds, cancel the invoice.
cancelFare :: (FareFlow m r c) => DRB.Booking -> DRide.Ride -> m ()
cancelFare booking ride = do
  when ride.onlinePayment $
    TopUp.cancelCardIntent booking.merchantId booking.merchantOperatingCityId booking.paymentMode ride.id
  mbCharge <- chargeFor ride
  case mbCharge of
    Just charge -> Charge.release charge booking "ride cancelled"
    Nothing -> void $ RidePaymentFinance.voidRidePaymentEntriesAndInvoice ride.id.getId

-- ---------------------------------------------------------------------------
-- dues
-- ---------------------------------------------------------------------------

-- | The rider's dues as the app shows them: the negative wallet balance, itemised by the debits that
--   make it up and the rides they came from.
duesView :: (FinanceBeamFlow.BeamFlow m r) => DP.Person -> m APIRidePayment.GetDueAmountResp
duesView person = do
  breakdown <- Wallet.duesBreakdown person.merchantOperatingCityId person.id
  let byRef refType = sum [amt | (r, amt) <- breakdown.byReferenceType, r == refType]
      perRide rideId =
        APIRidePayment.DueAmountRide
          { rideId = Id rideId,
            amount = sum [amt | (_, amt, r) <- breakdown.items, r == rideId],
            items = [APIRidePayment.DueItem {reference = refType, amount = amt} | (refType, amt, r) <- breakdown.items, r == rideId]
          }
  pure
    APIRidePayment.GetDueAmountResp
      { rides = map perRide breakdown.referenceIds,
        totalDueAmount = breakdown.total,
        rideFareDue = byRef RidePaymentFinance.ridePaymentRefRideFare,
        gstDue = sum (map (byRef . RidePaymentFinance.ridePaymentRefGST) RidePaymentFinance.taxRegimes),
        tollFareDue = byRef RidePaymentFinance.ridePaymentRefTollFare,
        tollVatDue = sum (map (byRef . RidePaymentFinance.ridePaymentRefTollVAT) RidePaymentFinance.taxRegimes),
        platformFeeDue = byRef RidePaymentFinance.ridePaymentRefPlatformFee,
        currency = breakdown.currency
      }

-- | Clear the dues: a top-up of exactly the negative balance. With a card on file the intent is
--   authorized and captured here; with pay-now the order is returned for the app to show.
clearDues :: DP.Person -> Maybe Payment.PaymentMethodId -> Bool -> Flow APIRidePayment.ClearDuesResp
clearDues person mbPaymentMethodId isMockPayment =
  Redis.withWaitAndLockRedis ("ClearDues:PersonId-" <> person.id.getId) 10 5000 $ do
    owed <- Wallet.dues person.merchantOperatingCityId person.id
    when (owed <= 0) $ throwError $ InvalidRequest "No pending dues to clear"
    mbLatest <- QRide.findMostRecentRideForRider person.id
    (ride, booking) <- mbLatest & fromMaybeM (InvalidRequest "No ride found for the dues")
    mbMerchant <- CQM.findById booking.merchantId
    policy <- policyFor mbMerchant booking
    let currency = booking.estimatedFare.currency
        failure msg = APIRidePayment.ClearDuesResp {orderId = Nothing, status = APIRidePayment.FAILED, amountCleared = 0, currency, ridesCleared = [], errorMessage = Just msg, sdkPayload = Nothing}
    case policy.topUpShape of
      RC.CardIntent -> do
        whenJust mbPaymentMethodId $ SPayment.updateDefaultPersonPaymentMethodId person
        driverAccountId <- ride.driverAccountId & fromMaybeM (RideFieldNotPresent "driverAccountId")
        let appFee = fromMaybe 0 ride.commission + SPayment.paymentChargeForAppFee ride.paymentCharge ride.paymentChargeBearer
            duesRef = Id (duesOrderRef person.id) :: Id DRide.Ride
            req =
              TopUp.CardIntentReq
                { amount = owed,
                  discountAmount = 0,
                  offerId = Nothing,
                  applicationFeeAmount = appFee,
                  currency,
                  driverAccountId,
                  rideRef = duesRef,
                  existingOrderId = Nothing,
                  -- never route dues through the ride's connected account
                  platformOnly = True
                }
        eitherIntent <- withTryCatch "clearDues:authorize" $ TopUp.authorizeCardIntent booking person req
        case eitherIntent of
          Left err -> do
            logError $ "clear dues: intent create failed for rider " <> person.id.getId <> ": " <> show err
            pure $ failure (userMessage (show err))
          Right Nothing -> pure $ failure "Payment order expired, please try again."
          Right (Just resp) -> do
            captured <- withTryCatch "clearDues:capture" $ TopUp.captureCardIntent booking person resp.paymentIntentId ride.id
            case captured of
              Right True -> do
                order <- QOrder.findById resp.orderId >>= fromMaybeM (PaymentOrderNotFound resp.orderId.getId)
                Wallet.withRiderWalletLock person.id $ TopUp.creditCharged person.id booking.merchantId booking.merchantOperatingCityId order
                afterWalletCredited person
                pure APIRidePayment.ClearDuesResp {orderId = Just resp.orderId, status = APIRidePayment.SUCCESS, amountCleared = owed, currency, ridesCleared = [ride.id], errorMessage = Nothing, sdkPayload = Nothing}
              Right False -> pure $ failure "Payment failed. Please try again."
              Left err -> pure $ failure (userMessage (show err))
      RC.PayNowOrder -> do
        outcome <-
          TopUp.mintPayNowOrder
            TopUp.PayNowRequest
              { rider = person,
                merchantId = booking.merchantId,
                merchantOperatingCityId = booking.merchantOperatingCityId,
                currency,
                purpose = RC.RideFare,
                chargeRef = duesOrderRef person.id,
                amount = owed,
                isMockPayment,
                payWindowDeadline = Nothing,
                orderExpiryMinutes = policy.orderExpiryMinutes
              }
        case outcome of
          TopUp.PayNowReady orderResp -> pure APIRidePayment.ClearDuesResp {orderId = Nothing, status = APIRidePayment.PAYABLE, amountCleared = 0, currency, ridesCleared = [], errorMessage = Nothing, sdkPayload = Just orderResp}
          TopUp.PayNowInFlight -> pure APIRidePayment.ClearDuesResp {orderId = Nothing, status = APIRidePayment.PAYABLE, amountCleared = 0, currency, ridesCleared = [], errorMessage = Nothing, sdkPayload = Nothing}
          _ -> pure $ failure "Payment failed. Please try again."
  where
    userMessage errMsg
      | "insufficient" `T.isInfixOf` T.toLower errMsg = "Payment failed due to insufficient funds. Please check your payment method."
      | "declined" `T.isInfixOf` T.toLower errMsg = "Payment was declined by your bank. Please try a different payment method."
      | "expired" `T.isInfixOf` T.toLower errMsg = "Payment method has expired. Please update your payment method."
      | "invalid" `T.isInfixOf` T.toLower errMsg = "Invalid payment method. Please check your payment details."
      | "timeout" `T.isInfixOf` T.toLower errMsg = "Payment request timed out. Please try again."
      | "network" `T.isInfixOf` T.toLower errMsg = "Network error occurred. Please check your connection and try again."
      | otherwise = "Payment failed. Please try again or contact support if the issue persists."

-- | The domain entity a dues top-up order (or intent) is stamped with: the rider, not a ride. The
--   webhook tells a dues order from a ride intent by this prefix.
duesOrderRef :: Id DP.Person -> Text
duesOrderRef riderId = "dues:" <> riderId.getId

isDuesOrderRef :: Text -> Bool
isDuesOrderRef = T.isPrefixOf "dues:"

-- | A wallet credit landed (dues cleared, a top-up refunded back): the rider's most recent ride, if
--   its fare was left unpaid, is paid now; a cancellation fee that went due is told settled to the BPP.
afterWalletCredited :: (FareFlow m r c) => DP.Person -> m ()
afterWalletCredited person = do
  owed <- Wallet.dues person.merchantOperatingCityId person.id
  when (owed <= 0) $ do
    mbLatest <- QRide.findMostRecentRideForRider person.id
    whenJust mbLatest $ \(ride, _booking) -> do
      when (ride.paymentStatus == DRide.Failed) $ do
        QRide.markPaymentStatus DRide.Completed ride.id
        SPayment.notifyBppPaymentStatus True ride.id
      Cancellation.onDuesCleared person ride

-- | Select: a rider with dues cannot book; a fare still waiting on its settle job is collected first.
guardNewRide :: (FareFlow m r c) => DP.Person -> DMOC.MerchantOperatingCity -> m ()
guardNewRide person _city = do
  mbLatest <- QRide.findMostRecentRideForRider person.id
  whenJust mbLatest $ \(ride, booking) ->
    Redis.withWaitAndLockRedisWithTimeout (SPayment.paymentJobExecLockKey ride.id.getId) 10 20 50000 $ do
      mbMerchant <- CQM.findById booking.merchantId
      policy <- policyFor mbMerchant booking
      owed <- Wallet.dues person.merchantOperatingCityId person.id
      when (policy.blockNewRidesWhenNegative && owed > 0) $ do
        logError $ "blocking new ride: rider " <> person.id.getId <> " owes " <> show owed
        throwError $ InvalidRequest "You have pending dues from a previous ride. Please clear your dues before booking a new ride."
      -- a completed ride whose settle job has not run yet: collect it now rather than let two rides pile up
      pendingEntries <- RidePaymentFinance.findPendingRidePaymentEntries ride.id.getId
      when (ride.status == DRide.COMPLETED && ride.onlinePayment && not (null pendingEntries)) $ do
        paid <- executeSettle ride booking person
        unless paid $
          throwError $ InvalidRequest "You have pending dues from a previous ride. Please clear your dues before booking a new ride."

-- ---------------------------------------------------------------------------
-- webhooks
-- ---------------------------------------------------------------------------

-- | A ride's card intent reported CHARGED by the gateway (webhook): land the money and settle the
--   ride's holds, in case the settle job has not or could not.
onIntentCharged :: (FareFlow m r c) => DOrder.PaymentOrder -> Text -> m ()
onIntentCharged order rideIdText = do
  let rideId = Id rideIdText :: Id DRide.Ride
  mbRide <- QRide.findById rideId
  whenJust mbRide $ \ride -> do
    booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
    rider <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
    pendingEntries <- RidePaymentFinance.findUnsettledRidePaymentEntries rideIdText
    Wallet.withRiderWalletLock booking.riderId $ TopUp.creditCharged booking.riderId booking.merchantId booking.merchantOperatingCityId order
    unless (null pendingEntries) $ do
      mbCharge <- chargeFor ride
      let ledgerCtx = fareCtx booking ride rider (fromMaybe INR ((.currency) <$> listToMaybe pendingEntries)) True
      case mbCharge of
        Just charge -> void $ Charge.settle charge booking ledgerCtx RidePaymentFinance.settledReasonRidePayment
        Nothing ->
          RidePaymentFinance.settleRidePaymentLedger ledgerCtx (map (.id) pendingEntries) RidePaymentFinance.settledReasonRidePayment >>= \case
            Right () -> logInfo $ "settled " <> show (length pendingEntries) <> " entries via webhook for ride " <> rideIdText
            Left err -> logError $ "webhook settle failed for ride " <> rideIdText <> ": " <> show err
      void $ RidePaymentFinance.markRideInvoicePaid rideIdText
      QRide.markPaymentStatus DRide.Completed ride.id

-- | A pay-now wallet top-up order (dues) is CHARGED: credit and run the after-credit hooks.
onWalletTopUpCharged :: (FareFlow m r c) => DOrder.PaymentOrder -> m ()
onWalletTopUpCharged order = do
  let riderId = cast @DPayment.Person @DP.Person order.personId
  person <- QPerson.findById riderId >>= fromMaybeM (PersonNotFound riderId.getId)
  mocId <- maybe (pure person.merchantOperatingCityId) (pure . cast) order.merchantOperatingCityId
  Wallet.withRiderWalletLock person.id $ TopUp.creditCharged person.id (cast order.merchantId) mocId order
  afterWalletCredited person
